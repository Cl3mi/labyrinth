"""Unit tests for protocol_smoke.py: framing, masking, handshake, message
building, argument parsing and one socket round trip against a minimal
in-process WebSocket server. Standard library only."""

import base64
import contextlib
import hashlib
import io
import os
import socket
import struct
import sys
import threading
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import protocol_smoke as ps  # noqa: E402


class UrlTest(unittest.TestCase):
    def test_host_port_path(self):
        self.assertEqual(ps.parse_ws_url("ws://127.0.0.1:8082/game"), ("127.0.0.1", 8082, "/game"))

    def test_default_port_and_path(self):
        self.assertEqual(ps.parse_ws_url("ws://example.test"), ("example.test", 80, "/"))

    def test_rejects_other_schemes(self):
        for url in ("http://127.0.0.1:8082/game", "wss://127.0.0.1/game", "127.0.0.1:8082"):
            with self.subTest(url=url), self.assertRaises(ValueError):
                ps.parse_ws_url(url)


class HandshakeTest(unittest.TestCase):
    # RFC 6455, section 1.3
    KEY = "dGhlIHNhbXBsZSBub25jZQ=="
    ACCEPT = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="

    def test_accept_key_rfc_example(self):
        self.assertEqual(ps.accept_key(self.KEY), self.ACCEPT)

    def test_request_has_required_headers(self):
        req = ps.handshake_request("127.0.0.1", 8082, "/game", self.KEY).decode()
        lines = req.split("\r\n")
        self.assertEqual(lines[0], "GET /game HTTP/1.1")
        self.assertIn("Host: 127.0.0.1:8082", lines)
        self.assertIn("Upgrade: websocket", lines)
        self.assertIn("Connection: Upgrade", lines)
        self.assertIn("Sec-WebSocket-Key: " + self.KEY, lines)
        self.assertIn("Sec-WebSocket-Version: 13", lines)
        self.assertTrue(req.endswith("\r\n\r\n"))

    def test_response_ok(self):
        head = ("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n"
                "Connection: Upgrade\r\nSec-WebSocket-Accept: " + self.ACCEPT).encode()
        ps.check_handshake_response(head, self.KEY)

    def test_response_wrong_status(self):
        with self.assertRaisesRegex(ps.SmokeFailure, "expected 101"):
            ps.check_handshake_response(b"HTTP/1.1 400 Bad Request\r\n", self.KEY)

    def test_response_wrong_accept(self):
        head = b"HTTP/1.1 101 Switching Protocols\r\nSec-WebSocket-Accept: bogus"
        with self.assertRaisesRegex(ps.SmokeFailure, "Sec-WebSocket-Accept"):
            ps.check_handshake_response(head, self.KEY)


class MaskingTest(unittest.TestCase):
    def test_mask_is_an_involution(self):
        key = b"\x01\x02\x03\x04"
        data = os.urandom(1000)
        self.assertEqual(ps.apply_mask(ps.apply_mask(data, key), key), data)

    def test_rfc_example(self):
        # RFC 6455, section 5.7: "Hello" masked with 37 fa 21 3d
        self.assertEqual(ps.apply_mask(b"Hello", bytes.fromhex("37fa213d")), bytes.fromhex("7f9f4d5158"))


class EncodeFrameTest(unittest.TestCase):
    def test_rfc_masked_text_frame(self):
        frame = ps.encode_frame(ps.OP_TEXT, b"Hello", mask_key=bytes.fromhex("37fa213d"))
        self.assertEqual(frame, bytes.fromhex("818537fa213d7f9f4d5158"))

    def test_client_frames_are_always_masked(self):
        frame = ps.encode_frame(ps.OP_TEXT, b"x")
        self.assertTrue(frame[1] & 0x80)
        self.assertEqual(len(frame), 2 + 4 + 1)

    def test_length_encodings(self):
        for n, header_len, marker in ((125, 2, 125), (126, 4, 126), (65535, 4, 126), (65536, 10, 127)):
            with self.subTest(n=n):
                frame = ps.encode_frame(ps.OP_TEXT, b"a" * n, mask_key=b"\0\0\0\0")
                self.assertEqual(frame[1] & 0x7F, marker)
                self.assertEqual(len(frame), header_len + 4 + n)
                if marker == 126:
                    self.assertEqual(struct.unpack(">H", frame[2:4])[0], n)
                if marker == 127:
                    self.assertEqual(struct.unpack(">Q", frame[2:10])[0], n)

    def test_close_frame_carries_status_code(self):
        frame = ps.encode_close(1000, mask_key=b"\0\0\0\0")
        self.assertEqual(frame[0], 0x88)
        self.assertEqual(frame[6:], b"\x03\xe8")


class DecodeFrameTest(unittest.TestCase):
    def test_rfc_unmasked_text_frame(self):
        frame, used = ps.decode_frame(bytes.fromhex("810548656c6c6f"))
        self.assertEqual((frame.fin, frame.opcode, frame.masked, frame.payload, used),
                         (True, ps.OP_TEXT, False, b"Hello", 7))

    def test_masked_frame(self):
        frame, _ = ps.decode_frame(bytes.fromhex("818537fa213d7f9f4d5158"))
        self.assertEqual(frame.payload, b"Hello")

    def test_incomplete_returns_none(self):
        full = ps.encode_frame(ps.OP_TEXT, b"a" * 300, mask_key=b"abcd")
        for cut in (0, 1, 3, 5, len(full) - 1):
            with self.subTest(cut=cut):
                self.assertIsNone(ps.decode_frame(full[:cut]))

    def test_16_and_64_bit_lengths(self):
        for n in (300, 70000):
            with self.subTest(n=n):
                header = b"\x81" + (bytes([126]) + struct.pack(">H", n) if n < 65536
                                    else bytes([127]) + struct.pack(">Q", n))
                frame, used = ps.decode_frame(header + b"z" * n)
                self.assertEqual((len(frame.payload), used), (n, len(header) + n))

    def test_two_frames_in_one_buffer(self):
        buf = bytes.fromhex("810548656c6c6f") + bytes.fromhex("8a00")
        first, used = ps.decode_frame(buf)
        second, _ = ps.decode_frame(buf[used:])
        self.assertEqual((first.payload, second.opcode), (b"Hello", ps.OP_PONG))


class AssemblerTest(unittest.TestCase):
    def test_fragmented_text_message(self):
        # RFC 6455, section 5.7: "Hel" + "lo" in two fragments
        asm = ps.MessageAssembler()
        f1, _ = ps.decode_frame(bytes.fromhex("010348656c"))
        f2, _ = ps.decode_frame(bytes.fromhex("80026c6f"))
        self.assertIsNone(asm.feed(f1))
        self.assertEqual(asm.feed(f2), "Hello")

    def test_control_frame_between_fragments_is_not_data(self):
        asm = ps.MessageAssembler()
        f1, _ = ps.decode_frame(bytes.fromhex("010348656c"))
        ping, _ = ps.decode_frame(bytes.fromhex("8900"))
        f2, _ = ps.decode_frame(bytes.fromhex("80026c6f"))
        asm.feed(f1)
        self.assertIsNone(asm.feed(ping))
        self.assertEqual(asm.feed(f2), "Hello")


class MessagesTest(unittest.TestCase):
    def test_connect(self):
        self.assertEqual(ps.connect_msg("smoke-1-1"), {"type": "CONNECT", "username": "smoke-1-1"})

    def test_start_game_one_treasure_per_player_no_bonus(self):
        for n in (2, 3, 4):
            with self.subTest(players=n):
                self.assertEqual(ps.start_game_msg(n), {
                    "type": "START_GAME",
                    "boardSize": {"rows": 7, "cols": 7},
                    "treasureCardCount": n,
                    "totalBonusCount": 0,
                })

    def test_push_and_move(self):
        self.assertEqual(ps.push_tile_msg(1, "DOWN"),
                         {"type": "PUSH_TILE", "rowOrColIndex": 1, "direction": "DOWN"})
        self.assertEqual(ps.move_pawn_msg(0, 6),
                         {"type": "MOVE_PAWN", "targetCoordinates": {"row": 0, "column": 6}})

    def test_disconnect(self):
        self.assertEqual(ps.disconnect_msg(), {"type": "DISCONNECT"})

    def test_push_order_starts_with_column_1_down(self):
        self.assertEqual(ps.PUSH_CANDIDATES,
                         [(1, "DOWN"), (3, "DOWN"), (5, "DOWN"), (1, "RIGHT"), (3, "RIGHT")])

    def test_push_order_rotates_per_turn(self):
        self.assertEqual(ps.push_order(0), ps.PUSH_CANDIDATES)
        self.assertEqual(ps.push_order(1)[0], (3, "DOWN"))
        self.assertEqual(ps.push_order(5), ps.PUSH_CANDIDATES)
        for turn in range(7):
            with self.subTest(turn=turn):
                self.assertEqual(sorted(ps.push_order(turn)), sorted(ps.PUSH_CANDIDATES))

    def test_player_names(self):
        self.assertEqual(ps.player_names("smoke-X", 3), ["smoke-X-1", "smoke-X-2", "smoke-X-3"])

    def test_own_position_from_state(self):
        state = {"players": [
            {"playerInfo": {"id": "a"}, "currentPosition": {"row": 0, "column": 0}},
            {"playerInfo": {"id": "b"}, "currentPosition": {"row": 0, "column": 6}},
        ]}
        self.assertEqual(ps.own_position(state, "b"), (0, 6))

    def test_turn_of_state(self):
        state = {"currentTurnInfo": {"currentPlayerId": "a", "state": "WAITING_FOR_MOVE"}}
        self.assertEqual(ps.turn_of(state), ("a", "WAITING_FOR_MOVE"))


class ArgsTest(unittest.TestCase):
    def parse(self, *argv, env=None):
        return ps.parse_args(list(argv), env=env or {})

    def test_defaults(self):
        a = self.parse("--url", "ws://h:1/game", env={"RUN_ID": "20261129T000000Z"})
        self.assertEqual((a.players, a.game, a.timeout, a.verbose), (2, False, 300.0, False))
        self.assertEqual(a.name_prefix, "smoke-20261129T000000Z")

    def test_prefix_without_run_id_is_utc_timestamp(self):
        a = self.parse("--url", "ws://h:1/game")
        self.assertRegex(a.name_prefix, r"^smoke-\d{8}T\d{6}Z$")

    def test_all_options(self):
        a = self.parse("--url", "ws://h:1/game", "--players", "3", "--game",
                       "--name-prefix", "p", "--timeout", "42", "-v")
        self.assertEqual((a.players, a.game, a.name_prefix, a.timeout, a.verbose), (3, True, "p", 42.0, True))

    def test_invalid_values_exit_2(self):
        for argv in ([], ["--url", "ws://h:1/game", "--players", "1"],
                     ["--url", "ws://h:1/game", "--players", "5"],
                     ["--url", "http://h:1/game"],
                     ["--url", "ws://h:1/game", "--timeout", "0"]):
            with self.subTest(argv=argv), contextlib.redirect_stderr(io.StringIO()):
                with self.assertRaises(SystemExit) as cm:
                    self.parse(*argv)
                self.assertEqual(cm.exception.code, 2)


class FrameLogTest(unittest.TestCase):
    def test_keeps_last_20_and_truncates(self):
        log = ps.FrameLog(keep=20, width=50)
        for i in range(25):
            log.add("smoke-1", "<", '{"type":"X","i":%d}' % i)
        log.add("smoke-2", ">", "y" * 200)
        lines = log.tail()
        self.assertEqual(len(lines), 20)
        self.assertIn('"i":6}', lines[0])
        self.assertIn("smoke-2 >", lines[-1])
        self.assertIn("(200 bytes)", lines[-1])

    def test_verbose_prints_each_frame(self):
        out = io.StringIO()
        log = ps.FrameLog(echo=out)
        log.add("smoke-1", ">", '{"type":"CONNECT"}')
        self.assertIn('smoke-1 > {"type":"CONNECT"}', out.getvalue())


class SocketRoundTripTest(unittest.TestCase):
    """WSConnection against a minimal server: handshake, a masked client frame,
    an unmasked server frame, a server ping answered with a pong, and close."""

    def setUp(self):
        self.srv = socket.socket()
        self.srv.bind(("127.0.0.1", 0))
        self.srv.listen(1)
        self.port = self.srv.getsockname()[1]
        self.got = {}
        self.thread = threading.Thread(target=self.serve, daemon=True)
        self.thread.start()

    def tearDown(self):
        self.srv.close()
        self.thread.join(5)

    def serve(self):
        conn, _ = self.srv.accept()
        with conn:
            conn.settimeout(5)
            buf = b""
            while b"\r\n\r\n" not in buf:
                buf += conn.recv(4096)
            head, buf = buf.split(b"\r\n\r\n", 1)
            key = [line.split(b": ", 1)[1] for line in head.split(b"\r\n")
                   if line.lower().startswith(b"sec-websocket-key")][0]
            accept = base64.b64encode(hashlib.sha1(key + ps.GUID.encode()).digest())
            conn.sendall(b"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n"
                         b"Connection: Upgrade\r\nSec-WebSocket-Accept: " + accept + b"\r\n\r\n")
            conn.sendall(b"\x89\x02hi" + b"\x81\x0c" + b'{"type":"A"}')
            frames = []
            while len(frames) < 3:
                decoded = ps.decode_frame(buf)
                if decoded is None:
                    buf += conn.recv(4096)
                    continue
                frame, used = decoded
                buf = buf[used:]
                frames.append(frame)
                if frame.opcode == ps.OP_CLOSE:
                    conn.sendall(b"\x88\x02\x03\xe8")
            self.got["frames"] = frames

    def test_round_trip(self):
        conn = ps.WSConnection(f"ws://127.0.0.1:{self.port}/game", timeout=5)
        messages = []
        while not messages:
            messages = conn.read_available(1.0)
        self.assertEqual(messages, ['{"type":"A"}'])
        conn.send_text('{"type":"CONNECT"}')
        conn.close()
        self.thread.join(5)
        frames = self.got["frames"]
        self.assertEqual([f.opcode for f in frames], [ps.OP_PONG, ps.OP_TEXT, ps.OP_CLOSE])
        self.assertEqual(frames[0].payload, b"hi")
        self.assertTrue(all(f.masked for f in frames), "client frames must be masked")
        self.assertEqual(frames[1].payload, b'{"type":"CONNECT"}')
        self.assertTrue(conn.closed)


class ReconnectScheduleTest(unittest.TestCase):
    """The real client's schedule: 0.5 s after the loss, then 1, 2, 4, 8 s after
    each failed attempt, 5 attempts, then its dialog."""

    def test_delays_match_the_client(self):
        self.assertEqual(ps.reconnect_delays(), [0.5, 1.0, 2.0, 4.0, 8.0])

    def test_message_has_only_the_token(self):
        self.assertEqual(ps.reconnect_msg("t-1"), {"type": "CONNECT", "identifierToken": "t-1"})

    def run_schedule(self, succeed_on, attempt_secs=0.0):
        now = [100.0]
        calls = []

        def clock():
            return now[0]

        def sleep(s):
            now[0] += s

        def attempt(url, token):
            calls.append(now[0])
            now[0] += attempt_secs
            if len(calls) == succeed_on:
                return "conn", ['{"type":"CONNECT_ACK"}'], {"type": "CONNECT_ACK"}
            raise OSError("refused")

        return ps.reconnect_on_schedule("ws://h:1/game", "tok", 100.0, attempt=attempt,
                                        sleep=sleep, clock=clock), calls

    def test_attempt_times_after_failures(self):
        (k, at, conn, _, answer, errors), calls = self.run_schedule(succeed_on=5)
        self.assertEqual([c - 100 for c in calls], [0.5, 1.5, 3.5, 7.5, 15.5])
        self.assertEqual((k, at - 100, conn, answer["type"], len(errors)), (5, 15.5, "conn", "CONNECT_ACK", 4))

    def test_attempt_duration_shifts_the_next_one(self):
        _, calls = self.run_schedule(succeed_on=3, attempt_secs=0.25)
        self.assertEqual([c - 100 for c in calls], [0.5, 1.75, 4.0])

    def test_gives_up_after_five_failures(self):
        (k, _, conn, _, answer, errors), calls = self.run_schedule(succeed_on=99)
        self.assertEqual((k, conn, answer, len(calls), len(errors)), (5, None, None, 5, 5))
        self.assertIn("attempt 5: OSError: refused", errors[-1])


class ReconnectArgsTest(unittest.TestCase):
    def parse(self, *argv):
        return ps.parse_args(["--url", "ws://h:1/game", *argv], env={})

    def test_names_set_the_player_count(self):
        a = self.parse("--names", "Alice,Bob")
        self.assertEqual((a.names, a.players), (["Alice", "Bob"], 2))
        self.assertEqual(ps.names_of(a), ["Alice", "Bob"])

    def test_reconnect_options(self):
        a = self.parse("--reconnect", "--ready-file", "/tmp/x", "--expect-reconnect", "player-not-found")
        self.assertEqual((a.reconnect, a.ready_file, a.expect_reconnect), (True, "/tmp/x", "player-not-found"))
        self.assertEqual(self.parse("--game", "--reconnect").expect_reconnect, "ack")

    def test_invalid_combinations_exit_2(self):
        for argv in (["--names", "Alice"], ["--names", "A,A"], ["--names", "A,,B"],
                     ["--names", "a,b,c,d,e"], ["--ready-file", "x"],
                     ["--expect-reconnect", "player-not-found"],
                     ["--game", "--reconnect", "--expect-reconnect", "player-not-found"]):
            with self.subTest(argv=argv), contextlib.redirect_stderr(io.StringIO()):
                with self.assertRaises(SystemExit) as cm:
                    self.parse(*argv)
                self.assertEqual(cm.exception.code, 2)


class ReconnectAttemptTest(unittest.TestCase):
    """reconnect_attempt against a minimal server: the first frame is CONNECT with
    only the token; the CONNECT_ACK is the answer. A server that never answers
    makes the attempt fail after the timeout."""

    def setUp(self):
        self.srv = socket.socket()
        self.srv.bind(("127.0.0.1", 0))
        self.srv.listen(1)
        self.port = self.srv.getsockname()[1]
        self.got = {}

    def tearDown(self):
        self.srv.close()

    def serve(self, answer):
        conn, _ = self.srv.accept()
        with conn:
            conn.settimeout(5)
            buf = b""
            while b"\r\n\r\n" not in buf:
                buf += conn.recv(4096)
            head, buf = buf.split(b"\r\n\r\n", 1)
            key = [line.split(b": ", 1)[1] for line in head.split(b"\r\n")
                   if line.lower().startswith(b"sec-websocket-key")][0]
            accept = base64.b64encode(hashlib.sha1(key + ps.GUID.encode()).digest())
            conn.sendall(b"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n"
                         b"Connection: Upgrade\r\nSec-WebSocket-Accept: " + accept + b"\r\n\r\n")
            while ps.decode_frame(buf) is None:
                buf += conn.recv(4096)
            self.got["first"] = ps.decode_frame(buf)[0].payload
            if answer:
                conn.sendall(b"\x81" + bytes([len(answer)]) + answer)
            try:
                conn.recv(4096)  # until the client closes
            except OSError:
                pass

    def start(self, answer):
        t = threading.Thread(target=self.serve, args=(answer,), daemon=True)
        t.start()
        return t

    def test_ack_is_the_answer(self):
        t = self.start(b'{"type":"CONNECT_ACK","playerId":"p1"}')
        conn, messages, answer = ps.reconnect_attempt(f"ws://127.0.0.1:{self.port}/game", "tok-1")
        conn.close(wait=0.2)
        t.join(5)
        self.assertEqual(self.got["first"], b'{"type":"CONNECT","identifierToken":"tok-1"}')
        self.assertEqual((answer["type"], answer["playerId"], len(messages)), ("CONNECT_ACK", "p1", 1))

    def test_no_answer_fails(self):
        t = self.start(None)
        with self.assertRaisesRegex(ps.SmokeFailure, "no CONNECT_ACK or ACTION_ERROR within 0.3s"):
            ps.reconnect_attempt(f"ws://127.0.0.1:{self.port}/game", "tok-1", timeout=0.3)
        t.join(5)

    def test_refused_connection_raises_oserror(self):
        self.srv.close()
        with self.assertRaises(OSError):
            ps.reconnect_attempt(f"ws://127.0.0.1:{self.port}/game", "tok-1", timeout=0.3)


if __name__ == "__main__":
    unittest.main()
