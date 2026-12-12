#!/usr/bin/env python3
"""Protocol smoke test for the Labyrinth game server, standard library only.

    protocol_smoke.py --url ws://HOST:PORT/game --players 2 [--game]
                      [--name-prefix P | --names A,B] [--timeout S] [-v]
                      [--reconnect [--ready-file F] [--expect-reconnect ack|player-not-found]]

Lobby scenario (default): every player connects and gets CONNECT_ACK, all
players see each other in LOBBY_STATE, then everyone sends DISCONNECT and the
lobby is empty again (checked by one extra player that sees only itself).

--game: the admin starts a 7x7 game with one treasure per player and no
bonuses. Every player plays its first turn as the minimal legal turn (push
column 1 DOWN, or the next push from PUSH_CANDIDATES if the server refuses
it, then move the pawn to its own position). Players 2..n then close their
socket, player 1 stays and keeps playing minimal turns until GAME_OVER, with
the push order rotated per turn (see push_order).
The server's AI only plays for players that are disconnected (TOGGLE_AI on a
connected player only sets a flag, the real client runs its own AI), and a
game in which every player has left is aborted. Leaving one scripted player
connected and letting the server play for the others is therefore how a
scripted game reaches GAME_OVER, usually within a few seconds, without any
change to the server. Players 2..n close without DISCONNECT, because
DISCONNECT followed by a close hands the player to the AI twice.

--reconnect (fault tests): once every player is connected (lobby) or has
played one turn with every player still connected (--game), the script
touches --ready-file and waits until the server drops every connection (the
test kills or restarts the server). Then each player reconnects as the real
client does: a new WebSocket, then CONNECT with only the identifierToken from
its CONNECT_ACK, on the client's schedule (first attempt 0.5 s after the
connection was lost, then 1, 2, 4, 8 s after each failed attempt, 5 attempts,
after that the client shows its manual reconnect dialog). An attempt fails
when the handshake does not get 101 or no answer arrives within 2 s.
Expected answer (--expect-reconnect): ack = CONNECT_ACK for the same player,
after which a --game continues to GAME_OVER; player-not-found = ACTION_ERROR
PLAYER_NOT_FOUND, after which each player sends CONNECT with its name (the
real client's fallback) and all must be back in LOBBY_STATE. One line per
player: "RECONNECT <name> attempt=<k> lost=<epoch> reconnected=<epoch>
after=<s> result=<CONNECT_ACK|PLAYER_NOT_FOUND|...>".

Player names are <name-prefix>-<n> (default smoke-$RUN_ID, or smoke-<UTC
timestamp>), or exactly the --names list, so one grep finds a run's log
lines. -v prints every frame with time and player; on a failure the last 20
frames are printed anyway.
Exit code 0 = pass, 1 = fail, 2 = usage error.
"""

import argparse
import base64
import collections
import hashlib
import json
import os
import select
import socket
import struct
import sys
import threading
import time
import urllib.parse

GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
OP_CONT, OP_TEXT, OP_BINARY, OP_CLOSE, OP_PING, OP_PONG = 0x0, 0x1, 0x2, 0x8, 0x9, 0xA

# Minimal legal pushes, in order. Column 1 DOWN is the default; the server
# refuses it right after a column 1 UP (no reversing the last push), so the
# next candidate is tried. Even indices hold fixed tiles and are never pushed.
PUSH_CANDIDATES = [(1, "DOWN"), (3, "DOWN"), (5, "DOWN"), (1, "RIGHT"), (3, "RIGHT")]


def push_order(turn):
    """Candidates for a player's <turn>-th own turn (0 = first: column 1 DOWN first).

    Player 1 rotates the start, because the server's AI often plans exactly the
    reverse of the last push (e.g. column 1 UP), which the server refuses; it then
    falls back to a random push and can loop for minutes. Rotating means one push
    blocks the AI's plan on at most one turn in five.
    """
    k = turn % len(PUSH_CANDIDATES)
    return PUSH_CANDIDATES[k:] + PUSH_CANDIDATES[:k]
MAX_PLAYERS = 4  # the server's lobby size

# The real client's reconnect schedule (ReconnectionManager): first attempt 0.5 s
# after the connection is lost; after failed attempt k the next one follows after
# min(1 s * 2^(k-1), 16 s); after 5 failed attempts the client gives up (dialog).
RECONNECT_FIRST_DELAY = 0.5
RECONNECT_ATTEMPTS = 5
RECONNECT_ANSWER_TIMEOUT = 2.0  # the client's wait for CONNECT_ACK before its fallback


def reconnect_delays():
    """Seconds to wait before each attempt: after the loss, then after each failure."""
    return [RECONNECT_FIRST_DELAY] + [min(1.0 * 2 ** (k - 1), 16.0) for k in range(1, RECONNECT_ATTEMPTS)]

Frame = collections.namedtuple("Frame", "fin opcode masked payload")


class SmokeFailure(Exception):
    """A protocol expectation was not met; the message names expected and actual."""


# ---------------------------------------------------------------- framing

def parse_ws_url(url):
    """ws://host[:port][/path] -> (host, port, path). Only plain ws:// is supported."""
    parts = urllib.parse.urlsplit(url)
    if parts.scheme != "ws" or not parts.hostname:
        raise ValueError(f"expected a ws:// URL, got {url!r}")
    return parts.hostname, parts.port or 80, parts.path or "/"


def accept_key(key):
    return base64.b64encode(hashlib.sha1((key + GUID).encode()).digest()).decode()


def handshake_request(host, port, path, key):
    return (f"GET {path} HTTP/1.1\r\n"
            f"Host: {host}:{port}\r\n"
            "Upgrade: websocket\r\n"
            "Connection: Upgrade\r\n"
            f"Sec-WebSocket-Key: {key}\r\n"
            "Sec-WebSocket-Version: 13\r\n"
            "\r\n").encode()


def check_handshake_response(head, key):
    lines = head.decode("latin-1").split("\r\n")
    status = lines[0] if lines else ""
    if " 101 " not in status + " ":
        raise SmokeFailure(f"handshake: expected 101 Switching Protocols, got {status!r}")
    headers = {}
    for line in lines[1:]:
        name, _, value = line.partition(":")
        headers[name.strip().lower()] = value.strip()
    expected = accept_key(key)
    actual = headers.get("sec-websocket-accept")
    if actual != expected:
        raise SmokeFailure(f"handshake: expected Sec-WebSocket-Accept {expected!r}, got {actual!r}")


def apply_mask(data, key):
    if not data:
        return b""
    n = len(data)
    repeated = (key * (n // 4 + 1))[:n]
    return (int.from_bytes(data, "big") ^ int.from_bytes(repeated, "big")).to_bytes(n, "big")


def encode_frame(opcode, payload, mask_key=None, fin=True):
    """One client frame. Clients must mask every frame (RFC 6455, 5.3)."""
    if mask_key is None:
        mask_key = os.urandom(4)
    n = len(payload)
    head = bytes([(0x80 if fin else 0) | opcode])
    if n < 126:
        head += bytes([0x80 | n])
    elif n < 1 << 16:
        head += bytes([0x80 | 126]) + struct.pack(">H", n)
    else:
        head += bytes([0x80 | 127]) + struct.pack(">Q", n)
    return head + mask_key + apply_mask(payload, mask_key)


def encode_close(code=1000, mask_key=None):
    return encode_frame(OP_CLOSE, struct.pack(">H", code), mask_key=mask_key)


def decode_frame(buf):
    """-> (Frame, bytes used), or None while the frame is incomplete."""
    if len(buf) < 2:
        return None
    b1, b2 = buf[0], buf[1]
    masked, n, pos = bool(b2 & 0x80), b2 & 0x7F, 2
    if n == 126:
        if len(buf) < 4:
            return None
        n, pos = struct.unpack(">H", buf[2:4])[0], 4
    elif n == 127:
        if len(buf) < 10:
            return None
        n, pos = struct.unpack(">Q", buf[2:10])[0], 10
    key = b""
    if masked:
        if len(buf) < pos + 4:
            return None
        key, pos = buf[pos:pos + 4], pos + 4
    if len(buf) < pos + n:
        return None
    payload = buf[pos:pos + n]
    if masked:
        payload = apply_mask(payload, key)
    return Frame(bool(b1 & 0x80), b1 & 0x0F, masked, payload), pos + n


class MessageAssembler:
    """Joins fragmented text frames; control frames are not data and return None."""

    def __init__(self):
        self.parts = []

    def feed(self, frame):
        if frame.opcode >= OP_CLOSE:
            return None
        self.parts.append(frame.payload)
        if not frame.fin:
            return None
        data, self.parts = b"".join(self.parts), []
        return data.decode("utf-8")


class WSConnection:
    """A blocking RFC 6455 client connection with masked text frames."""

    def __init__(self, url, timeout=10.0):
        host, port, path = parse_ws_url(url)
        self.sock = socket.create_connection((host, port), timeout=timeout)
        key = base64.b64encode(os.urandom(16)).decode()
        self.sock.sendall(handshake_request(host, port, path, key))
        buf = b""
        while b"\r\n\r\n" not in buf:
            chunk = self.sock.recv(4096)
            if not chunk:
                raise SmokeFailure("handshake: connection closed before the response")
            buf += chunk
        head, self.buf = buf.split(b"\r\n\r\n", 1)
        check_handshake_response(head, key)
        self.assembler = MessageAssembler()
        self.closed = False
        self.close_sent = False

    def fileno(self):
        return self.sock.fileno()

    def send_text(self, text):
        self.sock.sendall(encode_frame(OP_TEXT, text.encode("utf-8")))

    def _drain_buffer(self):
        messages = []
        while True:
            decoded = decode_frame(self.buf)
            if decoded is None:
                return messages
            frame, used = decoded
            self.buf = self.buf[used:]
            if frame.opcode == OP_PING:
                self.sock.sendall(encode_frame(OP_PONG, frame.payload))
            elif frame.opcode == OP_CLOSE:
                if not self.close_sent:
                    self.sock.sendall(encode_frame(OP_CLOSE, frame.payload[:2]))
                    self.close_sent = True
                self.closed = True
                return messages
            else:
                text = self.assembler.feed(frame)
                if text is not None:
                    messages.append(text)

    def read_available(self, timeout=0.0):
        """Reads what arrives within timeout and returns complete text messages."""
        if self.closed:
            return []
        ready, _, _ = select.select([self.sock], [], [], timeout)
        if ready:
            chunk = self.sock.recv(65536)
            if not chunk:
                self.closed = True
            self.buf += chunk
        return self._drain_buffer()

    def close(self, code=1000, wait=2.0):
        """Close handshake: send close, wait briefly for the server's close."""
        try:
            if not self.closed and not self.close_sent:
                self.sock.sendall(encode_close(code))
                self.close_sent = True
            end = time.monotonic() + wait
            while not self.closed and time.monotonic() < end:
                self.read_available(max(0.0, end - time.monotonic()))
        except OSError:
            pass
        finally:
            self.closed = True
            self.sock.close()


# ---------------------------------------------------------------- messages

def connect_msg(username):
    return {"type": "CONNECT", "username": username}


def reconnect_msg(token):
    """What the real client sends after a reconnect: CONNECT with only the token."""
    return {"type": "CONNECT", "identifierToken": token}


def start_game_msg(players):
    return {"type": "START_GAME", "boardSize": {"rows": 7, "cols": 7},
            "treasureCardCount": players, "totalBonusCount": 0}


def push_tile_msg(index, direction):
    return {"type": "PUSH_TILE", "rowOrColIndex": index, "direction": direction}


def move_pawn_msg(row, column):
    return {"type": "MOVE_PAWN", "targetCoordinates": {"row": row, "column": column}}


def disconnect_msg():
    return {"type": "DISCONNECT"}


def player_names(prefix, n):
    return [f"{prefix}-{i}" for i in range(1, n + 1)]


def own_position(state, player_id):
    for p in state.get("players") or []:
        if p["playerInfo"]["id"] == player_id:
            pos = p["currentPosition"]
            return pos["row"], pos["column"]
    raise SmokeFailure(f"game state: expected player {player_id} in players, not found")


def turn_of(state):
    info = state.get("currentTurnInfo") or {}
    return info.get("currentPlayerId"), info.get("state")


def lobby_names(msg):
    return sorted(p["name"] for p in msg.get("players") or [])


# ---------------------------------------------------------------- arguments

def parse_args(argv, env=None):
    env = os.environ if env is None else env
    run_id = env.get("RUN_ID") or time.strftime("%Y%m%dT%H%M%SZ", time.gmtime())

    def ws_url(value):
        try:
            parse_ws_url(value)
        except ValueError as e:
            raise argparse.ArgumentTypeError(str(e))
        return value

    def players(value):
        n = int(value)
        if not 2 <= n <= MAX_PLAYERS:
            raise argparse.ArgumentTypeError(f"expected 2..{MAX_PLAYERS} players, got {n}")
        return n

    def seconds(value):
        s = float(value)
        if s <= 0:
            raise argparse.ArgumentTypeError(f"expected a positive number of seconds, got {value}")
        return s

    def names_list(value):
        names = [n.strip() for n in value.split(",")]
        if not 2 <= len(names) <= MAX_PLAYERS or not all(names) or len(set(names)) != len(names):
            raise argparse.ArgumentTypeError(f"expected 2..{MAX_PLAYERS} distinct non-empty names, got {value!r}")
        return names

    p = argparse.ArgumentParser(description=__doc__.split("\n\n")[0],
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--url", required=True, type=ws_url, help="ws://HOST:PORT/game")
    p.add_argument("--players", type=players, default=2, help="number of players (default 2)")
    p.add_argument("--game", action="store_true", help="play a game to GAME_OVER")
    p.add_argument("--name-prefix", default=f"smoke-{run_id}", help="player names are <prefix>-<n>")
    p.add_argument("--names", type=names_list, help="exact player names, comma-separated (sets --players)")
    p.add_argument("--reconnect", action="store_true",
                   help="wait until the server drops the connections, then reconnect like the real client")
    p.add_argument("--ready-file", help="with --reconnect: touched when the fault can be injected")
    p.add_argument("--expect-reconnect", choices=("ack", "player-not-found"), default="ack",
                   help="with --reconnect: the expected answer to the token (default ack)")
    p.add_argument("--timeout", type=seconds, default=300.0, help="overall deadline in seconds (default 300)")
    p.add_argument("-v", "--verbose", action="store_true", help="print every frame")
    a = p.parse_args(argv)
    if a.names:
        a.players = len(a.names)
    if (a.ready_file or a.expect_reconnect != "ack") and not a.reconnect:
        p.error("--ready-file and --expect-reconnect need --reconnect")
    if a.reconnect and a.game and a.expect_reconnect != "ack":
        p.error("--game --reconnect continues the game, so it expects ack")
    return a


# ---------------------------------------------------------------- session

class FrameLog:
    """Every frame with time and player; keeps the last `keep` for failure output."""

    def __init__(self, keep=20, width=400, echo=None):
        self.lines = collections.deque(maxlen=keep)
        self.width = width
        self.echo = echo
        self.start = time.monotonic()

    def add(self, player, direction, text):
        shown = text if len(text) <= self.width else f"{text[:self.width]}... ({len(text)} bytes)"
        line = f"{time.monotonic() - self.start:8.3f}s {player} {direction} {shown}"
        self.lines.append(line)
        if self.echo is not None:
            print(line, file=self.echo, flush=True)

    def tail(self):
        return list(self.lines)


class Player:
    def __init__(self, number, name, conn):
        self.number = number
        self.name = name
        self.conn = conn
        self.inbox = []
        self.cursor = 0
        self.player_id = None
        self.token = None


class Session:
    def __init__(self, url, deadline, log):
        self.url = url
        self.deadline = deadline
        self.log = log
        self.players = []

    def remaining(self):
        return self.deadline - time.monotonic()

    def join(self, name, number):
        conn = WSConnection(self.url, timeout=max(1.0, min(10.0, self.remaining())))
        player = Player(number, name, conn)
        self.players.append(player)
        self.send(player, connect_msg(name))
        ack = self.wait_for(player, lambda m: m.get("type") == "CONNECT_ACK", "CONNECT_ACK")
        player.player_id = ack["playerId"]
        player.token = ack.get("identifierToken")
        return player

    def send(self, player, msg):
        text = json.dumps(msg, separators=(",", ":"))
        self.log.add(player.name, ">", text)
        player.conn.send_text(text)

    def pump(self, timeout):
        open_players = [p for p in self.players if not p.conn.closed]
        if not open_players:
            time.sleep(timeout)
            return
        select.select([p.conn for p in open_players], [], [], timeout)
        for p in open_players:
            # also drains frames that arrived together with an earlier read
            for text in p.conn.read_available(0):
                self.log.add(p.name, "<", text)
                try:
                    msg = json.loads(text)
                except ValueError:
                    raise SmokeFailure(f"{p.name}: expected a JSON message, got {text[:200]!r}")
                p.inbox.append(msg)

    def skip_pending(self, player):
        """Reads what has arrived and ignores it, so later waits see only replies."""
        self.pump(0)
        player.cursor = len(player.inbox)

    def wait_for(self, player, pred, what):
        while True:
            while player.cursor < len(player.inbox):
                msg = player.inbox[player.cursor]
                player.cursor += 1
                if pred(msg):
                    return msg
            if player.conn.closed:
                raise SmokeFailure(f"{player.name}: expected {what}, but the server closed the connection")
            left = self.remaining()
            if left <= 0:
                seen = [m.get("type") for m in player.inbox[-5:]]
                raise SmokeFailure(f"{player.name}: expected {what} before the deadline, "
                                   f"last messages {seen}")
            self.pump(min(left, 0.5))

    def close_all(self):
        for p in self.players:
            if not p.conn.closed:
                p.conn.close(wait=0.5)


def is_type(*types):
    return lambda m: m.get("type") in types


def lobby_with(names):
    want = sorted(names)
    return lambda m: m.get("type") == "LOBBY_STATE" and lobby_names(m) == want


def join_all(session, names):
    players = [session.join(name, i) for i, name in enumerate(names, 1)]
    for p in players:
        session.wait_for(p, lobby_with(names), f"LOBBY_STATE with players {sorted(names)}")
    return players


def names_of(args):
    return args.names or player_names(args.name_prefix, args.players)


def touch(path):
    if path:
        with open(path, "w") as f:
            f.write(f"{time.time():.3f}\n")


def wait_until_dropped(session, players):
    """Pumps until the server has closed every player's connection; -> {name: epoch}."""
    lost = {}
    while len(lost) < len(players):
        for p in players:
            if p.conn.closed and p.name not in lost:
                lost[p.name] = time.time()
        if len(lost) == len(players):
            break
        if session.remaining() <= 0:
            raise SmokeFailure(f"--reconnect: expected the server to drop every connection, "
                               f"still open: {[p.name for p in players if p.name not in lost]}")
        session.pump(min(session.remaining(), 0.1))
    return lost


def reconnect_attempt(url, token, timeout=RECONNECT_ANSWER_TIMEOUT):
    """One attempt of the real client: handshake, CONNECT with the token, first answer.

    -> (conn, messages, answer) on an answer (CONNECT_ACK or ACTION_ERROR); raises
    OSError or SmokeFailure when the attempt fails (no 101, closed, no answer)."""
    conn = WSConnection(url, timeout=timeout)
    try:
        conn.send_text(json.dumps(reconnect_msg(token), separators=(",", ":")))
        messages, end = [], time.monotonic() + timeout
        while time.monotonic() < end and not conn.closed:
            for text in conn.read_available(max(0.0, end - time.monotonic())):
                messages.append(text)
                msg = json.loads(text)
                if msg.get("type") in ("CONNECT_ACK", "ACTION_ERROR"):
                    return conn, messages, msg
        raise SmokeFailure("no CONNECT_ACK or ACTION_ERROR within "
                           f"{timeout:g}s{' (connection closed)' if conn.closed else ''}")
    except Exception:
        conn.close(wait=0.2)
        raise


def reconnect_on_schedule(url, token, lost_at, attempt=reconnect_attempt, sleep=time.sleep, clock=time.time):
    """The client's attempts after a loss at epoch lost_at.

    -> (k, epoch, conn, messages, answer, errors) for the first attempt with an
    answer; conn is None when all RECONNECT_ATTEMPTS failed (the client's dialog)."""
    errors, base = [], lost_at
    for k, delay in enumerate(reconnect_delays(), 1):
        sleep(max(0.0, base + delay - clock()))
        try:
            conn, messages, answer = attempt(url, token)
            return k, clock(), conn, messages, answer, errors
        except (OSError, SmokeFailure, ValueError) as e:
            errors.append(f"attempt {k}: {type(e).__name__}: {e}")
            base = clock()
    return RECONNECT_ATTEMPTS, clock(), None, [], None, errors


def reconnect_all(session, players, lost):
    """Every player reconnects in its own thread (they are separate clients)."""
    results = {}

    def worker(p):
        results[p.name] = reconnect_on_schedule(session.url, p.token, lost[p.name])

    threads = [threading.Thread(target=worker, args=(p,), daemon=True) for p in players]
    for t in threads:
        t.start()
    for t in threads:
        t.join(max(1.0, session.remaining()))
    answers = {}
    for p in players:
        if p.name not in results:
            raise SmokeFailure(f"{p.name}: reconnect still running at the deadline")
        k, at, conn, messages, answer, errors = results[p.name]
        for e in errors:
            print(f"  {p.name} {e}", flush=True)
        if conn is None:
            print(f"RECONNECT {p.name} attempt={k} lost={lost[p.name]:.3f} reconnected=- "
                  f"after=- result=GAVE_UP", flush=True)
            raise SmokeFailure(f"{p.name}: expected a reconnect within the client's {RECONNECT_ATTEMPTS} "
                               f"attempts, all failed (the client would show its dialog)")
        result = answer["type"] if answer["type"] == "CONNECT_ACK" else answer.get("errorCode")
        print(f"RECONNECT {p.name} attempt={k} lost={lost[p.name]:.3f} reconnected={at:.3f} "
              f"after={at - lost[p.name]:.2f}s result={result}", flush=True)
        p.conn = conn
        for text in messages:
            session.log.add(p.name, "<", text)
            p.inbox.append(json.loads(text))
        p.cursor = len(p.inbox)
        answers[p.name] = answer
    return answers


def expect_reconnect_ack(players, answers):
    for p in players:
        a = answers[p.name]
        if a["type"] != "CONNECT_ACK" or a.get("playerId") != p.player_id:
            raise SmokeFailure(f"{p.name}: expected CONNECT_ACK for player {p.player_id} after the reconnect, "
                               f"got {a.get('type')} {a.get('errorCode') or a.get('playerId')} {a.get('message')!r}")


def run_lobby_reconnect(session, args):
    names = names_of(args)
    players = join_all(session, names)
    touch(args.ready_file)
    lost = wait_until_dropped(session, players)
    answers = reconnect_all(session, players, lost)
    if args.expect_reconnect == "ack":
        expect_reconnect_ack(players, answers)
    else:
        for p in players:
            a = answers[p.name]
            if a["type"] != "ACTION_ERROR" or a.get("errorCode") != "PLAYER_NOT_FOUND":
                raise SmokeFailure(f"{p.name}: expected ACTION_ERROR PLAYER_NOT_FOUND for the old token, "
                                   f"got {a.get('type')} {a.get('errorCode')} {a.get('message')!r}")
        # the real client's fallback: CONNECT with the name on the same connection
        for p in players:
            session.send(p, connect_msg(p.name))
            ack = session.wait_for(p, is_type("CONNECT_ACK"), "CONNECT_ACK after CONNECT with the name")
            p.player_id, p.token = ack["playerId"], ack.get("identifierToken")
    for p in players:
        session.wait_for(p, lobby_with(names), f"LOBBY_STATE with players {sorted(names)} after the reconnect")
    for p in players:
        session.send(p, disconnect_msg())
        p.conn.close()
    return f"lobby reconnect players={len(players)} answer={args.expect_reconnect}"


def run_lobby(session, args):
    if args.reconnect:
        return run_lobby_reconnect(session, args)
    names = names_of(args)
    players = join_all(session, names)
    first = players[0]
    for p in reversed(players[1:]):
        session.send(p, disconnect_msg())
        p.conn.close()
    session.wait_for(first, lobby_with([first.name]), f"LOBBY_STATE with only {first.name}")
    session.send(first, disconnect_msg())
    first.conn.close()
    check_name = f"{names[0]}-check" if args.names else f"{args.name_prefix}-{args.players + 1}"
    check = session.join(check_name, args.players + 1)
    session.wait_for(check, lobby_with([check_name]),
                     f"an empty lobby (LOBBY_STATE with only {check_name})")
    session.send(check, disconnect_msg())
    check.conn.close()
    return f"lobby players={args.players}"


def play_minimal_turn(session, player, turn=0):
    """Push (push_order(turn), the next candidate if refused), then move to the own position."""
    state = None
    for index, direction in push_order(turn):
        session.skip_pending(player)
        session.send(player, push_tile_msg(index, direction))
        reply = session.wait_for(
            player,
            lambda m: m.get("type") == "ACTION_ERROR" or (
                m.get("type") == "GAME_STATE_UPDATE"
                and turn_of(m) == (player.player_id, "WAITING_FOR_MOVE")),
            f"WAITING_FOR_MOVE after PUSH_TILE {index} {direction}")
        if reply["type"] == "GAME_STATE_UPDATE":
            state = reply
            break
        if reply.get("errorCode") != "INVALID_PUSH":
            raise SmokeFailure(f"{player.name}: PUSH_TILE {index} {direction}: expected INVALID_PUSH "
                               f"or a game state, got {reply.get('errorCode')} {reply.get('message')!r}")
    if state is None:
        raise SmokeFailure(f"{player.name}: expected one of {push_order(turn)} to be accepted, all refused")
    row, column = own_position(state, player.player_id)
    session.skip_pending(player)
    session.send(player, move_pawn_msg(row, column))
    reply = session.wait_for(
        player,
        lambda m: m.get("type") in ("ACTION_ERROR", "GAME_OVER") or (
            m.get("type") == "GAME_STATE_UPDATE" and turn_of(m)[0] != player.player_id),
        "the next turn after MOVE_PAWN")
    if reply["type"] == "ACTION_ERROR":
        raise SmokeFailure(f"{player.name}: MOVE_PAWN to own position ({row},{column}): expected the next "
                           f"turn, got {reply.get('errorCode')} {reply.get('message')!r}")
    return reply


def play_until_over(session, first, by_id, state, pending_first_turn, first_turns=0):
    """The loop of --game: player 1 and every player in pending_first_turn play
    minimal turns; the others are left to the server's AI. -> (GAME_OVER, counts)."""
    over = None
    scripted = ai_turns = 0
    while over is None:
        current, phase = turn_of(state)
        player = by_id.get(current)
        if player is None:
            raise SmokeFailure(f"game state: expected the current player to be one of ours, got {current}")
        if player is first or current in pending_first_turn:
            own_turns = first_turns if player is first else 0
            reply = play_minimal_turn(session, player, own_turns)
            if player is first:
                first_turns += 1
            scripted += 1
            pending_first_turn.discard(current)
            if player is not first:
                # The server's AI plays only for disconnected players: hand this one over
                # and wait until the server has done so before the game goes on.
                player.conn.close()
                session.wait_for(first, lambda m: m.get("type") == "PLAYER_UPDATED"
                                 and m["player"]["id"] == current
                                 and m["player"].get("isConnected") is False
                                 and m["player"].get("isAiControlled") is True,
                                 f"PLAYER_UPDATED: {player.name} disconnected and AI-controlled")
            if reply["type"] == "GAME_OVER":
                over = reply
            else:
                state = reply  # already shows whose turn is next
            continue
        if phase == "WAITING_FOR_PUSH":
            ai_turns += 1
        msg = session.wait_for(
            first,
            lambda m: m.get("type") == "GAME_OVER" or (
                m.get("type") == "GAME_STATE_UPDATE" and turn_of(m) != (current, phase)),
            "the next turn or GAME_OVER")
        if msg["type"] == "GAME_OVER":
            over = msg
        else:
            state = msg
    return over, scripted, ai_turns


def latest_state(session, player, settle=0.5):
    """Reads for `settle` seconds, -> the player's last GAME_STATE_UPDATE (or None)."""
    end = time.monotonic() + settle
    while time.monotonic() < end:
        session.pump(max(0.0, end - time.monotonic()))
    player.cursor = len(player.inbox)
    for msg in reversed(player.inbox):
        if msg.get("type") == "GAME_STATE_UPDATE":
            return msg
    return None


def run_game(session, args):
    names = names_of(args)
    players = join_all(session, names)
    first = players[0]
    by_id = {p.player_id: p for p in players}

    started = time.monotonic()
    session.send(first, start_game_msg(args.players))
    state = None
    for p in players:
        msg = session.wait_for(p, is_type("GAME_STARTED"), "GAME_STARTED")
        if p is first:
            state = msg

    first_turns = scripted_before = 0
    reconnect_note = ""
    if args.reconnect:
        # every player plays one turn and stays connected, then the fault
        for _ in players:
            current, _phase = turn_of(state)
            player = by_id.get(current)
            if player is None:
                raise SmokeFailure(f"game state: expected the current player to be one of ours, got {current}")
            reply = play_minimal_turn(session, player, first_turns if player is first else 0)
            first_turns += player is first
            scripted_before += 1
            if reply["type"] == "GAME_OVER":
                raise SmokeFailure("--reconnect: the game ended before the fault")
            state = reply
        touch(args.ready_file)
        lost = wait_until_dropped(session, players)
        expect_reconnect_ack(players, reconnect_all(session, players, lost))
        state = latest_state(session, first)
        if state is None:
            raise SmokeFailure(f"{first.name}: expected a GAME_STATE_UPDATE after the reconnect, got none")
        reconnect_note = " reconnected=all"

    over, scripted, ai_turns = play_until_over(session, first, by_id, state,
                                               {p.player_id for p in players[1:]}, first_turns)
    scripted += scripted_before
    game_secs = time.monotonic() - started

    ranking = over.get("ranking") or []
    if len(ranking) != args.players:
        raise SmokeFailure(f"GAME_OVER: expected {args.players} ranking entries, got {len(ranking)}")
    winner = by_id.get(over.get("winnerId"))
    session.send(first, disconnect_msg())
    first.conn.close()
    return (f"game players={args.players} game_over={game_secs:.1f}s "
            f"winner={winner.name if winner else over.get('winnerId')} "
            f"scripted_turns={scripted} ai_turns={ai_turns}{reconnect_note}")


def main(argv=None):
    args = parse_args(sys.argv[1:] if argv is None else argv)
    log = FrameLog(echo=sys.stdout if args.verbose else None)
    started = time.monotonic()
    session = Session(args.url, started + args.timeout, log)
    try:
        summary = (run_game if args.game else run_lobby)(session, args)
    except (SmokeFailure, OSError, KeyError, TypeError) as e:
        session.close_all()
        print(f"FAIL {type(e).__name__}: {e}", file=sys.stderr)
        print("last frames:", file=sys.stderr)
        for line in log.tail():
            print("  " + line, file=sys.stderr)
        return 1
    session.close_all()
    print(f"OK {summary} total={time.monotonic() - started:.1f}s")
    return 0


if __name__ == "__main__":
    sys.exit(main())
