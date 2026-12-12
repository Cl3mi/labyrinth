import json
import os
import socket
import sys
import time
import unittest
import urllib.error
import urllib.request
import uuid
from datetime import datetime

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import fake_lobby  # noqa: E402


def call(base, method, path, body=None, timeout=5):
    data = None if body is None else json.dumps(body).encode()
    req = urllib.request.Request(base + path, data=data, method=method,
                                 headers={"Content-Type": "application/json"})
    try:
        with urllib.request.urlopen(req, timeout=timeout) as r:
            raw = r.read()
            return r.status, (json.loads(raw) if raw else None)
    except urllib.error.HTTPError as e:
        raw = e.read()
        e.close()
        return e.code, (json.loads(raw) if raw else None)


REG = {"name": "Team02 Local #1", "uri": "ws://localhost:9082", "maxPlayers": 4}


class LobbyTestCase(unittest.TestCase):
    ttl = 10
    allow_inject = False
    hang = False

    def setUp(self):
        self.lobby = fake_lobby.start("127.0.0.1", 0, ttl=self.ttl,
                                      allow_inject=self.allow_inject, hang=self.hang)
        self.base = "http://127.0.0.1:%d" % self.lobby.server_address[1]
        self.addCleanup(fake_lobby.stop, self.lobby)


class TestLobby(LobbyTestCase):
    def test_register_then_listed(self):
        status, created = call(self.base, "POST", "/servers", REG)
        self.assertEqual(status, 201)
        status, listed = call(self.base, "GET", "/servers")
        self.assertEqual(status, 200)
        self.assertEqual(len(listed), 1, listed)
        self.assertEqual(listed[0]["id"], created["id"])
        for k, v in REG.items():
            self.assertEqual(listed[0][k], v)

    def test_heartbeat_updates_status_and_players(self):
        _, created = call(self.base, "POST", "/servers", REG)
        status, upd = call(self.base, "PUT", "/servers/" + created["id"],
                           {"currentPlayerCount": 3, "status": "IN_GAME"})
        self.assertEqual(status, 200)
        self.assertEqual(upd["status"], "IN_GAME")
        _, listed = call(self.base, "GET", "/servers")
        self.assertEqual(listed[0]["status"], "IN_GAME")
        self.assertEqual(listed[0]["currentPlayerCount"], 3)
        status, _ = call(self.base, "PUT", "/servers/" + str(uuid.uuid4()),
                         {"currentPlayerCount": 0, "status": "LOBBY"})
        self.assertEqual(status, 404)

    def test_delete_unknown_is_404(self):
        status, _ = call(self.base, "DELETE", "/servers/" + str(uuid.uuid4()))
        self.assertEqual(status, 404)
        _, created = call(self.base, "POST", "/servers", REG)
        status, _ = call(self.base, "DELETE", "/servers/" + created["id"])
        self.assertEqual(status, 204)
        _, listed = call(self.base, "GET", "/servers")
        self.assertEqual(listed, [])

    def test_inject_requires_flag(self):
        status, _ = call(self.base, "POST", "/_inject", [{"id": "x"}])
        self.assertIn(status, (403, 404))
        _, listed = call(self.base, "GET", "/servers")
        self.assertEqual(listed, [])

    def test_post_returns_201_with_uuid_and_last_seen(self):
        status, created = call(self.base, "POST", "/servers", REG)
        self.assertEqual(status, 201)
        self.assertEqual(set(created), {"id", "name", "uri", "maxPlayers",
                                        "currentPlayerCount", "status", "lastSeen"})
        self.assertEqual(str(uuid.UUID(created["id"])), created["id"])
        self.assertTrue(created["lastSeen"].endswith("Z"), created["lastSeen"])
        datetime.fromisoformat(created["lastSeen"].replace("Z", "+00:00"))
        self.assertEqual(created["status"], "LOBBY")
        self.assertEqual(created["currentPlayerCount"], 0)

    def test_post_invalid_is_400(self):
        status, body = call(self.base, "POST", "/servers", {"name": "x"})
        self.assertEqual(status, 400)
        self.assertIn("message", body)


class TestExpiry(LobbyTestCase):
    ttl = 1

    def test_entry_expires_after_ttl(self):
        _, created = call(self.base, "POST", "/servers", REG)
        time.sleep(0.6)
        call(self.base, "PUT", "/servers/" + created["id"],
             {"currentPlayerCount": 1, "status": "LOBBY"})
        time.sleep(0.6)  # 1.2 s after POST, 0.6 s after PUT: still alive
        _, listed = call(self.base, "GET", "/servers")
        self.assertEqual(len(listed), 1, listed)
        time.sleep(0.8)
        _, listed = call(self.base, "GET", "/servers")
        self.assertEqual(listed, [])
        status, _ = call(self.base, "PUT", "/servers/" + created["id"],
                         {"currentPlayerCount": 1, "status": "LOBBY"})
        self.assertEqual(status, 404)


class TestInject(LobbyTestCase):
    allow_inject = True

    def test_injected_entries_listed_verbatim(self):
        entries = [
            {"id": "not-a-uuid", "name": "Spoof", "uri": "ws://evil:1", "maxPlayers": 99,
             "currentPlayerCount": 7, "status": "WEIRD", "lastSeen": "2020-01-01T00:00:00Z"},
            {"id": "dup", "name": "Team02 Prod #1", "uri": "ws://a:1"},
        ]
        status, _ = call(self.base, "POST", "/_inject", entries)
        self.assertIn(status, (200, 201, 204))
        _, listed = call(self.base, "GET", "/servers")
        self.assertEqual(listed, entries)


class TestHang(LobbyTestCase):
    hang = True

    def test_hang_mode_never_answers(self):
        s = socket.create_connection(("127.0.0.1", self.lobby.server_address[1]), timeout=1)
        self.addCleanup(s.close)
        s.sendall(b"GET /servers HTTP/1.1\r\nHost: x\r\n\r\n")
        with self.assertRaises(socket.timeout):
            s.recv(1024)
        with self.assertRaises(OSError):
            call(self.base, "GET", "/servers", timeout=1)


if __name__ == "__main__":
    unittest.main()
