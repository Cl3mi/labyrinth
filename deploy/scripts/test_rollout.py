import io
import json
import os
import sys
import unittest
from contextlib import redirect_stdout

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import rollout as r
from rollout import Instance
from lobby import LobbyView

NOW = 10_000.0
IDLE = LobbyView("LOBBY", 0, 1)
IN_GAME = LobbyView("IN_GAME", 2, 1)


def inst(n, lobby=None, conns=0):
    return Instance(n, True, "healthy", lobby, conns)


def seen(*ns, at=NOW - 10):
    return {n: at for n in ns}


class DecideNextTest(unittest.TestCase):
    def test_idle_without_connections_first(self):
        pending = [inst(1, IN_GAME, conns=2), inst(3, IDLE), inst(2, None)]
        self.assertEqual(r.decide_next(pending, seen(1, 2, 3), NOW, batch=2), [2, 3])

    def test_lobby_idle_but_connected_not_drained(self):
        # the lobby says idle (anyone can post that), Traefik sees a connection
        pending = [inst(1, IDLE, conns=1)]
        self.assertEqual(r.decide_next(pending, seen(1), NOW), [])
        # an unknown connection count counts as busy too
        self.assertEqual(r.decide_next([inst(1, IDLE, conns=None)], seen(1), NOW), [])
        # no connections, but the lobby (busiest matching entry) says in a game
        self.assertEqual(r.decide_next([inst(1, IN_GAME, conns=0)], seen(1), NOW), [])

    def test_occupied_chosen_after_600s(self):
        pending = [inst(1, IN_GAME, conns=2), inst(2, IN_GAME, conns=2)]
        self.assertEqual(r.decide_next(pending, {1: NOW - 599, 2: NOW - 599}, NOW), [])
        # past max_wait: longest waiting first
        self.assertEqual(r.decide_next(pending, {1: NOW - 601, 2: NOW - 700}, NOW, batch=2), [2, 1])
        # a drainable one still goes before an overdue one
        pending.append(inst(3, IDLE))
        self.assertEqual(r.decide_next(pending, {1: NOW - 601, 2: NOW - 700, 3: NOW}, NOW), [3])

    def test_batch_limits_selection(self):
        pending = [inst(n) for n in (4, 1, 3, 2)]
        self.assertEqual(r.decide_next(pending, seen(1, 2, 3, 4), NOW), [1])
        self.assertEqual(r.decide_next(pending, seen(1, 2, 3, 4), NOW, batch=3), [1, 2, 3])

    def test_empty_when_nothing_eligible(self):
        self.assertEqual(r.decide_next([], {}, NOW), [])
        pending = [inst(1, IN_GAME, conns=1)]
        self.assertEqual(r.decide_next(pending, seen(1), NOW), [])
        # never seen before: waiting starts now, not at 0
        self.assertEqual(r.decide_next(pending, {}, NOW), [])

    def test_no_drain_returns_batch_ascending(self):
        pending = [inst(3, IN_GAME, conns=2), inst(1, IN_GAME, conns=1), inst(2, IDLE)]
        self.assertEqual(r.decide_next(pending, {}, NOW, batch=2, no_drain=True), [1, 2])


OLD = "ghcr.io/cl3mi/labyrinth-server@sha256:" + "a" * 64
NEW = "ghcr.io/cl3mi/labyrinth-server@sha256:" + "b" * 64


def ps_rows(*rows):
    return "\n".join(json.dumps({"Service": f"game-{n}", "State": state, "Health": "healthy", "Image": img})
                     for n, state, img in rows)


def metrics(**conns):
    lines = ["# TYPE traefik_open_connections gauge"]
    lines += [f'traefik_open_connections{{entrypoint="game{n[4:]}",protocol="TCP"}} {c}' for n, c in conns.items()]
    return "\n".join(lines) + "\n"


class MainTest(unittest.TestCase):
    ENV = {"IMAGE": NEW, "INSTANCE_COUNT": "2", "SERVER_NAME_PREFIX": "Team02 Prod",
           "SERVER_PUBLICHOST": "192.0.2.7", "GAME_PORT_1": "9082", "VM_IP": "10.1.2.20",
           "LOBBY_URL": "http://lobby.invalid/servers"}

    def _run(self, argv, ps, lobby, page):
        calls = []

        def runner(*args):
            calls.append(args)
            return ps if "ps" in args else ""

        def http_get(url, timeout):
            return (lobby if "lobby" in url else page).encode()

        out = io.StringIO()
        with redirect_stdout(out):
            rc = r.main(argv, env=dict(self.ENV), runner=runner, http_get=http_get, sleep=lambda s: None)
        return rc, out.getvalue(), calls

    def test_dry_run_ignores_spoofed_idle_duplicate(self):
        # F-07: game-1 is in a game with 2 connections; someone registered an idle
        # duplicate of its lobby entry (same name and URI) and a foreign-URI one.
        lobby = json.dumps([
            {"name": "Team02 Prod #1", "uri": "ws://192.0.2.7:9082", "status": "IN_GAME", "currentPlayerCount": 2},
            {"name": "Team02 Prod #1", "uri": "ws://192.0.2.7:9082", "status": "LOBBY", "currentPlayerCount": 0},
            {"name": "Team02 Prod #1", "uri": "ws://203.0.113.9:9082", "status": "LOBBY", "currentPlayerCount": 0},
        ])
        ps = ps_rows((1, "running", OLD), (2, "running", NEW))
        rc, out, calls = self._run(["--dry-run"], ps, lobby, metrics(game1=2))
        self.assertEqual(rc, 0)
        self.assertNotIn("recreate game-1", out)
        self.assertIn("pending: game-1", out)
        self.assertFalse([c for c in calls if "up" in c], calls)

    def test_dry_run_picks_idle_instance(self):
        ps = ps_rows((1, "running", OLD), (2, "running", OLD))
        rc, out, calls = self._run(["--dry-run"], ps, "[]", metrics(game1=1))
        self.assertEqual(rc, 0)
        self.assertIn("would recreate game-2", out)
        self.assertNotIn("would recreate game-1", out)
        self.assertFalse([c for c in calls if "up" in c], calls)

    def test_rolls_until_nothing_pending(self):
        state = {"img": OLD}
        calls = []

        def runner(*args):
            calls.append(args)
            if "up" in args:
                state["img"] = NEW
                return ""
            return ps_rows((1, "running", state["img"]))

        out = io.StringIO()
        env = dict(self.ENV, INSTANCE_COUNT="1")
        with redirect_stdout(out):
            rc = r.main([], env=env, runner=runner, http_get=lambda u, t: b"[]" if "lobby" in u else metrics().encode(),
                        sleep=lambda s: None)
        self.assertEqual(rc, 0)
        ups = [c for c in calls if "up" in c]
        self.assertEqual(len(ups), 1)
        self.assertEqual(ups[0][-1], "game-1")
        self.assertIn("--wait", ups[0])

    def test_refuses_image_without_digest(self):
        env = dict(self.ENV, IMAGE="ghcr.io/cl3mi/labyrinth-server:latest")
        out = io.StringIO()
        with redirect_stdout(out):
            rc = r.main(["--dry-run"], env=env, runner=lambda *a: "", http_get=lambda u, t: b"[]")
        self.assertEqual(rc, 2)


if __name__ == "__main__":
    unittest.main()
