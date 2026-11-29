import json
import os
import sys
import threading
import unittest
import urllib.request

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import lobby_exporter as lx  # noqa: E402

HOST = "192.0.2.7"
PROD = lx.EnvConfig("prod", "Team02 Prod #", HOST, 9082, 10, "prod")
STAGING = lx.EnvConfig("staging", "Team02 Staging #", HOST, 9182, 1, "staging")
ENVS = [PROD, STAGING]


def e(name, uri, status="LOBBY", players=0):
    return {"name": name, "uri": uri, "status": status, "currentPlayerCount": players,
            "id": "x", "maxPlayers": 6}


def raw(*entries):
    return json.dumps(list(entries)).encode()


def parse_metrics(text):
    """Exposition text -> {(name, frozenset(labels.items())): value}."""
    out = {}
    for line in text.splitlines():
        if not line or line.startswith("#"):
            continue
        head, value = line.rsplit(" ", 1)
        if "{" in head:
            name, rest = head.split("{", 1)
            labels = {}
            for part in rest.rstrip("}").split(","):
                k, v = part.split("=", 1)
                labels[k] = json.loads(v)
        else:
            name, labels = head, {}
        out[(name, frozenset(labels.items()))] = float(value)
    return out


def get(m, name, **labels):
    return m.get((name, frozenset(labels.items())))


def series(m, name):
    return {k: v for k, v in m.items() if k[0] == name}


def scrape(body=None, exc=None):
    """One poll with a fake lobby answering `body` (or raising `exc`), parsed."""
    def fetch():
        if exc:
            raise exc
        return body
    p = lx.Poller(fetch, ENVS, interval=15)
    p.poll_once()
    return parse_metrics(p.metrics())


class LobbyExporter(unittest.TestCase):
    def test_foreign_team_ignored(self):
        m = scrape(raw(e("Team05 Server #1", f"ws://{HOST}:9082", "IN_GAME", 3),
                       e("Team02 Prod #1", f"ws://{HOST}:9082", "LOBBY", 0)))
        self.assertEqual(get(m, "labyrinth_lobby_up"), 1)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 1)
        self.assertEqual(get(m, "labyrinth_instance_players", env="prod", instance="prod-1"), 0)
        self.assertEqual(get(m, "labyrinth_lobby_foreign_entries", env="prod"), 0)
        # another team's entry on our address is not ours and not foreign either
        self.assertFalse([k for k in m if "Team05" in str(k)])

    def test_stage1_names_ignored(self):
        m = scrape(raw(e("Team02 Cloud / Autoscale #1", f"ws://{HOST}:9082", "IN_GAME", 4)))
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 0)
        self.assertEqual(get(m, "labyrinth_lobby_foreign_entries", env="prod"), 0)
        self.assertEqual(series(m, "labyrinth_instance_status"), {})

    def test_env_split_by_prefix_and_uri(self):
        m = scrape(raw(e("Team02 Prod #1", f"ws://{HOST}:9082", "LOBBY", 1),
                       e("Team02 Prod #3", f"ws://{HOST}:9084", "IN_GAME", 4),
                       e("Team02 Staging #1", f"ws://{HOST}:9182", "IN_GAME", 2)))
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 1)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-2"), 0)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-3"), 1)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="staging", instance="staging-1"), 1)
        self.assertEqual(get(m, "labyrinth_instance_players", env="prod", instance="prod-3"), 4)
        self.assertEqual(get(m, "labyrinth_instance_players", env="staging", instance="staging-1"), 2)
        self.assertEqual(get(m, "labyrinth_instance_status", env="prod", instance="prod-1", status="LOBBY"), 1)
        self.assertEqual(get(m, "labyrinth_instance_status", env="prod", instance="prod-1", status="IN_GAME"), 0)
        self.assertEqual(get(m, "labyrinth_instance_status", env="staging", instance="staging-1", status="IN_GAME"), 1)
        self.assertEqual(get(m, "labyrinth_instance_status", env="staging", instance="staging-1", status="LOBBY"), 0)
        # one series per configured instance, none beyond instance_count
        self.assertEqual(len(series(m, "labyrinth_instance_in_lobby")), 11)
        self.assertIsNone(get(m, "labyrinth_instance_in_lobby", env="staging", instance="staging-2"))

    def test_spoofed_uri_counted_as_foreign(self):
        m = scrape(raw(e("Team02 Prod #1", "ws://203.0.113.9:9082", "LOBBY", 0),
                       e("Team02 Prod #2", f"ws://{HOST}:9182", "LOBBY", 0),   # staging's port
                       e("Team02 Staging #1", f"ws://{HOST}:9182", "LOBBY", 0)))
        self.assertEqual(get(m, "labyrinth_lobby_foreign_entries", env="prod"), 2)
        self.assertEqual(get(m, "labyrinth_lobby_foreign_entries", env="staging"), 0)
        # a spoofed entry never makes our instance look listed
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 0)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-2"), 0)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="staging", instance="staging-1"), 1)

    def test_unknown_status_is_no_label(self):
        m = scrape(raw(e("Team02 Prod #1", f"ws://{HOST}:9082", "<script>", 0)))
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 1)
        self.assertEqual({dict(k[1])["status"] for k in series(m, "labyrinth_instance_status")},
                         set(lx.STATUSES))
        self.assertEqual(sum(series(m, "labyrinth_instance_status").values()), 0)

    def test_hostile_player_count_keeps_the_scrape_parseable(self):
        body = (b'[{"name": "Team02 Prod #1", "uri": "ws://192.0.2.7:9082", "status": "LOBBY", '
                b'"currentPlayerCount": ' + b"9" * 4001 + b'}, '
                + json.dumps(e("Team02 Prod #2", f"ws://{HOST}:9083", "LOBBY", -5)).encode() + b"]")
        m = scrape(body)
        self.assertEqual(get(m, "labyrinth_lobby_up"), 1)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 0)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-2"), 0)
        # Python reads 4001 nines as inf, Prometheus refuses the whole page
        self.assertTrue(all(abs(v) <= 1000 for v in m.values()))

    def test_lobby_down_sets_up_0(self):
        m = scrape(exc=OSError("connection refused"))
        self.assertEqual(get(m, "labyrinth_lobby_up"), 0)
        self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 0)
        self.assertEqual(series(m, "labyrinth_instance_status"), {})
        self.assertEqual(series(m, "labyrinth_lobby_foreign_entries"), {})

    def test_malformed_json_sets_up_0_no_crash(self):
        for body in (b"", b"{not json", b'{"a": 1}', b"\xff\xfe", b"[" * 100000):
            m = scrape(body)
            self.assertEqual(get(m, "labyrinth_lobby_up"), 0, body[:20])
            self.assertEqual(get(m, "labyrinth_instance_in_lobby", env="staging", instance="staging-1"), 0)

    def test_stale_poll_sets_up_0(self):
        clock = [1000.0]
        p = lx.Poller(lambda: raw(), ENVS, interval=15, clock=lambda: clock[0])
        p.poll_once()
        self.assertEqual(get(parse_metrics(p.metrics()), "labyrinth_lobby_up"), 1)
        clock[0] += 4 * 15 + 1
        self.assertEqual(get(parse_metrics(p.metrics()), "labyrinth_lobby_up"), 0)

    def test_interval_at_least_15s(self):
        self.assertEqual(lx.Poller(lambda: raw(), ENVS, interval=1).interval, 15)

    def test_load_envs_from_json(self):
        envs = lx.load_envs(["prod", "staging"], os.path.join(HERE, "..", "..", "envs"))
        self.assertEqual([(c.name, c.name_prefix, c.base_port, c.count, c.instance_prefix) for c in envs],
                         [("prod", "Team02 Prod #", 9082, 10, "prod"),
                          ("staging", "Team02 Staging #", 9182, 1, "staging")])

    def test_http_serves_metrics(self):
        p = lx.Poller(lambda: raw(e("Team02 Prod #1", f"ws://{HOST}:9082")), ENVS, interval=15)
        p.poll_once()
        server = lx.make_server("127.0.0.1", 0, p)
        t = threading.Thread(target=server.serve_forever, daemon=True)
        t.start()
        try:
            port = server.server_address[1]
            with urllib.request.urlopen(f"http://127.0.0.1:{port}/metrics", timeout=5) as r:
                body = r.read().decode()
                ctype = r.headers["Content-Type"]
            self.assertIn("text/plain", ctype)
            self.assertEqual(get(parse_metrics(body), "labyrinth_instance_in_lobby", env="prod", instance="prod-1"), 1)
        finally:
            server.shutdown()
            server.server_close()


if __name__ == "__main__":
    unittest.main()
