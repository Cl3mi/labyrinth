import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "..", "lib"))
import autoscaler as a
from autoscaler import Config, Instance
from lobby import LobbyView

NOW = 10_000.0
CFG = Config()


def inst(n, running=True, health="healthy", lobby=None, conns=0):
    return Instance(n, running, health, lobby, conns)


def stopped(n):
    return Instance(n, False, None, None, 0)


def decide(instances, lobby_ok=True, idle=None, unhealthy=None, cfg=CFG):
    return a.decide(instances, lobby_ok, idle or {}, unhealthy or {}, NOW, cfg)


LONG_IDLE = NOW - 301


class DecideTest(unittest.TestCase):
    def test_starts_missing_free_lowest_first(self):
        acts = decide([inst(1, conns=1, lobby=LobbyView("IN_GAME", 2, 1)), stopped(2), stopped(3), stopped(4)])
        self.assertEqual(acts.start, [2, 3])
        self.assertEqual((acts.stop, acts.restart), ([], []))

    def test_running_not_yet_in_lobby_counts_as_free(self):
        acts = decide([inst(1), inst(2), stopped(3)])
        self.assertEqual(acts.start, [])

    def test_stops_surplus_idle_highest_first_after_300s(self):
        four = [inst(n) for n in (1, 2, 3, 4)]
        idle = {n: LONG_IDLE for n in (1, 2, 3, 4)}
        self.assertEqual(decide(four, idle=idle).stop, [4, 3])
        # not idle long enough, or never seen idle
        self.assertEqual(decide(four, idle={4: NOW - 299, 3: NOW - 299}).stop, [])
        self.assertEqual(decide(four, idle={}).stop, [])

    def test_never_stops_below_min_running(self):
        two = [inst(1), inst(2)]
        self.assertEqual(decide(two, idle={1: LONG_IDLE, 2: LONG_IDLE}).stop, [])
        # busy ones count as running but not as free: 3 running, only 1 free
        mixed = [inst(1, conns=1), inst(2), inst(3)]
        self.assertEqual(decide(mixed, idle={2: LONG_IDLE, 3: LONG_IDLE}).stop, [])

    def test_never_stops_with_open_connections(self):
        ins = [inst(1), inst(2), inst(3, lobby=LobbyView("LOBBY", 0, 1), conns=1), inst(4)]
        acts = decide(ins, idle={n: LONG_IDLE for n in (1, 2, 3, 4)})
        self.assertNotIn(3, acts.stop)
        self.assertEqual(acts.stop, [4])

    def test_unknown_open_connections_never_stopped(self):
        ins = [inst(1), inst(2), inst(3, conns=None), inst(4, conns=None)]
        acts = decide(ins, idle={n: LONG_IDLE for n in (1, 2, 3, 4)})
        self.assertEqual(acts.stop, [])

    def test_spoofed_idle_entry_does_not_stop_busy_instance(self):
        # an attacker registers "idle" entries for our instances; local connections say busy
        lie = LobbyView("LOBBY", 0, 1)
        ins = [inst(n, lobby=lie, conns=2) for n in (1, 2, 3)]
        acts = decide(ins, idle={n: LONG_IDLE for n in (1, 2, 3)})
        self.assertEqual(acts.stop, [])
        # and lobby-busy entries make an instance non-free, so a replacement is started
        busy_lie = [inst(1, lobby=LobbyView("IN_GAME", 3, 1)), inst(2, lobby=LobbyView("IN_GAME", 3, 1)), stopped(3)]
        self.assertEqual(decide(busy_lie).start, [3])

    def test_respects_max(self):
        ins = [inst(n, conns=1, lobby=LobbyView("IN_GAME", 1, 1)) for n in range(1, 11)]
        self.assertEqual(decide(ins).start, [])
        nine = [inst(n, conns=1, lobby=LobbyView("IN_GAME", 1, 1)) for n in range(1, 10)] + [stopped(10)]
        self.assertEqual(decide(nine).start, [10])
        self.assertEqual(decide(nine, cfg=Config(max_instances=9)).start, [])

    def test_lobby_unreachable_no_start_stop_but_heals(self):
        ins = [inst(n) for n in (1, 2, 3, 4)] + [inst(5, health="unhealthy"), stopped(6)]
        acts = decide(ins, lobby_ok=False, idle={n: LONG_IDLE for n in (1, 2, 3, 4)},
                      unhealthy={5: NOW - 61})
        self.assertEqual((acts.start, acts.stop), ([], []))
        self.assertEqual(acts.restart, [5])
        self.assertEqual(decide([stopped(1), stopped(2)], lobby_ok=False).start, [])

    def test_restarts_unhealthy_after_30s(self):
        ins = [inst(1, health="unhealthy"), inst(2, health="unhealthy"), inst(3)]
        acts = decide(ins, unhealthy={1: NOW - 31, 2: NOW - 15})
        self.assertEqual(acts.restart, [1])
        self.assertEqual(decide(ins, unhealthy={}).restart, [])

    def test_min_values_capped_by_max(self):
        cfg = Config(min_free=1, min_running=1, max_instances=1)
        self.assertEqual(decide([stopped(1)], cfg=cfg).start, [1])
        self.assertEqual(decide([inst(1, conns=1, lobby=LobbyView("IN_GAME", 1, 1))], cfg=cfg).start, [])
        big = Config(min_free=2, min_running=2, max_instances=1)
        self.assertEqual(decide([inst(1, conns=1)], cfg=big).start, [])

    def test_unhealthy_restarted_even_with_open_connections(self):
        ins = [inst(1, health="unhealthy", conns=3), inst(2, conns=3), inst(3)]
        acts = decide(ins, unhealthy={1: NOW - 61}, idle={n: LONG_IDLE for n in (1, 2, 3)})
        self.assertEqual(acts.restart, [1])
        self.assertNotIn(2, acts.restart + acts.stop)

    def test_does_not_stop_what_it_restarts_or_starts(self):
        ins = [inst(1), inst(2), inst(3, health="unhealthy"), inst(4)]
        acts = decide(ins, idle={n: LONG_IDLE for n in (1, 2, 3, 4)}, unhealthy={3: NOW - 90})
        self.assertEqual(acts.restart, [3])
        self.assertNotIn(3, acts.stop)


class StateTest(unittest.TestCase):
    def test_update_since(self):
        ins = [inst(1), inst(2, conns=1), inst(3, health="unhealthy"), stopped(4)]
        idle = a.update_idle(ins, {2: 5.0, 1: 7.0}, NOW)
        self.assertEqual(idle, {1: 7.0})
        self.assertEqual(a.update_idle(ins, {}, NOW), {1: NOW})
        self.assertEqual(a.update_unhealthy(ins, {1: 3.0, 3: 4.0}, NOW), {3: 4.0})
        self.assertEqual(a.update_unhealthy(ins, {}, NOW), {3: NOW})


class ParseTest(unittest.TestCase):
    ROW1 = '{"Service":"game-1","State":"running","Health":"healthy"}'
    ROW2 = '{"Service":"game-2","State":"exited","Health":""}'
    ROW3 = '{"Service":"traefik","State":"running","Health":""}'

    def test_parse_compose_ps_ndjson_and_array(self):
        nd = "\n".join([self.ROW1, self.ROW2, self.ROW3]) + "\n"
        arr = "[" + ",".join([self.ROW1, self.ROW2, self.ROW3]) + "]"
        want = {1: (True, "healthy"), 2: (False, None)}
        self.assertEqual(a.parse_compose_ps(nd), want)
        self.assertEqual(a.parse_compose_ps(arr), want)
        self.assertEqual(a.parse_compose_ps(""), {})
        self.assertIsNone(a.parse_compose_ps("garbage{"))

    def test_paused_counts_as_running_and_unhealthy(self):
        row = '{"Service":"game-2","State":"paused","Health":""}'
        self.assertEqual(a.parse_compose_ps(row), {2: (True, "unhealthy")})
        # also when Compose still shows the last health result
        row = '{"Service":"game-2","State":"paused","Health":"healthy"}'
        self.assertEqual(a.parse_compose_ps(row), {2: (True, "unhealthy")})

    def test_paused_container_is_restarted_not_started(self):
        with tempfile.TemporaryDirectory() as d:
            env = self._main_env(d, None)
            paused = '{"Service":"game-1","State":"paused","Health":""}'
            calls = []
            orig = a.update_unhealthy
            a.update_unhealthy = lambda i, prev, now: {1: now - 31}
            try:
                rc = a.main([], env=env, runner=lambda *x: calls.append(x) or paused)
            finally:
                a.update_unhealthy = orig
            self.assertEqual(rc, 0)
            self.assertIn(("-p", "app", "restart", "game-1"), calls)
            self.assertFalse(any("up" in c and "game-1" in c for c in calls), calls)

    def test_default_unhealthy_before_restart_is_30s(self):
        self.assertEqual(Config().unhealthy_before_restart, 30)
        ins = [inst(1, health="unhealthy"), inst(2)]
        self.assertEqual(decide(ins, unhealthy={1: NOW - 30}).restart, [1])
        # a tick a fraction of a second early still restarts (timer jitter)
        self.assertEqual(decide(ins, unhealthy={1: NOW - 29.6}).restart, [1])
        self.assertEqual(decide(ins, unhealthy={1: NOW - 28.5}).restart, [])
        with tempfile.TemporaryDirectory() as d:
            env = self._main_env(d, None)  # no UNHEALTHY_BEFORE_RESTART: the default applies
            row = '{"Service":"game-1","State":"running","Health":"unhealthy"}'
            for age, want in ((31, True), (28, False)):
                calls = []
                orig = a.update_unhealthy
                a.update_unhealthy = lambda i, prev, now, age=age: {1: now - age}
                try:
                    a.main([], env=env, runner=lambda *x: calls.append(x) or row)
                finally:
                    a.update_unhealthy = orig
                self.assertEqual(("-p", "app", "restart", "game-1") in calls, want, age)

    def test_parse_open_connections(self):
        text = ('# TYPE traefik_open_connections gauge\n'
                'traefik_open_connections{entrypoint="game1",protocol="TCP"} 2\n'
                'traefik_open_connections{entrypoint="game1",protocol="WebSocket"} 1\n'
                'traefik_open_connections{entrypoint="game3",protocol="TCP"} 0\n'
                'traefik_open_connections{entrypoint="web",protocol="TCP"} 9\n'
                'other_metric{entrypoint="game2"} 5\n')
        self.assertEqual(a.parse_open_connections(text), {1: 3, 3: 0})
        self.assertIsNone(a.parse_open_connections(""))
        self.assertIsNone(a.parse_open_connections("<html>not metrics</html>"))

    def test_metric_family_absent_is_unknown(self):
        # renamed metric or changed page: every instance unknown
        self.assertIsNone(a.parse_open_connections("traefik_config_reloads_total 1\n"))
        self.assertIsNone(a.parse_open_connections('traefik_open_conns{entrypoint="game1"} 0\n'))

    def test_family_present_missing_series_is_zero_unparseable_is_none(self):
        head = "# TYPE traefik_open_connections gauge\n"
        got = a.parse_open_connections(head + 'traefik_open_connections{entrypoint="game1",protocol="TCP"} 2\n')
        self.assertEqual(got, {1: 2})  # game2 missing -> main reads 0
        for bad in ("NaN", "+Inf", "1e3", "abc", "-1"):
            got = a.parse_open_connections(
                head + f'traefik_open_connections{{entrypoint="game1",protocol="TCP"}} {bad}\n'
                'traefik_open_connections{entrypoint="game1",protocol="WebSocket"} 1\n')
            self.assertIsNone(got[1], bad)
        got = a.parse_open_connections(head + 'traefik_open_connections{entrypoint="game1"} 1 1700000000\n')
        self.assertEqual(got, {1: 1})

    def test_unreadable_series_line_poisons_its_entrypoint(self):
        head = "# TYPE traefik_open_connections gauge\n"
        for line in ('traefik_open_connections{entrypoint="game1",protocol="TCP"} 2 junk',
                     'traefik_open_connections{protocol="TCP",entrypoint="game1"} 2 junk'):
            self.assertEqual(a.parse_open_connections(head + line + "\n"), {1: None}, line)

    def test_entrypoint_label_boundary(self):
        head = "# TYPE traefik_open_connections gauge\n"
        got = a.parse_open_connections(
            head + 'traefik_open_connections{xentrypoint="game1",protocol="TCP"} 5\n'
            'traefik_open_connections{entrypoint="game1x",protocol="TCP"} 5\n'
            'traefik_open_connections{entrypoint="mygame1",protocol="TCP"} 5\n')
        self.assertEqual(got, {})

    def test_prom_output(self):
        ins = [inst(1), inst(2, health="unhealthy"), stopped(3)]
        out = a.render_prom("prod", ins)
        self.assertIn('labyrinth_instance_running{env="prod",instance="1"} 1', out)
        self.assertIn('labyrinth_instance_running{env="prod",instance="3"} 0', out)
        self.assertIn('labyrinth_instance_healthy{env="prod",instance="2"} 0', out)
        self.assertIn('labyrinth_instance_healthy{env="prod",instance="1"} 1', out)

    def _main_env(self, d, metrics):
        return {"AUTOSCALER_STATE_DIR": os.path.join(d, "state"), "AUTOSCALER_PAUSE_FILE": d + "/none",
                "AUTOSCALER_PROM_FILE": d + "/p.prom", "LOBBY_URL": "http://127.0.0.1:9/servers",
                "METRICS_URL": "http://127.0.0.1:9/m", "PUBLIC_HOST": "h"}

    def test_dry_run_has_no_side_effects(self):
        with tempfile.TemporaryDirectory() as d:
            calls = []
            rc = a.main(["--dry-run"], env=self._main_env(d, None), runner=lambda *x: calls.append(x) or "")
            self.assertEqual(rc, 0)
            self.assertEqual([c for c in calls if "up" in c or "stop" in c or "restart" in c], [])
            self.assertEqual(os.listdir(d), [])

    def test_state_dir_error_does_not_stop_healing(self):
        with tempfile.TemporaryDirectory() as d:
            blocker = os.path.join(d, "file")
            open(blocker, "w").close()
            env = self._main_env(d, None)
            env["AUTOSCALER_STATE_DIR"] = os.path.join(blocker, "sub")  # makedirs fails
            calls = []
            unhealthy_row = '{"Service":"game-1","State":"running","Health":"unhealthy"}'
            orig = a.update_unhealthy
            a.update_unhealthy = lambda i, prev, now: {1: now - 100}
            try:
                rc = a.main([], env=env, runner=lambda *x: calls.append(x) or unhealthy_row)
            finally:
                a.update_unhealthy = orig
            self.assertEqual(rc, 0)
            self.assertTrue(any("restart" in c for c in calls))

    def test_http_get_caps_response(self):
        import http.server, threading
        class H(http.server.BaseHTTPRequestHandler):
            def do_GET(self):
                self.send_response(200); self.end_headers()
                self.wfile.write(b"x" * (a.MAX_BODY + 10))
            def log_message(self, *x): pass
        srv = http.server.HTTPServer(("127.0.0.1", 0), H)
        threading.Thread(target=srv.serve_forever, daemon=True).start()
        try:
            with self.assertRaises(ValueError):
                a._http_get(f"http://127.0.0.1:{srv.server_port}/", 5)
        finally:
            srv.shutdown(); srv.server_close()

    # Paused (deploy, maintenance): no start, stop, restart or idle bookkeeping, but
    # the running/healthy metrics stay current. The SLI needs them: on 12.12. two
    # instances started by hand during a pause were joinable but counted as not
    # running, because the metrics file still showed the state before the pause.
    def test_pause_file_only_observes(self):
        with tempfile.TemporaryDirectory() as d:
            pause = os.path.join(d, "pause")
            open(pause, "w").close()
            prom = os.path.join(d, "autoscaler.prom")
            env = {"AUTOSCALER_PAUSE_FILE": pause, "AUTOSCALER_STATE_DIR": d,
                   "AUTOSCALER_PROM_FILE": prom, "AUTOSCALER_ENV": "prod"}
            ps = '{"Service":"game-1","State":"running","Health":"healthy"}\n' \
                 '{"Service":"game-9","State":"running","Health":"healthy"}'
            calls = []
            rc = a.main([], env=env, runner=lambda *x: calls.append(x) or ps)
            self.assertEqual(rc, 0)
            self.assertEqual([c for c in calls if "ps" not in c], [], "paused: only compose ps")
            self.assertEqual(sorted(os.listdir(d)), ["autoscaler.prom", "pause"])
            with open(prom) as f:
                text = f.read()
            self.assertIn('labyrinth_instance_running{env="prod",instance="9"} 1', text)
            self.assertIn('labyrinth_instance_running{env="prod",instance="2"} 0', text)

    def test_pause_with_failing_ps_keeps_the_last_metrics(self):
        with tempfile.TemporaryDirectory() as d:
            pause = os.path.join(d, "pause")
            open(pause, "w").close()
            prom = os.path.join(d, "autoscaler.prom")
            with open(prom, "w") as f:
                f.write("old\n")
            env = {"AUTOSCALER_PAUSE_FILE": pause, "AUTOSCALER_STATE_DIR": d, "AUTOSCALER_PROM_FILE": prom}

            def fail(*x):
                raise subprocess.SubprocessError("compose busy")
            self.assertEqual(a.main([], env=env, runner=fail), 0)
            with open(prom) as f:
                self.assertEqual(f.read(), "old\n")


if __name__ == "__main__":
    unittest.main()
