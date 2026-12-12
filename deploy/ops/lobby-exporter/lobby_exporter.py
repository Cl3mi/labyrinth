#!/usr/bin/env python3
"""Lobby exporter: what the shared lobby says about our game instances, as
Prometheus metrics on :9300/metrics.

    lobby_exporter.py --envs prod,staging [--lobby-url URL] [--port 9300]

The lobby is shared with other teams and has no authentication, so every entry
is an untrusted hint (deploy/lib/lobby.py). An entry counts as one of our
instances only if both its name ("<name_prefix> #N") and its URI
(ws://<public_ip>:<base_port + N - 1>, from deploy/envs/<env>.json) match; an
entry with one of our names and another URI is counted as foreign (spoofing).
Other teams' entries and the Stage 1 names are ignored.

Metrics (instance = <instance_prefix>-N, as on the game probes):
  labyrinth_instance_in_lobby{env,instance}        1 if listed with our URI
  labyrinth_instance_players{env,instance}         players of the busiest entry
  labyrinth_instance_status{env,instance,status}   1 for its status (LOBBY,
                                                   IN_GAME, FINISHED); an unknown
                                                   status sets none of them
  labyrinth_lobby_foreign_entries{env}             entries with our names but a
                                                   foreign URI
  labyrinth_lobby_up                               1 if the last poll returned a
                                                   server list, 0 if the lobby was
                                                   unreachable, answered garbage or
                                                   the last poll is older than 4
                                                   intervals
When the lobby is down every instance reports in_lobby 0 (players cannot find
it) and the other per-instance series are left out.

The lobby is polled in the background, at most every 15 s, with a 5 s timeout
and a 1 MiB body limit; a scrape never waits for the lobby.
"""
import argparse
import json
import os
import sys
import threading
import time
import urllib.request
from dataclasses import dataclass
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "..", "lib"))
import lobby as lobbylib  # noqa: E402

ENVS_DIR = os.path.join(HERE, "..", "..", "envs")
STATUSES = ("LOBBY", "IN_GAME", "FINISHED")
MIN_INTERVAL = 15
MAX_BODY = 1024 * 1024
TIMEOUT = 5


@dataclass(frozen=True)
class EnvConfig:
    name: str
    name_prefix: str   # "Team02 Prod #"
    public_host: str
    base_port: int
    count: int
    instance_prefix: str


def load_envs(names, envs_dir=ENVS_DIR) -> list[EnvConfig]:
    out = []
    for name in names:
        with open(os.path.join(envs_dir, f"{name}.json")) as f:
            v = json.load(f)
        out.append(EnvConfig(name, f"{v['name_prefix']} #", v["public_ip"], v["base_port"],
                             v["instance_count"], v["instance_prefix"]))
    return out


def render(entries, envs, up: bool) -> str:
    """Exposition text for a parsed server list (None = lobby down)."""
    lines = ["# HELP labyrinth_lobby_up 1 if the last lobby poll returned a server list.",
             "# TYPE labyrinth_lobby_up gauge",
             f"labyrinth_lobby_up {1 if up and entries is not None else 0}"]
    listed, players, status, foreign = [], [], [], []
    for c in envs:
        views = lobbylib.view(entries or [], c.name_prefix, c.public_host, c.base_port, c.count)
        for n in range(1, c.count + 1):
            labels = f'env="{c.name}",instance="{c.instance_prefix}-{n}"'
            v = views[n] if up and entries is not None else None
            listed.append(f"labyrinth_instance_in_lobby{{{labels}}} {1 if v and v.matches else 0}")
            if v is None:
                continue
            players.append(f"labyrinth_instance_players{{{labels}}} {v.players}")
            if v.matches:
                for s in STATUSES:
                    status.append(f'labyrinth_instance_status{{{labels},status="{s}"}} {int(v.status == s)}')
        if up and entries is not None:
            n = lobbylib.foreign_entries(entries, c.name_prefix, c.public_host, c.base_port, c.count)
            foreign.append(f'labyrinth_lobby_foreign_entries{{env="{c.name}"}} {n}')
    for name, help_, rows in (
            ("labyrinth_instance_in_lobby", "1 if the lobby lists the instance with its own URI.", listed),
            ("labyrinth_instance_players", "Players of the instance's busiest lobby entry.", players),
            ("labyrinth_instance_status", "1 for the instance's lobby status.", status),
            ("labyrinth_lobby_foreign_entries", "Lobby entries with our names but a foreign URI.", foreign)):
        lines += [f"# HELP {name} {help_}", f"# TYPE {name} gauge"] + rows
    return "\n".join(lines) + "\n"


class Poller:
    def __init__(self, fetch, envs, interval=MIN_INTERVAL, clock=time.monotonic):
        self.fetch, self.envs, self.clock = fetch, envs, clock
        self.interval = max(MIN_INTERVAL, interval)
        self._lock = threading.Lock()
        self._entries, self._at = None, None

    def poll_once(self) -> None:
        try:
            entries = lobbylib.parse_servers(self.fetch())
        except Exception as exc:  # noqa: BLE001 - any failure means "lobby down", never a crash
            print(f"lobby poll failed: {type(exc).__name__}: {exc}", file=sys.stderr)
            entries = None
        with self._lock:
            self._entries, self._at = entries, self.clock()

    def metrics(self) -> str:
        with self._lock:
            entries, at = self._entries, self._at
        fresh = at is not None and self.clock() - at <= 4 * self.interval
        return render(entries, self.envs, fresh)

    def run_forever(self) -> None:
        while True:
            start = self.clock()
            self.poll_once()
            time.sleep(max(0.0, self.interval - (self.clock() - start)))


def http_fetch(url: str):
    def fetch() -> bytes:
        with urllib.request.urlopen(url, timeout=TIMEOUT) as r:  # noqa: S310 (fixed URL from config)
            data = r.read(MAX_BODY + 1)
        if len(data) > MAX_BODY:
            raise ValueError(f"lobby answer larger than {MAX_BODY} bytes")
        return data
    return fetch


def make_server(host: str, port: int, poller: Poller) -> ThreadingHTTPServer:
    class Handler(BaseHTTPRequestHandler):
        def do_GET(self):  # noqa: N802
            if self.path.split("?")[0] != "/metrics":
                self.send_error(404)
                return
            body = poller.metrics().encode()
            self.send_response(200)
            self.send_header("Content-Type", "text/plain; version=0.0.4; charset=utf-8")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        def log_message(self, *args):  # no access log: scrapes every 15 s
            pass

    server = ThreadingHTTPServer((host, port), Handler)
    server.daemon_threads = True
    return server


def main(argv=None) -> int:
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--envs", required=True, help="comma-separated environments, e.g. prod,staging")
    p.add_argument("--lobby-url", default=os.environ.get("LOBBY_URL", "https://mgmt.dvl.spalx.dev/servers"))
    p.add_argument("--host", default="0.0.0.0")
    p.add_argument("--port", type=int, default=9300)
    p.add_argument("--interval", type=float, default=MIN_INTERVAL, help="seconds between polls (at least 15)")
    a = p.parse_args(argv)
    poller = Poller(http_fetch(a.lobby_url), load_envs(a.envs.split(",")), a.interval)
    threading.Thread(target=poller.run_forever, daemon=True).start()
    make_server(a.host, a.port, poller).serve_forever()
    return 0


if __name__ == "__main__":
    sys.exit(main())
