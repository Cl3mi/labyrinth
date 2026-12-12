#!/usr/bin/env python3
"""Rolling replacement of the running game containers on one app host.

    rollout.py [--env-file .env] [--dry-run] [--no-drain] [--max-wait 600] [--batch N]

Runs on the app host (deploy.sh calls it over SSH after the new env file and the
compose files are in place and the autoscaler is paused). A running `game-N` whose
container was created from another image than IMAGE (the digest being deployed)
is pending; each pass recreates the next ones with
`docker compose up -d --no-deps --wait game-N` until none is pending.

Which instance goes next (decide_next):
  - drainable ones first, lowest number first: no open connection through Traefik
    (the local signal; unknown counts as busy) and the lobby shows the instance
    idle (`LOBBY`, 0 players) or not at all;
  - then the ones that have waited longer than --max-wait (600 s), longest first:
    a game in progress is cut at that point, so a release is never held up for
    ever by one long game;
  - at most --batch per pass (1; 2 with --no-drain); nothing eligible: wait and
    look again (every --poll seconds).
--no-drain ignores connections and lobby (an urgent fix): the first --batch
pending ones, lowest number first.

The lobby is shared and unauthenticated (anyone can post an idle duplicate of our
entry): its data alone never makes an instance drainable, the connection count
must be 0 as well, and of several matching entries the busiest one counts. An
unreachable lobby makes every instance wait for --max-wait.

Configuration from the environment or --env-file (the app env file render_env.py
writes, KEY='value' lines): IMAGE, INSTANCE_COUNT, SERVER_NAME_PREFIX,
SERVER_PUBLICHOST, GAME_PORT_1, VM_IP (Traefik metrics on VM_IP:8899),
MANAGEMENT_API_URL (lobby: <url>/servers; LOBBY_URL overrides), COMPOSE_PROJECT
(default app) and COMPOSE_DIR (project directory; COMPOSE_FILE in its .env names
the compose files). --dry-run prints the decision of one pass and changes nothing.
Exit 0 when nothing is pending any more, 1 on a failed recreate or timeout,
2 on bad configuration.
"""
import argparse
import http.client
import json
import os
import re
import subprocess
import sys
import time

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
sys.path.insert(0, os.path.join(HERE, "..", "app", "autoscaler"))
import lobby as lobbylib  # noqa: E402
from autoscaler import Instance, parse_compose_ps, parse_open_connections, _http_get  # noqa: E402
from lobby import LobbyView  # noqa: E402

MAX_GAMES = 10
_DIGEST_REF = re.compile(r"^[^@\s]+@sha256:[0-9a-f]{64}$")
_SERVICE = re.compile(r"^game-(\d+)$")
# the lobby could not be read: no instance counts as idle there
LOBBY_UNKNOWN = LobbyView("UNKNOWN", 0, 0)


def drainable(i: Instance) -> bool:
    """No open connection (known) and the lobby shows the instance idle or not at all."""
    if i.open_conns != 0:
        return False
    return i.lobby is None or i.lobby.status is None or (i.lobby.status == "LOBBY" and i.lobby.players == 0)


def decide_next(pending: list[Instance], first_seen: dict[int, float], now: float,
                max_wait: float = 600, batch: int = 1, no_drain: bool = False) -> list[int]:
    """The instances to recreate now (at most `batch`); [] when none is eligible yet."""
    if no_drain:
        return sorted(i.n for i in pending)[:batch]
    ready = sorted(i.n for i in pending if drainable(i))
    overdue = sorted((first_seen.get(i.n, now), i.n) for i in pending
                     if not drainable(i) and now - first_seen.get(i.n, now) >= max_wait)
    return (ready + [n for _, n in overdue])[:batch]


def container_images(text: str) -> dict[int, str]:
    """`docker compose ps --format json`: the image each game-N container was created from."""
    text = text.strip()
    try:
        rows = json.loads(text) if text.startswith("[") else [json.loads(l) for l in text.splitlines() if l.strip()]
    except ValueError:
        return {}
    out = {}
    for row in rows if isinstance(rows, list) else []:
        if isinstance(row, dict):
            m = _SERVICE.match(str(row.get("Service", "")))
            if m:
                out[int(m.group(1))] = str(row.get("Image", ""))
    return out


def read_env_file(path: str) -> dict[str, str]:
    values = {}
    with open(path) as f:
        for line in f:
            line = line.rstrip("\n")
            if not line or line.startswith("#") or "=" not in line:
                continue
            key, value = line.split("=", 1)
            if len(value) >= 2 and value[0] == value[-1] and value[0] in "'\"":
                value = value[1:-1]
            values[key] = value
    return values


def _docker(*args: str) -> str:
    return subprocess.run(["docker", "compose", *args], check=True, capture_output=True,
                          text=True, timeout=300).stdout


def _observe(run, base, env, http_get, target, count) -> list[Instance]:
    """The pending instances of one look at the host."""
    raw = run(*base, "ps", "--all", "--format", "json")
    ps = parse_compose_ps(raw)
    if ps is None:
        raise RuntimeError("compose ps output not understood")
    images = container_images(raw)
    stale = sorted(n for n, (running, _) in ps.items() if running and images.get(n) != target)
    if not stale:
        return []
    prefix = env["SERVER_NAME_PREFIX"] + " #"
    host, base_port = env["SERVER_PUBLICHOST"], int(env["GAME_PORT_1"])
    lobby_url = env.get("LOBBY_URL") or env.get("MANAGEMENT_API_URL", "").rstrip("/") + "/servers"
    views = None
    try:
        entries = lobbylib.parse_servers(http_get(lobby_url, 5))
        if entries is not None:
            views = lobbylib.view(entries, prefix, host, base_port, max(MAX_GAMES, count, *stale))
    except (OSError, ValueError, http.client.HTTPException) as exc:
        print(f"lobby unreachable: {exc}", file=sys.stderr)
    conns = None
    try:
        page = http_get(env.get("METRICS_URL", f"http://{env.get('VM_IP', '127.0.0.1')}:8899/metrics"), 5)
        conns = parse_open_connections(page.decode("utf-8", "replace"))
    except (OSError, ValueError, http.client.HTTPException) as exc:
        print(f"metrics unreachable: {exc}", file=sys.stderr)
    pending = []
    for n in stale:
        running, health = ps[n]
        lv = LOBBY_UNKNOWN if views is None else (views[n] if views[n].matches else None)
        oc = None if conns is None else conns.get(n, 0)
        pending.append(Instance(n, running, health, lv, oc))
    return pending


def _describe(i: Instance, first_seen: dict, now: float) -> str:
    lobby = "absent" if i.lobby is None else f"{i.lobby.status}/{i.lobby.players}"
    conns = "unknown" if i.open_conns is None else str(i.open_conns)
    return f"game-{i.n} (connections {conns}, lobby {lobby}, waiting {now - first_seen.get(i.n, now):.0f} s)"


def main(argv=None, env=None, runner=None, http_get=None, sleep=None) -> int:
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--env-file")
    p.add_argument("--dry-run", action="store_true")
    p.add_argument("--no-drain", action="store_true")
    p.add_argument("--max-wait", type=float, default=600)
    p.add_argument("--batch", type=int, default=None, help="per pass (default 1, with --no-drain 2)")
    p.add_argument("--poll", type=float, default=10)
    p.add_argument("--wait-timeout", type=int, default=180, help="seconds until a recreated game is healthy")
    a = p.parse_args(sys.argv[1:] if argv is None else argv)
    env = dict(os.environ if env is None else env)
    if a.env_file:
        env = {**read_env_file(a.env_file), **env}
    run, get, nap = runner or _docker, http_get or _http_get, sleep or time.sleep
    batch = a.batch or (2 if a.no_drain else 1)

    target = env.get("IMAGE", "")
    if not _DIGEST_REF.match(target):
        print(f"rollout: IMAGE must be <repo>@sha256:<64 hex>, got {target!r}", file=sys.stderr)
        return 2
    try:
        count = int(env["INSTANCE_COUNT"])
        int(env["GAME_PORT_1"])
        env["SERVER_NAME_PREFIX"], env["SERVER_PUBLICHOST"]
    except (KeyError, ValueError) as exc:
        print(f"rollout: configuration incomplete: {exc}", file=sys.stderr)
        return 2
    base = ["-p", env.get("COMPOSE_PROJECT", "app")]
    if env.get("COMPOSE_DIR"):
        base += ["--project-directory", env["COMPOSE_DIR"]]

    first_seen: dict[int, float] = {}
    # every instance is eligible after max_wait; then at most one recreate each
    deadline = time.time() + a.max_wait + (a.wait_timeout + 30) * MAX_GAMES
    while True:
        try:
            pending = _observe(run, base, env, get, target, count)
        except (OSError, subprocess.SubprocessError, RuntimeError) as exc:
            print(f"rollout: {exc}", file=sys.stderr)
            return 1
        if not pending:
            print("rollout: every running game container is on the new image")
            return 0
        now = time.time()
        for i in pending:
            first_seen.setdefault(i.n, now)
        picks = decide_next(pending, first_seen, now, a.max_wait, batch, a.no_drain)
        if a.dry_run:
            print("pending: " + "; ".join(_describe(i, first_seen, now) for i in pending))
            for n in picks:
                print(f"would recreate game-{n}")
            if not picks:
                print("nothing eligible yet")
            return 0
        if not picks:
            if now > deadline:
                print("rollout: timeout, still pending: " + ", ".join(f"game-{i.n}" for i in pending),
                      file=sys.stderr)
                return 1
            nap(a.poll)
            continue
        for n in picks:
            i = next(x for x in pending if x.n == n)
            print(f"recreate {_describe(i, first_seen, now)}")
            try:
                run(*base, "up", "-d", "--no-deps", "--wait", "--wait-timeout", str(a.wait_timeout), f"game-{n}")
            except (OSError, subprocess.SubprocessError) as exc:
                print(f"rollout: recreate game-{n} failed: {exc}", file=sys.stderr)
                return 1
            first_seen.pop(n, None)


if __name__ == "__main__":
    sys.exit(main())
