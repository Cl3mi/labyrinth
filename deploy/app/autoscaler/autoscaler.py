#!/usr/bin/env python3
"""Container autoscaler for the game instances on one host.

Runs from a systemd timer. Decides how many `game-N` containers should run.

The lobby is shared with other teams and unauthenticated, so it is only used
to learn whether an instance looks busy. Stopping needs a local signal: the
number of open connections Traefik reports. Unknown counts as busy.
"""
import json
import os
import re
import subprocess
import sys
import time
import urllib.request
from dataclasses import dataclass, field

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "lib"))
import lobby as lobbylib  # noqa: E402
from lobby import LobbyView  # noqa: E402


@dataclass(frozen=True)
class Instance:
    n: int
    running: bool
    health: str | None
    lobby: LobbyView | None
    open_conns: int | None  # None = unknown, treated as busy


@dataclass(frozen=True)
class Config:
    min_free: int = 2
    min_running: int = 2
    max_instances: int = 10
    idle_before_stop: int = 300
    unhealthy_before_restart: int = 60


@dataclass
class Actions:
    start: list[int] = field(default_factory=list)
    stop: list[int] = field(default_factory=list)
    restart: list[int] = field(default_factory=list)


def is_free(i: Instance) -> bool:
    """Running, no open connection (known), and the lobby does not say busy."""
    if not i.running or i.open_conns != 0:
        return False
    return i.lobby is None or i.lobby.status is None or (i.lobby.status == "LOBBY" and i.lobby.players == 0)


def decide(instances, lobby_ok: bool, idle_since: dict, unhealthy_since: dict, now: float, cfg: Config) -> Actions:
    acts = Actions()
    insts = sorted((i for i in instances if i.n <= cfg.max_instances), key=lambda i: i.n)

    for i in insts:
        if i.running and i.health == "unhealthy":
            since = unhealthy_since.get(i.n)
            if since is not None and now - since >= cfg.unhealthy_before_restart:
                acts.restart.append(i.n)

    if not lobby_ok:
        return acts

    min_running = min(cfg.min_running, cfg.max_instances)
    min_free = min(cfg.min_free, cfg.max_instances)
    running = sum(1 for i in insts if i.running)
    free = sum(1 for i in insts if is_free(i))

    need = max(min_free - free, min_running - running, 0)
    if need:
        acts.start = [i.n for i in insts if not i.running][:need]
        return acts

    # Surplus: stop idle instances, highest number first, keeping the minimums.
    for i in sorted(insts, key=lambda i: -i.n):
        if free <= min_free or running <= min_running:
            break
        since = idle_since.get(i.n)
        if (is_free(i) and i.health != "unhealthy" and since is not None
                and now - since >= cfg.idle_before_stop):
            acts.stop.append(i.n)
            free -= 1
            running -= 1
    return acts


def update_idle(instances, idle_since: dict, now: float) -> dict:
    return {i.n: idle_since.get(i.n, now) for i in instances if is_free(i) and i.health != "unhealthy"}


def update_unhealthy(instances, unhealthy_since: dict, now: float) -> dict:
    return {i.n: unhealthy_since.get(i.n, now) for i in instances if i.running and i.health == "unhealthy"}


_SERVICE = re.compile(r"^game-(\d+)$")


def parse_compose_ps(text: str) -> dict[int, tuple[bool, str | None]] | None:
    """`docker compose ps --format json`: one object per line (Compose >= 2.21) or an array."""
    text = text.strip()
    if not text:
        return {}
    try:
        if text.startswith("["):
            rows = json.loads(text)
        else:
            rows = [json.loads(line) for line in text.splitlines() if line.strip()]
    except ValueError:
        return None
    if not isinstance(rows, list):
        return None
    result = {}
    for row in rows:
        if not isinstance(row, dict):
            continue
        m = _SERVICE.match(str(row.get("Service", "")))
        if m:
            result[int(m.group(1))] = (row.get("State") == "running", row.get("Health") or None)
    return result


_CONN = re.compile(r'^traefik_open_connections\{([^}]*)\}\s+([0-9.eE+-]+)\s*$')
_ENTRYPOINT = re.compile(r'entrypoint="game(\d+)"')


def parse_open_connections(text: str) -> dict[int, int] | None:
    """Sum of traefik_open_connections per gameN entrypoint. None if not a Traefik metrics page."""
    if not any(line.startswith("traefik_") for line in text.splitlines()):
        return None
    result = {}
    for line in text.splitlines():
        m = _CONN.match(line)
        if not m:
            continue
        ep = _ENTRYPOINT.search(m.group(1))
        if ep:
            try:
                result[int(ep.group(1))] = result.get(int(ep.group(1)), 0) + int(float(m.group(2)))
            except ValueError:
                pass
    return result


def render_prom(env: str, instances) -> str:
    lines = ["# TYPE labyrinth_instance_running gauge"]
    for i in instances:
        lines.append(f'labyrinth_instance_running{{env="{env}",instance="{i.n}"}} {int(i.running)}')
    lines.append("# TYPE labyrinth_instance_healthy gauge")
    for i in instances:
        ok = i.running and i.health in ("healthy", None)
        lines.append(f'labyrinth_instance_healthy{{env="{env}",instance="{i.n}"}} {int(ok)}')
    return "\n".join(lines) + "\n"


def _load(path: str) -> dict:
    try:
        with open(path) as f:
            return {int(k): float(v) for k, v in json.load(f).items()}
    except (OSError, ValueError, AttributeError):
        return {}


def _atomic_write(path: str, content: str) -> None:
    tmp = f"{path}.tmp"
    with open(tmp, "w") as f:
        f.write(content)
    os.replace(tmp, path)


def _http_get(url: str, timeout: float) -> bytes:
    with urllib.request.urlopen(url, timeout=timeout) as r:  # noqa: S310 (fixed http(s) URLs from config)
        return r.read()


def _docker(*args: str) -> str:
    return subprocess.run(["docker", "compose", *args], check=True, capture_output=True,
                          text=True, timeout=120).stdout


def main(argv=None, env=None, runner=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    env = os.environ if env is None else env
    run = runner or _docker
    dry = "--dry-run" in argv

    state_dir = env.get("AUTOSCALER_STATE_DIR", "/run/labyrinth-autoscaler")
    if os.path.exists(env.get("AUTOSCALER_PAUSE_FILE", "/etc/labyrinth/autoscaler.pause")):
        print("paused, doing nothing")
        return 0

    name = env.get("AUTOSCALER_ENV", "prod")
    cfg = Config(
        min_free=int(env.get("MIN_FREE", 2)), min_running=int(env.get("MIN_RUNNING", 2)),
        max_instances=int(env.get("MAX_INSTANCES", 10)),
        idle_before_stop=int(env.get("IDLE_BEFORE_STOP", 300)),
        unhealthy_before_restart=int(env.get("UNHEALTHY_BEFORE_RESTART", 60)))
    project = env.get("COMPOSE_PROJECT", "app")
    compose_dir = env.get("COMPOSE_DIR")
    base = ["-p", project] + (["--project-directory", compose_dir] if compose_dir else [])
    prefix = env.get("NAME_PREFIX", "Team02 Prod #")
    host = env.get("PUBLIC_HOST", "")
    base_port = int(env.get("BASE_PORT", 9082))
    lobby_url = env.get("LOBBY_URL", "https://mgmt.dvl.spalx.dev/servers")
    metrics_url = env.get("METRICS_URL", f"http://{env.get('VM_IP', '127.0.0.1')}:8899/metrics")
    now = time.time()

    try:
        ps = parse_compose_ps(run(*base, "ps", "--all", "--format", "json"))
    except (OSError, subprocess.SubprocessError) as exc:
        print(f"compose ps failed: {exc}", file=sys.stderr)
        return 1
    if ps is None:
        print("compose ps output not understood", file=sys.stderr)
        return 1

    entries = None
    try:
        entries = lobbylib.parse_servers(_http_get(lobby_url, 5))
    except (OSError, ValueError) as exc:
        print(f"lobby unreachable: {exc}", file=sys.stderr)
    lobby_ok = entries is not None
    views = lobbylib.view(entries or [], prefix, host, base_port, cfg.max_instances)

    conns = None
    try:
        conns = parse_open_connections(_http_get(metrics_url, 5).decode("utf-8", "replace"))
    except (OSError, ValueError) as exc:
        print(f"metrics unreachable: {exc}", file=sys.stderr)

    instances = []
    for n in range(1, cfg.max_instances + 1):
        running, health = ps.get(n, (False, None))
        # Without a metrics page the count is unknown (busy); a Traefik page that
        # has no series for an entrypoint means nothing ever connected through it.
        oc = None if conns is None else conns.get(n, 0)
        lv = views[n] if lobby_ok and views[n].matches else None
        instances.append(Instance(n, running, health, lv, oc))

    os.makedirs(state_dir, exist_ok=True)
    idle_path, unh_path = os.path.join(state_dir, "idle.json"), os.path.join(state_dir, "unhealthy.json")
    idle = update_idle(instances, _load(idle_path), now)
    unhealthy = update_unhealthy(instances, _load(unh_path), now)
    acts = decide(instances, lobby_ok, idle, unhealthy, now, cfg)
    for n in acts.stop + acts.restart + acts.start:  # a restarted or started instance is not idle
        idle.pop(n, None)
    for n in acts.restart:
        unhealthy.pop(n, None)
    _atomic_write(idle_path, json.dumps(idle))
    _atomic_write(unh_path, json.dumps(unhealthy))

    plan = [("up -d --no-deps", acts.start, ["up", "-d", "--no-deps"]),
            ("stop", acts.stop, ["stop"]), ("restart", acts.restart, ["restart"])]
    for label, ns, cmd in plan:
        for n in ns:
            print(f"{label} game-{n}")
            if not dry:
                try:
                    run(*base, *cmd, f"game-{n}")
                except (OSError, subprocess.SubprocessError) as exc:
                    print(f"{label} game-{n} failed: {exc}", file=sys.stderr)

    prom = env.get("AUTOSCALER_PROM_FILE", "/var/lib/node_exporter/textfile/autoscaler.prom")
    try:
        _atomic_write(prom, render_prom(name, instances))
    except OSError as exc:
        print(f"cannot write {prom}: {exc}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
