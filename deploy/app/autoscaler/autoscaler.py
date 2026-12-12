#!/usr/bin/env python3
"""Container autoscaler for the game instances on one host.

Runs from a systemd timer. Decides how many `game-N` containers should run.

The lobby is shared with other teams and unauthenticated, so it is only used
to learn whether an instance looks busy. Stopping needs a local signal: the
number of open connections Traefik reports. Unknown counts as busy.
"""
import http.client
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
    unhealthy_before_restart: int = 30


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


# The timer fires every 30 s with up to 1 s jitter; a tick that comes a fraction
# of a second early must not postpone a restart by a whole tick (30 s since the
# first unhealthy sighting = the second tick after it).
TICK_JITTER = 1.0


def decide(instances, lobby_ok: bool, idle_since: dict, unhealthy_since: dict, now: float, cfg: Config) -> Actions:
    acts = Actions()
    insts = sorted((i for i in instances if i.n <= cfg.max_instances), key=lambda i: i.n)

    # Healing is deliberately independent of open connections: the signal is
    # Docker's own healthcheck (local, not lobby data), and a hung container
    # with stuck connections serves nobody. The never-touch-busy rule guards
    # stop decisions, which rest on untrusted lobby data.
    for i in insts:
        if i.running and i.health == "unhealthy":
            since = unhealthy_since.get(i.n)
            if since is not None and now - since >= cfg.unhealthy_before_restart - TICK_JITTER:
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
        if not m:
            continue
        state = row.get("State")
        if state == "paused":
            # A paused container (`docker pause`, a frozen cgroup) serves nobody and
            # its healthcheck cannot run, so Compose reports no health. It counts as
            # running and unhealthy: the restart path heals it (`compose restart`
            # works on a paused container), while `up -d` would fail on it.
            result[int(m.group(1))] = (True, "unhealthy")
        else:
            result[int(m.group(1))] = (state == "running", row.get("Health") or None)
    return result


_FAMILY = "traefik_open_connections"
_SERIES = re.compile(r'^traefik_open_connections\{([^}]*)\}\s+(\S+)(?:\s+-?\d+)?\s*$')
_ENTRYPOINT = re.compile(r'(?:^|,)\s*entrypoint="game(\d+)"\s*(?:,|$)')
_NUMBER = re.compile(r'^\d+(?:\.\d+)?$')


def parse_open_connections(text: str) -> dict[int, int | None] | None:
    """Open connections per gameN entrypoint, summed over protocols.

    None if the metric family is absent (renamed metric, wrong page): every
    count is then unknown. If the family is present, an entrypoint without a
    series has no connections yet (Traefik creates the gauge on the first one)
    and is simply missing from the result. An entrypoint with an unparseable
    value maps to None (unknown).
    """
    lines = text.splitlines()
    if not any(l.startswith(f"# TYPE {_FAMILY} ") or l.startswith(_FAMILY + "{") or l.startswith(_FAMILY + " ")
               for l in lines):
        return None
    result: dict[int, int | None] = {}
    for line in lines:
        if not line.startswith(_FAMILY + "{"):
            continue
        m = _SERIES.match(line)
        if not m:
            # Series line we cannot read: poison any entrypoint it names.
            ep = _ENTRYPOINT.search(line[len(_FAMILY) + 1:].split("}")[0])
            if ep:
                result[int(ep.group(1))] = None
            continue
        ep = _ENTRYPOINT.search(m.group(1))
        if not ep:
            continue
        n = int(ep.group(1))
        if not _NUMBER.match(m.group(2)):
            result[n] = None
        elif result.get(n, 0) is not None:
            result[n] = result.get(n, 0) + int(float(m.group(2)))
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


MAX_BODY = 1024 * 1024


def _http_get(url: str, timeout: float) -> bytes:
    with urllib.request.urlopen(url, timeout=timeout) as r:  # noqa: S310 (fixed http(s) URLs from config)
        data = r.read(MAX_BODY + 1)
    if len(data) > MAX_BODY:
        raise ValueError(f"response from {url} larger than {MAX_BODY} bytes")
    return data


def _docker(*args: str) -> str:
    return subprocess.run(["docker", "compose", *args], check=True, capture_output=True,
                          text=True, timeout=120).stdout


def main(argv=None, env=None, runner=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    env = os.environ if env is None else env
    run = runner or _docker
    dry = "--dry-run" in argv

    state_dir = env.get("AUTOSCALER_STATE_DIR", "/run/labyrinth-autoscaler")
    paused = os.path.exists(env.get("AUTOSCALER_PAUSE_FILE", "/etc/labyrinth/autoscaler.pause"))
    prom = env.get("AUTOSCALER_PROM_FILE", "/var/lib/node_exporter/textfile/autoscaler.prom")

    name = env.get("AUTOSCALER_ENV", "prod")
    cfg = Config(
        min_free=int(env.get("MIN_FREE", 2)), min_running=int(env.get("MIN_RUNNING", 2)),
        max_instances=int(env.get("MAX_INSTANCES", 10)),
        idle_before_stop=int(env.get("IDLE_BEFORE_STOP", 300)),
        unhealthy_before_restart=int(env.get("UNHEALTHY_BEFORE_RESTART", 30)))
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
        return 0 if paused else 1
    if ps is None:
        print("compose ps output not understood", file=sys.stderr)
        return 0 if paused else 1

    # Paused (deploy, maintenance): act on nothing and keep no idle state, but keep
    # the running/healthy metrics current. The SLI counts an instance as joinable
    # only while it runs here; a stale file hid joinable instances on 12.12.
    if paused:
        print("paused: metrics only")
        if not dry:
            observed = [Instance(n, *ps.get(n, (False, None)), None, None) for n in range(1, cfg.max_instances + 1)]
            try:
                _atomic_write(prom, render_prom(name, observed))
            except OSError as exc:
                print(f"cannot write {prom}: {exc}", file=sys.stderr)
        return 0

    entries = None
    try:
        entries = lobbylib.parse_servers(_http_get(lobby_url, 5))
    except (OSError, ValueError, http.client.HTTPException) as exc:
        print(f"lobby unreachable: {exc}", file=sys.stderr)
    lobby_ok = entries is not None
    views = lobbylib.view(entries or [], prefix, host, base_port, cfg.max_instances)

    conns = None
    try:
        conns = parse_open_connections(_http_get(metrics_url, 5).decode("utf-8", "replace"))
    except (OSError, ValueError, http.client.HTTPException) as exc:
        print(f"metrics unreachable: {exc}", file=sys.stderr)

    instances = []
    for n in range(1, cfg.max_instances + 1):
        running, health = ps.get(n, (False, None))
        # No metric family on the page: unknown (busy). Family present but no series
        # for this entrypoint: nothing ever connected through it, so 0.
        oc = None if conns is None else conns.get(n, 0)  # None inside conns = unparseable
        lv = views[n] if lobby_ok and views[n].matches else None
        instances.append(Instance(n, running, health, lv, oc))

    idle_path, unh_path = os.path.join(state_dir, "idle.json"), os.path.join(state_dir, "unhealthy.json")
    try:
        if not dry:
            os.makedirs(state_dir, exist_ok=True)
        idle_prev, unh_prev = _load(idle_path), _load(unh_path)
    except OSError as exc:
        print(f"cannot use state dir {state_dir}: {exc}", file=sys.stderr)
        idle_prev, unh_prev = {}, {}
    idle = update_idle(instances, idle_prev, now)
    unhealthy = update_unhealthy(instances, unh_prev, now)
    acts = decide(instances, lobby_ok, idle, unhealthy, now, cfg)
    if not dry:
        for n in acts.stop + acts.restart + acts.start:  # a restarted or started instance is not idle
            idle.pop(n, None)
        for n in acts.restart:
            unhealthy.pop(n, None)
        try:
            _atomic_write(idle_path, json.dumps(idle))
            _atomic_write(unh_path, json.dumps(unhealthy))
        except OSError as exc:
            print(f"cannot write state: {exc}", file=sys.stderr)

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

    if dry:
        return 0
    try:
        _atomic_write(prom, render_prom(name, instances))
    except OSError as exc:
        print(f"cannot write {prom}: {exc}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
