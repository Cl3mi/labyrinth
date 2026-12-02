#!/usr/bin/env python3
"""Render the env file of one host role for one environment.

    render_env.py <env> <role>[,<role>...] [--digest sha256:<64 hex>] [--vm app|db|ops]  > .env

<env> is local, staging or prod (values from deploy/envs/<env>.json, nothing
secret), or ops (the ops VM: roles ops and agents only). <role> is app, db, ops or
agents; several roles of one host are rendered into one file (a key two roles
share, such as VM_IP, must have the same value in both). Secrets come from the
environment variables of the same name (in CI: the GitHub environment's
secrets); a missing or empty one (GitHub expands an undefined secret to an empty
string) is an error that names it. The output holds exactly the
roles' keys, one KEY='value' per line, single-quoted so Compose takes `$` and
spaces literally. --digest is required for the app role: the game image is always
deployed by digest. For staging and prod the app role refuses a public_ip that is
not an IP address (the committed placeholder "s2-ip-unset" until the network
exists): the game servers would register an unreachable URI in the lobby.

The agents role (deploy/agents/compose.yml) has no secrets: VM_IP, ALLOY_ENV and
ALLOY_VM of the VM named by --vm: app (the env's app VM, app-<env>), db (its
database VM, db-<env>; on staging the app VM, which runs the staging database)
or ops (10.1.2.10). The names match the vm labels of render_targets.py.

Secrets per role (SECRETS below):
  app  DB_APP_PASSWORD
  db   DB_OWNER_PASSWORD, DB_APP_PASSWORD, DB_MONITOR_PASSWORD (labyrinth_monitor,
       used by postgres-exporter; deploy/db/set_monitor_password.sh sets it on
       every deploy), S3_ACCESS_KEY, S3_SECRET_KEY
  ops  NTFY_TOPIC (the private ntfy.sh topic alerts go to), GRAFANA_ADMIN_USER
       (never "admin", the name every password-guessing bot tries first),
       GRAFANA_ADMIN_PASSWORD
"""
import argparse
import ipaddress
import json
import os
import re
import sys

ENVS_DIR = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "envs")
IMAGE_REPO = "ghcr.io/cl3mi/labyrinth-server"
MAX_GAMES = 10
OPS_IP = "10.1.2.10"
_DIGEST = re.compile(r"^sha256:[0-9a-f]{64}$")

SECRETS = {
    "app": ("DB_APP_PASSWORD",),
    "db": ("DB_OWNER_PASSWORD", "DB_APP_PASSWORD", "DB_MONITOR_PASSWORD", "S3_ACCESS_KEY", "S3_SECRET_KEY"),
    "ops": ("NTFY_TOPIC", "GRAFANA_ADMIN_USER", "GRAFANA_ADMIN_PASSWORD"),
    "agents": (),
}


def load_values(env: str) -> dict:
    if env == "ops":
        return {}
    # DEPLOY_ENVS_DIR: a copy of deploy/envs with test values (local tests only)
    with open(os.path.join(os.environ.get("DEPLOY_ENVS_DIR") or ENVS_DIR, f"{env}.json")) as f:
        return json.load(f)


def _app(env: str, digest: str, v: dict, s: dict) -> list[tuple[str, object]]:
    if not _DIGEST.match(digest or ""):
        raise ValueError(f"digest: expected sha256:<64 hex>, got {digest!r}")
    if env in ("staging", "prod"):
        try:
            ipaddress.ip_address(str(v["public_ip"]))
        except ValueError:
            raise ValueError(f"public_ip of {env}: expected an IP address (deploy/envs/{env}.json), "
                             f"got {v['public_ip']!r}") from None
    # image_repo: only in local test copies of the env files (a local registry)
    rows = [("IMAGE", f"{v.get('image_repo', IMAGE_REPO)}@{digest}"), ("INSTANCE_COUNT", v["instance_count"])]
    rows += [(f"GAME_PORT_{i}", v["base_port"] + i - 1) for i in range(1, MAX_GAMES + 1)]
    # entry points beyond the instance count listen on loopback only (staging: 9183-
    # 9191); locally all of them stay reachable (the laptop stack publishes them)
    rows += [(f"GAME_BIND_{i}", "127.0.0.1" if env in ("staging", "prod") and i > v["instance_count"] else "")
             for i in range(1, MAX_GAMES + 1)]
    rows += [
        ("SERVER_PUBLICHOST", v["public_ip"]),
        ("SERVER_NAME_PREFIX", v["name_prefix"]),
        ("INSTANCE_PREFIX", v["instance_prefix"]),
        ("DB_URL", f"jdbc:postgresql://{v['db_host']}:5432/labyrinth"),
        ("DB_APP_PASSWORD", s["DB_APP_PASSWORD"]),
        ("MANAGEMENT_API_URL", v["management_api_url"]),
        ("VM_IP", v["internal_ip"]),
    ]
    return rows


def _db(v: dict, s: dict) -> list[tuple[str, object]]:
    # VM_IP of the host the database runs on: db-prod has its own VM, staging's
    # database shares the app-staging VM (db_vm_ip in deploy/envs/<env>.json)
    return [(k, s[k]) for k in SECRETS["db"]] + [("BACKUP_ENV", v["backup_env"]), ("VM_IP", v["db_vm_ip"])]


def _ops(s: dict) -> list[tuple[str, object]]:
    if s["GRAFANA_ADMIN_USER"].strip().lower() == "admin":
        raise ValueError("GRAFANA_ADMIN_USER: must not be 'admin' (the first name a password guesser tries)")
    return [(k, s[k]) for k in SECRETS["ops"]]


def _agents(env: str, vm: str | None, v: dict) -> list[tuple[str, object]]:
    if vm == "ops":
        ip, name = OPS_IP, "ops"
    elif vm == "app" and env != "ops":
        ip, name = v["internal_ip"], f"app-{env}"
    elif vm == "db" and env != "ops":
        ip = v["db_vm_ip"]
        name = f"db-{env}" if ip != v["internal_ip"] else f"app-{env}"
    else:
        raise ValueError(f"vm: expected app, db or ops for the agents role in {env}, got {vm!r}")
    return [("VM_IP", ip), ("ALLOY_ENV", "ops" if vm == "ops" else env), ("ALLOY_VM", name)]


def _quote(key: str, value) -> str:
    text = str(value)
    if "'" in text or "\n" in text or "\r" in text:
        raise ValueError(f"{key}: a value with a single quote or a line break cannot be quoted for Compose")
    return f"{key}='{text}'"


def _rows(env: str, role: str, digest: str, values: dict, secrets: dict[str, str], vm: str | None):
    if role not in SECRETS:
        raise ValueError(f"role: expected one of {sorted(SECRETS)}, got {role!r}")
    if env == "ops" and role not in ("ops", "agents"):
        raise ValueError(f"role {role!r}: the ops VM has the roles ops and agents only")
    # an empty value counts as missing: GitHub expands an undefined secret to ""
    missing = [k for k in SECRETS[role] if not secrets.get(k)]
    if missing:
        raise KeyError(f"missing secret(s) for {env}/{role}: {', '.join(missing)}")
    if role == "app":
        return _app(env, digest, values, secrets)
    if role == "db":
        return _db(values, secrets)
    if role == "agents":
        return _agents(env, vm, values)
    return _ops(secrets)


def render_env(env: str, role: str, digest: str, values: dict, secrets: dict[str, str],
               vm: str | None = None) -> str:
    """The env file text for <role> (or roles "a,b") in <env>; KeyError names a missing secret."""
    merged: dict[str, object] = {}
    for r in role.split(","):
        for key, val in _rows(env, r, digest, values, secrets, vm):
            if key in merged and str(merged[key]) != str(val):
                raise ValueError(f"{key}: roles {role} disagree ({merged[key]!r} vs {val!r})")
            merged.setdefault(key, val)
    return "".join(_quote(k, val) + "\n" for k, val in merged.items())


def main(argv=None) -> int:
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("env", choices=["local", "staging", "prod", "ops"])
    p.add_argument("role", help=f"one of {sorted(SECRETS)}, or several separated by commas")
    p.add_argument("--digest", default="", help="game image digest sha256:<64 hex> (role app)")
    p.add_argument("--vm", choices=["app", "db", "ops"], help="the VM of the agents role")
    a = p.parse_args(argv)
    wanted = {k for r in a.role.split(",") for k in SECRETS.get(r, ())}
    secrets = {k: os.environ[k] for k in wanted if os.environ.get(k)}
    try:
        text = render_env(a.env, a.role, a.digest, load_values(a.env), secrets, a.vm)
    except (KeyError, ValueError) as exc:
        print(f"render_env: {exc.args[0] if exc.args else exc}", file=sys.stderr)
        return 1
    sys.stdout.write(text)
    return 0


if __name__ == "__main__":
    sys.exit(main())
