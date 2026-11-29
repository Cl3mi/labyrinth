#!/usr/bin/env python3
"""Render the env file of one host role for one environment.

    render_env.py <env> <role> [--digest sha256:<64 hex>]  > <role>.env

<env> is local, staging or prod (values from deploy/envs/<env>.json, nothing
secret), <role> is app, db or ops. Secrets come from the environment variables of
the same name (in CI: the GitHub environment's secrets); a missing one is an error
that names it. The output holds exactly the role's keys, one KEY='value' per line,
single-quoted so Compose takes `$` and spaces literally. --digest is required for
the app role: the game image is always deployed by digest.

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
import json
import os
import re
import sys

ENVS_DIR = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "envs")
IMAGE_REPO = "ghcr.io/cl3mi/labyrinth-server"
MAX_GAMES = 10
_DIGEST = re.compile(r"^sha256:[0-9a-f]{64}$")

SECRETS = {
    "app": ("DB_APP_PASSWORD",),
    "db": ("DB_OWNER_PASSWORD", "DB_APP_PASSWORD", "DB_MONITOR_PASSWORD", "S3_ACCESS_KEY", "S3_SECRET_KEY"),
    "ops": ("NTFY_TOPIC", "GRAFANA_ADMIN_USER", "GRAFANA_ADMIN_PASSWORD"),
}


def load_values(env: str) -> dict:
    with open(os.path.join(ENVS_DIR, f"{env}.json")) as f:
        return json.load(f)


def _app(digest: str, v: dict, s: dict) -> list[tuple[str, object]]:
    if not _DIGEST.match(digest or ""):
        raise ValueError(f"digest: expected sha256:<64 hex>, got {digest!r}")
    rows = [("IMAGE", f"{IMAGE_REPO}@{digest}"), ("INSTANCE_COUNT", v["instance_count"])]
    rows += [(f"GAME_PORT_{i}", v["base_port"] + i - 1) for i in range(1, MAX_GAMES + 1)]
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


def _quote(key: str, value) -> str:
    text = str(value)
    if "'" in text or "\n" in text or "\r" in text:
        raise ValueError(f"{key}: a value with a single quote or a line break cannot be quoted for Compose")
    return f"{key}='{text}'"


def render_env(env: str, role: str, digest: str, values: dict, secrets: dict[str, str]) -> str:
    """The env file text for <role> in <env>; KeyError names a missing secret."""
    if role not in SECRETS:
        raise ValueError(f"role: expected one of {sorted(SECRETS)}, got {role!r}")
    missing = [k for k in SECRETS[role] if k not in secrets]
    if missing:
        raise KeyError(f"missing secret(s) for {env}/{role}: {', '.join(missing)}")
    if role == "app":
        rows = _app(digest, values, secrets)
    elif role == "db":
        rows = _db(values, secrets)
    else:
        rows = _ops(secrets)
    return "".join(_quote(k, val) + "\n" for k, val in rows)


def main(argv=None) -> int:
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("env", choices=["local", "staging", "prod"])
    p.add_argument("role", choices=sorted(SECRETS))
    p.add_argument("--digest", default="", help="game image digest sha256:<64 hex> (role app)")
    a = p.parse_args(argv)
    secrets = {k: os.environ[k] for k in SECRETS[a.role] if k in os.environ}
    try:
        text = render_env(a.env, a.role, a.digest, load_values(a.env), secrets)
    except (KeyError, ValueError) as exc:
        print(f"render_env: {exc.args[0] if exc.args else exc}", file=sys.stderr)
        return 1
    sys.stdout.write(text)
    return 0


if __name__ == "__main__":
    sys.exit(main())
