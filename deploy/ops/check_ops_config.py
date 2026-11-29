#!/usr/bin/env python3
"""Checks the merged ops Compose configuration (`docker compose config --format
json` on stdin) for the settings the ops stack must never lose:
  - Grafana: anonymous access off, sign-up off, brute-force protection on, admin
    user from the env file and not "admin";
  - Prometheus: retention 15 days or 6 GB;
  - Alertmanager: no ntfy URL or topic in its environment or command (the URL
    comes from a file render_webhook_url.sh writes, mounted read-only);
  - the lobby-exporter polls at most every 15 s (no --interval below it).
Prints one line per problem; exit 0 = clean, 1 = problems.
"""
import json
import sys


def problems(cfg: dict) -> list[str]:
    s = cfg.get("services", {})
    out = []
    g = (s.get("grafana") or {}).get("environment") or {}
    want = {"GF_AUTH_ANONYMOUS_ENABLED": "false", "GF_USERS_ALLOW_SIGN_UP": "false",
            "GF_SECURITY_DISABLE_BRUTE_FORCE_LOGIN_PROTECTION": "false"}
    for k, v in want.items():
        if str(g.get(k)).lower() != v:
            out.append(f"grafana: {k} must be {v}, is {g.get(k)!r}")
    if str(g.get("GF_SECURITY_ADMIN_USER", "admin")).strip().lower() in ("", "admin"):
        out.append(f"grafana: GF_SECURITY_ADMIN_USER must be set and not 'admin', is {g.get('GF_SECURITY_ADMIN_USER')!r}")
    cmd = (s.get("prometheus") or {}).get("command") or []
    for flag in ("--storage.tsdb.retention.time=15d", "--storage.tsdb.retention.size=6GB"):
        if flag not in cmd:
            out.append(f"prometheus: {flag} missing from {cmd}")
    am = s.get("alertmanager") or {}
    exposed = json.dumps([am.get("environment") or {}, am.get("command") or [], am.get("entrypoint") or []])
    if "ntfy" in exposed.lower() or "NTFY_TOPIC" in exposed:
        out.append("alertmanager: the ntfy URL or topic is in its environment or command")
    mounts = [v for v in am.get("volumes") or [] if isinstance(v, dict) and v.get("target") == "/etc/alertmanager/webhook_url"]
    if not mounts or not mounts[0].get("read_only"):
        out.append("alertmanager: /etc/alertmanager/webhook_url must be a read-only mount")
    lx = " ".join((s.get("lobby-exporter") or {}).get("command") or [])
    if "--interval" in lx:
        out.append("lobby-exporter: no --interval (the default and minimum is 15 s)")
    return out


def main() -> int:
    found = problems(json.load(sys.stdin))
    for p in found:
        print(f"FAIL {p}")
    return 1 if found else 0


if __name__ == "__main__":
    sys.exit(main())
