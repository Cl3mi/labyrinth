#!/usr/bin/env python3
"""Checks the merged ops Compose configuration (`docker compose config --format
json` on stdin) for the settings the ops stack must never lose:
  - Grafana: anonymous access off, sign-up off, brute-force protection on, admin
    user from the env file and not "admin";
  - Prometheus: retention 15 days or 6 GB;
  - Alertmanager: webhook URL rendered from NTFY_TOPIC (ntfy.sh, alertmanager
    template), file mode 0600;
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
    url = str((am.get("environment") or {}).get("ALERT_WEBHOOK_URL", ""))
    if not (url.startswith("https://ntfy.sh/") and url.endswith("?template=alertmanager")):
        out.append(f"alertmanager: ALERT_WEBHOOK_URL must be https://ntfy.sh/<topic>?template=alertmanager")
    script = " ".join(am.get("command") or [])
    if "umask 077" not in script or "/alertmanager/webhook_url" not in script:
        out.append("alertmanager: webhook_url must be written with umask 077")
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
