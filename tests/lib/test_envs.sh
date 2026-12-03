#!/usr/bin/env bash
# Sourced by tests/lib/common.sh and test scripts outside check.sh.

# test_envs_dir <dir> [<env>.<key>=<json value>...]: a copy of deploy/envs in <dir>
# for render_env.py (DEPLOY_ENVS_DIR=<dir>), with the test address 192.0.2.7
# (TEST-NET-1) as public_ip of staging and prod: the committed placeholder is
# refused until the network's address is committed. Further overrides as
# arguments, e.g. staging.management_api_url='"http://10.1.2.10:18081"'.
test_envs_dir() {
  local dir=$1
  shift
  mkdir -p "$dir"
  python3 - "$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)/deploy/envs" "$dir" "$@" <<'PY'
import json, os, sys
src, dst, overrides = sys.argv[1], sys.argv[2], sys.argv[3:]
envs = {f[:-5]: json.load(open(os.path.join(src, f))) for f in os.listdir(src) if f.endswith(".json")}
for e in ("staging", "prod"):
    envs[e]["public_ip"] = "192.0.2.7"
for o in overrides:
    key, value = o.split("=", 1)
    e, k = key.split(".", 1)
    envs[e][k] = json.loads(value)
for e, v in envs.items():
    with open(os.path.join(dst, f"{e}.json"), "w") as f:
        json.dump(v, f, indent=2)
PY
}
