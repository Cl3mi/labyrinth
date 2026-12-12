#!/usr/bin/env python3
"""Render Prometheus file_sd target files for the ops stack.

    render_targets.py <out dir> <env>... [--ops-ip 10.1.2.10 | --no-ops]

Reads deploy/envs/<env>.json and writes one <job>.json per job into <out dir>
(atomically, mode 0644; nothing in it is secret). Prometheus re-reads the files
on change, so a new environment or instance count needs no restart.

An environment gets targets only when its "live" is true. Before its VMs exist
every target would be down, and TargetDown, NoFreeInstance and the SLO burn
alerts would page for an environment nobody can play on yet; prod stays
"live": false until its VMs exist. The same flag lets the delivery deploy prod
(job prod-gate), so both start with the commit that sets it.

  probes    one target per game instance, <probe host>:<port>, labels env and
            instance=<instance_prefix>-N (the same instance label the
            lobby-exporter and the autoscaler metrics carry, so the SLI can join
            them). The probe host is the app VM's internal address: the probe
            goes through Traefik, as a player's connection does.
  node      node-exporter :9100 on every VM (app, db if it has its own, ops)
  cadvisor  cAdvisor :8080 where it runs ("cadvisor": true) and on ops
  traefik   Traefik metrics :8899 on the app VM
  alloy     Alloy's own metrics :12345 on every VM that runs it: the app VM
            and a database VM of its own where "alloy" is true, and ops. Its
            per-container rate limit drops a log flood before Loki, so only
            Alloy's counter shows those drops (LogsDropped)
  postgres  postgres-exporter :9187 on a database VM of its own (db-prod)
  loki      Loki :3100 on ops
Exporter targets carry env and vm. The laptop runs everything in one Compose
project, so local.json names the compose services instead ("probe_host",
"scrape_addresses"); prod and staging derive everything from their addresses.
"""
import argparse
import json
import os
import sys

ENVS_DIR = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "envs")
OPS_IP = "10.1.2.10"
JOBS = ("probes", "node", "cadvisor", "traefik", "alloy", "postgres", "loki")
PORTS = {"node": 9100, "cadvisor": 8080, "traefik": 8899, "alloy": 12345, "postgres": 9187, "loki": 3100}


def load_values(env: str) -> dict:
    with open(os.path.join(ENVS_DIR, f"{env}.json")) as f:
        return json.load(f)


def _group(address: str, **labels) -> dict:
    return {"targets": [address], "labels": labels}


def _env_targets(env: str, v: dict) -> dict[str, list]:
    out = {job: [] for job in JOBS}
    if v["live"] is not True:
        return out
    probe_host = v.get("probe_host", v["internal_ip"])
    for n in range(1, v["instance_count"] + 1):
        out["probes"].append(_group(f"{probe_host}:{v['base_port'] + n - 1}", env=env,
                                    instance=f"{v['instance_prefix']}-{n}"))
    local = v.get("scrape_addresses")
    if local is not None:
        for job, address in local.items():
            out[job].append(_group(address, env=env, vm="laptop"))
        return out
    app, db = v["internal_ip"], v["db_vm_ip"]
    app_vm, db_vm = f"app-{env}", f"db-{env}"
    out["node"].append(_group(f"{app}:{PORTS['node']}", env=env, vm=app_vm))
    out["traefik"].append(_group(f"{app}:{PORTS['traefik']}", env=env, vm=app_vm))
    if v.get("cadvisor"):
        out["cadvisor"].append(_group(f"{app}:{PORTS['cadvisor']}", env=env, vm=app_vm))
    if v.get("alloy"):
        out["alloy"].append(_group(f"{app}:{PORTS['alloy']}", env=env, vm=app_vm))
    if db != app:
        # the database has a VM of its own: its node-exporter and postgres-exporter
        out["node"].append(_group(f"{db}:{PORTS['node']}", env=env, vm=db_vm))
        out["postgres"].append(_group(f"{db}:{PORTS['postgres']}", env=env, vm=db_vm))
        if v.get("alloy"):
            # deploy.sh runs Alloy on the database VM too where "alloy" is true
            out["alloy"].append(_group(f"{db}:{PORTS['alloy']}", env=env, vm=db_vm))
    return out


def render_targets(envs: dict[str, dict], ops_ip: str | None) -> dict[str, list]:
    """{job: file_sd groups} for the given {env name: values}; ops_ip None = no ops VM."""
    out = {job: [] for job in JOBS}
    for env, values in envs.items():
        for job, groups in _env_targets(env, values).items():
            out[job] += groups
    if ops_ip:
        # ops runs node-exporter, cAdvisor, Alloy and Loki
        for job in ("node", "cadvisor", "alloy", "loki"):
            out[job].append(_group(f"{ops_ip}:{PORTS[job]}", env="ops", vm="ops"))
    return out


def _write(path: str, data) -> None:
    tmp = f"{path}.tmp"
    with open(tmp, "w") as f:
        json.dump(data, f, indent=2)
        f.write("\n")
    os.chmod(tmp, 0o644)
    os.replace(tmp, path)


def main(argv=None) -> int:
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("out_dir")
    p.add_argument("envs", nargs="+", choices=["local", "staging", "prod"])
    g = p.add_mutually_exclusive_group()
    g.add_argument("--ops-ip", default=OPS_IP, help=f"internal address of the ops VM (default {OPS_IP})")
    g.add_argument("--no-ops", action="store_true", help="no ops VM targets (laptop)")
    a = p.parse_args(argv)
    targets = render_targets({e: load_values(e) for e in a.envs}, None if a.no_ops else a.ops_ip)
    os.makedirs(a.out_dir, exist_ok=True)
    for job, groups in targets.items():
        _write(os.path.join(a.out_dir, f"{job}.json"), groups)
    print(f"render_targets: {sum(len(g) for g in targets.values())} target group(s) in {a.out_dir}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
