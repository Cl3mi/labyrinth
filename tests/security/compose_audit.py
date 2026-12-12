#!/usr/bin/env python3
"""Security audit of Compose files.

    compose_audit.py <compose file> [<override> ...]

The files are merged in order like `docker compose -f a -f b` (mappings merge,
lists add up, `!reset` removes a key, `!override` replaces it), then every
service must have:
  - cap_drop [ALL] and security_opt no-new-privileges:true, and not be privileged;
  - a memory limit (mem_limit or deploy.resources.limits.memory);
  - no Docker socket mount, neither the socket nor a directory holding it (/,
    /var, /var/run, /run), because the socket is root on the host; only
    cadvisor may mount them, read-only;
  - no published port except on 127.0.0.1 (long form: host_ip 127.0.0.1 on
    every entry): a published port bypasses ufw, the single firewall of every
    host;
  - network_mode host only for the services that must be reachable from the
    network (they then sit behind ufw): traefik, node-exporter, cadvisor,
    alloy, postgres (db host), postgres-exporter, loki, grafana; never
    service:<x> or container:<x> (another container's network, maybe the host's).
Prints one line per problem; exit 0 = clean, 1 = problems, 2 = usage error.
Variables (${...}) are not interpolated, so an address must be literal.
"""
import sys

import yaml

HOST_NETWORK_ALLOWED = {"traefik", "node-exporter", "cadvisor", "alloy", "postgres", "postgres-exporter", "loki", "grafana"}
SOCKET_ALLOWED = {"cadvisor"}


class _Reset:
    pass


class _Override:
    def __init__(self, value):
        self.value = value


RESET = _Reset()


class _Loader(yaml.SafeLoader):
    pass


def _reset(loader, node):
    return RESET


def _override(loader, node):
    if isinstance(node, yaml.MappingNode):
        return _Override(loader.construct_mapping(node, deep=True))
    if isinstance(node, yaml.SequenceNode):
        return _Override(loader.construct_sequence(node, deep=True))
    return _Override(loader.construct_scalar(node))


_Loader.add_constructor("!reset", _reset)
_Loader.add_constructor("!override", _override)


def _merge(base, over):
    if isinstance(over, _Override):
        return over.value
    if isinstance(base, dict) and isinstance(over, dict):
        out = dict(base)
        for k, v in over.items():
            if v is RESET:
                out.pop(k, None)
            elif k in out:
                out[k] = _merge(out[k], v)
            else:
                out[k] = _plain(v)
        return out
    if isinstance(base, list) and isinstance(over, list):
        return base + [x for x in over if x not in base]
    return _plain(over)


def _plain(v):
    """Strip tags inside a value that has no base to merge into."""
    if isinstance(v, _Override):
        return v.value
    if isinstance(v, dict):
        return {k: _plain(x) for k, x in v.items() if x is not RESET}
    return v


def load(files):
    merged = {}
    for path in files:
        with open(path) as f:
            doc = yaml.load(f, Loader=_Loader) or {}
        merged = _merge(merged, doc)
    return merged.get("services") or {}


# Directories that contain the Docker socket (/var/run is usually a link to /run).
SOCKET_DIRS = {"/", "/var", "/var/run", "/run"}


def _is_socket(source):
    """The socket itself or a directory that contains it. The containerd socket
    counts too: with it a container controls the host just as with Docker's."""
    path = str(source).rstrip("/") or "/"
    return path.endswith(("docker.sock", "containerd.sock")) or path in SOCKET_DIRS


def _volume(v):
    """(source, read_only) of a short or long volume entry."""
    if isinstance(v, dict):
        return v.get("source", ""), bool(v.get("read_only"))
    parts = str(v).split(":")
    return parts[0], len(parts) > 2 and "ro" in parts[2].split(",")


def _port_loopback(p):
    # a long-form entry without published still gets a random port on 0.0.0.0
    if isinstance(p, dict):
        return str(p.get("host_ip", "")) == "127.0.0.1"
    return str(p).startswith("127.0.0.1:")


def check_service(name, svc):
    problems = []
    if not isinstance(svc, dict):
        return [f"{name}: not a mapping"]
    if [str(c).upper() for c in svc.get("cap_drop") or []] != ["ALL"]:
        problems.append(f"{name}: cap_drop must be [ALL], is {svc.get('cap_drop')}")
    if not any(str(o).replace("=", ":") in ("no-new-privileges:true", "no-new-privileges")
               for o in svc.get("security_opt") or []):
        problems.append(f"{name}: security_opt must contain no-new-privileges:true")
    if svc.get("privileged"):
        problems.append(f"{name}: privileged is not allowed")
    limits = ((svc.get("deploy") or {}).get("resources") or {}).get("limits") or {}
    if not svc.get("mem_limit") and not limits.get("memory"):
        problems.append(f"{name}: no memory limit (mem_limit or deploy.resources.limits.memory)")
    for v in svc.get("volumes") or []:
        source, read_only = _volume(v)
        if _is_socket(source) and not (name in SOCKET_ALLOWED and read_only):
            problems.append(f"{name}: Docker socket mount {source} (the socket or a directory holding it; "
                            f"only cadvisor, read-only)")
    for p in svc.get("ports") or []:
        if not _port_loopback(p):
            problems.append(f"{name}: port {p} is not published on 127.0.0.1")
    mode = str(svc.get("network_mode") or "")
    if mode == "host" and name not in HOST_NETWORK_ALLOWED:
        problems.append(f"{name}: network_mode host is only for {sorted(HOST_NETWORK_ALLOWED)}")
    if mode.startswith(("service:", "container:")):
        # shares another container's network stack, which may be the host's
        problems.append(f"{name}: network_mode {mode} is not allowed")
    return problems


def audit(files):
    problems = []
    for name, svc in sorted(load(files).items()):
        problems += check_service(name, svc)
    return problems


def main(argv=None):
    files = sys.argv[1:] if argv is None else argv
    if not files:
        print(__doc__.strip(), file=sys.stderr)
        return 2
    problems = audit(files)
    for p in problems:
        print(f"FAIL {p}")
    if not problems:
        print(f"OK {len(load(files))} services in {' + '.join(files)}")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
