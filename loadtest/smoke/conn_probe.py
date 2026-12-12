#!/usr/bin/env python3
"""Open and hold WebSocket connections, report which handshakes were accepted.

    conn_probe.py ws://HOST:PORT/game=N [ws://HOST:PORT2/game=M ...] [--hold S]

Opens N connections to the first URL, then M to the second, ... in that order
and keeps every accepted one open (no game message is sent) until all are
done, then waits --hold seconds and closes them. Prints one line per
connection: "<url> #<i> 101" or "<url> #<i> <status line or error>", then a
summary "<url> accepted=<a> refused=<r>" per URL. Exit 0 always (the caller
judges the counts); 2 = usage error. Used for the per-IP connection limit.
"""
import argparse
import os
import sys
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import protocol_smoke as ps  # noqa: E402


def target(value):
    url, sep, n = value.rpartition("=")
    if not sep or not n.isdigit() or not url.startswith("ws://"):
        raise argparse.ArgumentTypeError(f"expected ws://HOST:PORT/path=N, got {value!r}")
    return url, int(n)


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("targets", nargs="+", type=target)
    p.add_argument("--hold", type=float, default=0.0, help="seconds to keep the connections open at the end")
    a = p.parse_args(argv)
    held, summary = [], []
    try:
        for url, n in a.targets:
            accepted = 0
            for i in range(1, n + 1):
                try:
                    held.append(ps.WSConnection(url, timeout=5))
                    accepted += 1
                    print(f"{url} #{i} 101", flush=True)
                except (ps.SmokeFailure, OSError) as exc:
                    print(f"{url} #{i} {exc}", flush=True)
            summary.append(f"{url} accepted={accepted} refused={n - accepted}")
        time.sleep(a.hold)
    finally:
        for c in held:
            c.close(wait=0.5)
    print("\n".join(summary))
    return 0


if __name__ == "__main__":
    sys.exit(main())
