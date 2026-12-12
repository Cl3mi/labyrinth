#!/usr/bin/env python3
"""Idle-connection check for a game server or a proxy in front of it (F-09).

    idle_client.py --url ws://HOST:PORT/game [--game] [--seconds 300]
                   [--name-prefix P]

Two players join the lobby (with --game the first one starts a 7x7 game), then
neither sends anything for --seconds; pings are answered, everything else is
only read. Afterwards each connection has to prove it still works end to end:
in the lobby a third player joins and both idle players must see it in
LOBBY_STATE; in a game each idle player sends a push and must get an answer
(a state or ACTION_ERROR, it does not matter which).

Prints one line per player (closed or not, when, frames received) and exits 0
only if no connection was closed. Uses the WebSocket client of
protocol_smoke.py.
"""

import argparse
import os
import sys
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import protocol_smoke as ps  # noqa: E402


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--url", required=True)
    p.add_argument("--game", action="store_true", help="idle inside a running game instead of the lobby")
    p.add_argument("--seconds", type=float, default=300.0, help="idle time (default 300)")
    p.add_argument("--name-prefix", default="idle-" + time.strftime("%Y%m%dT%H%M%SZ", time.gmtime()))
    a = p.parse_args(argv)

    log = ps.FrameLog()
    session = ps.Session(a.url, time.monotonic() + a.seconds + 120, log)
    names = ps.player_names(a.name_prefix, 2)
    try:
        players = ps.join_all(session, names)
        if a.game:
            session.send(players[0], ps.start_game_msg(2))
            for pl in players:
                session.wait_for(pl, ps.is_type("GAME_STARTED"), "GAME_STARTED")
        start = time.monotonic()
        print(f"idle {'game' if a.game else 'lobby'} start (UTC {time.strftime('%H:%M:%S', time.gmtime())})", flush=True)
        closed_at = {}
        received = {pl.name: 0 for pl in players}
        while time.monotonic() - start < a.seconds:
            before = {pl.name: len(pl.inbox) for pl in players}
            session.pump(1.0)
            for pl in players:
                received[pl.name] += len(pl.inbox) - before[pl.name]
                pl.cursor = len(pl.inbox)
                if pl.conn.closed and pl.name not in closed_at:
                    closed_at[pl.name] = time.monotonic() - start
                    print(f"{pl.name}: closed after {closed_at[pl.name]:.1f}s idle", flush=True)
            if len(closed_at) == len(players):
                break
        idle = time.monotonic() - start
        # round trip on every connection that is still open
        alive = [pl for pl in players if not pl.conn.closed]
        if alive and not a.game:
            third = f"{a.name_prefix}-3"
            session.join(third, 3)
            for pl in alive:
                session.wait_for(pl, ps.lobby_with(names + [third]), f"LOBBY_STATE with {third}")
        elif alive:
            for pl in alive:
                session.skip_pending(pl)
                session.send(pl, ps.push_tile_msg(1, "DOWN"))
                session.wait_for(pl, lambda m: True, "any answer to a push")
        for pl in players:
            state = f"closed after {closed_at[pl.name]:.1f}s" if pl.name in closed_at else "open, round trip ok"
            print(f"{pl.name}: {state}; frames received while idle: {received[pl.name]}")
        ok = not closed_at
        print(f"{'OK' if ok else 'FAIL'} idle {'game' if a.game else 'lobby'} {idle:.0f}s, "
              f"{len(players) - len(closed_at)}/{len(players)} connections open")
        return 0 if ok else 1
    except (ps.SmokeFailure, OSError) as exc:
        print(f"FAIL {type(exc).__name__}: {exc}")
        print("last frames:\n" + log.tail())
        return 1
    finally:
        session.close_all()


if __name__ == "__main__":
    sys.exit(main())
