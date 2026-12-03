#!/usr/bin/env python3
"""Clients for the fault scripts, on the WebSocket client of protocol_smoke.py.

    fault_clients.py flood --url ws://HOST:PORT/game --rate 1000 --seconds 300
        One connection (no CONNECT) sends --rate invalid JSON frames per second
        for --seconds and reads every answer (the server answers each with
        ACTION_ERROR). Prints the achieved rates. Exit 0 if the connection
        stayed open to the end.

    fault_clients.py idle-turn --url ws://HOST:PORT/game --ready-file F --go-file G
                     [--wait 180] [--name-prefix P]
        Two players join, the first starts the game; then F is touched and the
        script waits for G (the test changes the lobby in between). Player 2
        closes its socket (the server hands it to its AI and, 30 s later, its
        cleanup removes the registration); player 1 stays connected and never
        acts. Measured: the seconds from the start of player 1's turn until the
        server passes the turn on (its 120 s turn timer), within --wait seconds.
        Prints "TURN_PASSED after=<s>" or "TURN_NOT_PASSED within=<s>", the
        close time as "CLOSED p2 at=<epoch>". Exit 0 if the turn passed.
"""
import argparse
import json
import os
import sys
import time

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "loadtest", "smoke"))
import protocol_smoke as ps  # noqa: E402

TURN_SECONDS = 120  # StartGameCommandHandler: fixed turn time


def flood(a):
    conn = ps.WSConnection(a.url, timeout=10)
    payload = '{"type": not json'
    sent = answered = 0
    start = time.monotonic()
    end = start + a.seconds
    next_report = start + 30
    interval = 1.0 / a.rate
    due = start
    while time.monotonic() < end and not conn.closed:
        now = time.monotonic()
        # send what is due (catch up in bursts of at most 100), then read
        burst = 0
        while due <= now and burst < 100:
            conn.send_text(payload)
            sent += 1
            burst += 1
            due += interval
        answered += sum(1 for m in conn.read_available(0) if '"ACTION_ERROR"' in m)
        if now >= next_report:
            el = now - start
            print(f"flood {el:5.0f}s sent={sent} ({sent / el:.0f}/s) answered={answered} ({answered / el:.0f}/s)",
                  flush=True)
            next_report += 30
        wait = due - time.monotonic()
        if wait > 0:
            time.sleep(min(0.005, wait))
    el = time.monotonic() - start
    closed = conn.closed
    drain_end = time.monotonic() + 5
    while time.monotonic() < drain_end and not conn.closed:
        answered += sum(1 for m in conn.read_available(0.2) if '"ACTION_ERROR"' in m)
    conn.close(wait=1)
    print(f"FLOOD seconds={el:.0f} sent={sent} rate_sent={sent / el:.0f}/s answered={answered} "
          f"rate_answered={answered / el:.0f}/s closed_early={'yes' if closed else 'no'}", flush=True)
    return 1 if closed else 0


def idle_turn(a):
    log = ps.FrameLog()
    session = ps.Session(a.url, time.monotonic() + a.wait + 120, log)
    names = ps.player_names(a.name_prefix, 2)
    p1, p2 = ps.join_all(session, names)
    session.send(p1, ps.start_game_msg(2))
    state = session.wait_for(p1, ps.is_type("GAME_STARTED"), "GAME_STARTED")
    started_at = time.time()
    session.wait_for(p2, ps.is_type("GAME_STARTED"), "GAME_STARTED")
    ps.touch(a.ready_file)
    while not os.path.exists(a.go_file):
        if session.remaining() <= 0:
            raise ps.SmokeFailure(f"expected the go file {a.go_file} before the deadline")
        session.pump(0.2)
    p2.conn.close()
    print(f"CLOSED {p2.name} at={time.time():.3f}", flush=True)
    # the latest state tells whose turn it is
    p1.cursor = 0
    for msg in p1.inbox:
        if msg.get("type") in ("GAME_STARTED", "GAME_STATE_UPDATE"):
            state = msg
    p1.cursor = len(p1.inbox)
    # the turn timer runs from the moment the turn began, not from the close
    turn_started = None
    if ps.turn_of(state)[0] == p1.player_id:
        turn_started = started_at if state.get("type") == "GAME_STARTED" else time.time()
        print(f"TURN_START {p1.name} at={turn_started:.3f}", flush=True)
    end = time.monotonic() + a.wait
    while time.monotonic() < end:
        session.pump(0.5)
        while p1.cursor < len(p1.inbox):
            msg = p1.inbox[p1.cursor]
            p1.cursor += 1
            if msg.get("type") not in ("GAME_STATE_UPDATE", "GAME_STARTED"):
                continue
            current = ps.turn_of(msg)[0]
            if current == p1.player_id and turn_started is None:
                turn_started = time.time()
                print(f"TURN_START {p1.name} at={turn_started:.3f}", flush=True)
            elif current != p1.player_id and turn_started is not None:
                after = time.time() - turn_started
                print(f"TURN_PASSED after={after:.1f}s delay={after - TURN_SECONDS:+.1f}s "
                      f"(turn time {TURN_SECONDS} s)", flush=True)
                session.close_all()
                return 0
        if p1.conn.closed:
            raise ps.SmokeFailure(f"{p1.name}: the server closed the connection")
    waited = time.time() - turn_started if turn_started else a.wait
    print(f"TURN_NOT_PASSED within={waited:.0f}s (turn time {TURN_SECONDS} s)", flush=True)
    session.close_all()
    return 1


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = p.add_subparsers(dest="cmd", required=True)
    f = sub.add_parser("flood")
    f.add_argument("--url", required=True)
    f.add_argument("--rate", type=float, default=1000)
    f.add_argument("--seconds", type=float, default=300)
    i = sub.add_parser("idle-turn")
    i.add_argument("--url", required=True)
    i.add_argument("--ready-file", required=True)
    i.add_argument("--go-file", required=True)
    i.add_argument("--wait", type=float, default=180)
    i.add_argument("--name-prefix", default="idle-" + time.strftime("%Y%m%dT%H%M%SZ", time.gmtime()))
    a = p.parse_args(argv)
    try:
        return flood(a) if a.cmd == "flood" else idle_turn(a)
    except (ps.SmokeFailure, OSError, KeyError, ValueError) as e:
        print(f"FAIL {type(e).__name__}: {e}", flush=True)
        return 1


if __name__ == "__main__":
    sys.exit(main())
