#!/usr/bin/env python3
"""Fixture lines for test_redaction.sh, taken from the server code.

    fixtures.py <repo root> <name>   -> one JSON object per line: level, msg, where, raw

Every way the code reaches a player name under Labyrinth.Server/src/main is looked
at: getUsername(), the record accessor username() and a plain `username` variable
(parameters and locals that carry the name). A use inside
  - log.<level>(...), gameLogger.log/error(...) or beginTurn(...) (which ends in
    gameLogger.log) becomes a log line;
  - throw new X(...) becomes the exception header line "<class>: <message>" (raw:
    true, no logback prefix; the stack trace header is kept by the frame drop) and,
    in persistence/, the line GameRestorer logs with that message.
The name is filled in for the use and "7" for every other argument; string
concatenation and statements over several lines are handled. A use that is none of
these must be in username_allowlist.txt, otherwise the script exits 1, naming it.
"""
import json
import os
import re
import sys

root, name = sys.argv[1:3]
here = os.path.dirname(os.path.abspath(__file__))
src = os.path.join(root, "Labyrinth.Server/src/main")


def scan(text):
    """outside[i]: False inside a string/char literal or a comment."""
    out = [True] * len(text)
    i, n = 0, len(text)
    while i < n:
        c = text[i]
        if text.startswith("//", i):
            j = text.find("\n", i)
            j = n if j < 0 else j
        elif text.startswith("/*", i):
            j = text.find("*/", i)
            j = n if j < 0 else j + 2
        elif c in "\"'":
            j = i + 1
            while j < n and text[j] != c:
                j += 2 if text[j] == "\\" else 1
            j += 1
        else:
            i += 1
            continue
        for k in range(i, min(j, n)):
            out[k] = False
        i = j
    return out


def blank_comments(text, outside, a, b):
    """text[a:b+1] with comments replaced by spaces; string literals stay."""
    out = []
    i = a
    while i <= b:
        if text.startswith("//", i) and outside[i]:
            j = text.find("\n", i)
            j = len(text) if j < 0 else j
        elif text.startswith("/*", i) and outside[i]:
            j = text.find("*/", i)
            j = len(text) if j < 0 else j + 2
        else:
            out.append(text[i])
            i += 1
            continue
        j = min(j, b + 1)
        out.append(" " * (j - i))
        i = j
    return "".join(out)


def split_top(s, sep):
    parts, depth, cur, q, i = [], 0, "", None, 0
    while i < len(s):
        c = s[i]
        if q:
            cur += c
            if c == "\\":
                i += 1
                cur += s[i]
            elif c == q:
                q = None
        elif c in "\"'":
            q = c
            cur += c
        elif c in "([{":
            depth += 1
            cur += c
        elif c in ")]}":
            depth -= 1
            cur += c
        elif c == sep and depth == 0:
            parts.append(cur.strip())
            cur = ""
        else:
            cur += c
        i += 1
    parts.append(cur.strip())
    return parts


def call_args(stmt, open_idx):
    """Arguments of the call whose '(' is at open_idx, or None if unbalanced."""
    depth, q, i = 0, None, open_idx
    while i < len(stmt):
        c = stmt[i]
        if q:
            if c == "\\":
                i += 1
            elif c == q:
                q = None
        elif c in "\"'":
            q = c
        elif c == "(":
            depth += 1
        elif c == ")":
            depth -= 1
            if depth == 0:
                return split_top(stmt[open_idx + 1:i], ",")
        i += 1
    return None


def evaluate(expr):
    """A string concatenation: literals as they are, getUsername() as the name, the rest 7."""
    res = ""
    for part in split_top(expr, "+"):
        if NAME_USE.search(part) and not (part.startswith('"') and part.endswith('"')):
            res += name
        elif len(part) >= 2 and part[0] == '"' and part[-1] == '"' and '"' not in part[1:-1].replace('\\"', ""):
            res += part[1:-1].replace('\\"', '"')
        else:
            res += "7"
    return res


# getUsername(), username() and a plain `username` (not a member of something else)
NAME_USE = re.compile(r"getUsername\(\)|\busername\(\)|(?<![\w.])username\b(?!\s*\()")

CALLS = [
    (re.compile(r"\bthrow\s+new\s+(\w+)\("), "throw"),
    (re.compile(r"\blog\.(trace|debug|info|warn|error)\("), "log"),
    (re.compile(r"\bgameLogger\.(log|error)\("), "gl"),
    (re.compile(r"\bbeginTurn\("), "turn"),
]


def classify(stmt, idx):
    """(level, message) for the logging call that holds the use at idx, else None."""
    for rx, kind in CALLS:
        for m in rx.finditer(stmt):
            args = call_args(stmt, m.end() - 1)
            if args is None:
                continue
            end = stmt.find(")", m.end())
            if not (m.end() <= idx):
                continue
            if not NAME_USE.search(",".join(args)):
                continue
            if kind == "log":
                fmt, params = evaluate(args[0]), args[1:]
                parts = fmt.split("{}")
                msg = parts[0]
                for i, tail in enumerate(parts[1:]):
                    a = params[i] if i < len(params) else ""
                    msg += (name if NAME_USE.search(a) else "7") + tail
                return m.group(1).upper(), msg
            if kind == "gl":
                typ = args[0].split(".")[-1]
                return ("ERROR" if m.group(1) == "error" else "INFO"), f"[{typ}] {evaluate(args[1])}"
            if kind == "turn":
                return "INFO", f"[NEXT_TURN] {evaluate(args[1])}"
            return "THROW", f"{m.group(1)}: {evaluate(args[0])}"
    return None


allow = []
for line in open(os.path.join(here, "username_allowlist.txt")):
    if line.strip() and not line.startswith("#"):
        path, rx, _why = [x.strip() for x in line.split(" | ", 2)]
        allow.append((path, re.compile(rx)))

fixtures, bad, seen = [], [], set()
for dirpath, _, files in sorted(os.walk(src)):
    for f in sorted(files):
        if not f.endswith(".java"):
            continue
        path = os.path.join(dirpath, f)
        text = open(path, encoding="utf-8").read()
        outside = scan(text)
        for m in NAME_USE.finditer(text):
            if not outside[m.start()]:
                continue  # in a comment or literal
            a = m.start()
            while a > 0 and not (text[a - 1] in ";{}" and outside[a - 1]):
                a -= 1
            b = m.end()
            while b < len(text) and not (text[b] in ";{" and outside[b]):
                b += 1
            if (path, a) in seen:
                continue
            seen.add((path, a))
            # comments blanked (same length, so indexes stay valid)
            stmt = blank_comments(text, outside, a, b)
            where = f"{os.path.relpath(path, src)}:{text.count(chr(10), 0, m.start()) + 1}"
            hit = classify(stmt, m.start() - a)
            if hit and hit[0] == "THROW":
                # the header line of the stack trace, and what GameRestorer logs around it
                fixtures.append({"level": "ERROR", "msg": "java.lang." + hit[1], "where": where, "raw": True})
                if "/persistence/" in path:
                    msg = hit[1].split(": ", 1)[1]
                    fixtures.append({"level": "ERROR", "where": where, "raw": False,
                                     "msg": f"Could not restore game 6f1c2a3e-8d47-4b19-a0c5-3e92d71b8f64, marking it aborted: {msg}"})
            elif hit:
                fixtures.append({"level": hit[0], "msg": hit[1], "where": where, "raw": False})
            elif not any(path.endswith(p) and rx.search(stmt) for p, rx in allow):
                bad.append(f"{where}: {' '.join(stmt.split())[:140]}")
if bad:
    print("name use (getUsername(), username(), username) that is neither a fixture nor in username_allowlist.txt:", file=sys.stderr)
    for b in bad:
        print("  " + b, file=sys.stderr)
    sys.exit(1)
for fx in fixtures:
    print(json.dumps(fx, ensure_ascii=False))
