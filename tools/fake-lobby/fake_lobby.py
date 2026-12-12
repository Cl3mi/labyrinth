#!/usr/bin/env python3
"""Fake game lobby (management server) for local and CI tests.

Implements the same paths, field names and status codes as the management API
the game server talks to (GET/POST /servers, PUT/DELETE /servers/{id}), using
only the standard library. Entries live in memory and expire after --ttl
seconds without a PUT.
"""
import argparse
import json
import threading
import time
import uuid
from datetime import datetime, timezone
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

STATUSES = ("LOBBY", "IN_GAME", "FINISHED")


def now_iso():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


class Lobby(ThreadingHTTPServer):
    daemon_threads = True

    def __init__(self, addr, ttl, allow_inject, hang):
        super().__init__(addr, Handler)
        self.ttl = ttl
        self.allow_inject = allow_inject
        self.hang = hang
        self.lock = threading.Lock()
        self.entries = {}   # id -> [entry dict, monotonic time of last heartbeat or None]
        self.order = []     # insertion order of ids / injected keys
        self.stopping = threading.Event()

    def expire(self):
        """Drop expired entries; caller holds the lock."""
        cutoff = time.monotonic() - self.ttl
        for key in [k for k, (_, seen) in self.entries.items()
                    if seen is not None and seen < cutoff]:
            del self.entries[key]


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, fmt, *args):
        pass

    def handle(self):
        if self.server.hang:
            # Accept the connection and never answer.
            self.server.stopping.wait()
            return
        super().handle()

    def send_json(self, status, body=None):
        raw = b"" if body is None else json.dumps(body).encode()
        self.send_response(status)
        if body is not None:
            self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(raw)))
        self.end_headers()
        if status != 204:
            self.wfile.write(raw)

    def error(self, status, message):
        self.send_json(status, {"message": message, "code": status, "timestamp": now_iso()})

    def read_json(self):
        length = int(self.headers.get("Content-Length") or 0)
        try:
            return json.loads(self.rfile.read(length) or b"null")
        except ValueError:
            return None

    def server_id(self):
        parts = self.path.split("?")[0].strip("/").split("/")
        return parts[1] if len(parts) == 2 and parts[0] == "servers" else None

    def do_GET(self):
        if self.path.split("?")[0].rstrip("/") != "/servers":
            return self.error(404, "Not found")
        with self.server.lock:
            self.server.expire()
            self.send_json(200, [self.server.entries[k][0] for k in self.server.entries])

    def do_POST(self):
        path = self.path.split("?")[0].rstrip("/")
        body = self.read_json()
        if path == "/_inject":
            if not self.server.allow_inject:
                return self.error(404, "Not found")
            if not isinstance(body, list):
                return self.error(400, "Expected a list of entries")
            with self.server.lock:
                for i, entry in enumerate(body):
                    self.server.entries["_inject-%s-%d" % (uuid.uuid4(), i)] = [entry, None]
            return self.send_json(201, body)
        if path != "/servers":
            return self.error(404, "Not found")
        if (not isinstance(body, dict) or not isinstance(body.get("name"), str)
                or not isinstance(body.get("uri"), str)
                or not isinstance(body.get("maxPlayers"), int)):
            return self.error(400, "name, uri and maxPlayers are required")
        entry = {"id": str(uuid.uuid4()), "name": body["name"], "uri": body["uri"],
                 "maxPlayers": body["maxPlayers"], "currentPlayerCount": 0,
                 "status": "LOBBY", "lastSeen": now_iso()}
        with self.server.lock:
            self.server.entries[entry["id"]] = [entry, time.monotonic()]
        self.send_json(201, entry)

    def do_PUT(self):
        sid = self.server_id()
        if sid is None:
            return self.error(404, "Not found")
        body = self.read_json()
        if (not isinstance(body, dict) or body.get("status") not in STATUSES
                or not isinstance(body.get("currentPlayerCount"), int)):
            return self.error(400, "currentPlayerCount and a valid status are required")
        with self.server.lock:
            self.server.expire()
            slot = self.server.entries.get(sid)
            if slot is None or slot[1] is None:
                return self.error(404, "Server not found")
            slot[0]["currentPlayerCount"] = body["currentPlayerCount"]
            slot[0]["status"] = body["status"]
            slot[0]["lastSeen"] = now_iso()
            slot[1] = time.monotonic()
            entry = dict(slot[0])
        self.send_json(200, entry)

    def do_DELETE(self):
        sid = self.server_id()
        if sid is None:
            return self.error(404, "Not found")
        with self.server.lock:
            self.server.expire()
            slot = self.server.entries.get(sid)
            if slot is None or slot[1] is None:
                return self.error(404, "Server not found")
            del self.server.entries[sid]
        self.send_json(204)


def start(host="127.0.0.1", port=0, ttl=10, allow_inject=False, hang=False):
    """Start a lobby in a background thread and return the server object."""
    server = Lobby((host, port), ttl, allow_inject, hang)
    threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.02}, daemon=True).start()
    return server


def stop(server):
    server.stopping.set()
    server.shutdown()
    server.server_close()


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--host", default="127.0.0.1")
    p.add_argument("--port", type=int, default=8080)
    p.add_argument("--ttl", type=float, default=10, help="seconds without PUT before an entry expires")
    p.add_argument("--allow-inject", action="store_true", help="enable POST /_inject")
    p.add_argument("--hang", action="store_true", help="accept connections, never answer")
    a = p.parse_args()
    server = Lobby((a.host, a.port), a.ttl, a.allow_inject, a.hang)
    print("fake lobby on %s:%d (ttl %gs)" % (a.host, server.server_address[1], a.ttl), flush=True)
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass


if __name__ == "__main__":
    main()
