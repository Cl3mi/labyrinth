#!/usr/bin/env python3
"""Webhook sink for local tests: stands in for ntfy.sh behind Alertmanager.

Answers every POST with 200 and prints it as one JSON line on stdout:
{"path": ..., "body": <parsed JSON, or the text if it is not JSON>}. Tests read
the lines with `docker logs`. Bodies over 1 MiB are refused with 413.
"""
import argparse
import json
import sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

MAX_BODY = 1024 * 1024


class Handler(BaseHTTPRequestHandler):
    def do_POST(self):  # noqa: N802
        length = int(self.headers.get("Content-Length") or 0)
        if length > MAX_BODY:
            self.send_error(413)
            return
        raw = self.rfile.read(length).decode("utf-8", "replace")
        try:
            body = json.loads(raw)
        except ValueError:
            body = raw
        print(json.dumps({"path": self.path, "body": body}), flush=True)
        self.send_response(200)
        self.send_header("Content-Length", "0")
        self.end_headers()

    def log_message(self, *args):
        pass


def make_server(host, port):
    return ThreadingHTTPServer((host, port), Handler)


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--host", default="0.0.0.0")
    p.add_argument("--port", type=int, default=9000)
    a = p.parse_args(argv)
    make_server(a.host, a.port).serve_forever()


if __name__ == "__main__":
    sys.exit(main())
