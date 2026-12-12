"""remote_setup (tests/levels/remote.sh) checks an instance that runs.

The autoscaler decides which instances run; game-1 may be stopped while others
serve (12.12., after a reboot of app-prod: game-2 and game-8 ran, the verify of
prod failed on game-1). remote_setup takes the first instance whose game port
answers the WebSocket handshake with 101. A fake env file points at local ports:
nothing listens on the first, a stub answers 101 on the second.
"""
import json
import os
import shutil
import socket
import subprocess
import tempfile
import threading
import unittest

REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def free_port_pair():
    """(base, base + 1) with base unused and base + 1 bound by the returned socket."""
    for _ in range(50):
        s = socket.socket()
        s.bind(("127.0.0.1", 0))
        port = s.getsockname()[1]
        probe = socket.socket()
        try:
            probe.bind(("127.0.0.1", port - 1))
        except OSError:
            s.close()
            continue
        finally:
            probe.close()
        return port - 1, s
    raise RuntimeError("no free port pair")


def serve_101(sock):
    sock.listen()

    def loop():
        while True:
            try:
                conn, _ = sock.accept()
            except OSError:
                return
            with conn:
                conn.recv(4096)
                conn.sendall(b"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\r\n")

    threading.Thread(target=loop, daemon=True).start()


class RemoteSetup(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp, True)

    def setup_with(self, base, count):
        with open(os.path.join(self.tmp, "staging.json"), "w") as f:
            json.dump({"internal_ip": "127.0.0.1", "public_ip": "127.0.0.1", "base_port": base,
                       "instance_count": count, "name_prefix": "Team02 Staging",
                       "management_api_url": "http://127.0.0.1:9"}, f)
        script = ('REPO_ROOT="$1"; REMOTE_ENV=staging; REMOTE_PUBLIC=0; '
                  'source "$1/tests/levels/remote.sh"; remote_setup >/dev/null; echo "$R_N $R_PORT"')
        r = subprocess.run(["bash", "-c", script, "bash", REPO], capture_output=True, text=True, timeout=60,
                           env={**os.environ, "DEPLOY_ENVS_DIR": self.tmp})
        self.assertEqual(r.returncode, 0, r.stderr)
        return r.stdout.split()

    def test_takes_the_first_instance_that_answers(self):
        base, sock = free_port_pair()
        self.addCleanup(sock.close)
        serve_101(sock)
        self.assertEqual(self.setup_with(base, 2), ["2", str(base + 1)])

    def test_none_answers_keeps_instance_1(self):
        base, sock = free_port_pair()
        sock.close()
        # the probe of instance 1 then fails visibly instead of being skipped
        self.assertEqual(self.setup_with(base, 2), ["1", str(base)])


if __name__ == "__main__":
    unittest.main()
