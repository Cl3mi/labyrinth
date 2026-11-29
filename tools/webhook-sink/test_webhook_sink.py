import contextlib
import io
import json
import os
import sys
import threading
import unittest
import urllib.request

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import webhook_sink  # noqa: E402


class Sink(unittest.TestCase):
    def test_post_is_printed_as_one_json_line(self):
        server = webhook_sink.make_server("127.0.0.1", 0)
        threading.Thread(target=server.serve_forever, daemon=True).start()
        out = io.StringIO()
        try:
            with contextlib.redirect_stdout(out):
                req = urllib.request.Request(f"http://127.0.0.1:{server.server_address[1]}/alertmanager",
                                             data=json.dumps({"status": "firing"}).encode(), method="POST")
                with urllib.request.urlopen(req, timeout=5) as r:
                    self.assertEqual(r.status, 200)
        finally:
            server.shutdown()
            server.server_close()
        self.assertEqual(json.loads(out.getvalue()), {"path": "/alertmanager", "body": {"status": "firing"}})


if __name__ == "__main__":
    unittest.main()
