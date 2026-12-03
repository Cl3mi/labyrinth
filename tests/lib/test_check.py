"""Self-test of tests/check.sh: an interrupted run still cleans up.

A fake level (CHECK_LEVELS_DIR) registers a teardown that writes a marker,
optionally fails one check, then blocks in a check until the whole process
group gets SIGINT (what Ctrl-C does) or SIGTERM.
"""
import os
import shutil
import signal
import subprocess
import tempfile
import time
import unittest

REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
CHECK = os.path.join(REPO, "tests", "check.sh")

LEVEL = """
fake_fail() { echo "planted failure" >&2; return 1; }
fake_block() { touch "$MARK_DIR/blocking"; sleep 30; }
fake_teardown() { touch "$MARK_DIR/teardown"; rm -rf "$MARK_DIR/secret-env"; }
level_unit() {
  mkdir -p "$MARK_DIR/secret-env"
  TEARDOWN+=(fake_teardown)
  [ "${FAKE_FAIL:-0}" = 1 ] && check fake-fail fake_fail
  check fake-block fake_block
}
"""


class Interrupt(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp, True)
        os.makedirs(os.path.join(self.tmp, "levels"))
        with open(os.path.join(self.tmp, "levels", "unit.sh"), "w") as f:
            f.write(LEVEL)
        self.run_id = "selftest-%d-%d" % (os.getpid(), time.monotonic_ns())
        self.out = os.path.join(REPO, "tests", "out", self.run_id)
        self.addCleanup(shutil.rmtree, self.out, True)

    def interrupt(self, sig, fail):
        self.tmpdir = os.path.join(self.tmp, "tmpdir")
        os.makedirs(self.tmpdir)
        # a CHECK_FILTER of the calling run (CI runs this file under one) would skip the fake checks
        env = {**{k: v for k, v in os.environ.items() if k != "CHECK_FILTER"}, "TMPDIR": self.tmpdir, "CHECK_LEVELS_DIR": os.path.join(self.tmp, "levels"),
               "MARK_DIR": self.tmp, "RUN_ID": self.run_id, "FAKE_FAIL": "1" if fail else "0"}
        proc = subprocess.Popen(["bash", CHECK, "unit", "--only"], env=env, start_new_session=True,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        try:
            end = time.monotonic() + 20
            while not os.path.exists(os.path.join(self.tmp, "blocking")):
                self.assertLess(time.monotonic(), end, "fake level never started")
                self.assertIsNone(proc.poll(), proc.stdout.read() if proc.poll() is not None else "")
                time.sleep(0.05)
            os.killpg(proc.pid, sig)
            out, _ = proc.communicate(timeout=20)
        finally:
            if proc.poll() is None:
                os.killpg(proc.pid, signal.SIGKILL)
        return proc.returncode, out

    def test_sigint_runs_teardown_without_collect(self):
        rc, out = self.interrupt(signal.SIGINT, fail=False)
        self.assertEqual(rc, 130, out)
        self.assertTrue(os.path.exists(os.path.join(self.tmp, "teardown")), out)
        self.assertFalse(os.path.exists(os.path.join(self.tmp, "secret-env")), out)
        self.assertFalse(os.path.exists(os.path.join(self.out, "collect")), out)
        # the interrupted check's output file is gone, its output is in check.log
        self.assertEqual(os.listdir(self.tmpdir), [])
        with open(os.path.join(self.out, "check.log")) as f:
            self.assertIn("=== INTERRUPTED fake-block", f.read())

    def test_sigint_after_a_failure_collects_then_tears_down(self):
        rc, out = self.interrupt(signal.SIGINT, fail=True)
        self.assertEqual(rc, 130, out)
        self.assertIn("FAIL fake-fail", out)
        self.assertTrue(os.path.isdir(os.path.join(self.out, "collect")), out)
        self.assertTrue(os.path.exists(os.path.join(self.tmp, "teardown")), out)

    def test_sigterm_runs_teardown(self):
        rc, out = self.interrupt(signal.SIGTERM, fail=False)
        self.assertEqual(rc, 143, out)
        self.assertTrue(os.path.exists(os.path.join(self.tmp, "teardown")), out)


class Filter(unittest.TestCase):
    def test_check_filter_runs_only_matching_checks(self):
        tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, tmp, True)
        os.makedirs(os.path.join(tmp, "levels"))
        with open(os.path.join(tmp, "levels", "unit.sh"), "w") as f:
            f.write("ok_fn() { true; }\nbad_fn() { return 1; }\n"
                    "level_unit() { check python-a ok_fn; check other-b bad_fn; check python-c ok_fn; }\n")
        run_id = "selftest-filter-%d-%d" % (os.getpid(), time.monotonic_ns())
        self.addCleanup(shutil.rmtree, os.path.join(REPO, "tests", "out", run_id), True)
        env = {**os.environ, "CHECK_LEVELS_DIR": os.path.join(tmp, "levels"), "RUN_ID": run_id,
               "CHECK_FILTER": "^python-"}
        r = subprocess.run(["bash", CHECK, "unit", "--only"], env=env, capture_output=True, text=True, timeout=30)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("PASS python-a", r.stdout)
        self.assertIn("PASS python-c", r.stdout)
        self.assertNotIn("other-b", r.stdout)


if __name__ == "__main__":
    unittest.main()
