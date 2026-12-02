"""Static checks of deploy/ops: image pins, the ops configuration checker, the
compose security audit."""
import os
import re
import subprocess
import sys
import unittest

import yaml

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(HERE, "..", "..")
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(ROOT, "tests", "security"))
import check_ops_config  # noqa: E402
import compose_audit  # noqa: E402

with open(os.path.join(HERE, "compose.yml")) as f:
    COMPOSE = yaml.safe_load(f)


def tools_pin(var):
    with open(os.path.join(ROOT, "tests", "lib", "tools.sh")) as f:
        return re.search(rf"^{var}='([^']+)'", f.read(), re.M).group(1)


def good_cfg():
    """The services as `docker compose config` would print them, interpolated."""
    s = yaml.safe_load(yaml.safe_dump(COMPOSE["services"]))
    s["grafana"]["environment"]["GF_SECURITY_ADMIN_USER"] = "ops-admin"
    for v in s["alertmanager"]["volumes"]:
        if isinstance(v, dict) and "${" in str(v.get("source")):
            v["source"] = "/srv/data/alertmanager-secret/webhook_url"
    return {"services": s}


class Pins(unittest.TestCase):
    def test_every_image_pinned_by_tag_and_digest(self):
        for name, svc in COMPOSE["services"].items():
            self.assertRegex(svc["image"], r"^[^@]+:[^@]+@sha256:[0-9a-f]{64}$", name)

    def test_promtool_and_amtool_are_the_deployed_versions(self):
        self.assertEqual(COMPOSE["services"]["prometheus"]["image"], tools_pin("PROMETHEUS_IMAGE"))
        self.assertEqual(COMPOSE["services"]["alertmanager"]["image"], tools_pin("ALERTMANAGER_IMAGE"))

    def test_loki_is_the_pin_of_the_redaction_test(self):
        self.assertEqual(COMPOSE["services"]["loki"]["image"], tools_pin("LOKI_IMAGE"))


class OpsConfig(unittest.TestCase):
    def test_repo_config_is_clean(self):
        self.assertEqual(check_ops_config.problems(good_cfg()), [])

    def test_detects_anonymous_grafana_and_admin_user(self):
        cfg = good_cfg()
        cfg["services"]["grafana"]["environment"]["GF_AUTH_ANONYMOUS_ENABLED"] = "true"
        cfg["services"]["grafana"]["environment"]["GF_SECURITY_ADMIN_USER"] = "admin"
        self.assertEqual(len(check_ops_config.problems(cfg)), 2)

    def test_detects_the_topic_in_the_alertmanager_environment(self):
        cfg = good_cfg()
        cfg["services"]["alertmanager"]["environment"] = {"URL": "https://ntfy.sh/secret"}
        self.assertEqual(len(check_ops_config.problems(cfg)), 1)

    def test_detects_missing_retention(self):
        cfg = good_cfg()
        cfg["services"]["prometheus"]["command"].remove("--storage.tsdb.retention.size=6GB")
        self.assertEqual(len(check_ops_config.problems(cfg)), 1)

    def test_compose_audit_clean(self):
        self.assertEqual(compose_audit.audit([os.path.join(HERE, "compose.yml")]), [])

    def test_only_loopback_ports_and_host_network_only_for_loki_and_grafana(self):
        hosts = sorted(n for n, s in COMPOSE["services"].items() if s.get("network_mode") == "host")
        self.assertEqual(hosts, ["grafana", "loki"])
        for name, svc in COMPOSE["services"].items():
            for p in svc.get("ports", []):
                self.assertTrue(str(p).startswith("127.0.0.1:"), f"{name}: {p}")



class AlertmanagerRouting(unittest.TestCase):
    """amtool check-config (level unit) checks the syntax; this the timings."""

    with open(os.path.join(HERE, "alertmanager", "alertmanager.yml")) as f:
        CFG = yaml.safe_load(f)

    def test_critical_alerts_go_out_after_5s_to_the_same_receiver(self):
        route = self.CFG["route"]
        crit = [r for r in route.get("routes", []) if r.get("matchers") == ['severity = "critical"']]
        self.assertEqual(len(crit), 1, route.get("routes"))
        self.assertEqual(crit[0]["group_wait"], "5s")
        # inherits receiver, grouping, group_interval and repeat_interval
        self.assertEqual(set(crit[0]), {"matchers", "group_wait"})

    def test_default_timings_unchanged(self):
        route = self.CFG["route"]
        self.assertEqual((route["receiver"], route["group_wait"], route["group_interval"], route["repeat_interval"]),
                         ("ntfy", "30s", "5m", "4h"))
        self.assertEqual(route["group_by"], ["alertname", "env", "instance"])

if __name__ == "__main__":
    unittest.main()
