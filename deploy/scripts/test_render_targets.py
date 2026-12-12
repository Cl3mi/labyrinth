import json
import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import render_targets as rt  # noqa: E402


def render(*envs, ops_ip=rt.OPS_IP):
    """Targets of these envs as if each were live (the shape of a deployed env)."""
    return rt.render_targets({e: {**rt.load_values(e), "live": True} for e in envs}, ops_ip)


def render_committed(*envs, ops_ip=rt.OPS_IP):
    """Targets from the committed env files, "live" as committed."""
    return rt.render_targets({e: rt.load_values(e) for e in envs}, ops_ip)


def addresses(groups):
    return sorted(t for g in groups for t in g["targets"])


def by_target(groups):
    return {t: g["labels"] for g in groups for t in g["targets"]}


class Probes(unittest.TestCase):
    def test_prod_has_10_probe_targets(self):
        probes = render("prod")["probes"]
        self.assertEqual(len(addresses(probes)), 10)
        self.assertEqual(addresses(probes), sorted(f"10.1.2.20:{p}" for p in range(9082, 9092)))

    def test_staging_has_1_probe_target(self):
        self.assertEqual(render("staging")["probes"],
                         [{"targets": ["10.1.2.30:9182"], "labels": {"env": "staging", "instance": "staging-1"}}])

    def test_probe_labels_env_and_instance(self):
        labels = by_target(render("prod")["probes"])
        self.assertEqual(labels["10.1.2.20:9082"], {"env": "prod", "instance": "prod-1"})
        self.assertEqual(labels["10.1.2.20:9091"], {"env": "prod", "instance": "prod-10"})

    def test_prod_and_staging_together(self):
        self.assertEqual(len(addresses(render("prod", "staging")["probes"])), 11)

    def test_local_probes_go_to_traefik_on_the_stack_network(self):
        self.assertEqual(addresses(render("local", ops_ip=None)["probes"]), ["traefik:9082", "traefik:9083"])


class Live(unittest.TestCase):
    """An environment that is not live yet has no target: nothing pages for it."""

    def test_every_env_file_says_whether_it_is_live(self):
        for env in ("local", "staging", "prod"):
            self.assertIn(rt.load_values(env).get("live"), (True, False), env)

    def test_committed_prod_is_live(self):
        # prod went live on 12.12. (Task 18); flipping it back stops its deploys
        # and its monitoring, which must be a deliberate change of this test too
        self.assertIs(rt.load_values("prod")["live"], True)

    def test_prod_not_live_has_no_target(self):
        t = rt.render_targets({"prod": {**rt.load_values("prod"), "live": False}}, rt.OPS_IP)
        for job, groups in t.items():
            with self.subTest(job=job):
                self.assertEqual([g for g in groups if g["labels"].get("env") == "prod"], [])
        # only the ops VM's own exporters
        self.assertEqual(by_target(t["node"]), {"10.1.2.10:9100": {"env": "ops", "vm": "ops"}})
        self.assertEqual(t["probes"], [])

    def test_committed_staging_and_prod(self):
        t = render_committed("prod", "staging")
        self.assertEqual(addresses(t["probes"]),
                         sorted([f"10.1.2.20:{p}" for p in range(9082, 9092)] + ["10.1.2.30:9182"]))
        self.assertEqual(sorted({g["labels"]["env"] for gs in t.values() for g in gs}), ["ops", "prod", "staging"])

    def test_live_flag_turns_targets_on(self):
        off = rt.render_targets({"prod": {**rt.load_values("prod"), "live": False}}, None)
        on = rt.render_targets({"prod": {**rt.load_values("prod"), "live": True}}, None)
        self.assertEqual(sum(len(g) for g in off.values()), 0)
        self.assertEqual(len(on["probes"]), 10)

    def test_missing_live_flag_is_an_error(self):
        v = rt.load_values("staging")
        del v["live"]
        with self.assertRaises(KeyError):
            rt.render_targets({"staging": v}, None)


class EnvFiles(unittest.TestCase):
    def test_instance_prefix_is_the_env_name(self):
        # the SLI joins probe, lobby-exporter and autoscaler series on env and
        # instance; Prometheus rewrites the autoscaler's instance="N" to <env>-N,
        # so <instance_prefix>-N must be the same string
        names = sorted(f[:-5] for f in os.listdir(rt.ENVS_DIR) if f.endswith(".json"))
        self.assertEqual(names, ["local", "prod", "staging"])
        for env in names:
            self.assertEqual(rt.load_values(env)["instance_prefix"], env, env)


class Exporters(unittest.TestCase):
    def test_prod_exporters(self):
        t = render("prod")
        self.assertEqual(by_target(t["node"]), {
            "10.1.2.20:9100": {"env": "prod", "vm": "app-prod"},
            "10.1.2.21:9100": {"env": "prod", "vm": "db-prod"},
            "10.1.2.10:9100": {"env": "ops", "vm": "ops"}})
        self.assertEqual(addresses(t["cadvisor"]), ["10.1.2.10:8080", "10.1.2.20:8080"])
        self.assertEqual(addresses(t["traefik"]), ["10.1.2.20:8899"])
        # Alloy on every VM that runs it (its rate-limit drops show only there);
        # ufw on app-prod and db-prod allows ops to 12345, on ops the ops bridge
        self.assertEqual(by_target(t["alloy"]), {
            "10.1.2.20:12345": {"env": "prod", "vm": "app-prod"},
            "10.1.2.21:12345": {"env": "prod", "vm": "db-prod"},
            "10.1.2.10:12345": {"env": "ops", "vm": "ops"}})
        self.assertEqual(addresses(t["postgres"]), ["10.1.2.21:9187"])
        self.assertEqual(addresses(t["loki"]), ["10.1.2.10:3100"])

    def test_staging_shares_one_vm_no_cadvisor_no_postgres_exporter(self):
        t = render("staging", ops_ip=None)
        self.assertEqual(by_target(t["node"]), {"10.1.2.30:9100": {"env": "staging", "vm": "app-staging"}})
        self.assertEqual(t["cadvisor"], [])
        self.assertEqual(t["alloy"], [])  # no Alloy on staging
        self.assertEqual(t["postgres"], [])
        self.assertEqual(addresses(t["traefik"]), ["10.1.2.30:8899"])

    def test_alloy_on_ops_scraped_once(self):
        self.assertEqual(addresses(render("prod", "staging")["alloy"]).count("10.1.2.10:12345"), 1)
        self.assertEqual(addresses(render("staging")["alloy"]), ["10.1.2.10:12345"])

    def test_no_db_alloy_target_without_alloy(self):
        t = rt.render_targets({"prod": {**rt.load_values("prod"), "live": True, "alloy": False}}, None)
        self.assertEqual(t["alloy"], [])

    def test_ops_only_once_for_two_envs(self):
        self.assertEqual(addresses(render("prod", "staging")["node"]).count("10.1.2.10:9100"), 1)

    def test_local_addresses_are_the_compose_services(self):
        t = render("local", ops_ip=None)
        self.assertEqual(addresses(t["node"]), ["node-exporter:9100"])
        self.assertEqual(addresses(t["postgres"]), ["postgres-exporter:9187"])
        self.assertEqual(addresses(t["loki"]), ["loki:3100"])
        self.assertEqual(addresses(t["alloy"]), ["alloy:12345"])
        self.assertEqual(by_target(t["traefik"])["traefik:8899"], {"env": "local", "vm": "laptop"})

    def test_every_job_file_is_rendered(self):
        self.assertEqual(set(render("staging")), set(rt.JOBS))


class Cli(unittest.TestCase):
    def test_writes_one_file_per_job(self):
        with tempfile.TemporaryDirectory() as d:
            subprocess.run([sys.executable, os.path.join(HERE, "render_targets.py"), d, "prod", "staging"],
                           check=True)
            self.assertEqual(sorted(os.listdir(d)), sorted(f"{j}.json" for j in rt.JOBS))
            with open(os.path.join(d, "probes.json")) as f:
                # prod (live) and staging: 10 + 1 probes
                self.assertEqual(len(addresses(json.load(f))), 11)

    def test_unknown_env_fails(self):
        with tempfile.TemporaryDirectory() as d:
            r = subprocess.run([sys.executable, os.path.join(HERE, "render_targets.py"), d, "qa"],
                               capture_output=True, text=True)
            self.assertNotEqual(r.returncode, 0)


if __name__ == "__main__":
    unittest.main()
