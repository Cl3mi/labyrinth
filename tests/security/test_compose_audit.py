import os
import subprocess
import sys
import tempfile
import textwrap
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
import compose_audit  # noqa: E402

GOOD = """
services:
  app:
    image: x@sha256:00
    cap_drop: [ALL]
    security_opt: [no-new-privileges:true]
    mem_limit: 64m
    ports: ["127.0.0.1:8080:8080"]
"""


class Fixtures(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)

    def write(self, text, name="compose.yml"):
        path = os.path.join(self.tmp.name, name)
        with open(path, "w") as f:
            f.write(textwrap.dedent(text))
        return path

    def problems(self, *texts):
        return compose_audit.audit([self.write(t, f"c{i}.yml") for i, t in enumerate(texts)])

    def assert_one_problem(self, text, fragment):
        found = self.problems(text)
        self.assertEqual(len(found), 1, found)
        self.assertIn(fragment, found[0])

    def test_good_fixture_passes(self):
        self.assertEqual(self.problems(GOOD), [])

    def test_missing_cap_drop(self):
        self.assert_one_problem(GOOD.replace("    cap_drop: [ALL]\n", ""), "cap_drop")

    def test_cap_drop_not_all(self):
        self.assert_one_problem(GOOD.replace("cap_drop: [ALL]", "cap_drop: [NET_RAW]"), "cap_drop")

    def test_missing_no_new_privileges(self):
        self.assert_one_problem(GOOD.replace("security_opt: [no-new-privileges:true]", "security_opt: []"),
                                "no-new-privileges")

    def test_missing_memory_limit(self):
        self.assert_one_problem(GOOD.replace("    mem_limit: 64m\n", ""), "memory limit")

    def test_deploy_memory_limit_counts(self):
        text = GOOD.replace("    mem_limit: 64m\n", "    deploy: {resources: {limits: {memory: 64m}}}\n")
        self.assertEqual(self.problems(text), [])

    def test_docker_socket_mount(self):
        self.assert_one_problem(GOOD + "    volumes: [/var/run/docker.sock:/var/run/docker.sock:ro]\n",
                                "Docker socket")

    def test_docker_socket_long_syntax(self):
        self.assert_one_problem(GOOD + "    volumes: [{type: bind, source: /run/docker.sock, target: /s}]\n",
                                "Docker socket")

    def test_cadvisor_socket_read_only_is_allowed(self):
        text = GOOD.replace("  app:", "  cadvisor:") + "    volumes: [/var/run/docker.sock:/var/run/docker.sock:ro]\n"
        self.assertEqual(self.problems(text), [])

    def test_cadvisor_socket_read_write_is_not(self):
        text = GOOD.replace("  app:", "  cadvisor:") + "    volumes: [/var/run/docker.sock:/var/run/docker.sock]\n"
        self.assert_one_problem(text, "Docker socket")

    # the containerd socket is as powerful as the Docker socket (cAdvisor needs it
    # on a Docker with the containerd image store)
    def test_containerd_socket_mount(self):
        self.assert_one_problem(
            GOOD + "    volumes: [/run/containerd/containerd.sock:/run/containerd/containerd.sock:ro]\n",
            "Docker socket")

    def test_cadvisor_containerd_socket_read_only_is_allowed(self):
        text = GOOD.replace("  app:", "  cadvisor:") + \
            "    volumes: [/run/containerd/containerd.sock:/run/containerd/containerd.sock:ro]\n"
        self.assertEqual(self.problems(text), [])

    def test_cadvisor_containerd_socket_read_write_is_not(self):
        text = GOOD.replace("  app:", "  cadvisor:") + \
            "    volumes: [/run/containerd/containerd.sock:/run/containerd/containerd.sock]\n"
        self.assert_one_problem(text, "Docker socket")

    def test_port_without_host_ip(self):
        self.assert_one_problem(GOOD.replace('"127.0.0.1:8080:8080"', '"8080:8080"'), "port")

    def test_port_on_other_address(self):
        self.assert_one_problem(GOOD.replace('"127.0.0.1:8080:8080"', '"0.0.0.0:8080:8080"'), "port")

    def test_port_long_syntax_without_loopback(self):
        self.assert_one_problem(GOOD.replace('ports: ["127.0.0.1:8080:8080"]', "ports: [{target: 80, published: 8080}]"),
                                "port")

    def test_port_long_syntax_loopback(self):
        text = GOOD.replace('ports: ["127.0.0.1:8080:8080"]',
                            "ports: [{target: 80, published: 8080, host_ip: 127.0.0.1}]")
        self.assertEqual(self.problems(text), [])

    def test_port_long_syntax_without_published(self):
        # Docker publishes {target: 80} on 0.0.0.0 with a random host port
        self.assert_one_problem(GOOD.replace('ports: ["127.0.0.1:8080:8080"]', "ports: [{target: 80}]"), "port")

    def test_port_short_syntax_container_only(self):
        self.assert_one_problem(GOOD.replace('"127.0.0.1:8080:8080"', '"80"'), "port")

    def test_directory_holding_the_socket(self):
        for src in ("/var/run", "/run", "/", "/var", "/run/", "/var/run/"):
            self.assert_one_problem(GOOD + f"    volumes: [{src}:/host:ro]\n", "Docker socket")

    def test_directory_holding_the_socket_long_syntax(self):
        self.assert_one_problem(GOOD + "    volumes: [{type: bind, source: /var/run, target: /h, read_only: true}]\n",
                                "Docker socket")

    def test_unrelated_directory_is_fine(self):
        self.assertEqual(self.problems(GOOD + "    volumes: [/var/lib/app:/data:ro, ./conf:/conf:ro, data:/d]\n"), [])

    def test_cadvisor_may_mount_socket_directories_read_only(self):
        text = GOOD.replace("  app:", "  cadvisor:") + "    volumes: [/:/rootfs:ro, /var/run:/var/run:ro]\n"
        self.assertEqual(self.problems(text), [])

    def test_network_mode_of_another_service_or_container(self):
        for mode in ("service:traefik", "container:abc"):
            self.assert_one_problem(GOOD.replace("    ports:", f"    network_mode: \"{mode}\"\n    ports:"),
                                    "network_mode")

    def test_host_network_outside_allowlist(self):
        self.assert_one_problem(GOOD.replace("    ports:", "    network_mode: host\n    ports:"), "network_mode")

    def test_host_network_on_allowlist(self):
        for name in ("traefik", "node-exporter", "cadvisor", "postgres", "postgres-exporter", "loki", "grafana"):
            text = GOOD.replace("  app:", f"  {name}:").replace("    ports:", "    network_mode: host\n    ports:")
            self.assertEqual(self.problems(text), [], name)

    def test_privileged(self):
        self.assert_one_problem(GOOD + "    privileged: true\n", "privileged")

    def test_override_is_merged_into_the_base(self):
        override = """
        services:
          app:
            ports: ["8081:8081"]
        """
        found = self.problems(GOOD, override)
        self.assertEqual(len(found), 1, found)
        self.assertIn("8081", found[0])

    def test_override_reset_removes_a_key(self):
        base = GOOD.replace("  app:", "  traefik:").replace("    ports: [\"127.0.0.1:8080:8080\"]\n",
                                                             "    network_mode: host\n")
        override = """
        services:
          traefik:
            network_mode: !reset null
            ports: ["127.0.0.1:9082:9082"]
        """
        self.assertEqual(self.problems(base, override), [])

    def test_anchors_and_merge_keys(self):
        text = """
        x-base: &base
          cap_drop: [ALL]
          security_opt: [no-new-privileges:true]
          mem_limit: 64m
        services:
          a: {<<: *base, image: x}
          b: {<<: *base, image: y, cap_drop: []}
        """
        found = self.problems(text)
        self.assertEqual(len(found), 1, found)
        self.assertTrue(found[0].startswith("b:"), found)

    def test_cli_exit_codes(self):
        good, bad = self.write(GOOD, "good.yml"), self.write(GOOD.replace("    mem_limit: 64m\n", ""), "bad.yml")
        script = os.path.join(HERE, "compose_audit.py")
        self.assertEqual(subprocess.run([sys.executable, script, good], capture_output=True).returncode, 0)
        r = subprocess.run([sys.executable, script, bad], capture_output=True, text=True)
        self.assertEqual(r.returncode, 1)
        self.assertIn("memory limit", r.stdout)


class RealFiles(unittest.TestCase):
    def test_app_stack_passes(self):
        self.assertEqual(compose_audit.audit([os.path.join(REPO, "deploy/app/compose.yml")]), [])

    def test_app_stack_with_local_override_passes(self):
        # the local override completes services of the DB, agents and ops stacks,
        # so the laptop's file set includes all of them
        files = [os.path.join(REPO, p) for p in ("deploy/app/compose.yml", "deploy/db/compose.yml",
                                                 "deploy/db/compose.staging.yml", "deploy/agents/compose.yml",
                                                 "deploy/ops/compose.yml", "deploy/local/compose.override.yml")]
        self.assertEqual(compose_audit.audit(files), [])

    def test_game_healthcheck_values(self):
        # A restarted game counts as back only once it is healthy, and clients stop
        # reconnecting after about 15 s: the 5 s interval and the 1 s start
        # interval keep the restart-to-routable time inside that (F-01, ST-00);
        # start_period covers a slow start under load. A changed value must be a
        # deliberate decision that also changes this test.
        services = compose_audit.load([os.path.join(REPO, "deploy/app/compose.yml")])
        games = sorted((n for n in services if n.startswith("game-")), key=lambda n: int(n[5:]))
        self.assertEqual(games, [f"game-{n}" for n in range(1, 11)])
        want = {"interval": "5s", "timeout": "2s", "start_period": "60s", "start_interval": "1s", "retries": 3}
        for name in games:
            with self.subTest(service=name):
                hc = services[name].get("healthcheck") or {}
                self.assertEqual({k: hc.get(k) for k in want}, want)
                self.assertNotIn("disable", hc)

    def test_db_stack_prod_passes(self):
        self.assertEqual(compose_audit.audit([os.path.join(REPO, "deploy/db/compose.yml")]), [])

    def test_db_stack_staging_passes(self):
        files = [os.path.join(REPO, p) for p in ("deploy/app/compose.yml", "deploy/db/compose.yml",
                                                 "deploy/db/compose.staging.yml")]
        self.assertEqual(compose_audit.audit(files), [])
        postgres = compose_audit.load(files)["postgres"]
        self.assertNotIn("network_mode", postgres)
        self.assertNotIn("ports", postgres)

    def test_fixed_addresses_outside_the_dynamic_range(self):
        # Docker hands out addresses from ip_range only, so a container started
        # while game-N is stopped can never take game-N's fixed address
        import ipaddress
        files = [os.path.join(REPO, p) for p in ("deploy/app/compose.yml", "deploy/agents/compose.yml",
                                                 "deploy/ops/compose.yml", "deploy/local/compose.override.yml")]
        with open(files[0]) as f:
            net = compose_audit.yaml.load(f, Loader=compose_audit._Loader)["networks"]["labyrinth"]
        cfg = net["ipam"]["config"][0]
        subnet, dynamic = ipaddress.ip_network(cfg["subnet"]), ipaddress.ip_network(cfg["ip_range"])
        self.assertTrue(dynamic.subnet_of(subnet))
        fixed = [ipaddress.ip_address(n["ipv4_address"]) for svc in compose_audit.load(files).values()
                 for n in (svc.get("networks") if isinstance(svc.get("networks"), dict) else {}).values()
                 if isinstance(n, dict) and "ipv4_address" in n]
        self.assertEqual(len(fixed), 12)  # traefik, fake lobby, game-1..10
        for ip in fixed:
            self.assertIn(ip, subnet)
            self.assertNotIn(ip, dynamic)

    def test_lan_opt_in_is_flagged(self):
        # the LAN file publishes on a non-loopback address on purpose (laptop only)
        files = [os.path.join(REPO, p) for p in ("deploy/app/compose.yml", "deploy/local/compose.override.yml",
                                                 "deploy/local/compose.lan.yml")]
        self.assertTrue(compose_audit.audit(files))


if __name__ == "__main__":
    unittest.main()
