import os
import subprocess
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import render_env  # noqa: E402

DIGEST = "sha256:" + "ab" * 32
APP_SECRETS = {"DB_APP_PASSWORD": "app-pw"}
DB_SECRETS = {"DB_OWNER_PASSWORD": "owner-pw", "DB_APP_PASSWORD": "app-pw", "DB_MONITOR_PASSWORD": "mon-pw",
              "S3_ACCESS_KEY": "ak", "S3_SECRET_KEY": "sk"}
OPS_SECRETS = {"NTFY_TOPIC": "topic", "GRAFANA_ADMIN_USER": "ops-admin", "GRAFANA_ADMIN_PASSWORD": "gpw"}


def parse(text):
    """KEY='value' lines -> dict (the quoting render_env promises)."""
    out = {}
    for line in text.splitlines():
        key, _, raw = line.partition("=")
        assert raw.startswith("'") and raw.endswith("'"), f"unquoted value in {line!r}"
        out[key] = raw[1:-1]
    return out


PUBLIC_IP = "192.0.2.7"


def values(env, **overrides):
    """The committed values, with an address for the network's public IP (the
    committed placeholder is refused, see PublicIp)."""
    v = render_env.load_values(env)
    if env in ("staging", "prod"):
        v["public_ip"] = PUBLIC_IP
    v.update(overrides)
    return v


def render(env, role, secrets, vm=None, **overrides):
    return parse(render_env.render_env(env, role, DIGEST, values(env, **overrides), secrets, vm))


class AppRole(unittest.TestCase):
    def test_prod_port_10_is_9091(self):
        self.assertEqual(render("prod", "app", APP_SECRETS)["GAME_PORT_10"], "9091")

    def test_staging_port_1_is_9182(self):
        self.assertEqual(render("staging", "app", APP_SECRETS)["GAME_PORT_1"], "9182")

    def test_all_ten_ports_from_base_port(self):
        env = render("prod", "app", APP_SECRETS)
        self.assertEqual([env[f"GAME_PORT_{i}"] for i in range(1, 11)], [str(9081 + i) for i in range(1, 11)])

    def test_staging_db_host_is_postgres(self):
        self.assertEqual(render("staging", "app", APP_SECRETS)["DB_URL"], "jdbc:postgresql://postgres:5432/labyrinth")

    def test_prod_db_host(self):
        self.assertEqual(render("prod", "app", APP_SECRETS)["DB_URL"], "jdbc:postgresql://10.1.2.21:5432/labyrinth")

    def test_image_by_digest(self):
        self.assertEqual(render("prod", "app", APP_SECRETS)["IMAGE"], "ghcr.io/cl3mi/labyrinth-server@" + DIGEST)

    def test_identity_and_addresses(self):
        env = render("staging", "app", APP_SECRETS, public_ip="192.0.2.7")
        self.assertEqual((env["INSTANCE_COUNT"], env["SERVER_PUBLICHOST"], env["SERVER_NAME_PREFIX"],
                          env["INSTANCE_PREFIX"], env["VM_IP"], env["MANAGEMENT_API_URL"]),
                         ("1", "192.0.2.7", "Team02 Staging", "staging", "10.1.2.30",
                          "https://mgmt.dvl.spalx.dev"))

    def test_local_uses_the_fake_lobby(self):
        self.assertEqual(render("local", "app", APP_SECRETS)["MANAGEMENT_API_URL"], "http://fake-lobby:8080")

    def test_exactly_the_app_keys(self):
        expected = {"IMAGE", "INSTANCE_COUNT", "SERVER_PUBLICHOST", "SERVER_NAME_PREFIX", "INSTANCE_PREFIX",
                    "DB_URL", "DB_APP_PASSWORD", "MANAGEMENT_API_URL", "VM_IP"} | {f"GAME_PORT_{i}" for i in range(1, 11)} \
            | {f"GAME_BIND_{i}" for i in range(1, 11)}
        self.assertEqual(set(render("prod", "app", APP_SECRETS)), expected)

    def test_unused_entry_points_bind_to_loopback_on_staging(self):
        env = render("staging", "app", APP_SECRETS)
        self.assertEqual(env["GAME_BIND_1"], "")
        self.assertEqual({env[f"GAME_BIND_{i}"] for i in range(2, 11)}, {"127.0.0.1"})

    def test_prod_and_local_entry_points_unchanged(self):
        prod = render("prod", "app", APP_SECRETS)
        self.assertEqual({prod[f"GAME_BIND_{i}"] for i in range(1, 11)}, {""})
        local = render("local", "app", APP_SECRETS)
        self.assertEqual({local[f"GAME_BIND_{i}"] for i in range(1, 11)}, {""})

    def test_empty_secret_counts_as_missing(self):
        # GitHub expands an undefined secret to an empty string
        with self.assertRaises(KeyError) as ctx:
            render("prod", "app", {"DB_APP_PASSWORD": ""})
        self.assertIn("DB_APP_PASSWORD", str(ctx.exception))
        with self.assertRaises(KeyError) as ctx:
            render("prod", "db", {**DB_SECRETS, "S3_SECRET_KEY": ""})
        self.assertIn("S3_SECRET_KEY", str(ctx.exception))

    def test_cli_empty_secret_fails(self):
        env = {**os.environ, "DB_APP_PASSWORD": ""}
        r = subprocess.run([sys.executable, os.path.join(HERE, "render_env.py"), "local", "app",
                            "--digest", DIGEST], env=env, capture_output=True, text=True)
        self.assertEqual(r.returncode, 1)
        self.assertIn("DB_APP_PASSWORD", r.stderr)
        self.assertEqual(r.stdout, "")

    def test_missing_db_app_password_raises_key_error(self):
        with self.assertRaises(KeyError) as ctx:
            render("prod", "app", {})
        self.assertIn("DB_APP_PASSWORD", str(ctx.exception))


class OtherRoles(unittest.TestCase):
    def test_db_role_has_no_image(self):
        env = render("prod", "db", DB_SECRETS)
        self.assertNotIn("IMAGE", env)
        self.assertEqual(set(env), {"DB_OWNER_PASSWORD", "DB_APP_PASSWORD", "DB_MONITOR_PASSWORD",
                                    "S3_ACCESS_KEY", "S3_SECRET_KEY", "BACKUP_ENV", "VM_IP"})
        # VM_IP is the DB host's own address (db-prod), not app-prod's
        self.assertEqual((env["BACKUP_ENV"], env["VM_IP"]), ("prod", "10.1.2.21"))

    def test_db_role_vm_ip_staging_is_the_shared_staging_vm(self):
        env = render("staging", "db", DB_SECRETS)
        self.assertEqual((env["BACKUP_ENV"], env["VM_IP"]), ("staging", "10.1.2.30"))

    def test_db_role_missing_secret(self):
        secrets = dict(DB_SECRETS)
        del secrets["S3_SECRET_KEY"]
        with self.assertRaises(KeyError):
            render("prod", "db", secrets)

    def test_db_role_missing_monitor_password(self):
        secrets = dict(DB_SECRETS)
        del secrets["DB_MONITOR_PASSWORD"]
        with self.assertRaises(KeyError) as ctx:
            render("prod", "db", secrets)
        self.assertIn("DB_MONITOR_PASSWORD", str(ctx.exception))

    def test_ops_role_keys(self):
        self.assertEqual(render("prod", "ops", OPS_SECRETS),
                         {"NTFY_TOPIC": "topic", "GRAFANA_ADMIN_USER": "ops-admin", "GRAFANA_ADMIN_PASSWORD": "gpw"})

    def test_grafana_admin_user_admin_is_refused(self):
        for bad in ("admin", "Admin"):
            with self.assertRaises(ValueError) as ctx:
                render("prod", "ops", {**OPS_SECRETS, "GRAFANA_ADMIN_USER": bad})
            self.assertIn("GRAFANA_ADMIN_USER", str(ctx.exception))

    def test_unused_secrets_do_not_leak_into_other_roles(self):
        env = render("prod", "app", {**DB_SECRETS, **OPS_SECRETS})
        self.assertFalse({"DB_OWNER_PASSWORD", "S3_SECRET_KEY", "GRAFANA_ADMIN_PASSWORD"} & set(env))

    def test_unknown_role(self):
        with self.assertRaises(ValueError):
            render_env.render_env("prod", "web", DIGEST, values("prod"), APP_SECRETS)


class PublicIp(unittest.TestCase):
    def test_committed_placeholder_refused_for_staging_and_prod(self):
        for env in ("staging", "prod"):
            with self.assertRaises(ValueError) as ctx:
                render_env.render_env(env, "app", DIGEST, values(env, public_ip="s2-ip-unset"), APP_SECRETS)
            self.assertIn("public_ip", str(ctx.exception))

    def test_host_name_refused(self):
        with self.assertRaises(ValueError):
            render("prod", "app", APP_SECRETS, public_ip="games.example.org")

    def test_ip_accepted(self):
        self.assertEqual(render("prod", "app", APP_SECRETS)["SERVER_PUBLICHOST"], PUBLIC_IP)

    def test_db_and_ops_roles_do_not_need_it(self):
        v = values("prod", public_ip="s2-ip-unset")
        render_env.render_env("prod", "db", DIGEST, v, DB_SECRETS)
        render_env.render_env("prod", "agents", DIGEST, v, {}, "app")


class AgentsAndMerging(unittest.TestCase):
    def test_agents_per_vm(self):
        self.assertEqual(render("prod", "agents", {}, vm="app"),
                         {"VM_IP": "10.1.2.20", "ALLOY_ENV": "prod", "ALLOY_VM": "app-prod"})
        self.assertEqual(render("prod", "agents", {}, vm="db"),
                         {"VM_IP": "10.1.2.21", "ALLOY_ENV": "prod", "ALLOY_VM": "db-prod"})
        # staging's database shares the app VM
        self.assertEqual(render("staging", "agents", {}, vm="db"),
                         {"VM_IP": "10.1.2.30", "ALLOY_ENV": "staging", "ALLOY_VM": "app-staging"})
        self.assertEqual(render("ops", "agents", {}, vm="ops"),
                         {"VM_IP": "10.1.2.10", "ALLOY_ENV": "ops", "ALLOY_VM": "ops"})

    def test_agents_needs_vm(self):
        with self.assertRaises(ValueError):
            render("prod", "agents", {})

    def test_staging_host_file_merges_roles(self):
        env = render("staging", "app,db,agents", {**APP_SECRETS, **DB_SECRETS}, vm="app")
        self.assertEqual(env["VM_IP"], "10.1.2.30")
        self.assertTrue({"IMAGE", "DB_OWNER_PASSWORD", "ALLOY_VM"} <= set(env))
        self.assertEqual(sum(1 for k in env if k == "VM_IP"), 1)

    def test_conflicting_shared_key_refused(self):
        # db-prod's VM_IP is not app-prod's: one file cannot hold both
        with self.assertRaises(ValueError) as ctx:
            render("prod", "app,db", {**APP_SECRETS, **DB_SECRETS})
        self.assertIn("VM_IP", str(ctx.exception))

    def test_ops_env_has_only_ops_roles(self):
        self.assertEqual(set(render("ops", "ops,agents", OPS_SECRETS, vm="ops")),
                         {"NTFY_TOPIC", "GRAFANA_ADMIN_USER", "GRAFANA_ADMIN_PASSWORD", "VM_IP", "ALLOY_ENV", "ALLOY_VM"})
        with self.assertRaises(ValueError):
            render("ops", "app", APP_SECRETS)

    def test_cli_multi_role(self):
        env = {**os.environ, **OPS_SECRETS}
        out = subprocess.run([sys.executable, os.path.join(HERE, "render_env.py"), "ops", "ops,agents", "--vm", "ops"],
                             env=env, capture_output=True, text=True, check=True).stdout
        self.assertEqual(parse(out)["ALLOY_VM"], "ops")


class Quoting(unittest.TestCase):
    def test_dollar_and_spaces_are_quoted_literally(self):
        text = render_env.render_env("prod", "app", DIGEST, values("prod"),
                                     {"DB_APP_PASSWORD": "a $b ${C} d"})
        self.assertIn("DB_APP_PASSWORD='a $b ${C} d'", text.splitlines())
        self.assertIn("SERVER_NAME_PREFIX='Team02 Prod'", text.splitlines())

    def test_values_that_cannot_be_quoted_are_refused(self):
        for bad in ("it's", "line\nbreak"):
            with self.assertRaises(ValueError):
                render_env.render_env("prod", "app", DIGEST, values("prod"),
                                      {"DB_APP_PASSWORD": bad})

    def test_digest_must_be_sha256(self):
        for bad in ("latest", "sha256:abc", "ghcr.io/x@sha256:" + "ab" * 32):
            with self.assertRaises(ValueError):
                render_env.render_env("prod", "app", bad, values("prod"), APP_SECRETS)


class Cli(unittest.TestCase):
    def test_cli_reads_secrets_from_the_environment(self):
        env = {**os.environ, "DB_APP_PASSWORD": "from-env"}
        out = subprocess.run([sys.executable, os.path.join(HERE, "render_env.py"), "local", "app",
                              "--digest", DIGEST], env=env, capture_output=True, text=True, check=True).stdout
        self.assertEqual(parse(out)["DB_APP_PASSWORD"], "from-env")

    def test_cli_missing_secret_names_it_and_fails(self):
        env = {k: v for k, v in os.environ.items() if k != "DB_APP_PASSWORD"}
        r = subprocess.run([sys.executable, os.path.join(HERE, "render_env.py"), "local", "app",
                            "--digest", DIGEST], env=env, capture_output=True, text=True)
        self.assertEqual(r.returncode, 1)
        self.assertIn("DB_APP_PASSWORD", r.stderr)
        self.assertEqual(r.stdout, "")


if __name__ == "__main__":
    unittest.main()
