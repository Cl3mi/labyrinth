# Plan shape of the Stage 2 infrastructure, against a mock provider: no CloudStack
# API call, no state backend. Run with `tofu init -backend=false && tofu test`
# from infra/ (tests/check.sh unit does that).
#
# The keys come from fixture public keys under tests/fixtures/ (their private
# halves were thrown away); the real ones live in team-keys/ and deploy-keys/.

mock_provider "cloudstack" {
  mock_resource "cloudstack_network" {
    defaults = {
      id                    = "00000000-0000-4000-8000-0000000000a1"
      source_nat_ip_id      = "00000000-0000-4000-8000-0000000000a2"
      source_nat_ip_address = "192.0.2.10"
    }
  }
}

variables {
  state_passphrase = "test-only-passphrase-0000"
  team_keys_dir    = "tests/fixtures/team-keys"
  deploy_keys_dir  = "tests/fixtures/deploy-keys"
}

# Without enable_prod only ops and app-staging exist: prod VMs are created in a
# separate, later apply.
run "staging_only_by_default" {
  command = plan

  assert {
    condition     = length(cloudstack_instance.vm) == 2
    error_message = "expected 2 instances with enable_prod=false, got ${length(cloudstack_instance.vm)}: ${join(",", keys(cloudstack_instance.vm))}"
  }
  assert {
    condition     = toset(keys(cloudstack_instance.vm)) == toset(["ops", "app-staging"])
    error_message = "expected instances ops and app-staging, got ${join(",", keys(cloudstack_instance.vm))}"
  }
  assert {
    condition     = toset(keys(cloudstack_disk.data)) == toset(["ops", "app-staging"])
    error_message = "expected data disks for ops and app-staging, got ${join(",", keys(cloudstack_disk.data))}"
  }
  assert {
    condition     = toset(keys(cloudstack_snapshot_policy.data)) == toset(["app-staging"])
    error_message = "expected a snapshot policy for app-staging only, got ${join(",", keys(cloudstack_snapshot_policy.data))}"
  }
}

run "prod_enabled" {
  command = plan

  variables {
    enable_prod = true
  }

  assert {
    condition     = toset(keys(cloudstack_instance.vm)) == toset(["ops", "app-staging", "db-prod", "app-prod"])
    error_message = "expected the 4 instances, got ${join(",", keys(cloudstack_instance.vm))}"
  }

  # fixed addresses, replacements destroy the VM completely (expunge)
  assert {
    condition = { for k, v in cloudstack_instance.vm : k => v.ip_address } == {
      "ops" = "10.1.2.10", "app-prod" = "10.1.2.20", "db-prod" = "10.1.2.21", "app-staging" = "10.1.2.30"
    }
    error_message = "unexpected instance addresses: ${jsonencode({ for k, v in cloudstack_instance.vm : k => v.ip_address })}"
  }
  assert {
    condition     = alltrue([for v in cloudstack_instance.vm : v.expunge == true])
    error_message = "every instance must have expunge = true"
  }
  assert {
    condition     = alltrue([for v in cloudstack_instance.vm : v.network_id == cloudstack_network.s2.id])
    error_message = "every instance must be on the Stage 2 network"
  }
  assert {
    condition = { for k, v in cloudstack_instance.vm : k => v.service_offering } == {
      "ops" = "s2.2c2g", "app-prod" = "s2.2c4g", "db-prod" = "s2.1c1g", "app-staging" = "s2.1c1g"
    }
    error_message = "unexpected service offerings: ${jsonencode({ for k, v in cloudstack_instance.vm : k => v.service_offering })}"
  }

  # data volumes: db-prod 10 GB, app-staging 10 GB, ops 20 GB, attached to their VM
  assert {
    condition = { for k, v in cloudstack_disk.data : k => v.disk_offering } == {
      "ops" = "d1.20", "db-prod" = "d1.10", "app-staging" = "d1.10"
    }
    error_message = "unexpected data disks: ${jsonencode({ for k, v in cloudstack_disk.data : k => v.disk_offering })}"
  }
  assert {
    condition     = alltrue([for k, v in cloudstack_disk.data : v.attach && v.virtual_machine_id == cloudstack_instance.vm[k].id])
    error_message = "every data disk must be attached to its own VM"
  }

  # volume snapshots for the two databases: daily 03:30 Vienna, keep 7
  assert {
    condition     = toset(keys(cloudstack_snapshot_policy.data)) == toset(["db-prod", "app-staging"])
    error_message = "expected snapshot policies for db-prod and app-staging, got ${join(",", keys(cloudstack_snapshot_policy.data))}"
  }
  assert {
    condition = alltrue([for k, v in cloudstack_snapshot_policy.data :
      v.interval_type == "DAILY" && v.schedule == "30:03" && v.timezone == "Europe/Vienna" && v.max_snaps == 7
    && v.volume_id == cloudstack_disk.data[k].id])
    error_message = "snapshot policies must be DAILY 30:03 Europe/Vienna, max_snaps 7, on the VM's data disk"
  }

  # public ports only on the Stage 2 source-NAT IP, from the VPN only
  assert {
    condition     = cloudstack_firewall.s2.ip_address_id == cloudstack_network.s2.source_nat_ip_id && cloudstack_firewall.s2.managed == true
    error_message = "the firewall must manage the Stage 2 source-NAT IP (managed = true)"
  }
  assert {
    condition     = alltrue([for r in cloudstack_firewall.s2.rule : r.cidr_list == toset(["10.98.0.0/16"])])
    error_message = "every firewall rule must have cidr_list [10.98.0.0/16], got ${jsonencode([for r in cloudstack_firewall.s2.rule : r.cidr_list])}"
  }
  assert {
    condition     = toset(flatten([for r in cloudstack_firewall.s2.rule : [for p in r.ports : "${r.protocol}/${p}"]])) == toset(["tcp/9082-9091", "tcp/9182", "tcp/22", "tcp/3000"])
    error_message = "firewall ports: expected tcp 9082-9091, 9182, 22, 3000, got ${jsonencode(flatten([for r in cloudstack_firewall.s2.rule : r.ports]))}"
  }

  assert {
    condition     = cloudstack_port_forward.s2.ip_address_id == cloudstack_network.s2.source_nat_ip_id && cloudstack_port_forward.s2.managed == true
    error_message = "the port forwards must manage the Stage 2 source-NAT IP (managed = true)"
  }
  assert {
    condition = toset([for f in cloudstack_port_forward.s2.forward :
      "${f.protocol} ${f.public_port}-${f.public_end_port} ${f.virtual_machine_id}:${f.private_port}-${f.private_end_port}"]) == toset([
      "tcp 9082-9091 ${cloudstack_instance.vm["app-prod"].id}:9082-9091",
      "tcp 9182-9182 ${cloudstack_instance.vm["app-staging"].id}:9182-9182",
      "tcp 22-22 ${cloudstack_instance.vm["ops"].id}:22-22",
      "tcp 3000-3000 ${cloudstack_instance.vm["ops"].id}:3000-3000",
    ])
    error_message = "port forwards: expected exactly 9082-9091 -> app-prod, 9182 -> app-staging, 22 and 3000 -> ops, got ${jsonencode([for f in cloudstack_port_forward.s2.forward : "${f.public_port}-${f.public_end_port}"])}"
  }

  assert {
    condition     = output.public_ip == "192.0.2.10"
    error_message = "output public_ip must be the network's source-NAT address, got ${output.public_ip}"
  }

  # user data: nothing secret-looking. Known harmless words are removed first:
  # "alertmanager-secret" is the name of a directory on ops (the webhook URL file
  # is written there at deploy time, never by cloud-init).
  assert {
    condition = alltrue([for k, v in cloudstack_instance.vm :
    length(regexall("password|secret|token|BEGIN .*PRIVATE KEY", replace(v.user_data, "alertmanager-secret", ""))) == 0])
    error_message = "user_data matches password|secret|token|BEGIN .*PRIVATE KEY in: ${join(",", [for k, v in cloudstack_instance.vm : k if length(regexall("password|secret|token|BEGIN .*PRIVATE KEY", replace(v.user_data, "alertmanager-secret", ""))) > 0])}"
  }
  # CloudStack takes at most 32768 characters of base64 user data
  assert {
    condition     = alltrue([for v in cloudstack_instance.vm : length(base64encode(v.user_data)) <= 32768])
    error_message = "user_data too large (base64): ${jsonencode({ for k, v in cloudstack_instance.vm : k => length(base64encode(v.user_data)) })}"
  }
  # the user data hash that replaces the VM when it changes
  assert {
    condition     = alltrue([for k, v in cloudstack_instance.vm : terraform_data.user_data[k].input == sha256(v.user_data)])
    error_message = "terraform_data.user_data must hold sha256 of each VM's user data"
  }
  # host firewall: the game ports per environment, as ufw writes them
  assert {
    condition     = strcontains(cloudstack_instance.vm["app-staging"].user_data, "9182 10.98.0.0/16 ") && strcontains(cloudstack_instance.vm["app-prod"].user_data, "9082:9091 10.98.0.0/16 ") && !strcontains(cloudstack_instance.vm["app-staging"].user_data, "9182:9182")
    error_message = "ufw game port rules: expected 9182 on app-staging and 9082:9091 on app-prod"
  }
  # deploy keys: one per environment, restricted to the ops address
  assert {
    condition = alltrue([for k, v in cloudstack_instance.vm :
    strcontains(v.user_data, "from=\\\"10.1.2.10\\\",no-agent-forwarding,no-port-forwarding,no-pty ssh-ed25519")])
    error_message = "every VM must carry a restricted deploy key"
  }
  assert {
    condition     = strcontains(cloudstack_instance.vm["app-prod"].user_data, "fixture-deploy-production") && strcontains(cloudstack_instance.vm["app-staging"].user_data, "fixture-deploy-staging") && strcontains(cloudstack_instance.vm["ops"].user_data, "fixture-deploy-ops") && !strcontains(cloudstack_instance.vm["app-staging"].user_data, "fixture-deploy-production")
    error_message = "each VM must carry its own environment's deploy key and no other"
  }
}

# Without any team key nobody could log in: the plan fails instead.
run "no_team_keys_fails" {
  command = plan

  variables {
    team_keys_dir = "tests/fixtures/empty"
  }

  expect_failures = [cloudstack_instance.vm]
}
