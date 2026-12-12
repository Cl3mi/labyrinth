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
    condition     = toset(keys(terraform_data.snapshot_policy)) == toset(["app-staging"])
    error_message = "expected a snapshot policy for app-staging only, got ${join(",", keys(terraform_data.snapshot_policy))}"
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
    condition     = toset(keys(terraform_data.snapshot_policy)) == toset(["db-prod", "app-staging"])
    error_message = "expected snapshot policies for db-prod and app-staging, got ${join(",", keys(terraform_data.snapshot_policy))}"
  }
  assert {
    condition = alltrue([for k, v in terraform_data.snapshot_policy :
      v.input.interval_type == "DAILY" && v.input.schedule == "30:03" && v.input.timezone == "Europe/Vienna" && v.input.max_snaps == 7
    && v.input.volume_id == cloudstack_disk.data[k].id && v.input.project == var.project])
    error_message = "snapshot policies must be DAILY 30:03 Europe/Vienna, max_snaps 7, on the VM's data disk, in the team project"
  }

  # the forwards are listed in the team project (cloudstack_port_forward 0.7.0
  # looks the VMs up outside it and finds none: first apply 12.12., upstream #355)
  assert {
    condition     = terraform_data.port_forward.input.project == var.project
    error_message = "the port forwards must name the team project"
  }

  # provisioners run only on create: any change of the wanted forwards or policies
  # (a replaced VM or disk has a new id) must replace the resource, or the scripts
  # never run again (plan of 12.12. showed an in-place update)
  assert {
    condition     = terraform_data.port_forward.triggers_replace == terraform_data.port_forward.input
    error_message = "terraform_data.port_forward must be replaced when its input changes (triggers_replace = input)"
  }
  assert {
    condition     = alltrue([for k, v in terraform_data.snapshot_policy : v.triggers_replace == v.input])
    error_message = "terraform_data.snapshot_policy must be replaced when its input changes (triggers_replace = input)"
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
    condition     = terraform_data.port_forward.input.ip_address_id == cloudstack_network.s2.source_nat_ip_id
    error_message = "the port forwards must be on the Stage 2 source-NAT IP"
  }
  assert {
    condition = toset([for f in terraform_data.port_forward.input.forwards :
      "${f.protocol} ${f.public_port}-${f.public_end_port} ${f.virtual_machine_id}:${f.private_port}-${f.private_end_port}"]) == toset([
      "tcp 9082-9091 ${cloudstack_instance.vm["app-prod"].id}:9082-9091",
      "tcp 9182-9182 ${cloudstack_instance.vm["app-staging"].id}:9182-9182",
      "tcp 22-22 ${cloudstack_instance.vm["ops"].id}:22-22",
      "tcp 3000-3000 ${cloudstack_instance.vm["ops"].id}:3000-3000",
    ])
    error_message = "port forwards: expected exactly 9082-9091 -> app-prod, 9182 -> app-staging, 22 and 3000 -> ops, got ${jsonencode([for f in terraform_data.port_forward.input.forwards : "${f.public_port}-${f.public_end_port}"])}"
  }

  assert {
    condition     = output.public_ip == "192.0.2.10"
    error_message = "output public_ip must be the network's source-NAT address, got ${output.public_ip}"
  }

  # Stage 1 is never referenced: no configured value of any planned resource and
  # no user data contains a Stage 1 identifier (tools/stage1-ids.txt, kept
  # outside infra/; it lists the Stage 1 address too) or the name
  # team02-game-01. Only configured values: computed attributes are unknown in a
  # plan, and an unknown would make the whole condition unknown.
  assert {
    condition = length([
      for needle in concat(
        [for l in split("\n", file("../tools/stage1-ids.txt")) : split(" ", trimspace(l))[1] if length(split(" ", trimspace(l))) >= 2 && !startswith(trimspace(l), "#")],
        ["team02-game-01"],
        ) : needle if strcontains(join(" ", flatten([
          [for a in ["name", "display_text", "cidr", "gateway", "network_offering", "zone", "project"] : cloudstack_network.s2[a]],
          [for v in cloudstack_instance.vm : [v.name, v.display_name, v.template, v.zone, v.project, v.network_id, v.ip_address, v.service_offering]],
          [for v in cloudstack_disk.data : [v.name, v.disk_offering, v.zone, v.project, v.virtual_machine_id]],
          [for v in terraform_data.snapshot_policy : [v.input.volume_id, v.input.schedule, v.input.timezone]],
          cloudstack_firewall.s2.ip_address_id, [for r in cloudstack_firewall.s2.rule : concat(tolist(r.cidr_list), tolist(r.ports))],
          terraform_data.port_forward.input.ip_address_id, [for f in terraform_data.port_forward.input.forwards : f.virtual_machine_id],
          [for k, m in module.cloud_init : m.user_data],
      ])), needle)
    ]) == 0
    error_message = "a planned resource references Stage 1 (an identifier from tools/stage1-ids.txt or team02-game-01)"
  }
  # ... and the identifier list is not empty (the check above would pass vacuously)
  assert {
    condition     = length(regexall("(?m)^ip [0-9a-f-]{36}$", file("../tools/stage1-ids.txt"))) == 1 && length(cloudstack_instance.vm) > 0
    error_message = "tools/stage1-ids.txt must list the Stage 1 IP ID"
  }

  # user data: nothing secret-looking. The regex is case-sensitive on purpose:
  # sshd options such as "PasswordAuthentication no" are expected and harmless.
  # Known harmless words are removed first:
  # "alertmanager-secret" is the name of a directory on ops (the webhook URL file
  # is written there at deploy time, never by cloud-init).
  assert {
    condition = alltrue([for k, v in module.cloud_init :
    length(regexall("password|secret|token|BEGIN .*PRIVATE KEY", replace(v.user_data, "alertmanager-secret", ""))) == 0])
    error_message = "user_data matches password|secret|token|BEGIN .*PRIVATE KEY in: ${join(",", [for k, v in module.cloud_init : k if length(regexall("password|secret|token|BEGIN .*PRIVATE KEY", replace(v.user_data, "alertmanager-secret", ""))) > 0])}"
  }
  # CloudStack takes at most 32768 characters of base64 user data; the instances
  # get the cloud-config gzipped and base64-encoded
  assert {
    condition     = alltrue([for k, v in cloudstack_instance.vm : v.user_data == base64gzip(module.cloud_init[k].user_data) && length(v.user_data) <= 32768])
    error_message = "instance user_data must be base64gzip of the cloud-config and at most 32768 characters: ${jsonencode({ for k, v in cloudstack_instance.vm : k => length(v.user_data) })}"
  }
  # the user data hash that replaces the VM when it changes: the user data
  # rendered without team keys (team users are synced on running VMs by
  # scripts/team_users.sh), while the instance itself gets every current key
  assert {
    condition     = alltrue([for k, v in cloudstack_instance.vm : terraform_data.user_data[k].input == sha256(module.cloud_init_hash[k].user_data)])
    error_message = "terraform_data.user_data must hold sha256 of each VM's user data rendered without team keys"
  }
  assert {
    condition = alltrue([for k, m in module.cloud_init_hash :
      !strcontains(m.user_data, "fixture-alice") && !strcontains(m.user_data, "fixture-bob") && strcontains(m.user_data, "AllowUsers deploy")
    && strcontains(module.cloud_init[k].user_data, "fixture-alice") && strcontains(module.cloud_init[k].user_data, "AllowUsers alice bob deploy")])
    error_message = "the hashed user data must not contain the team keys, the instance's user data must contain all of them"
  }
  assert {
    condition     = output.user_data_hash == { for k, v in terraform_data.user_data : k => v.input }
    error_message = "output user_data_hash must show each VM's replacement hash"
  }
  # host firewall: the game ports per environment, as ufw writes them
  assert {
    condition     = strcontains(module.cloud_init["app-staging"].user_data, "9182 10.98.0.0/16 ") && strcontains(module.cloud_init["app-prod"].user_data, "9082:9091 10.98.0.0/16 ") && !strcontains(module.cloud_init["app-staging"].user_data, "9182:9182")
    error_message = "ufw game port rules: expected 9182 on app-staging and 9082:9091 on app-prod"
  }
  # Alloy's metrics (LogsDropped): reachable from Prometheus on every VM that runs
  # Alloy (ops from its own bridge network), not on app-staging (no Alloy there)
  assert {
    condition     = strcontains(module.cloud_init["ops"].user_data, "12345 172.30.84.0/24 ") && strcontains(module.cloud_init["db-prod"].user_data, "12345 10.1.2.10 ") && strcontains(module.cloud_init["app-prod"].user_data, "12345 10.1.2.10 ") && !strcontains(module.cloud_init["app-staging"].user_data, "12345 ")
    error_message = "ufw Alloy rules: expected 12345 from the ops bridge on ops and from 10.1.2.10 on db-prod and app-prod, none on app-staging"
  }
  # deploy keys: one per environment, restricted to the ops address
  assert {
    condition = alltrue([for k, v in module.cloud_init :
    strcontains(v.user_data, "from=\\\"10.1.2.10\\\",no-agent-forwarding,no-port-forwarding,no-pty ssh-ed25519")])
    error_message = "every VM must carry a restricted deploy key"
  }
  assert {
    condition     = strcontains(module.cloud_init["app-prod"].user_data, "fixture-deploy-production") && strcontains(module.cloud_init["app-staging"].user_data, "fixture-deploy-staging") && strcontains(module.cloud_init["ops"].user_data, "fixture-deploy-ops") && !strcontains(module.cloud_init["app-staging"].user_data, "fixture-deploy-production")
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

# Baseline for the two runs below: the hashes alone, applied against the mock
# provider, so the output is a known value (a plan-only run hands its outputs on
# as unknown). Only terraform_data is targeted: nothing with prevent_destroy is
# created, so the test can clean up.
run "hash_baseline" {
  command = apply

  variables {
    enable_prod = true
  }

  plan_options {
    target = [terraform_data.user_data]
  }
}

# Adding or removing a team key never replaces a VM: the hash stays the same
# (scripts/team_users.sh brings running VMs up to date), while the instances'
# user data carries the current keys for new or rebuilt VMs.
run "team_keys_change_keeps_hash" {
  command = plan

  variables {
    enable_prod   = true
    team_keys_dir = "tests/fixtures/team-keys-one"
    baseline_hash = run.hash_baseline.user_data_hash
  }

  assert {
    condition     = output.user_data_hash == var.baseline_hash
    error_message = "removing a team key changed the user data hash (would replace VMs): ${jsonencode(output.user_data_hash)} vs ${jsonencode(var.baseline_hash)}"
  }
  assert {
    condition = length(module.cloud_init) == 4 && alltrue([for k, m in module.cloud_init :
    strcontains(m.user_data, "AllowUsers alice deploy") && strcontains(m.user_data, "fixture-alice") && !strcontains(m.user_data, "fixture-bob")])
    error_message = "the user data the instances get must carry exactly the current team keys (alice only)"
  }
}

# Any other change of the user data still changes the hash (here: other deploy
# keys), so the VM is replaced as before.
run "other_change_changes_hash" {
  command = plan

  variables {
    enable_prod     = true
    deploy_keys_dir = "tests/fixtures/deploy-keys-alt"
    baseline_hash   = run.hash_baseline.user_data_hash
  }

  assert {
    condition     = length(output.user_data_hash) == 4 && alltrue([for k, h in output.user_data_hash : h != var.baseline_hash[k]])
    error_message = "a changed deploy key must change every VM's user data hash: ${jsonencode(output.user_data_hash)} vs ${jsonencode(var.baseline_hash)}"
  }
}
