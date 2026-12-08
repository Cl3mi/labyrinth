# Cloud-init user data per VM (infra/cloud-init). The same module renders it for
# the local boot tests (tests/boot/boot_local.sh), so what boots in QEMU is what
# the VMs get.
module "cloud_init" {
  source   = "./cloud-init"
  for_each = local.active_vms

  name       = each.key
  template   = each.value.template
  env        = each.value.env
  vm_ip      = each.value.ip
  data_disk  = each.value.data_disk != null
  swap       = each.value.swap
  team_keys  = local.team_keys
  deploy_key = local.deploy_keys[each.value.deploy_env]
}

# The same user data without the team users, only for the hash below. Team users
# (infra/team-keys/) change whenever someone joins or leaves; replacing every VM
# for that would cost the data on it and a maintenance window. Running VMs get
# them from scripts/team_users.sh instead; new or rebuilt VMs get every current
# key from the instance's user data above.
module "cloud_init_hash" {
  source   = "./cloud-init"
  for_each = local.active_vms

  name       = each.key
  template   = each.value.template
  env        = each.value.env
  vm_ip      = each.value.ip
  data_disk  = each.value.data_disk != null
  swap       = each.value.swap
  team_keys  = {}
  deploy_key = local.deploy_keys[each.value.deploy_env]
}

# Holds the hash of each VM's user data (without the team users, see above). User
# data is applied once at the first boot, so a change must replace the VM
# (replace_triggered_by below) rather than be patched in place; the plan then
# shows a replacement, which plan_guard.sh refuses for the prod VMs unless
# explicitly allowed.
resource "terraform_data" "user_data" {
  for_each = local.active_vms
  input    = sha256(module.cloud_init_hash[each.key].user_data)
}

resource "cloudstack_instance" "vm" {
  for_each = local.active_vms

  name             = "team02-${each.key}"
  display_name     = "team02-${each.key}"
  service_offering = each.value.offering
  template         = var.template
  zone             = var.zone
  project          = var.project
  network_id       = cloudstack_network.s2.id
  ip_address       = each.value.ip
  # gzip + base64: CloudStack takes at most 32 KB of base64 user data, the plain
  # cloud-config of ops is about 25 KB; cloud-init unpacks gzip by itself
  user_data = base64gzip(module.cloud_init[each.key].user_data)

  # a replacement destroys the old VM completely before the new one is created:
  # the RAM limit leaves no room for both
  expunge = true

  lifecycle {
    replace_triggered_by = [terraform_data.user_data[each.key]]
    # the provider reads user data back from the API; changes are handled only
    # through the hash above (replacement), never by an in-place update that
    # would stop and start the VM
    ignore_changes = [user_data]

    precondition {
      condition     = length(local.team_keys) > 0
      error_message = "No team keys in ${var.team_keys_dir}/ (<user>.pub): nobody could log in to the VMs."
    }
    precondition {
      condition     = alltrue([for u in keys(local.team_keys) : can(regex("^[a-z][a-z0-9-]{0,30}$", u)) && !contains(["root", "deploy", "runner", "ubuntu"], u)])
      error_message = "Team key file names must be <user>.pub with a lower-case user name that is not root, deploy, runner or ubuntu."
    }
    precondition {
      condition     = local.deploy_keys[each.value.deploy_env] != ""
      error_message = "Missing deploy key ${var.deploy_keys_dir}/${each.value.deploy_env}.pub for ${each.key}."
    }
  }
}
