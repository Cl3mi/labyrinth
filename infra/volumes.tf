# Data volumes (Postgres, monitoring data). They outlive VM replacements: a new VM
# gets the same volume attached and mounts it by its filesystem label.
resource "cloudstack_disk" "data" {
  for_each = { for k, v in local.active_vms : k => v if v.data_disk != null }

  name               = "team02-${each.key}-data"
  disk_offering      = each.value.data_disk
  attach             = true
  virtual_machine_id = cloudstack_instance.vm[each.key].id
  zone               = var.zone
  project            = var.project

  # No delete_protection: the platform does not allow updateVolume for team
  # accounts (API error 432, Task 16 Step 3, 12.12.). prevent_destroy and
  # plan_guard.sh (never deletes a disk) are the protection.
  lifecycle {
    prevent_destroy = true
  }
}
