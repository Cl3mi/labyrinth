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

  lifecycle {
    prevent_destroy = true
  }
}
