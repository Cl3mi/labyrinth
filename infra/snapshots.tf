# Daily volume snapshots of the database volumes at 03:30 Vienna time (after the
# 03:00 dump), 7 kept. Not cloudstack_snapshot_policy: in provider 0.7.0 it has no
# project argument, reads the new policy back outside the project and fails the
# apply (first apply 12.12.). scripts/snapshot_policy.sh lists in the project and
# creates only what is missing; the policy goes with the volume when that is
# destroyed. Provisioners run only on create, so a change (a new volume id when
# the data disk is replaced) replaces the resource (triggers_replace) and runs the
# script again.
locals {
  snapshot_policy = {
    for k, v in local.active_vms : k => {
      volume_id     = cloudstack_disk.data[k].id
      project       = var.project
      interval_type = "DAILY"
      schedule      = "30:03" # MM:HH
      timezone      = "Europe/Vienna"
      max_snaps     = 7
    } if v.snapshots
  }
}

resource "terraform_data" "snapshot_policy" {
  for_each = local.snapshot_policy

  input            = each.value
  triggers_replace = each.value

  provisioner "local-exec" {
    command = "${path.module}/scripts/snapshot_policy.sh"
    environment = {
      VOLUME_ID     = self.input.volume_id
      PROJECT_ID    = self.input.project
      INTERVAL_TYPE = self.input.interval_type
      SCHEDULE      = self.input.schedule
      TIMEZONE      = self.input.timezone
      MAX_SNAPS     = self.input.max_snaps
    }
  }
}
