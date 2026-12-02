# Daily volume snapshots of the database volumes at 03:30 Vienna time (after the
# 03:00 dump), 7 kept.
resource "cloudstack_snapshot_policy" "data" {
  for_each = { for k, v in local.active_vms : k => v if v.snapshots }

  volume_id     = cloudstack_disk.data[each.key].id
  interval_type = "DAILY"
  schedule      = "30:03" # MM:HH
  timezone      = "Europe/Vienna"
  max_snaps     = 7
}
