locals {
  # Every Stage 2 VM. prod = created only with enable_prod. data_disk = disk
  # offering of the data volume (null: none). deploy_env = the GitHub environment
  # whose deploy key may log in as `deploy`.
  vms = {
    "ops" = {
      template   = "ops"
      env        = "ops"
      ip         = "10.1.2.10"
      offering   = "s2.2c2g"
      data_disk  = "d1.20"
      snapshots  = false
      swap       = true
      deploy_env = "ops"
      prod       = false
    }
    "app-staging" = {
      template   = "app"
      env        = "staging"
      ip         = "10.1.2.30"
      offering   = "s2.1c1g"
      data_disk  = "d1.10"
      snapshots  = true
      swap       = true
      deploy_env = "staging"
      prod       = false
    }
    "db-prod" = {
      template   = "db"
      env        = "prod"
      ip         = "10.1.2.21"
      offering   = "s2.1c1g"
      data_disk  = "d1.10"
      snapshots  = true
      swap       = true
      deploy_env = "production"
      prod       = true
    }
    "app-prod" = {
      template   = "app"
      env        = "prod"
      ip         = "10.1.2.20"
      offering   = "s2.2c4g"
      data_disk  = null
      snapshots  = false
      swap       = false # game latency: never swap on the game host
      deploy_env = "production"
      prod       = true
    }
  }

  active_vms = { for k, v in local.vms : k => v if var.enable_prod || !v.prod }

  team_keys_path   = "${path.module}/${var.team_keys_dir}"
  deploy_keys_path = "${path.module}/${var.deploy_keys_dir}"

  team_keys = {
    for f in fileset(local.team_keys_path, "*.pub") :
    trimsuffix(f, ".pub") => trimspace(file("${local.team_keys_path}/${f}"))
  }
  deploy_keys = {
    for env in ["staging", "production", "ops"] :
    env => fileexists("${local.deploy_keys_path}/${env}.pub") ? trimspace(file("${local.deploy_keys_path}/${env}.pub")) : ""
  }

  # Public ports on the Stage 2 IP (firewall source: the VPN only). A forward
  # exists only while its VM exists, and the firewall opens exactly the
  # forwarded ports.
  vpn_cidr = "10.98.0.0/16"
  forwards = [
    for f in [
      { vm = "app-prod", port = 9082, end_port = 9091 },    # prod game instances #1-#10
      { vm = "app-staging", port = 9182, end_port = 9182 }, # staging game instance
      { vm = "ops", port = 22, end_port = 22 },             # bastion SSH
      { vm = "ops", port = 3000, end_port = 3000 },         # Grafana
    ] : f if contains(keys(local.active_vms), f.vm)
  ]
}
