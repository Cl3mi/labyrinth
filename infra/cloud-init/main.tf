# Renders the cloud-init user data of one Stage 2 VM. Used by the root module (one
# instance per VM) and by tests/boot/boot_local.sh (local QEMU boot with test keys),
# so the boot tests run exactly what the VMs get. The output contains public keys
# and configuration only, never a secret: secrets reach the VMs at deploy time.

terraform {
  required_version = ">= 1.10.0"
}

variable "name" {
  description = "VM name: ops, app-staging, db-prod or app-prod."
  type        = string
}

variable "template" {
  description = "Template: app, db or ops."
  type        = string

  validation {
    condition     = contains(["app", "db", "ops"], var.template)
    error_message = "template must be app, db or ops."
  }
}

variable "env" {
  description = "Environment of the VM: prod, staging or ops (deploy/envs/<env>.json for app and db)."
  type        = string
}

variable "vm_ip" {
  description = "Internal address of the VM."
  type        = string
}

variable "data_disk" {
  description = "The VM has a data volume: mount it at /srv/data (fail-closed: Docker starts only with it)."
  type        = bool
}

variable "swap" {
  description = "Create a 1 GB swap file."
  type        = bool
}

variable "team_keys" {
  description = "Team members: user name => SSH public key."
  type        = map(string)
}

variable "deploy_key" {
  description = "SSH public key of the deploy user (the environment's key, used by the runner on ops)."
  type        = string
}

locals {
  ops_ip   = "10.1.2.10"
  vpn_cidr = "10.98.0.0/16"
  # bridge network of the ops stack (deploy/ops/compose.yml): Prometheus and
  # Alertmanager reach the exporters on the ops host itself from there
  ops_bridge = "172.30.84.0/24"

  # Docker CE: one major version, upgrades within it only
  docker_major = "29"

  # GitHub Actions runner, installed on ops but not registered (that needs a
  # registration token and happens by hand). Checksum from the release notes,
  # equal to the asset digest GitHub publishes.
  runner_version = "2.338.2"
  runner_sha256  = "baebf204307bac6193480852732f0aba2ae97b6c5597c244f4d5558390147c40"

  # the deploy key works only from ops, and only for commands
  deploy_key_options = "from=\"${local.ops_ip}\",no-agent-forwarding,no-port-forwarding,no-pty"

  repo_deploy = "${path.module}/../../deploy"
  envs        = var.template == "ops" ? {} : jsondecode(file("${local.repo_deploy}/envs/${var.env}.json"))
  game_first  = var.template == "app" ? tonumber(local.envs.base_port) : 0
  game_last   = var.template == "app" ? tonumber(local.envs.base_port) + tonumber(local.envs.instance_count) - 1 : 0
  game_ports  = local.game_first == local.game_last ? tostring(local.game_first) : "${local.game_first}:${local.game_last}"
  # the app host that may reach the database (deploy/envs/prod.json internal_ip)
  db_client = var.template == "db" ? local.envs.internal_ip : ""

  # Host firewall (ufw, default deny inbound): port, source, reason. Services that
  # are reachable from the network use the host network, so ufw is the only
  # firewall in front of them.
  ufw_rules = concat(
    [{ port = "22", from = local.ops_ip, why = "SSH from ops (bastion, deploy)" }],
    var.template == "ops" ? [
      { port = "22", from = local.vpn_cidr, why = "SSH from the VPN (bastion, public port forward)" },
      { port = "3000", from = local.vpn_cidr, why = "Grafana from the VPN (public port forward)" },
      { port = "3100", from = "10.1.2.0/24", why = "Loki push from Alloy on the Stage 2 VMs" },
      { port = "9100", from = local.ops_bridge, why = "node-exporter for Prometheus (ops bridge)" },
      { port = "8080", from = local.ops_bridge, why = "cAdvisor for Prometheus (ops bridge)" },
      { port = "3100", from = local.ops_bridge, why = "Loki for Prometheus and Grafana (ops bridge)" },
      { port = "12345", from = local.ops_bridge, why = "Alloy metrics for Prometheus (ops bridge)" },
    ] : [],
    var.template == "app" ? concat(
      [
        { port = local.game_ports, from = local.vpn_cidr, why = "game ports from the VPN (public port forward)" },
        { port = local.game_ports, from = local.ops_ip, why = "game ports from ops (probes, remote checks)" },
        { port = "9100", from = local.ops_ip, why = "node-exporter for Prometheus" },
        { port = "8899", from = local.ops_ip, why = "Traefik metrics for Prometheus" },
      ],
      try(local.envs.cadvisor, false) ? [{ port = "8080", from = local.ops_ip, why = "cAdvisor for Prometheus" }] : [],
      try(local.envs.alloy, false) ? [{ port = "12345", from = local.ops_ip, why = "Alloy metrics for Prometheus" }] : [],
    ) : [],
    var.template == "db" ? concat(
      [
        { port = "5432", from = local.db_client, why = "Postgres from the app host" },
        { port = "9100", from = local.ops_ip, why = "node-exporter for Prometheus" },
        { port = "9187", from = local.ops_ip, why = "postgres-exporter for Prometheus" },
      ],
      # deploy.sh runs Alloy on the database VM where the environment has "alloy"
      try(local.envs.alloy, false) ? [{ port = "12345", from = local.ops_ip, why = "Alloy metrics for Prometheus" }] : [],
    ) : [],
  )

  # Directories outside the data volume: path, owner, mode.
  host_dirs = concat(
    [
      { path = "/var/lib/node_exporter/textfile", owner = "deploy", mode = "0755" },
      { path = "/home/deploy/labyrinth", owner = "deploy", mode = "0755" },
      # systemd units of the deploy, installed by team02-install-units
      { path = "/opt/labyrinth/units", owner = "deploy", mode = "0755" },
    ],
    var.template == "app" ? [
      { path = "/etc/labyrinth", owner = "deploy", mode = "0755" },
      { path = "/opt/labyrinth/autoscaler", owner = "deploy", mode = "0755" },
    ] : [],
  )

  # Directories on the data volume that the stacks bind-mount (they must exist with
  # these owners, or Compose refuses to create the container): path, owner, mode.
  data_dirs = !var.data_disk ? [] : var.template == "ops" ? [
    { path = "/srv/data/prometheus", owner = "65534:65534", mode = "0755" },
    { path = "/srv/data/prometheus-targets", owner = "deploy:deploy", mode = "0755" },
    { path = "/srv/data/alertmanager", owner = "65534:65534", mode = "0755" },
    { path = "/srv/data/alertmanager-secret", owner = "deploy:deploy", mode = "0700" },
    { path = "/srv/data/loki", owner = "10001:10001", mode = "0755" },
    { path = "/srv/data/grafana", owner = "472:472", mode = "0755" },
    ] : [
    # Postgres (db-prod, and the staging Postgres container on app-staging)
    { path = "/srv/data/postgres", owner = "70:70", mode = "0700" },
  ]

  allow_users = concat(sort(keys(var.team_keys)), ["deploy"], var.template == "ops" ? ["runner"] : [])

  users = concat(
    [for u in sort(keys(var.team_keys)) : {
      name                = u
      groups              = "sudo"
      sudo                = "ALL=(ALL) NOPASSWD:ALL"
      shell               = "/bin/bash"
      lock_passwd         = true
      ssh_authorized_keys = [var.team_keys[u]]
    }],
    [{
      name                = "deploy"
      groups              = "docker"
      shell               = "/bin/bash"
      lock_passwd         = true
      ssh_authorized_keys = ["${local.deploy_key_options} ${var.deploy_key}"]
    }],
    var.template == "ops" ? [{
      # runs the GitHub Actions runner: no Docker group, no sudo, no SSH key
      name        = "runner"
      shell       = "/bin/bash"
      lock_passwd = true
    }] : [],
  )

  sshd_config = <<-EOT
    # Stage 2 SSH policy (cloud-init). Files in sshd_config.d are read in order and
    # the first value wins, so this file overrides 50-cloud-init.conf.
    PasswordAuthentication no
    KbdInteractiveAuthentication no
    AuthenticationMethods publickey
    PermitRootLogin no
    PermitEmptyPasswords no
    X11Forwarding no
    MaxAuthTries 3
    AllowUsers ${join(" ", local.allow_users)}
  EOT

  files = concat(
    [
      { path = "/etc/team02/name", permissions = "0644", content = "${var.name}\n" },
      {
        path        = "/etc/team02/ufw.rules"
        permissions = "0644"
        content     = join("", [for r in local.ufw_rules : "${r.port} ${r.from} ${r.why}\n"])
      },
      {
        path        = "/etc/team02/host-dirs"
        permissions = "0644"
        content     = join("", [for d in local.host_dirs : "${d.path} ${d.owner} ${d.mode}\n"])
      },
      { path = "/etc/ssh/sshd_config.d/10-team02.conf", permissions = "0644", content = local.sshd_config },
      {
        path        = "/etc/docker/daemon.json"
        permissions = "0644"
        # tag={{.Name}}: Alloy labels each log line with the container name from it
        content = "${jsonencode({
          "log-driver"   = "json-file"
          "log-opts"     = { "max-size" = "10m", "max-file" = "3", "tag" = "{{.Name}}" }
          "live-restore" = true
        })}\n"
      },
      {
        path        = "/etc/apt/preferences.d/docker-ce"
        permissions = "0644"
        content     = "Package: docker-ce docker-ce-cli docker-ce-rootless-extras\nPin: version 5:${local.docker_major}.*\nPin-Priority: 1001\n"
      },
      {
        path        = "/etc/apt/apt.conf.d/20auto-upgrades"
        permissions = "0644"
        content     = "APT::Periodic::Update-Package-Lists \"1\";\nAPT::Periodic::Unattended-Upgrade \"1\";\n"
      },
      { path = "/usr/local/sbin/team02-setup", permissions = "0755", content = file("${path.module}/setup.sh") },
      # the deploy installs its systemd units (backups, autoscaler) with exactly
      # this one root command; setup.sh checks the sudoers file with visudo
      { path = "/usr/local/sbin/team02-install-units", permissions = "0755", owner = "root:root", content = file("${path.module}/install-units.sh") },
      # the deploy's host audit reads the SSH policy and the ufw rules with this
      # read-only command (both need root)
      { path = "/usr/local/sbin/team02-host-facts", permissions = "0755", owner = "root:root", content = file("${path.module}/host-facts.sh") },
      {
        path        = "/etc/sudoers.d/team02-deploy"
        permissions = "0440"
        owner       = "root:root"
        content     = "# deploy: only the unit installer and the host facts, both without arguments\ndeploy ALL=(root) NOPASSWD: /usr/local/sbin/team02-install-units \"\", /usr/local/sbin/team02-host-facts \"\"\n"
      },
      # root filesystem metrics for node-exporter's textfile collector, the same
      # files as in deploy/agents (the deploy later copies the same script there)
      {
        path        = "/etc/systemd/system/labyrinth-rootfs-metrics.service"
        permissions = "0644"
        content     = file("${local.repo_deploy}/agents/labyrinth-rootfs-metrics.service")
      },
      {
        path        = "/etc/systemd/system/labyrinth-rootfs-metrics.timer"
        permissions = "0644"
        content     = file("${local.repo_deploy}/agents/labyrinth-rootfs-metrics.timer")
      },
      {
        path        = "/home/deploy/labyrinth/agents/rootfs_metrics.sh"
        permissions = "0755"
        owner       = "deploy:deploy"
        defer       = true
        content     = file("${local.repo_deploy}/agents/rootfs_metrics.sh")
      },
    ],
    var.data_disk ? [
      { path = "/usr/local/sbin/prepare-data.sh", permissions = "0755", content = file("${path.module}/prepare-data.sh") },
      {
        path        = "/etc/team02/data-dirs"
        permissions = "0644"
        content     = join("", [for d in local.data_dirs : "${d.path} ${d.owner} ${d.mode}\n"])
      },
      {
        path        = "/etc/systemd/system/team02-data.service"
        permissions = "0644"
        content     = <<-EOT
          # Mounts the data volume at /srv/data (prepare-data.sh), then starts Docker.
          # Retries every 15 s for ever: after a VM replacement the volume is attached
          # only after the new VM has booted.
          [Unit]
          Description=Team02: data volume at /srv/data, then Docker
          After=local-fs.target
          StartLimitIntervalSec=0

          [Service]
          Type=oneshot
          RemainAfterExit=yes
          ExecStart=/usr/local/sbin/prepare-data.sh ${var.name}
          ExecStartPost=/bin/systemctl --no-block start docker.service
          Restart=on-failure
          RestartSec=15s

          [Install]
          WantedBy=multi-user.target
        EOT
      },
      {
        path        = "/etc/systemd/system/docker.service.d/10-data-volume.conf"
        permissions = "0644"
        content     = <<-EOT
          # Docker (and with it Postgres or the monitoring stack) never starts without
          # the data volume: an empty database or empty monitoring data on the root
          # disk would look healthy and silently diverge from the real data.
          [Unit]
          RequiresMountsFor=/srv/data
          ConditionPathIsMountPoint=/srv/data
        EOT
      },
    ] : [],
    var.template == "ops" ? [
      { path = "/usr/local/sbin/team02-install-runner", permissions = "0755", content = file("${path.module}/install-runner.sh") },
    ] : [],
  )

  common = yamlencode(merge({
    hostname          = "team02-${var.name}"
    preserve_hostname = false
    users             = local.users
    disable_root      = true
    ssh_pwauth        = false
    apt = {
      sources = {
        "docker.list" = {
          source = "deb [arch=amd64 signed-by=$KEY_FILE] https://download.docker.com/linux/ubuntu $RELEASE stable"
          key    = file("${path.module}/docker-apt-key.asc")
        }
      }
    }
    package_update = true
    packages = [
      "docker-ce", "docker-ce-cli", "containerd.io", "docker-compose-plugin",
      "age", "ufw", "unattended-upgrades", "python3",
    ]
    write_files = local.files
    }, var.swap ? {
    # 1 GB swap (not on the game host, where latency matters)
    swap = { filename = "/swapfile", size = 1073741824 }
  } : {}))

  user_data = templatefile("${path.module}/${var.template}.yaml.tftpl", {
    common         = local.common
    name           = var.name
    env            = var.env
    runner_version = local.runner_version
    runner_sha256  = local.runner_sha256
  })
}

output "user_data" {
  description = "The rendered cloud-config."
  value       = local.user_data
}
