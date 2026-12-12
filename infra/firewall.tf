# Public firewall of the Stage 2 IP: the forwarded ports, from the VPN only.
# managed = true: the IP belongs to Stage 2 alone, so a rule added by hand is
# removed at the next apply.
resource "cloudstack_firewall" "s2" {
  ip_address_id = cloudstack_network.s2.source_nat_ip_id
  managed       = true

  rule {
    cidr_list = [local.vpn_cidr]
    protocol  = "tcp"
    ports     = [for f in local.forwards : f.port == f.end_port ? tostring(f.port) : "${f.port}-${f.end_port}"]
  }
}
