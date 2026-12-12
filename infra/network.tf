# The Stage 2 network with its own source-NAT IP. Stage 1's network and IP are
# not referenced anywhere in this configuration.
resource "cloudstack_network" "s2" {
  name             = "team02-s2"
  display_text     = "team02-s2 (Stage 2)"
  cidr             = "10.1.2.0/24"
  gateway          = "10.1.2.1"
  network_offering = var.network_offering
  zone             = var.zone
  project          = var.project

  # The provider associates one public IP with the new network; an isolated
  # network makes its first IP the source-NAT IP, exported as
  # source_nat_ip_id / source_nat_ip_address.
  source_nat_ip = true

  lifecycle {
    prevent_destroy = true
  }
}
