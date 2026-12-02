# Port forwards of the Stage 2 IP. The provider creates them without opening the
# firewall (openfirewall=false), so only firewall.tf opens ports. managed = true:
# forwards added by hand are removed at the next apply.
resource "cloudstack_port_forward" "s2" {
  ip_address_id = cloudstack_network.s2.source_nat_ip_id
  managed       = true

  dynamic "forward" {
    for_each = local.forwards
    content {
      protocol           = "tcp"
      public_port        = forward.value.port
      public_end_port    = forward.value.end_port
      private_port       = forward.value.port
      private_end_port   = forward.value.end_port
      virtual_machine_id = cloudstack_instance.vm[forward.value.vm].id
    }
  }
}
