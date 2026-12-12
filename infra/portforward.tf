# Port forwards of the Stage 2 IP. Not cloudstack_port_forward: in provider 0.7.0
# it looks the VMs up outside the project and finds none (first apply 12.12.;
# upstream issue #355). scripts/port_forward.sh makes the forwards of the IP
# exactly this set, like managed = true: a forward added by hand is removed at the
# next change. It never opens the firewall (openfirewall=false), so only
# firewall.tf opens ports. Provisioners run only on create, so any change (a
# replaced VM has a new id) must replace this resource (triggers_replace): the
# destroy removes the old forwards, the create sets the new ones.
locals {
  port_forward = {
    ip_address_id = cloudstack_network.s2.source_nat_ip_id
    project       = var.project
    forwards = [
      for f in local.forwards : {
        protocol           = "tcp"
        public_port        = f.port
        public_end_port    = f.end_port
        private_port       = f.port
        private_end_port   = f.end_port
        virtual_machine_id = cloudstack_instance.vm[f.vm].id
      }
    ]
  }
}

resource "terraform_data" "port_forward" {
  input            = local.port_forward
  triggers_replace = local.port_forward

  provisioner "local-exec" {
    command = "${path.module}/scripts/port_forward.sh"
    environment = {
      IP_ID      = self.input.ip_address_id
      PROJECT_ID = self.input.project
      FORWARDS   = jsonencode(self.input.forwards)
    }
  }

  provisioner "local-exec" {
    when    = destroy
    command = "${path.module}/scripts/port_forward.sh"
    environment = {
      IP_ID      = self.input.ip_address_id
      PROJECT_ID = self.input.project
      FORWARDS   = "[]"
    }
  }
}
