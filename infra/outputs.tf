output "public_ip" {
  description = "The Stage 2 source-NAT IP (<s2-ip>): goes into deploy/envs/*.json as public_ip."
  value       = cloudstack_network.s2.source_nat_ip_address
}

output "network_id" {
  description = "ID of the Stage 2 network."
  value       = cloudstack_network.s2.id
}

output "vm_ips" {
  description = "Internal address of each VM."
  value       = { for k, v in cloudstack_instance.vm : k => v.ip_address }
}

output "user_data_hash" {
  description = "SHA-256 of each VM's user data without the team users; a change replaces the VM."
  value       = { for k, v in terraform_data.user_data : k => v.input }
}
