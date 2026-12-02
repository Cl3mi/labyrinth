variable "state_passphrase" {
  description = "Passphrase for state and plan encryption (TF_VAR_state_passphrase); kept in the password manager and the GitHub environment."
  type        = string
  sensitive   = true

  validation {
    condition     = length(var.state_passphrase) >= 16
    error_message = "state_passphrase must be at least 16 characters."
  }
}

variable "enable_prod" {
  description = "Create db-prod and app-prod. Off by default, so ops and app-staging can be built and verified first."
  type        = bool
  default     = false
}

variable "project" {
  description = "CloudStack project of the team."
  type        = string
  default     = "cd9db827-32a4-4680-a337-da9002ed7888"
}

variable "zone" {
  description = "CloudStack zone."
  type        = string
  default     = "15f6f0a7-389e-4ee7-b4fd-5036429aac48"
}

variable "template" {
  description = "VM template: Ubuntu 24.04."
  type        = string
  default     = "f512a94a-337b-4e5f-a19a-14ddf7ad28da"
}

variable "network_offering" {
  description = "Offering of the Stage 2 network (isolated, source NAT to the internet)."
  type        = string
  default     = "isolated-internet"
}

variable "team_keys_dir" {
  description = "Directory (relative to infra/) with one <user>.pub per team member; each becomes a sudo user on every VM."
  type        = string
  default     = "team-keys"
}

variable "deploy_keys_dir" {
  description = "Directory (relative to infra/) with the deploy keys staging.pub, production.pub and ops.pub (one per GitHub environment)."
  type        = string
  default     = "deploy-keys"
}
