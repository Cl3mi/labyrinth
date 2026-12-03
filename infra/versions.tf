terraform {
  # use_lockfile (S3-native state locking) and state encryption need OpenTofu >= 1.10
  required_version = ">= 1.10.0"

  required_providers {
    cloudstack = {
      source  = "cloudstack/cloudstack"
      version = "= 0.7.0"
    }
  }
}
