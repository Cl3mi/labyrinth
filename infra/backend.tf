# Remote state in the cloud's S3 (path-style endpoint), locked with an S3 lock
# file, encrypted by OpenTofu itself before it leaves the machine: the state holds
# every resource ID and the rendered user data, and the bucket is shared storage.
# Credentials come from AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY in the
# environment (GitHub environment secrets in the pipeline), never from a file here.
# The passphrase is TF_VAR_state_passphrase; without it neither state nor plan
# files can be read or written (enforced).
terraform {
  backend "s3" {
    bucket         = "team02-tfstate"
    key            = "stufe2/terraform.tfstate"
    region         = "us-east-1"
    use_lockfile   = true
    use_path_style = true
    endpoints = {
      s3 = "https://s3.cloud.dibse.at"
    }
    skip_credentials_validation = true
    skip_requesting_account_id  = true
    skip_metadata_api_check     = true
  }

  encryption {
    key_provider "pbkdf2" "state" {
      passphrase = var.state_passphrase
    }
    method "aes_gcm" "state" {
      keys = key_provider.pbkdf2.state
    }
    state {
      method   = method.aes_gcm.state
      enforced = true
    }
    plan {
      method   = method.aes_gcm.state
      enforced = true
    }
  }
}
