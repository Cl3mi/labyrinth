# API URL and keys come from CLOUDSTACK_API_URL, CLOUDSTACK_API_KEY and
# CLOUDSTACK_SECRET_KEY in the environment (GitHub environment secrets in the
# pipeline), so nothing secret is in this repository or in a tfvars file.
provider "cloudstack" {}
