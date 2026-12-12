# Deploy keys

The public half of the SSH key the pipeline uses to log in as `deploy`, one per
GitHub environment:

| File | Environment | VMs |
|---|---|---|
| `staging.pub` | `staging` | app-staging |
| `production.pub` | `production` | app-prod, db-prod |
| `ops.pub` | `ops` | ops |

The private halves are GitHub environment secrets only. cloud-init writes each key
with `from="10.1.2.10",no-agent-forwarding,no-port-forwarding,no-pty`: it works
only from the runner on ops and only for commands. `deploy` is in the `docker`
group; its only sudo rights are the two root helpers `team02-install-units` and
`team02-host-facts`, without arguments. The plan fails for a VM whose key file is
missing.
