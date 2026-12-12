# Postmortem: container metrics missing in the cloud (12.12.2026)

Blameless. Written for PM-01 (`evidence/INDEX.md`): the most significant finding of
the Stage 2 verification day. Times in UTC; 14:48–15:50 from the run logs, the
later ones reconstructed from the session to within a few minutes.

## Summary

From the first ops deploy (12.12., 14:49) on, Prometheus received no per-container
series from cAdvisor on any cloud VM, although both cAdvisor targets were `up`.
Container CPU and memory panels in Grafana were empty, and the alert
`ContainerRestarting` (a crash loop of a game container) could not fire. Nothing
noticed it for about 1.5 hours; it was found by hand while collecting evidence for
the load test. No player-facing impact.

## Impact

- **SLIs:** none. `labyrinth:joinable:bool` and the move latency do not use
  cAdvisor; the WebSocket probe and `GameInstanceDown` worked throughout (O-01).
- **Observability:** no per-container CPU/RAM on ops (from 14:49) and app-prod
  (from 15:50; staging runs no cAdvisor); P-01 had to be reported with host-level CPU/RAM instead of per-container
  values.
- **Alerting:** `ContainerRestarting` was blind. A game container restarting in a loop
  would still have been caught by `GameInstanceDown`/`ContainerUnhealthy` if it stayed
  down, but not if it kept coming back between probes.

## Timeline

| Time | Event |
|---|---|
| 14:48 | First ops deploy. cAdvisor never becomes healthy (its health check asks `localhost`, it listens on the internal address); deploy fails. |
| 14:54 | Fix: health check URL; stack test changed to `127.0.0.2`. Ops deploy succeeds at 15:02, cAdvisor `healthy`, target `up`. Its log already shows `failed to identify the read-write layer ID`; nobody looked. |
| 15:50 | Prod live; app-prod's cAdvisor the same. Dashboards not opened yet. |
| 16:20 | While collecting P-01 resource data: `container_*` queries return nothing. Prometheus has no `container_*` series at all. |
| 16:30 | Cause found: Docker 29.10 on the VMs (fresh install) keeps images in the containerd store (`io.containerd.snapshotter.v1`); cAdvisor v0.53 cannot map containers there. The laptops run Docker upgraded from older versions with `overlay2`, so local tests never saw it. Upstream fix in cAdvisor v0.54 (containerd-snapshotter support). |
| 16:35 | A throwaway cAdvisor on app-prod to test the fix is refused (no ad-hoc privileged containers on prod). The QEMU boot level (fresh Docker = containerd store) reproduces it instead: new check RED. |
| 16:55 | cAdvisor v0.61.1 + containerd socket: boot check GREEN; the new image hard-codes `localhost` in its health check again: caught by the stack test on `127.0.0.2`, fixed with an own health check. Commit `e1b66f2`. |
| 17:25 | Alert `ContainerMetricsMissing` added; on the real prod data it finds both affected cAdvisors. |
| 18:06 | Fix and alert deployed (pre-merge deploy); container series arrive from ops and app-prod, the alert's expression is empty. |

## Causes

1. **Environment difference not tested:** Docker's default image store changed for
   fresh installs; laptops (upgraded) and VMs (fresh) differ. Every local test of
   cAdvisor ran on `overlay2`.
2. **The boot level did not run cAdvisor**, although it is the only test environment
   with a freshly installed Docker like the VMs.
3. **`up` looked healthy:** a scrape target that answers with only root-cgroup
   series is `up`; there was no alert for "reachable but empty".
4. **Logs not read after the first fix:** the error line was in cAdvisor's log at
   14:54, while attention was on the health check.

## What went well

- The evidence process (numbers per container were pre-registered for P-01) forced
  someone to look at the data.
- The boot level could reproduce the cloud environment, so the fix was tested
  without touching prod.
- The stack test change from the morning (`127.0.0.2`) caught the second health
  check regression before it reached the VMs.

## Actions

| # | Action | Status |
|---|---|---|
| 1 | cAdvisor v0.61.1 with the containerd socket, own health check (`deploy/agents/compose.yml`) | done (`e1b66f2`); reaches the cloud with the merge deploy |
| 2 | Boot level checks that cAdvisor names a game container on a fresh Docker (`tests/boot/deploy_local.sh`) | done |
| 3 | Compose audit treats `containerd.sock` like `docker.sock` | done |
| 4 | Alert `ContainerMetricsMissing` (up but no container series for 15 min) + promtool tests + RUNBOOK entry | done |
| 5 | Deploy and confirm container series for ops and app-prod in Prometheus, alert silent | done 18:06 (pre-merge deploy on request; `evidence/2026-12-12_cAdvisor-cloud.txt`): 9 + 8 named containers, `ContainerMetricsMissing` loaded and inactive. Per-container values of a load test: next P-01 run |
| 6 | Read every agent's log once after a first deploy to a new kind of host (RUNBOOK §14) | open (team) |
