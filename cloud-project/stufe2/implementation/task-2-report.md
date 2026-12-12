# Task 2 report: Metrics endpoint without game code

Status: DONE. Commit: see `git log` on stufe2 ("Server: expose health and Prometheus metrics on internal port 8081").

## Implemented
- pom.xml: spring-boot-starter-actuator, micrometer-registry-prometheus (versions from Boot parent).
- application.properties: management.server.port=8081, exposure include=health,prometheus, health probes enabled, show-details=never.
- Test resource config/application.properties: only management.api.url=http://127.0.0.1:9 (+ comment); keeps tests out of the shared lobby.
- ActuatorEndpointTest (two @Nested classes, each its own context): prometheus 200 with jvm_memory_used_bytes, liveness 200, game port /actuator/prometheus 404, management /actuator/env and /heapdump 404, management.api.url still resolves; DB-down context (flyway off, hikari timeout 1000, postgres URL on 127.0.0.1:9) liveness 200.

## TDD
- RED: `source tests/lib/tools.sh; cd Labyrinth.Server && MANAGEMENT_API_URL=http://127.0.0.1:9 mvn25 -q test -Dtest=ActuatorEndpointTest`: 6 errors (no actuator -> management port bean injection failed).
- After deps+properties: 5/6 pass, prometheus 404. Cause: Spring Boot disables metric export in tests; fixed in the test with `management.prometheus.metrics.export.enabled=true` (main config unchanged; production exports by default).
- GREEN: Tests run 6, Failures 0 (DatabaseDown 1, Exposure 5).

## Full suite / check
- `mvn25 -q test` (full server): no failures. `tests/check.sh unit`: PASS maven-contracts, maven-management-client, maven-server (24s), shellcheck; ALL PASSED (20261129T003757Z).

## Self-review
- Only the 4 listed files committed, explicit paths. No planning-doc names or decision IDs.
- Unreachable DB at startup logs recorder/lobby errors but context loads; liveness stays 200.

## Concerns
- Commit trailer uses "Claude Opus 5.5" per global-constraints (the session reminder named Sonnet 5.5).
- Test contexts bind random ports only; no fixed 8081 used in tests.

## Manual steps left
None.
