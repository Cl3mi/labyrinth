### Task 2: Metrics endpoint without game code (D14)

**Files:** Modify `Labyrinth.Server/pom.xml` (+ `spring-boot-starter-actuator`, + `micrometer-registry-prometheus`), `application.properties`. Create `Labyrinth.Server/src/test/resources/config/application.properties` (test-only: `management.api.url=http://127.0.0.1:9`). Spring Boot loads `classpath:/config/` *in addition to* the main file and with precedence, so `ApplicationTests` and the new test stop registering in the shared lobby (DESIGN §3.1); all other keys stay. Test `Labyrinth.Server/src/test/java/labyrinth/server/ActuatorEndpointTest.java`.

**Interfaces:** `GET :8081/actuator/prometheus`,
`:8081/actuator/health/{liveness,readiness}`; nothing else exposed; nothing on the
game port. Liveness does not include the DB.

- [ ] **Step 1: Test.** `@SpringBootTest(webEnvironment = RANDOM_PORT, properties = "management.server.port=0")` + `@LocalManagementPort`, asserting:
  - prometheus → 200 containing `jvm_memory_used_bytes`;
  - liveness → 200;
  - game port `/actuator/prometheus` → 404;
  - management port `/actuator/env` and `/actuator/heapdump` → 404;
  - with `spring.flyway.enabled=false`,
    `spring.datasource.hikari.connection-timeout=1000` and an unreachable datasource
    URL, liveness is still 200.
- [ ] **Step 2: Run** → FAIL.
- [ ] **Step 3: Properties.**
  - `management.server.port=8081`
  - `management.endpoints.web.exposure.include=health,prometheus`
  - `management.endpoint.health.probes.enabled=true`
  - `management.endpoint.health.show-details=never`

  Check that the existing custom key `management.api.url` still resolves.
- [ ] **Step 4: Run** `./mvnw -q test` → PASS.
- [ ] **Step 5: Commit** `"Server: expose health and Prometheus metrics on internal port 8081"`

