# Running the game server in a container

The image is built from `Labyrinth.Server/Dockerfile` with the **repository root** as
build context (the server needs the Contracts and ManagementClient modules):

```bash
docker build -f Labyrinth.Server/Dockerfile -t labyrinth-server:dev .
```

Deployments (compose files, environment per instance, rollout) live in `deploy/`.
Production and staging run the image by digest, never by tag. The older
`docker run -p 8082:8082` / `docker-compose` instructions in this file are gone: the
game containers no longer publish ports on public addresses, and they register in the
lobby with values the deployment sets per instance.

## What the image expects

- Runs as uid 10001 and works with a read-only root filesystem:
  `--read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges`.
- Game WebSocket on `SERVER_PORT` (path `/game`). Health and metrics are on
  `MANAGEMENT_SERVER_PORT` (8081), which is never published. The built-in
  healthcheck calls `/actuator/health/liveness` there.
- Configuration comes only from environment variables: `SERVER_PORT`,
  `SERVER_PUBLICHOST`, `SERVER_NAME`, `LABYRINTH_INSTANCE_ID`, `MANAGEMENT_API_URL`,
  `SPRING_DATASOURCE_URL` / `_USERNAME` / `_PASSWORD`, `SPRING_FLYWAY_ENABLED`, and
  the JVM flags in `JAVA_TOOL_OPTIONS`.
- `MANAGEMENT_API_URL` must point at a lobby you own. For local tests use the fake
  lobby in `tools/fake-lobby/`. The image defaults it to the dead address
  `http://127.0.0.1:9`, so a bare `docker run` registers nowhere; deployments set
  it explicitly.
- The entrypoint maps the class data archive `/app/app.jsa` with `-Xshare:on` and
  stops at once if it cannot. `-XX:MaxMetaspaceSize` in the deployments is sized
  for the archived classes (and C1 only); re-measure with `tests/gates/memory.sh`
  before changing either.

## Local test

`tests/check.sh image` builds the image and runs it with a fake lobby and a
throwaway Postgres (`tests/lib/container.sh`). The protocol smoke test is
`loadtest/smoke/protocol_smoke.py`.
