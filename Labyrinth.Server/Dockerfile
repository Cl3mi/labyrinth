# syntax=docker/dockerfile:1
# Labyrinth game server image. Build from the repository root:
#   docker build -f Labyrinth.Server/Dockerfile -t labyrinth-server:dev .
#
# Runtime contract:
#   - runs as uid 10001, works with --read-only --tmpfs /tmp --cap-drop ALL
#     --security-opt no-new-privileges (the server writes no files; the JVM and
#     Tomcat only use /tmp);
#   - game WebSocket on SERVER_PORT (default 8082, path /game), health and
#     metrics on MANAGEMENT_SERVER_PORT (default 8081, never published);
#   - JVM flags and memory limits come from JAVA_TOOL_OPTIONS at deploy time; the
#     class data archive (/app/app.jsa) is part of the entrypoint.

# ---- build: the two library modules into the local Maven repo, then the server jar
FROM maven:3.10.0-eclipse-temurin-27@sha256:a83dca2f65c72ace081f55a63231adbd6d88741caa4fdc68f7d5c9e450d1070c AS build
WORKDIR /src
COPY Labyrinth.Contracts/ Labyrinth.Contracts/
COPY Labyrinth.ManagementClient/ Labyrinth.ManagementClient/
COPY Labyrinth.Server/ Labyrinth.Server/
RUN --mount=type=cache,target=/root/.m2 \
    mvn -B -q -f Labyrinth.Contracts/pom.xml -DskipTests install \
 && mvn -B -q -f Labyrinth.ManagementClient/pom.xml -DskipTests install \
 && mvn -B -q -f Labyrinth.Server/pom.xml -DskipTests package
# Unpacked layout (app.jar + lib/): starts faster than the nested fat jar and lets
# class data sharing cover the application's classes.
RUN java -Djarmode=tools -jar Labyrinth.Server/target/labyrinth-server-1.0.0.jar \
      extract --destination /app --application-filename app.jar

# ---- runtime
FROM eclipse-temurin:25-jre-noble@sha256:f3dd0838e69b881cc382237d5901e74ae3705b1056ad964b2e0e523b174fef99
RUN groupadd --system --gid 10001 labyrinth \
 && useradd --system --uid 10001 --gid 10001 --no-create-home --home-dir /nonexistent \
      --shell /usr/sbin/nologin labyrinth
WORKDIR /app
COPY --from=build /app/ /app/
# Class data sharing: a training start (context refresh only, dead lobby URL so it
# never registers anywhere) records the loaded classes in /app/app.jsa, and the
# entrypoint maps it. Measured with 0.5 CPU and C1 only: start 10.9 s -> 5.4 s.
RUN MANAGEMENT_API_URL=http://127.0.0.1:9 java -XX:ArchiveClassesAtExit=/app/app.jsa \
      -Dspring.context.exit=onRefresh -Xmx192m -XX:+UseSerialGC -jar /app/app.jar
# Safe default: a bare `docker run` never registers in a real lobby. Deployments set
# MANAGEMENT_API_URL explicitly.
ENV MANAGEMENT_API_URL=http://127.0.0.1:9
EXPOSE 8082
# Liveness only (it ignores the database). The image has neither curl nor wget,
# so bash talks HTTP over /dev/tcp.
HEALTHCHECK --interval=5s --timeout=2s --start-period=60s --start-interval=1s --retries=3 \
  CMD ["bash", "-c", "exec 3<>/dev/tcp/127.0.0.1/${MANAGEMENT_SERVER_PORT:-8081} && printf 'GET /actuator/health/liveness HTTP/1.0\\r\\n\\r\\n' >&3 && read -r -t 1 status <&3 && [[ $status == HTTP/1.?' 200'* ]]"]
USER 10001:10001
# -Xshare:on: if the archive does not map, stop at once with a CDS error instead of
# starting without it (MaxMetaspaceSize is sized for the archived classes).
ENTRYPOINT ["java", "-Xshare:on", "-XX:SharedArchiveFile=/app/app.jsa", "-jar", "/app/app.jar"]
