#!/usr/bin/env bash
# Level image: build the game image and check it the way production runs it,
# next to a fake lobby and a throwaway Postgres (Flyway in the app):
# hardening flags, health, uid, protocol smoke (lobby and a full game), DB state
# during and after the game, Dockerfile lint and the CRITICAL vulnerability gate.
# Containers stay up until check.sh has run the collector, then TEARDOWN removes them.
# shellcheck source-path=SCRIPTDIR source=../lib/container.sh source=../lib/db_assert.sh
source "$REPO_ROOT/tests/lib/container.sh"
source "$REPO_ROOT/tests/lib/db_assert.sh"

IMG_P=img
export DB_ASSERT_PG="s2t-$IMG_P-pg"

image_build() {
  cd "$REPO_ROOT" || return
  docker build -q -f Labyrinth.Server/Dockerfile -t "$GAME_IMAGE" .
}

image_hadolint() {
  cd "$REPO_ROOT" || return
  hadolint Labyrinth.Server/Dockerfile
}

image_start() {
  ct_up "$IMG_P"
  ct_game_run "$IMG_P"
  expect_eq "health of s2t-$IMG_P-game" healthy "$(ct_wait_healthy "s2t-$IMG_P-game" 120)"
}

image_hardening() {
  local c="s2t-$IMG_P-game"
  expect_eq "uid in $c" 10001 "$(docker exec "$c" id -u)"
  expect_eq "hardening of $c" "true [ALL] [no-new-privileges] map[/tmp:]" \
    "$(docker inspect -f '{{.HostConfig.ReadonlyRootfs}} {{.HostConfig.CapDrop}} {{.HostConfig.SecurityOpt}} {{.HostConfig.Tmpfs}}' "$c")"
  expect_eq "published ports of $c" "127.0.0.1:$GAME_PORT" \
    "$(docker inspect -f '{{range $p, $b := .HostConfig.PortBindings}}{{range $b}}{{.HostIp}}:{{.HostPort}} {{end}}{{end}}' "$c" | xargs)"
  # the class data archive maps with the app classpath (as in the -Xshare:on entrypoint)
  expect_eq "CDS archive in $c" "sharing" \
    "$(docker exec "$c" java -Xshare:on -XX:SharedArchiveFile=/app/app.jsa -cp /app/app.jar -version 2>&1 | grep -o 'sharing' | head -1)"
  expect_eq "entrypoint of $c" "[java -Xshare:on -XX:SharedArchiveFile=/app/app.jsa -jar /app/app.jar]" \
    "$(docker inspect -f '{{.Config.Entrypoint}}' "$c")"
  expect_eq "write to / in $c" denied \
    "$(docker exec "$c" sh -c 'touch /x 2>/dev/null && echo allowed || echo denied')"
}

image_smoke_lobby() {
  ct_smoke --name-prefix "smoke-$RUN_ID" --timeout 30
  # the fake lobby lists the server with its name and public URI
  local servers
  servers=$(ct_lobby_servers "$IMG_P")
  echo "$servers"
  expect_eq "fake lobby entry" "$GAME_SERVER_NAME|ws://localhost:$GAME_PORT|LOBBY" \
    "$(python3 -c 'import json,sys; print(" ".join(s["name"]+"|"+s["uri"]+"|"+s["status"] for s in json.load(sys.stdin)))' <<<"$servers")"
}

image_game() {
  local log="$OUT_DIR/smoke-game.log" pid rc=0
  ct_smoke --game --name-prefix "smoke-$RUN_ID-g" --timeout 120 >"$log" 2>&1 &
  pid=$!
  # while the game runs: IN_GAME with a snapshot row
  DB_ASSERT_WAIT=30 assert_latest_game_running "$GAME_INSTANCE_ID" || rc=1
  wait "$pid" || rc=1
  cat "$log"
  [ "$rc" -eq 0 ] || return 1
  # player 2 handed its seat to the server's AI, so one result row is a bot
  assert_latest_game_finished "$GAME_INSTANCE_ID" 2 1
  assert_no_username_column
}

image_trivy() {
  cd "$REPO_ROOT" || return
  local tar="$OUT_DIR/image.tar" rc=0
  docker save "$GAME_IMAGE" -o "$tar"
  trivy image --input "${tar#"$PWD"/}" --severity CRITICAL --exit-code 1 \
    --no-progress --skip-version-check --scanners vuln --show-suppressed || rc=$?
  rm -f "$tar"
  return "$rc"
}

image_teardown() { ct_down "$IMG_P"; }

level_image() {
  TEARDOWN+=(image_teardown)
  check image-build image_build
  check image-hadolint image_hadolint
  check image-start-healthy image_start
  check image-hardening image_hardening
  check image-smoke-lobby image_smoke_lobby
  check image-smoke-game-db image_game
  check image-trivy-critical image_trivy
}
