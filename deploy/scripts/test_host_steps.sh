#!/usr/bin/env bash
# shellcheck disable=SC2317,SC2031 # stubs called by the sourced steps; tmp is never changed in a subshell
# test_host_steps.sh: host_steps.sh functions with docker, systemctl, python3 and
# sleep replaced by stubs (no container, no VM):
#   - running_count counts every game-N (three running games are three);
#   - pause fails when an autoscaler pass is still running after the wait;
#   - activate: a failed pull discards .env.new and leaves .env untouched; a good
#     pull makes .env.new the .env, also when no agent is named (nothing to pull);
#     with --ghcr-login: docker login ghcr.io (token from stdin) before the pulls,
#     docker logout ghcr.io after them on success and on failure (also when the
#     login fails), the token never in a command line or the calls log;
#   - agents: Alloy is restarted when its configuration file changed (or no hash
#     was recorded yet), not otherwise, and not when it is not deployed;
#   - db: Postgres re-reads its configuration after `up` (pg_hba.conf); a pg_hba
#     error fails the step before the migration;
#   - app: a drain deploy refuses to recreate Traefik (config hash changed) while
#     a game runs, goes ahead with --no-drain, with an unchanged hash, or when no
#     game runs;
#   - ops: Prometheus, Alertmanager and blackbox get SIGHUP on every run, Loki is
#     restarted only when its configuration file changed (or no hash was recorded).
set -uo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
fails=0
ok() { echo "ok   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }
expect() { if [ "$2" = "$3" ]; then ok "$1"; else bad "$1: expected [$2], actual [$3]"; fi; }
# waits_after_restart <service>: yes if a `up ... --wait ... <service>` call comes
# after the service's restart in the calls log (the host audit right after the
# step must not see it half started: first ops deploy 12.12., Loki)
waits_after_restart() {
  awk -v s="$1" '$0 ~ ("restart " s "$") {r = NR} r && NR > r && $0 ~ ("up .*--wait.* " s "$") {w = 1} END {print (w ? "yes" : "no")}' "$CALLS"
}

export HOST_STEPS_DIR="$tmp/dir" HOST_STEPS_ETC="$tmp/etc" HOST_STEPS_PAUSE="$tmp/etc/pause" HOST_STEPS_PAUSE_WAIT=2
mkdir -p "$tmp/etc"
mkdir -p "$HOST_STEPS_DIR/ops/loki" "$HOST_STEPS_DIR/agents/alloy" "$HOST_STEPS_DIR/db"
CALLS="$tmp/calls"

# run_step <function> <args...>: in a subshell with the stubs, cwd = HOST_STEPS_DIR;
# prints the exit code. Stub behaviour from STUB_* variables.
# shellcheck disable=SC2329 # the stubs are called by host_steps.sh
run_step() {
  (
    # shellcheck source-path=SCRIPTDIR source=host_steps.sh
    source "$HERE/host_steps.sh"
    docker() {
      echo "docker $*" >>"$CALLS"
      case "$*" in
        login*)
          cat >"$tmp/login_stdin"
          [ "${STUB_LOGIN_FAIL:-0}" = 1 ] && return 1; return 0 ;;
        *" pull "*) [ "${STUB_PULL_FAIL:-0}" = 1 ] && return 1; return 0 ;;
        *"ps --status running"*) tr ' ' '\n' <<<"${STUB_RUNNING:-}" ;;
        *"ps -aq traefik"*) echo "${STUB_TRAEFIK_ID-abc123}" ;;
        inspect*) echo "${STUB_HAVE_HASH:-h1}" ;;
        *"config --hash traefik"*) echo "traefik ${STUB_WANT_HASH:-h1}" ;;
        *"exec -T postgres psql"*) printf 't\n%s\n' "${STUB_HBA_ERRORS:-0}" ;;
      esac
      return 0
    }
    systemctl() { echo activating; }
    sleep() { :; }
    python3() { echo "python3 $*" >>"$CALLS"; }
    install() { echo "install $*" >>"$CALLS"; }
    cd "$HOST_STEPS_DIR" || exit 1
    "$@"
  ) >"$tmp/out" 2>&1
  echo $?
}

echo "== running_count"
# shellcheck source-path=SCRIPTDIR source=host_steps.sh
(source "$HERE/host_steps.sh"
 expect "three running games" 3 "$(running_count " game-1 game-2 game-3 ")"
 expect "game-10 and traefik" 1 "$(running_count " traefik game-10 ")"
 expect "none" 0 "$(running_count "  ")"
 exit "$fails") || fails=$((fails + $?))

echo "== pause"
expect "pause fails while a pass keeps running" 1 "$(run_step step_pause)"
if grep -q 'still running' "$tmp/out"; then ok "pause names the reason"; else bad "pause message: $(cat "$tmp/out")"; fi

echo "== activate"
echo "IMAGE='old'" >"$HOST_STEPS_DIR/.env"
echo "IMAGE='new'" >"$HOST_STEPS_DIR/.env.new"
expect "activate with a failed pull fails" 1 "$(STUB_PULL_FAIL=1 run_step step_activate node-exporter)"
expect ".env after a failed pull" "IMAGE='old'" "$(cat "$HOST_STEPS_DIR/.env")"
expect ".env.new after a failed pull" absent "$([ -e "$HOST_STEPS_DIR/.env.new" ] && echo present || echo absent)"
echo "IMAGE='new'" >"$HOST_STEPS_DIR/.env.new"
: >"$CALLS"
expect "activate with good pulls" 0 "$(run_step step_activate node-exporter)"
expect ".env after good pulls" "IMAGE='new'" "$(cat "$HOST_STEPS_DIR/.env")"
expect "pulls with the new env file (stack, agents)" 2 "$(grep -c -- '--env-file .env.new.* pull' "$CALLS")"
echo "IMAGE='newer'" >"$HOST_STEPS_DIR/.env.new"
: >"$CALLS"
expect "activate without agents (nothing to pull for them)" 0 "$(run_step step_activate)"
expect ".env after activate without agents" "IMAGE='newer'" "$(cat "$HOST_STEPS_DIR/.env")"
expect "without agents: only the stack is pulled" "1 0" \
  "$(grep -c -- '--env-file .env.new pull' "$CALLS") $(grep -c -- '-p agents.* pull' "$CALLS")"

echo "== activate with a registry login (private image)"
TOKEN=s2t-ghcr-token-secret
echo "IMAGE='old'" >"$HOST_STEPS_DIR/.env"
echo "IMAGE='new'" >"$HOST_STEPS_DIR/.env.new"
: >"$CALLS"
expect "activate with login and good pulls" 0 "$(printf '%s\n' "$TOKEN" | run_step step_activate --ghcr-login s2t-actor node-exporter)"
expect ".env after login + good pulls" "IMAGE='new'" "$(cat "$HOST_STEPS_DIR/.env")"
expect "login, stack pull, agents pull, logout in this order" "login|pull|pull|logout" \
  "$(sed -n 's/^docker \(login\|logout\).*/\1/p; s/^docker .* pull .*/pull/p' "$CALLS" | paste -sd'|')"
expect "login command" "docker login ghcr.io -u s2t-actor --password-stdin" "$(grep '^docker login' "$CALLS")"
expect "logout command" "docker logout ghcr.io" "$(grep '^docker logout' "$CALLS")"
expect "token reached docker login on stdin" "$TOKEN" "$(cat "$tmp/login_stdin")"
expect "agents named after the login are pulled" 1 "$(grep -c -- '-p agents.* pull --quiet node-exporter$' "$CALLS")"
echo "IMAGE='newer'" >"$HOST_STEPS_DIR/.env.new"
: >"$CALLS"
expect "activate with login and a failed pull fails" 1 "$(printf '%s\n' "$TOKEN" | STUB_PULL_FAIL=1 run_step step_activate --ghcr-login s2t-actor node-exporter)"
expect "failed pull: logged out anyway" 1 "$(grep -c '^docker logout ghcr.io' "$CALLS")"
expect "failed pull: .env unchanged" "IMAGE='new'" "$(cat "$HOST_STEPS_DIR/.env")"
echo "IMAGE='newer'" >"$HOST_STEPS_DIR/.env.new"
: >"$CALLS"
expect "failed login fails the step" 1 "$(printf '%s\n' "$TOKEN" | STUB_LOGIN_FAIL=1 run_step step_activate --ghcr-login s2t-actor node-exporter)"
expect "failed login: no pull, logout anyway" "0 1" "$(grep -c ' pull ' "$CALLS") $(grep -c '^docker logout' "$CALLS")"
expect "failed login: .env.new discarded, .env unchanged" "absent IMAGE='new'" \
  "$([ -e "$HOST_STEPS_DIR/.env.new" ] && echo present || echo absent) $(cat "$HOST_STEPS_DIR/.env")"
expect "login without a user name refused" 1 "$(printf '%s\n' "$TOKEN" | run_step step_activate --ghcr-login)"
echo "IMAGE='new'" >"$HOST_STEPS_DIR/.env.new"
: >"$CALLS"
expect "activate without login (public image)" 0 "$(run_step step_activate node-exporter)"
expect "without login: neither login nor logout" 0 "$(grep -c '^docker log\(in\|out\)' "$CALLS")"
if grep -rq "$TOKEN" "$CALLS" "$tmp/out"; then bad "the token appears in the calls log or the output"; else ok "token never in the calls log or the output"; fi

echo "== agents: Alloy restart on a changed configuration"
echo "a: 1" >"$HOST_STEPS_DIR/agents/alloy/config.alloy"
: >"$CALLS"
expect "agents first run" 0 "$(run_step step_agents node-exporter alloy)"
expect "first run (no recorded hash): Alloy restarted" 1 "$(grep -c -- '-p agents.* restart alloy' "$CALLS")"
expect "Alloy healthy again before the step ends" yes "$(waits_after_restart alloy)"
: >"$CALLS"
run_step step_agents node-exporter alloy >/dev/null
expect "unchanged Alloy config: no restart" 0 "$(grep -c 'restart alloy' "$CALLS")"
echo "a: 2" >"$HOST_STEPS_DIR/agents/alloy/config.alloy"
: >"$CALLS"
run_step step_agents node-exporter alloy >/dev/null
expect "changed Alloy config: restarted" 1 "$(grep -c -- '-p agents.* restart alloy' "$CALLS")"
echo "a: 3" >"$HOST_STEPS_DIR/agents/alloy/config.alloy"
: >"$CALLS"
run_step step_agents node-exporter >/dev/null
expect "Alloy not deployed here: no restart" 0 "$(grep -c 'restart alloy' "$CALLS")"

echo "== db: configuration reload"
for f in migrate.sh set_monitor_password.sh; do
  printf '#!/bin/sh\necho "%s $*" >>"%s"\n' "$f" "$CALLS" >"$HOST_STEPS_DIR/db/$f"
  chmod +x "$HOST_STEPS_DIR/db/$f"
done
: >"$CALLS"
expect "db step" 0 "$(run_step step_db prod)"
expect "db: pg_reload_conf() after up, before the migration" \
  "up postgres|reload|migrate" \
  "$(grep -oE 'up -d .*postgres$|pg_reload_conf|^migrate.sh' "$CALLS" | sed 's/^up -d.*/up postgres/; s/pg_reload_conf/reload/; s/migrate.sh/migrate/' | paste -sd'|')"
: >"$CALLS"
expect "db: pg_hba.conf with errors fails the step" 1 "$(STUB_HBA_ERRORS=2 run_step step_db prod)"
if grep -q 'pg_hba.conf has errors' "$tmp/out"; then ok "db: refusal names pg_hba.conf"; else bad "db message: $(cat "$tmp/out")"; fi
expect "db: no migration after a pg_hba error" 0 "$(grep -c '^migrate.sh' "$CALLS")"

echo "== app: Traefik recreation during a drain deploy"
printf "%s='%s'\n" INSTANCE_COUNT 1 SERVER_NAME_PREFIX x SERVER_PUBLICHOST 192.0.2.7 GAME_PORT_1 9182 \
  VM_IP 10.1.2.30 MANAGEMENT_API_URL http://lobby.invalid >"$HOST_STEPS_DIR/.env"
: >"$HOST_STEPS_PAUSE"
: >"$CALLS"
rc=$(STUB_RUNNING="traefik game-1" STUB_WANT_HASH=h2 run_step step_app staging 1 1 1)
expect "drain + changed Traefik + running game: refused" 1 "$rc"
if grep -q 'Traefik would be recreated' "$tmp/out"; then ok "refusal names Traefik"; else bad "refusal message: $(cat "$tmp/out")"; fi
expect "Traefik not touched after the refusal" 0 "$(grep -c 'up -d.*traefik' "$CALLS")"
: >"$CALLS"
STUB_RUNNING="traefik game-1" STUB_WANT_HASH=h2 run_step step_app staging 1 1 1 --no-drain >/dev/null
expect "--no-drain: Traefik brought up" 1 "$(grep -c 'up -d.*traefik' "$CALLS")"
: >"$CALLS"
STUB_RUNNING="traefik game-1" STUB_WANT_HASH=h1 run_step step_app staging 1 1 1 >/dev/null
expect "unchanged hash: Traefik brought up" 1 "$(grep -c 'up -d.*traefik' "$CALLS")"
: >"$CALLS"
expect "no game running (first deploy): app step completes" 0 \
  "$(STUB_RUNNING="traefik" STUB_WANT_HASH=h2 run_step step_app staging 1 1 1)"
expect "no game running: Traefik brought up" 1 "$(grep -c 'up -d.*traefik' "$CALLS")"
expect "no game running: game-1 created, then started (minimum 1)" "1 1" \
  "$(grep -c 'up -d --no-start --no-deps.*game-1' "$CALLS") $(grep -c 'up -d --no-deps --wait.*game-1' "$CALLS")"
expect "then rollout.py" 1 "$(grep -c 'python3 scripts/rollout.py' "$CALLS")"
expect "autoscaler.env written" 'COMPOSE_DIR="'"$HOST_STEPS_DIR"'"' "$(grep '^COMPOSE_DIR=' "$tmp/etc/autoscaler.env")"
: >"$CALLS"
sed -i "s/^INSTANCE_COUNT=.*/INSTANCE_COUNT='4'/" "$HOST_STEPS_DIR/.env"
expect "three of four games running, minimum 3: app step completes" 0 \
  "$(STUB_RUNNING="traefik game-1 game-2 game-3" run_step step_app prod 2 3 10)"
expect "three games running: no game started by the minimum" 0 "$(grep -c 'up -d --no-deps --wait' "$CALLS")"

echo "== ops: reload"
printf '#!/bin/sh\nexit 0\n' >"$HOST_STEPS_DIR/ops/render_webhook_url.sh"
chmod +x "$HOST_STEPS_DIR/ops/render_webhook_url.sh"
echo "NTFY_TOPIC='t'" >"$HOST_STEPS_DIR/.env"
echo "limits: 1" >"$HOST_STEPS_DIR/ops/loki/config.yml"
: >"$CALLS"
expect "ops first run" 0 "$(run_step step_ops)"
expect "first run: SIGHUP to Prometheus, Alertmanager and blackbox" 1 "$(grep -c 'kill -s HUP prometheus alertmanager blackbox' "$CALLS")"
expect "first run (no recorded hash): Loki restarted" 1 "$(grep -c 'restart loki' "$CALLS")"
expect "Loki healthy again before the step ends" yes "$(waits_after_restart loki)"
: >"$CALLS"
run_step step_ops >/dev/null
expect "unchanged Loki config: no restart" 0 "$(grep -c 'restart loki' "$CALLS")"
echo "limits: 2" >"$HOST_STEPS_DIR/ops/loki/config.yml"
: >"$CALLS"
run_step step_ops >/dev/null
expect "changed Loki config: restarted" 1 "$(grep -c 'restart loki' "$CALLS")"
expect "SIGHUP again" 1 "$(grep -c 'kill -s HUP prometheus alertmanager blackbox' "$CALLS")"

[ "$fails" -eq 0 ] || { echo "test_host_steps: $fails check(s) failed"; exit 1; }
echo "test_host_steps: all checks passed"
