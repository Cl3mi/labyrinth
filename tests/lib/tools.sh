#!/usr/bin/env bash
# One function per tool. Each uses the local binary if there is one, otherwise
# the official image below (pinned by tag + digest) via `docker run --rm`, with the
# repo mounted at its own path and the current directory as working directory, so
# laptop, CI and teammates run the same versions.

TOOLS_REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

# Pinned images (tag + digest).
MAVEN_IMAGE='maven:3.9-eclipse-temurin-25@sha256:93b8a14ea2f412782e4e842651273b4d903e35cc496284f178fbbe2d67d00976'
SHELLCHECK_IMAGE='koalaman/shellcheck:v0.10.0@sha256:2097951f02e735b613f4a34de20c40f937a6c8f18ecb170612c88c34517221fb'
HADOLINT_IMAGE='hadolint/hadolint:v2.15.1@sha256:32dac94127fd60b7b7e3fbfc65e1383b9b5e25c9bfd7b8536de7a539fe68a12d'
# Workflow and YAML lint, secret scan (lint job of .github/workflows/ci.yml).
ACTIONLINT_IMAGE='rhysd/actionlint:1.7.7@sha256:887a259a5a534f3c4f36cb02dca341673c6089431057242cdc931e9f133147e9'
YAMLLINT_IMAGE='pipelinecomponents/yamllint:0.35.1@sha256:9715bee93f2da65cb69d54e9c39cd01fa057eb62c0a2b2d4ad0a3b31509bdcd9'
GITLEAKS_IMAGE='zricethezav/gitleaks:v8.28.0@sha256:cdbb7c955abce02001a9f6c9f602fb195b7fadc1e812065883f695d1eeaba854'
TRIVY_IMAGE='aquasec/trivy:0.76.1@sha256:790fd66d1697395d8693d1acaa1ea702406a20f109b6fc7bac8db623eca6c06c'
# Same pin as deploy/db/lib.sh (the backup scripts on the DB host use that one).
AWS_CLI_IMAGE='amazon/aws-cli:2.42.0@sha256:a731f68fd7e3a3d084e5936b8213042fe4efc67d4ee89d6415f04d0e88036948'
# Throwaway Loki for deploy/agents/alloy/test_redaction.sh (production Loki is the
# ops stack's own pin).
# shellcheck disable=SC2034 # used by test_redaction.sh
LOKI_IMAGE='grafana/loki:3.5.7@sha256:0eaee7bf39cc83aaef46914fb58f287d4f4c4be6ec96b86c2ed55719a75e49c8'
# promtool and amtool come with the Prometheus and Alertmanager images the ops stack
# runs (deploy/ops/compose.yml pins the same ones; deploy/ops/test_ops_compose.py checks it).
PROMETHEUS_IMAGE='prom/prometheus:v3.5.0@sha256:63805ebb8d2b3920190daf1cb14a60871b16fd38bed42b857a3182bc621f4996'
ALERTMANAGER_IMAGE='prom/alertmanager:v0.28.1@sha256:27c475db5fb156cab31d5c18a4251ac7ed567746a2483ff264516437a39b15ba'
# age has no official image: built locally from tests/lib/age.Dockerfile (Alpine
# package, version pinned there). The tag names that version; a change of the
# Dockerfile needs a new tag.
AGE_IMAGE='labyrinth-age:1.3.2-r1'
# k6 (>= 1.0: the stable k6/websockets module). Pin shared by the load tests under
# loadtest/k6/.
K6_IMAGE='grafana/k6:1.4.2@sha256:3656673de3f30424e8ebcfa46acd9558d83b6a43612d0f668ffeac953950c6c7'
# OpenTofu for infra/ (fmt, validate, test with the mock provider; the boot tests
# render the cloud-init templates with it). infra/versions.tf requires >= 1.10.
TOFU_IMAGE='ghcr.io/opentofu/opentofu:1.13.10@sha256:f89e790760542e8ca6c168301e7ab7fb0885ea9a4856fb810e75ee02b40ae727'
# QEMU, qemu-img and cloud-localds for the boot tests: no official image, so a local
# image from Debian packages, versions pinned in tests/lib/qemu.Dockerfile (the tag
# names them; a change of the Dockerfile needs a new tag).
QEMU_IMAGE='labyrinth-qemu:10.0.13-1'

# Runs shellcheck with the given arguments.
shellcheck() {
  local local_bin
  if local_bin=$(type -P shellcheck); then
    "$local_bin" "$@"
  else
    docker run --rm --name "s2t-shellcheck-$$" \
      --user "$(id -u):$(id -g)" \
      -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT:ro" -w "$PWD" \
      "$SHELLCHECK_IMAGE" "$@"
  fi
}

# Runs hadolint with the given arguments (Dockerfile paths relative to $PWD).
hadolint() {
  local local_bin
  if local_bin=$(type -P hadolint); then
    "$local_bin" "$@"
  else
    docker run --rm --name "s2t-hadolint-$$" \
      --user "$(id -u):$(id -g)" \
      -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT:ro" -w "$PWD" \
      "$HADOLINT_IMAGE" hadolint "$@"
  fi
}

# _lint_tool <image> <entrypoint> <args...>: a lint tool from its image, no network,
# the repo read-only, current directory as working directory.
_lint_tool() {
  local image=$1 entry=$2
  shift 2
  docker run --rm -i --name "s2t-${entry##*/}-$$-$RANDOM" --network none \
    --user "$(id -u):$(id -g)" --read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges \
    -e HOME=/tmp -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT:ro" -w "$PWD" \
    --entrypoint "$entry" "$image" "$@"
}

# actionlint <args...>: GitHub workflow lint (the image brings shellcheck for run: steps).
actionlint() {
  local local_bin
  if local_bin=$(type -P actionlint); then "$local_bin" "$@"; return; fi
  _lint_tool "$ACTIONLINT_IMAGE" /usr/local/bin/actionlint "$@"
}

# yamllint <args...>
yamllint() {
  local local_bin
  if local_bin=$(type -P yamllint); then "$local_bin" "$@"; return; fi
  _lint_tool "$YAMLLINT_IMAGE" yamllint "$@"
}

# gitleaks <args...>: e.g. `gitleaks dir --no-banner .` (working tree) or
# `gitleaks git --no-banner .` (history; needs the .git directory, read-only).
gitleaks() {
  local local_bin
  if local_bin=$(type -P gitleaks); then "$local_bin" "$@"; return; fi
  _lint_tool "$GITLEAKS_IMAGE" gitleaks "$@"
}

# Runs trivy with the given arguments. The vulnerability databases are cached in
# ~/.cache/trivy. The accepted findings in .trivyignore.yaml (repo root) apply
# unless TRIVY_IGNOREFILE names another file. The container gets no Docker socket:
# scan a local image with `docker save` + `trivy image --input <tar>` (the tar must
# be under the repo).
trivy() {
  local local_bin cache="${XDG_CACHE_HOME:-$HOME/.cache}/trivy"
  local ignore="${TRIVY_IGNOREFILE:-$TOOLS_REPO_ROOT/.trivyignore.yaml}"
  if local_bin=$(type -P trivy); then
    TRIVY_IGNOREFILE=$ignore "$local_bin" "$@"
  else
    mkdir -p "$cache"
    docker run --rm --name "s2t-trivy-$$" \
      --user "$(id -u):$(id -g)" -e HOME=/tmp -e TRIVY_CACHE_DIR=/cache \
      -e TRIVY_IGNOREFILE="$ignore" \
      -v "$cache:/cache" \
      -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT:ro" -w "$PWD" \
      "$TRIVY_IMAGE" "$@"
  fi
}

# mvn25 <args...>: Maven on JDK 25, in the current directory. The host JDK may be
# newer (27 breaks Lombok), so without a native JDK 25 it runs in the container.
# The container shares the host network and Docker socket (Testcontainers), runs as
# the calling user (target/ stays owned by the user) and uses ~/.m2 as repository.
mvn25() {
  # the version text first, then grep (`java -version | grep -q` under pipefail
  # can fail when grep quits early and java dies of SIGPIPE)
  local jv
  jv=$(java -version 2>&1 || true)
  if type -P mvn >/dev/null && grep -q '"25[."]' <<<"$jv"; then
    mvn "$@"
    return
  fi
  local sock=/var/run/docker.sock
  mkdir -p "$HOME/.m2"
  docker run --rm --name "s2t-mvn-$$" --network host \
    --user "$(id -u):$(id -g)" --group-add "$(stat -c %g "$sock")" \
    -e HOME=/tmp/home -e MAVEN_CONFIG=/tmp/home/.m2 -e MANAGEMENT_API_URL \
    -v "$sock:$sock" -v "$HOME/.m2:/tmp/home/.m2" \
    -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT" -w "$PWD" \
    "$MAVEN_IMAGE" mvn -Dmaven.repo.local=/tmp/home/.m2/repository "$@"
}

# aws <args...>: AWS CLI v2. Credentials, region and endpoint come from the
# caller's exported AWS_* variables (passed by name, so no secret is on a command
# line). stdin and stdout are streamed: move files with `aws s3 cp - s3://...` and
# `aws s3 cp s3://... -`. The container uses the host network, so an endpoint on
# 127.0.0.1 works.
aws() {
  local local_bin
  if local_bin=$(type -P aws); then
    "$local_bin" "$@"
    return
  fi
  docker run --rm -i --name "s2t-aws-$$-$RANDOM" --network host \
    --user "$(id -u):$(id -g)" --read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges \
    -e HOME=/tmp -e AWS_ACCESS_KEY_ID -e AWS_SECRET_ACCESS_KEY -e AWS_SESSION_TOKEN \
    -e AWS_DEFAULT_REGION -e AWS_REGION -e AWS_ENDPOINT_URL -e AWS_RETRY_MODE -e AWS_MAX_ATTEMPTS \
    -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT:ro" -w "$PWD" \
    "$AWS_CLI_IMAGE" "$@"
}

_age_image() {
  docker image inspect "$AGE_IMAGE" >/dev/null 2>&1 \
    || docker build -q -t "$AGE_IMAGE" - <"$TOOLS_REPO_ROOT/tests/lib/age.Dockerfile" >/dev/null
}

# age <args...>: encrypt/decrypt as the age CLI does, data on stdin/stdout. Without
# a native age the container has no network and sees only the repo (read-only)
# and the directory of each -i/-R file (read-only), so write output with a
# redirect, not -o.
age() {
  local local_bin
  if local_bin=$(type -P age); then
    "$local_bin" "$@"
    return
  fi
  _age_image || return
  local args=() mounts=() prev="" a path
  for a in "$@"; do
    case $prev in
      -i|--identity|-R|--recipients-file)
        path=$(realpath "$a") || return
        mounts+=(-v "$(dirname "$path"):$(dirname "$path"):ro")
        a=$path
        ;;
    esac
    args+=("$a")
    prev=$a
  done
  docker run --rm -i --name "s2t-age-$$-$RANDOM" --network none \
    --user "$(id -u):$(id -g)" --read-only --cap-drop ALL --security-opt no-new-privileges \
    -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT:ro" "${mounts[@]}" -w "$PWD" \
    "$AGE_IMAGE" age "${args[@]}"
}

# age-keygen [-y]: a new key pair on stdout (public key as a comment line), or with
# -y the public key of the identity on stdin. Redirect the output into a file.
age-keygen() {
  local local_bin
  if local_bin=$(type -P age-keygen); then
    # age >= 1.4 makes post-quantum keys (age1pq1...) by default; backup.sh and the
    # VMs' age take only classic X25519 recipients
    if [ "${1:-}" != -y ] && "$local_bin" --help 2>&1 | grep -q -- '-pq=false'; then
      set -- -pq=false "$@"
    fi
    "$local_bin" "$@"
    return
  fi
  _age_image || return
  docker run --rm -i --name "s2t-age-$$-$RANDOM" --network none \
    --user "$(id -u):$(id -g)" --read-only --cap-drop ALL --security-opt no-new-privileges \
    "$AGE_IMAGE" age-keygen "$@"
}

# _prom_tool <image> <tool> <args...>: a tool from a Prometheus project image, no
# network, the repo read-only.
_prom_tool() {
  local image=$1 tool=$2 local_bin
  shift 2
  if local_bin=$(type -P "$tool"); then
    "$local_bin" "$@"
    return
  fi
  docker run --rm -i --name "s2t-$tool-$$-$RANDOM" --network none \
    --user "$(id -u):$(id -g)" --read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges \
    -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT:ro" -w "$PWD" \
    --entrypoint "/bin/$tool" "$image" "$@"
}

# promtool <args...>: e.g. `promtool test rules <file>`, `promtool check config <file>`.
promtool() { _prom_tool "$PROMETHEUS_IMAGE" promtool "$@"; }

# amtool <args...>: e.g. `amtool check-config <file>`.
amtool() { _prom_tool "$ALERTMANAGER_IMAGE" amtool "$@"; }

# tofu <args...>: OpenTofu (>= 1.10). A native tofu is used if there is one,
# otherwise the pinned image. The container sees the repo read-write at its own path
# (init writes .terraform/ and the lock file), shares the provider plugin cache in
# ~/.cache/labyrinth/tofu-plugins and has network access, which `tofu init` needs
# for the provider registry. Only credentials-free commands run locally (init
# -backend=false, fmt, validate, test with the mock provider); nothing passes cloud
# or S3 credentials into it.
tofu() {
  local local_bin cache="${XDG_CACHE_HOME:-$HOME/.cache}/labyrinth/tofu-plugins"
  mkdir -p "$cache"
  if local_bin=$(type -P tofu); then
    TF_PLUGIN_CACHE_DIR=${TF_PLUGIN_CACHE_DIR:-$cache} "$local_bin" "$@"
    return
  fi
  docker run --rm -i --name "s2t-tofu-$$-$RANDOM" \
    --user "$(id -u):$(id -g)" --cap-drop ALL --security-opt no-new-privileges \
    -e HOME=/tmp -e TF_PLUGIN_CACHE_DIR=/plugin-cache -e TF_IN_AUTOMATION=1 -e CHECKPOINT_DISABLE=1 \
    -v "$cache:/plugin-cache" \
    -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT" -w "$PWD" \
    "$TOFU_IMAGE" "$@"
}

_qemu_image() {
  docker image inspect "$QEMU_IMAGE" >/dev/null 2>&1 \
    || docker build -q -t "$QEMU_IMAGE" - <"$TOOLS_REPO_ROOT/tests/lib/qemu.Dockerfile" >/dev/null
}

# _qemu_run <docker run options...> -- <command...>: a tool from the QEMU image as
# the calling user, the repo and ~/.cache/labyrinth (cloud images) at their own
# paths.
_qemu_run() {
  local opts=() cache="${XDG_CACHE_HOME:-$HOME/.cache}/labyrinth"
  while [ "$1" != -- ]; do opts+=("$1"); shift; done
  shift
  _qemu_image || return
  mkdir -p "$cache"
  docker run "${opts[@]}" --user "$(id -u):$(id -g)" --cap-drop ALL --security-opt no-new-privileges \
    -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT" -v "$cache:$cache" -w "$PWD" \
    "$QEMU_IMAGE" "$@"
}

# qemu-img <args...>, cloud-localds <args...>: native if installed, else the image.
qemu-img() {
  local local_bin
  if local_bin=$(type -P qemu-img); then "$local_bin" "$@"; return; fi
  _qemu_run --rm -i --name "s2t-qemu-img-$$-$RANDOM" --network none -- qemu-img "$@"
}
cloud-localds() {
  local local_bin
  if local_bin=$(type -P cloud-localds); then "$local_bin" "$@"; return; fi
  _qemu_run --rm -i --name "s2t-localds-$$-$RANDOM" --network none -- cloud-localds "$@"
}

# qemu_vm_start <name> <pidfile> <qemu-system-x86_64 args...>: starts a VM in the
# background. Native QEMU daemonizes with the pidfile; otherwise a detached
# container named <name> runs it, with /dev/kvm and the host network (user-mode
# networking: hostfwd ports bind on the host, the guest reaches the host's
# loopback through its gateway address). qemu_vm_stop <name> <pidfile> ends it.
qemu_vm_start() {
  local name=$1 pidfile=$2 local_bin
  shift 2
  if local_bin=$(type -P qemu-system-x86_64); then
    "$local_bin" -daemonize -pidfile "$pidfile" "$@"
    return
  fi
  _qemu_run -d --name "$name" --network host --device /dev/kvm -- qemu-system-x86_64 "$@" >/dev/null
}
qemu_vm_stop() {
  local name=$1 pidfile=$2
  if [ -f "$pidfile" ]; then kill "$(cat "$pidfile")" 2>/dev/null || true; rm -f "$pidfile"; fi
  docker rm -f "$name" >/dev/null 2>&1 || true
}

# k6 <args...>: Grafana k6 (>= 1.0). A native k6 is used if it is new enough, otherwise
# the pinned image. The container shares the host network (127.0.0.1 ports of the
# local stack are reachable) and sees the repo read-write at its own path (scripts
# in, --summary-export files out); run it with the repo as working directory or give
# absolute script paths. Pass settings with `-e KEY=VALUE`.
k6() {
  local local_bin="" kv=""
  if local_bin=$(type -P k6); then kv=$("$local_bin" version 2>/dev/null || true); fi
  if [ -n "$local_bin" ] && grep -Eq 'k6 v(1|[2-9])\.' <<<"$kv"; then
    # the version in use goes to the output of every run, so evidence records it
    [ "${1:-}" != run ] || echo "k6: $("$local_bin" version | head -1) (native)" >&2
    "$local_bin" "$@"
    return
  fi
  [ "${1:-}" != run ] || echo "k6: image $K6_IMAGE" >&2
  docker run --rm -i --name "s2t-k6-$$-$RANDOM" --network host \
    --user "$(id -u):$(id -g)" --cap-drop ALL --security-opt no-new-privileges \
    -e HOME=/tmp -v "$TOOLS_REPO_ROOT:$TOOLS_REPO_ROOT" -w "$PWD" \
    "$K6_IMAGE" "$@"
}
