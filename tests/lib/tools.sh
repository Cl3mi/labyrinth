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
TRIVY_IMAGE='aquasec/trivy:0.76.1@sha256:790fd66d1697395d8693d1acaa1ea702406a20f109b6fc7bac8db623eca6c06c'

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
  if type -P mvn >/dev/null && java -version 2>&1 | grep -q '"25[."]'; then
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
