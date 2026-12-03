# QEMU and cloud-localds for the boot tests (tests/boot/boot_local.sh) on machines
# without a native install (used by tests/lib/tools.sh). Debian packages on a
# digest-pinned base, versions pinned: a new Debian revision makes the build fail
# instead of silently changing the tool. Built locally on first use, never pushed.
# The container runs as the calling user with /dev/kvm passed through.
FROM debian:13.8-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      qemu-system-x86=1:10.0.13+ds-0+deb13u1 \
      qemu-utils=1:10.0.13+ds-0+deb13u1 \
      cloud-image-utils=0.33-1 \
      socat=1.8.0.3-1+deb13u1 \
 && rm -rf /var/lib/apt/lists/*
USER 65534:65534
ENTRYPOINT []
