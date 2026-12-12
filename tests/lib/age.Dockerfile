# age and age-keygen for machines without a native install (used by
# tests/lib/tools.sh). age's author publishes release binaries but no container
# image, so this is Alpine's signed package (built from source by the distro,
# verified by apk) on a digest-pinned base, with the package version pinned: a
# new Alpine revision of the package makes the build fail instead of silently
# changing the tool. Built locally on first use, never pushed.
FROM alpine:3.24.4@sha256:f59abe656b692d901e184be3445e084786602108599d2a51d229c0f5a48c71bf
RUN apk add --no-cache age=1.3.2-r1
USER 65534:65534
ENTRYPOINT []
