# Runtime image: just the static binary, a CA bundle and two volumes.
# Build after scripts/build-static.sh has produced dist/ for each platform:
#
#   docker buildx build --platform linux/amd64,linux/arm64 -t library-manager .
FROM scratch

ARG TARGETARCH

COPY dist/rootfs/ /
COPY --chown=65534:65534 dist/rootfs-volumes/ /
COPY dist/library-manager-linux-${TARGETARCH} /library-manager

ENV LIBRARY_MANAGER_HOST=0.0.0.0 \
    LIBRARY_MANAGER_PORT=8080 \
    LIBRARY_MANAGER_DATA_DIR=/data \
    LIBRARY_MANAGER_LIBRARY_DIR=/library

VOLUME ["/data", "/library"]
EXPOSE 8080
USER 65534:65534

ENTRYPOINT ["/library-manager"]
