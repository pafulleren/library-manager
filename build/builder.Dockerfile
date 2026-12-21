# Builder image for fully static (musl) release binaries.
#
# The base is pinned by digest and bumped by Dependabot. `apk upgrade` pulls in
# the latest security fixes from the pinned Alpine branch; the scheduled
# rebuild workflow builds this with --pull --no-cache so fixes to statically
# linked libraries (OpenSSL, SQLite, musl) are picked up.
FROM docker.io/library/alpine:3.25@sha256:deacde40308b959536d03736c06b3d40e090189155a25fe244ec5c606cf9dc2e

RUN apk upgrade --no-cache \
 && apk add --no-cache \
      bash build-base ca-certificates curl file git m4 patch rsync unzip \
      bubblewrap opam \
      libev-dev \
      openssl-dev openssl-libs-static \
      sqlite-dev sqlite-static \
      gmp-dev gmp-static \
      zlib-dev zlib-static \
      linux-headers pkgconf

ENV OPAMROOT=/opam \
    OPAMYES=1 \
    OPAMCONFIRMLEVEL=unsafe-yes \
    OPAMROOTISOK=1 \
    OPAMDEPEXTYES=1

WORKDIR /src
