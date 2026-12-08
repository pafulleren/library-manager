#!/bin/sh
# Builds a fully static release binary inside the builder image
# (build/builder.Dockerfile). Used by CI and for local release builds:
#
#   podman build -t lm-builder -f build/builder.Dockerfile build
#   podman run --rm -v "$PWD":/src -v lm-opam:/opam lm-builder scripts/build-static.sh
#
# Expects the frontend to be prebuilt in frontend/prebuilt/ (see
# scripts/build-frontend.sh). Writes to dist/:
#   library-manager-linux-<arch>        the stripped static binary
#   BUILDINFO-linux-<arch>.json         versions of statically linked C libraries
#   rootfs/                             extra files for the OCI image
#
# Environment:
#   OCAML_VERSION  compiler version for a fresh opam switch (default below)
#   VERSION        release version to stamp into the binary (default: from dune-project)
#   REBUILD        rebuild counter recorded in BUILDINFO (default: 0)
#   SOURCE_REV     source revision recorded in BUILDINFO (default: git HEAD)
set -eu

cd "$(dirname "$0")/.."

# Separate build dir so a static build doesn't clobber the dev _build/.
export DUNE_BUILD_DIR=_build-static
# The checkout is owned by the host user, not the container's root.
git config --global --add safe.directory "$PWD" 2>/dev/null || true

OCAML_VERSION="${OCAML_VERSION:-5.5.2}"
REBUILD="${REBUILD:-0}"

case "$(uname -m)" in
  x86_64) arch=amd64 ;;
  aarch64) arch=arm64 ;;
  *) echo "unsupported architecture: $(uname -m)" >&2; exit 1 ;;
esac

if [ ! -f frontend/prebuilt/index.html ]; then
  echo "frontend/prebuilt/ is missing; run scripts/build-frontend.sh first" >&2
  exit 1
fi

# opam ------------------------------------------------------------------------

if [ ! -d "$OPAMROOT/default" ]; then
  opam init --bare --disable-sandboxing --no-setup
  opam switch create default "ocaml-base-compiler.$OCAML_VERSION"
fi
eval "$(opam env --switch=default --set-switch)"
opam update --repositories

if [ -f library-manager.opam.locked ]; then
  opam install . --deps-only --with-test --locked
else
  echo "warning: no library-manager.opam.locked, resolving latest versions" >&2
  opam install . --deps-only --with-test
fi

# build -----------------------------------------------------------------------

if [ -n "${VERSION:-}" ]; then
  # Stamped into the binary by lib/dune; dune-project is left untouched.
  export LIBRARY_MANAGER_VERSION="$VERSION"
fi

dune build --profile static @install @runtest

mkdir -p dist
out="dist/library-manager-linux-$arch"
install -m 0755 _build-static/install/default/bin/library-manager "$out"
strip "$out"

if readelf -d "$out" 2>/dev/null | grep -q NEEDED; then
  echo "error: $out is dynamically linked:" >&2
  readelf -d "$out" | grep NEEDED >&2
  exit 1
fi
file "$out"
"$out" --version

# OCI image root filesystem: CA bundle for outbound HTTPS, and empty volume
# directories so they are owned by the unprivileged runtime user.
mkdir -p dist/rootfs/etc/ssl/certs dist/rootfs-volumes/data dist/rootfs-volumes/library
cp /etc/ssl/certs/ca-certificates.crt dist/rootfs/etc/ssl/certs/

# BUILDINFO -------------------------------------------------------------------

# Source revision: SOURCE_REV if given, otherwise git's HEAD. In a colocated
# jj repo HEAD is the *parent* of the working-copy commit (@-), so local
# builds should pass SOURCE_REV explicitly (see README). CI checks out the
# exact commit with plain git, where HEAD is correct.
source_rev="${SOURCE_REV:-$(git rev-parse --verify --quiet HEAD 2>/dev/null || echo unknown)}"

pkg_version() {
  # apk prints "<name>-<version> <arch> {origin} (license) [installed]"
  apk list --installed "$1" 2>/dev/null | head -n1 | cut -d' ' -f1 | sed "s/^$1-//"
}

cat >"dist/BUILDINFO-linux-$arch.json" <<EOF
{
  "version": "$("$out" --version)",
  "rebuild": $REBUILD,
  "git": "$source_rev",
  "arch": "$arch",
  "alpine": "$(cat /etc/alpine-release)",
  "ocaml": "$(ocamlfind ocamlopt -version)",
  "openssl": "$(pkg_version openssl-libs-static)",
  "sqlite": "$(pkg_version sqlite-static)",
  "musl": "$(pkg_version musl)",
  "libev": "$(pkg_version libev-dev)",
  "built_at": "$(date -u +%Y-%m-%dT%H:%M:%SZ)"
}
EOF
cat "dist/BUILDINFO-linux-$arch.json"
