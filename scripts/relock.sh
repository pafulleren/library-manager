#!/bin/sh
# Regenerates library-manager.opam.locked inside the builder image, pinning the
# exact dependency versions CI installs. Run after changing dependencies in
# dune-project:
#
#   podman run --rm -v "$PWD":/src -v lm-opam:/opam lm-builder scripts/relock.sh
set -eu

cd "$(dirname "$0")/.."
OCAML_VERSION="${OCAML_VERSION:-5.5.2}"

if [ ! -d "$OPAMROOT/default" ]; then
  opam init --bare --disable-sandboxing --no-setup
  opam switch create default "ocaml-base-compiler.$OCAML_VERSION"
fi
eval "$(opam env --switch=default --set-switch)"
opam update --repositories
opam install . --deps-only --with-test
opam lock . --lock-suffix=locked
echo "Wrote library-manager.opam.locked"
