#!/bin/sh
# Builds the frontend into frontend/prebuilt/ (the input of the static build)
# and enforces the bundle size budget. Needs gleam, erlang and bun (the Nix
# devShell, or setup-beam + setup-bun in CI).
set -eu

cd "$(dirname "$0")/../frontend"

# Gzipped size budgets in bytes.
JS_BUDGET=$((350 * 1024))
CSS_BUDGET=$((1536 * 1024))

bun install --frozen-lockfile
rm -rf prebuilt
# Production builds of dependencies (otherwise Lit ships in dev mode).
NODE_ENV=production gleam run -m lustre/dev build --minify --outdir=prebuilt

gz() { gzip -9c "$1" | wc -c; }

fail=0
js=$(gz prebuilt/frontend.js)
css=$(cat prebuilt/*.css | gzip -9c | wc -c)
echo "frontend.js: $js bytes gzipped (budget $JS_BUDGET)"
echo "css (incl. inlined fonts): $css bytes gzipped (budget $CSS_BUDGET)"
[ "$js" -le "$JS_BUDGET" ] || { echo "error: JS bundle over budget" >&2; fail=1; }
[ "$css" -le "$CSS_BUDGET" ] || { echo "error: CSS/fonts over budget" >&2; fail=1; }
if grep -q "Lit is in dev mode" prebuilt/frontend.js; then
  echo "error: bundle contains a development build of Lit" >&2; fail=1
fi
exit $fail
