#!/bin/sh
# Packages the static arm64 server binary and CA bundle into an Android APK.
# Expects dist/library-manager-linux-arm64 (and optionally
# dist/rootfs/etc/ssl/certs/ca-certificates.crt) from scripts/build-static.sh.
#
# Environment:
#   VERSION                   versionName stamped into the APK (default: 0.0.0-dev)
#   REBUILD                   rebuild counter folded into versionCode (default: 0)
#   ANDROID_KEYSTORE_PATH     optional keystore for release signing (else debug-signed)
#   ANDROID_KEYSTORE_PASSWORD optional keystore password
#   ANDROID_KEY_ALIAS         optional key alias
#   ANDROID_KEY_PASSWORD      optional key password
set -eu

cd "$(dirname "$0")/.."

BIN="dist/library-manager-linux-arm64"
CA="dist/rootfs/etc/ssl/certs/ca-certificates.crt"

if [ ! -f "$BIN" ]; then
  echo "error: $BIN not found; build the arm64 static binary first" >&2
  exit 1
fi

VERSION="${VERSION:-0.0.0-dev}"
REBUILD="${REBUILD:-0}"

# Derive a numeric Android versionCode: MAJOR*1000000 + MINOR*10000 + PATCH*100 + REBUILD
base="${VERSION%%-*}"
IFS=. read -r maj min pat <<EOF
$base
EOF
case "${maj:-0}" in ''|*[!0-9]*) maj=0 ;; esac
case "${min:-0}" in ''|*[!0-9]*) min=0 ;; esac
case "${pat:-0}" in ''|*[!0-9]*) pat=0 ;; esac
case "${REBUILD:-0}" in ''|*[!0-9]*) REBUILD=0 ;; esac
VERSION_CODE=$(( maj * 1000000 + min * 10000 + pat * 100 + REBUILD ))
if [ "$VERSION_CODE" -le 0 ]; then VERSION_CODE=1; fi

mkdir -p android/app/src/main/jniLibs/arm64-v8a android/app/src/main/assets
install -m 0755 "$BIN" android/app/src/main/jniLibs/arm64-v8a/liblibrarymanager.so
if [ -f "$CA" ]; then
  install -m 0644 "$CA" android/app/src/main/assets/ca-certificates.crt
fi

GRADLE_CMD="${GRADLE_CMD:-gradle}"
(cd android && "$GRADLE_CMD" assembleRelease \
  -PappVersion="$VERSION" \
  -PappVersionCode="$VERSION_CODE" \
  --no-daemon)

APK="android/app/build/outputs/apk/release/app-release.apk"
if [ ! -f "$APK" ]; then
  echo "error: expected APK at $APK" >&2
  exit 1
fi

mkdir -p dist
cp "$APK" dist/library-manager-android-arm64.apk
ls -lh dist/library-manager-android-arm64.apk
