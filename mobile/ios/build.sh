#!/usr/bin/env bash
# Build the Leksah iOS remote client and, with --install, put it on a device.
#
#   LEKSAH_IOS_TEAM=ABCDE12345 ./build.sh [--install [DEVICE]]
#
# LEKSAH_IOS_TEAM      your Apple developer team id (required: automatic signing)
# LEKSAH_IOS_BUNDLE_ID the app's bundle id (default org.leksah.remote; a bundle
#                      id belongs to one team, so pick your own if that one is
#                      taken)
# LEKSAH_PAIRING_URL   optional: a URL `leksah-cmd remote url` printed, built
#                      into the app so it connects without being asked (the
#                      token is then in the app bundle: keep such builds to
#                      your own devices)
# DEVICE               a device name or identifier from `xcrun devicectl list
#                      devices` (default: the only connected iPhone/iPad)
#
# Needs Xcode (the system one) and nix (for xcodegen).  The build runs with a
# clean environment: a nix shell's DEVELOPER_DIR/SDKROOT would point xcodebuild
# at nix's macOS SDK.
set -euo pipefail
cd "$(dirname "$0")"

: "${LEKSAH_IOS_TEAM:?set LEKSAH_IOS_TEAM to your Apple developer team id}"
bundle_id="${LEKSAH_IOS_BUNDLE_ID:-org.leksah.remote}"
developer_dir="${LEKSAH_DEVELOPER_DIR:-/Applications/Xcode.app/Contents/Developer}"

clean() {
  env -i HOME="$HOME" USER="${USER:-}" PATH=/usr/bin:/bin:/usr/sbin:/sbin \
    DEVELOPER_DIR="$developer_dir" "$@"
}

nix shell nixpkgs#xcodegen -c xcodegen generate --quiet

clean xcodebuild -project Leksah.xcodeproj -scheme Leksah -configuration Release \
  -destination 'generic/platform=iOS' -derivedDataPath build \
  -allowProvisioningUpdates \
  DEVELOPMENT_TEAM="$LEKSAH_IOS_TEAM" LEKSAH_IOS_BUNDLE_ID="$bundle_id" \
  LEKSAH_PAIRING_URL="${LEKSAH_PAIRING_URL:-}" \
  build > build.log 2>&1 || {
    grep -E 'error:|BUILD FAILED' build.log | sort -u >&2
    echo "build failed; see $(pwd)/build.log" >&2
    exit 1
  }
app="$(pwd)/build/Build/Products/Release-iphoneos/Leksah.app"
echo "built $app"

if [ "${1:-}" = "--install" ]; then
  device="${2:-}"
  if [ -z "$device" ]; then
    # The one reachable iPhone or iPad: by cable ("connected") or over the
    # network ("available (paired)").  (A physical device's identifier is
    # 8-16 hex digits; simulators' are UUIDs.)
    device=$(clean xcrun devicectl list devices 2>/dev/null \
      | grep -E ' connected |available \(paired\)' | grep -E 'iPhone|iPad' \
      | grep -oE '\b[0-9A-F]{8}-[0-9A-F]{16}\b' || true)
    [ "$(echo "$device" | grep -c .)" = 1 ] || {
      echo "connect one iPhone or iPad, or name it: ./build.sh --install DEVICE" >&2
      exit 1
    }
  fi
  clean xcrun devicectl device install app --device "$device" "$app"
  clean xcrun devicectl device process launch --device "$device" "$bundle_id" || true
fi
