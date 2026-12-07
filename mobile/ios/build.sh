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
#                      devices`; also LEKSAH_IOS_DEVICE.  Default: the one
#                      iPhone/iPad devicectl is connected to (by cable, or a
#                      network link already up), else the one paired device
#                      in reach, else the one last installed to
#                      (build/last-device) if it is in reach.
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

# --use-cache: regenerate only when project.yml (or the source tree's shape)
# changed, so an unchanged project keeps Xcode's incremental build state.
nix shell nixpkgs#xcodegen -c xcodegen generate --quiet --use-cache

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
  device="${2:-${LEKSAH_IOS_DEVICE:-}}"
  if [ -z "$device" ]; then
    # Physical iPhones and iPads only (a physical device's identifier is
    # 8-16 hex digits; simulators' are UUIDs).  Other paired devices nearby
    # (someone else's phone, an iPad) show as "available (paired)", so one
    # already "connected" (a cable, or a network link already up) wins, then
    # a single paired one in reach, then the last one installed to.
    devices=$(clean xcrun devicectl list devices 2>/dev/null | grep -E 'iPhone|iPad' || true)
    ids() { grep -oE '\b[0-9A-F]{8}-[0-9A-F]{16}\b' || true; }
    connected=$(echo "$devices" | grep ' connected ' | ids)
    reachable=$(echo "$devices" | grep -E ' connected |available \(paired\)' | ids)
    last=$(cat build/last-device 2>/dev/null || true)
    if [ "$(echo "$connected" | grep -c .)" = 1 ]; then device="$connected"
    elif [ "$(echo "$reachable" | grep -c .)" = 1 ]; then device="$reachable"
    elif [ -n "$last" ] && echo "$reachable" | grep -qx "$last"; then device="$last"
    else
      echo "Which device?  ./build.sh --install DEVICE (or set LEKSAH_IOS_DEVICE), one of:" >&2
      echo "$devices" | grep -E ' connected |available \(paired\)' \
        | sed -E 's/  +.*//; s/^/  /' >&2
      exit 1
    fi
  fi
  # A device reached over the network sometimes drops the first connection
  # ("disconnected immediately after connecting"): try once more.
  clean xcrun devicectl device install app --device "$device" "$app" \
    || { sleep 2; clean xcrun devicectl device install app --device "$device" "$app"; }
  echo "$device" > build/last-device
  clean xcrun devicectl device process launch --terminate-existing \
    --device "$device" "$bundle_id" || true
fi
