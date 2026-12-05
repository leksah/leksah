#!/usr/bin/env bash
# Build the Leksah Android remote client (a debug APK) and, with --install,
# put it on the device adb sees.
#
#   ./build.sh [--install]
#
# Needs nix; the Android SDK, JDK and Gradle come from ./shell.nix.  Gradle
# fetches the Android Gradle plugin from Google's Maven the first time.
set -euo pipefail
cd "$(dirname "$0")"
nix develop --impure --expr "import $(pwd)/shell.nix {}" -c \
  gradle --no-daemon --quiet :app:assembleDebug
apk="$(pwd)/app/build/outputs/apk/debug/app-debug.apk"
echo "built $apk"
if [ "${1:-}" = "--install" ]; then
  nix develop --impure --expr "import $(pwd)/shell.nix {}" -c adb install -r "$apk"
fi
