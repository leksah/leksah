# The Android SDK, JDK and Gradle for building the Leksah Android app
# (./build.sh), from the nixpkgs leksah's flake pins.
#
# Building with the Android SDK means accepting its license
# (https://developer.android.com/studio/terms); nixpkgs makes that explicit
# with `android_sdk.accept_license`, set here.
let
  # leksah's nixpkgs: haskellNix's nixpkgs-unstable, as flake.lock pins it.
  lock = builtins.fromJSON (builtins.readFile ../../flake.lock);
  nixpkgs = builtins.fetchTree
    lock.nodes.${lock.nodes.haskellNix.inputs.nixpkgs-unstable}.locked;
in
#
# `withEmulator = true` adds the emulator and an API 35 system image for this
# Mac's architecture (a few GB), for trying the app without a phone:
#   nix develop --impure --expr "import $(pwd)/shell.nix { withEmulator = true; }"
# (see the README's "Without a phone").
{ pkgs ? import nixpkgs {
    config = { allowUnfree = true; android_sdk.accept_license = true; };
  }
, withEmulator ? false }:
let
  android = pkgs.androidenv.composeAndroidPackages {
    platformVersions = [ "35" ];
    buildToolsVersions = [ "35.0.0" ];
    includeEmulator = withEmulator;
    includeSystemImages = withEmulator;
    systemImageTypes = [ "google_apis" ];
    abiVersions = [ (if pkgs.stdenv.hostPlatform.isAarch64 then "arm64-v8a" else "x86_64") ];
    includeNDK = false;
  };
  sdk = "${android.androidsdk}/libexec/android-sdk";
in pkgs.mkShell {
  packages = [ android.androidsdk pkgs.jdk17 pkgs.gradle ];
  ANDROID_HOME = sdk;
  ANDROID_SDK_ROOT = sdk;
  JAVA_HOME = pkgs.jdk17.home;
  # AGP downloads its own aapt2 from Google's Maven; point it at the SDK's.
  GRADLE_OPTS = "-Dorg.gradle.project.android.aapt2FromMavenOverride=${sdk}/build-tools/35.0.0/aapt2";
}
