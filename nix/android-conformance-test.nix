# sample-app-native/android/conformance-test.sh, with an Android SDK that has
# the emulator and an android-34 google_apis x86_64 system image, for running
# the conformance fixture on an emulator (see the script's header).
{ pkgs }:

let
  sdk = (pkgs.androidenv.composeAndroidPackages {
    platformVersions    = [ "34" ];
    includeEmulator     = true;
    includeSystemImages = true;
    systemImageTypes    = [ "google_apis" ];
    abiVersions         = [ "x86_64" ];
  }).androidsdk;
in
pkgs.writeShellApplication {
  name = "conformance-test";
  runtimeInputs = [ sdk pkgs.python3 pkgs.coreutils pkgs.findutils pkgs.gawk pkgs.gnugrep ];
  runtimeEnv = {
    ANDROID_HOME = "${sdk}/libexec/android-sdk";
    ANDROID_SDK_ROOT = "${sdk}/libexec/android-sdk";
  };
  text = builtins.readFile ../sample-app-native/android/conformance-test.sh;
}
