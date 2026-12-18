#!/usr/bin/env bash
# Runs the conformance fixture (sample-app-native/Conformance.hs) on an Android
# emulator or device, taps every probe, and checks the result of each tap
# through the `conformance: ...` lines the app logs and a few screen colors.
#
#   conformance-test APK [OUT_DIR]
#
# APK is an .apk file or a directory holding one (a nix-build result, e.g.
# sample-app-native-mhs-android or sample-app-native-conformance-android).
# OUT_DIR (default: conformance-out) receives screenshots and the device log.
#
# With a device attached (adb devices, or ANDROID_SERIAL) the test uses it.
# Otherwise it boots a headless x86_64 emulator (needs KVM) and stops it at the
# end; `nix-build -A sample-app-native-android-conformance-test` provides the
# SDK, emulator and system image for that.
set -euo pipefail

apk=${1:?usage: conformance-test APK [OUT_DIR]}
out=${2:-conformance-out}
if [ -d "$apk" ]; then
  apk=$(find -L "$apk" -maxdepth 1 -name '*.apk' | head -n 1)
fi
[ -f "$apk" ] || { echo "no .apk at ${1}" >&2; exit 2; }
mkdir -p "$out"
out=$(cd "$out" && pwd)

package=io.dmj.miso
log="$out/logcat.txt"
raw=$(mktemp)
booted=0
avd_home=
logcat_pid=

cleanup() {
  rm -f "$raw"
  if [ -n "$logcat_pid" ]; then kill "$logcat_pid" 2>/dev/null || true; fi
  if [ "$booted" = 1 ]; then
    adb emu kill >/dev/null 2>&1 || true
    timeout 60 adb wait-for-disconnect >/dev/null 2>&1 || true
  fi
  if [ -n "$avd_home" ]; then rm -rf "$avd_home"; fi
}
trap cleanup EXIT

# Errors Lynx reported (one "onErrorOccurred type ..." line each, with the
# details), apart from one known at startup: the emscripten (wasm2js) glue in
# GHC-JS output logs "no native wasm support detected" with console.error on
# the main thread, which has no WebAssembly, and then runs without it.
errors() {
  grep -F 'onErrorOccurred type' "$log" | grep -vF "no native wasm support detected" || true
}

fail() {
  echo "FAIL: $*" >&2
  adb exec-out screencap -p > "$out/failure.png" 2>/dev/null || true
  echo "--- last conformance and error lines of the device log:" >&2
  grep -F 'conformance:' "$log" | tail -n 20 >&2 || true
  errors | tail -n 5 >&2
  exit 1
}

boot_emulator() {
  echo "No device attached: booting an emulator"
  avd_home=$(mktemp -d)
  export ANDROID_USER_HOME="$avd_home" ANDROID_AVD_HOME="$avd_home/avd"
  echo no | avdmanager create avd --force -n conformance -d pixel_5 \
    -k "system-images;android-34;google_apis;x86_64" > "$out/avdmanager.log" 2>&1
  local emulator=emulator
  if [ -n "${ANDROID_HOME:-}" ]; then emulator=$ANDROID_HOME/emulator/emulator; fi
  "$emulator" -avd conformance -no-window -no-audio -no-snapshot -no-boot-anim \
    -gpu swiftshader_indirect -memory 4096 -cores 4 > "$out/emulator.log" 2>&1 &
  booted=1
  timeout 120 adb wait-for-device
  local deadline=$((SECONDS + 600))
  until [ "$(adb shell getprop sys.boot_completed 2>/dev/null | tr -d '\r')" = 1 ]; do
    if [ "$SECONDS" -ge "$deadline" ]; then fail "the emulator did not boot in 10 minutes"; fi
    sleep 5
  done
  echo "Emulator booted"
}

# Waits for the app to log TEXT, as a whole console line. Main-thread lines
# carry Lynx's "[main-thread.js] " prefix.
expect() {
  local deadline=$((SECONDS + ${2:-60}))
  until grep -qF -- "\"$1\"" "$log"; do
    if [ -n "$(errors)" ]; then fail "Lynx reported an error while waiting for: $1"; fi
    if [ "$SECONDS" -ge "$deadline" ]; then fail "timed out waiting for: $1"; fi
    sleep 0.5
  done
  echo "ok: $1"
}

# A freshly booted emulator can still be applying configuration changes when
# the app starts. Each one relaunches the activity, whose new LynxView loads
# the app again from scratch. Wait until every load Lynx started has finished
# and none has started for 5 seconds.
settle() {
  local deadline=$((SECONDS + 180)) last=-1 since=$SECONDS starts ends
  while :; do
    starts=$(grep -c 'App::LoadApp start' "$log" || true)
    ends=$(grep -c 'App::LoadApp end' "$log" || true)
    if [ "$starts" != "$last" ]; then last=$starts; since=$SECONDS; fi
    if [ "$starts" -ge 1 ] && [ "$starts" = "$ends" ] && [ $((SECONDS - since)) -ge 5 ]; then break; fi
    if [ -n "$(errors)" ]; then fail "Lynx reported an error while the app was loading"; fi
    if [ "$SECONDS" -ge "$deadline" ]; then fail "the app did not finish loading ($starts started, $ends finished)"; fi
    sleep 0.5
  done
  echo "ok: app loaded ($starts time(s))"
}

# Prints "name top bottom" for every probe color found on the screen: the
# longest run of rows with that color in a column at 10% of the width, which
# is inside the panels and left of their labels.
bands() {
  adb exec-out screencap > "$raw"
  python3 - "$raw" <<'PY'
import struct, sys
data = open(sys.argv[1], 'rb').read()
w, h = struct.unpack_from('<II', data)
start = len(data) - w * h * 4
x = w // 10
colors = {
    'increment': (70, 130, 180),   # steelblue
    'toggle': (46, 139, 87),       # seagreen
    'dynamic': (47, 79, 79),       # darkslategray, the dynamic child
    'paint-shell': (51, 65, 85),
    'painted': (245, 158, 11),     # set by the MTS paint probe
    'read': (147, 112, 219),       # mediumpurple
    'child': (75, 0, 130),         # indigo
}
rows = {name: [] for name in colors}
for y in range(h):
    i = start + (y * w + x) * 4
    px = data[i:i + 3]
    for name, c in colors.items():
        if all(abs(a - b) <= 6 for a, b in zip(px, c)):
            rows[name].append(y)
for name, ys in rows.items():
    runs = []
    for y in ys:
        if runs and y == runs[-1][1] + 1:
            runs[-1][1] = y
        else:
            runs.append([y, y])
    if runs:
        top, bottom = max(runs, key=lambda r: r[1] - r[0])
        if bottom - top >= 20:
            print(name, top, bottom)
PY
}

# Polls the screen until probe color NAME is (has) or is not (lacks) on it.
expect_screen() {
  local deadline=$((SECONDS + 15)) found
  while :; do
    found=$(bands)
    if [ "$1" = has ] && grep -q "^$2 " <<< "$found"; then break; fi
    if [ "$1" = lacks ] && ! grep -q "^$2 " <<< "$found"; then break; fi
    if [ "$SECONDS" -ge "$deadline" ]; then
      fail "screen: $3 (found: $(tr '\n' ' ' <<< "$found"))"
    fi
    sleep 0.5
  done
  echo "ok: screen: $3"
}

# Center of a probe's band on the boot screen.
center() {
  awk -v n="$1" '$1 == n { print int(($2 + $3) / 2) }' "$out/boot-bands.txt"
}

tap() {
  local y
  y=$(center "$1")
  [ -n "$y" ] || fail "no $1 probe on the screen"
  adb shell input tap "$width_half" "$y"
}

devices=$(adb devices)
if [ -z "${ANDROID_SERIAL:-}" ] && ! grep -qE $'\tdevice$' <<< "$devices"; then
  boot_emulator
fi

echo "Installing $apk"
adb uninstall "$package" >/dev/null 2>&1 || true
adb install "$apk" > /dev/null
adb logcat -c
adb logcat -v threadtime > "$log" &
logcat_pid=$!
adb shell am start -W -n "$package/.MainActivity" > /dev/null

width=$(adb shell wm size | awk '/size/ { split($NF, a, "x"); w = a[1] } END { print w }')
width_half=$((width / 2))
echo "Screen: $(adb shell wm size | awk '/size/ { s = $NF } END { print s }')"

# The component mounts on both threads; the background thread's line means
# that taps are handled.
settle
expect "conformance: count=0 dynamic=True last=boot"
expect "[main-thread.js] conformance: count=0 dynamic=True last=boot"
expect_screen has child "first paint shows every probe"
bands > "$out/boot-bands.txt"
for probe in increment toggle dynamic paint-shell read child; do
  grep -q "^$probe " "$out/boot-bands.txt" || fail "no $probe probe on the first screen"
done
adb exec-out screencap -p > "$out/1-boot.png"

tap increment; expect "conformance: count=1 dynamic=True last=bts: increment"
tap increment; expect "conformance: count=2 dynamic=True last=bts: increment"
tap increment; expect "conformance: count=3 dynamic=True last=bts: increment"

tap toggle; expect "conformance: count=3 dynamic=False last=bts: toggle dynamic"
expect_screen lacks dynamic "dynamic child removed"
adb exec-out screencap -p > "$out/2-dynamic-removed.png"
tap toggle; expect "conformance: count=3 dynamic=True last=bts: toggle dynamic"
expect_screen has dynamic "dynamic child inserted again"

tap paint-shell; expect "[main-thread.js] conformance: mts paint"
expect_screen has painted "MTS-only background-color applied"

tap read; expect "[main-thread.js] conformance: mts read count=3"

tap child; expect "conformance: child parentCount=3 childCount=1"
tap child; expect "conformance: child parentCount=3 childCount=2"

# The parent's new count reaches the child as props.
tap increment; expect "conformance: count=4 dynamic=True last=bts: increment"
tap child; expect "conformance: child parentCount=4 childCount=3"

adb exec-out screencap -p > "$out/3-end.png"
if [ -n "$(errors)" ]; then fail "Lynx reported an error"; fi
echo "PASS: every conformance probe"
