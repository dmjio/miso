#!/usr/bin/env bash
# Runs the conformance fixture (sample-app-native/Conformance.hs) on an iOS
# simulator, taps every probe, and checks the result of each tap through the
# `conformance: ...` lines the app logs and a few screen colors, like
# ../android/conformance-test.sh.
#
#   conformance-test.sh PRODUCTS [OUT_DIR]
#
# PRODUCTS is the Build/Products directory of `xcodebuild build-for-testing`
# for the simulator, with the conformance bundle in MisoLynx.app/Resource/.
# OUT_DIR (default: conformance-out) receives screenshots, the simulator log
# and the xcodebuild log.
#
# It creates a simulator (an iPhone on the newest iOS runtime installed),
# boots it, and deletes it at the end. simctl cannot tap, so the
# MisoLynxUITests runner (UITests/TapServer.m) launches the app and taps where
# this script asks.
set -euo pipefail

products=${1:?usage: conformance-test.sh PRODUCTS [OUT_DIR]}
out=${2:-conformance-out}
products=$(cd "$products" && pwd)
app="$products/Debug-iphonesimulator/MisoLynx.app"
xctestrun=$(find "$products" -maxdepth 1 -name '*.xctestrun' | head -n 1)
if [ ! -d "$app" ] || [ -z "$xctestrun" ]; then
  echo "no Debug-iphonesimulator/MisoLynx.app or .xctestrun in $1" >&2
  exit 2
fi
mkdir -p "$out"
out=$(cd "$out" && pwd)

log="$out/simulator.log"
taps=$(mktemp -d)
shots=$(mktemp -d)
udid=
log_pid=
server_pid=
tap_count=0

cleanup() {
  if [ -n "$server_pid" ]; then
    { printf 'stop\n' > "$taps/next" && mv "$taps/next" "$taps/$((tap_count + 1))"; } || true
    sleep 5
    kill "$server_pid" 2>/dev/null || true
  fi
  if [ -n "$log_pid" ]; then kill "$log_pid" 2>/dev/null || true; fi
  if [ -n "$udid" ]; then
    xcrun simctl shutdown "$udid" >/dev/null 2>&1 || true
    xcrun simctl delete "$udid" >/dev/null 2>&1 || true
  fi
  rm -rf "$taps" "$shots"
}
trap cleanup EXIT

# Errors Lynx reported (the host logs one "MisoLynx: Lynx error" line each),
# apart from one known at startup: the emscripten (wasm2js) glue in GHC-JS
# output logs "no native wasm support detected" with console.error on the
# main thread, which has no WebAssembly, and then runs without it.
errors() {
  grep -F 'MisoLynx: Lynx error' "$log" | grep -vF "no native wasm support detected" || true
}

screenshot() {
  xcrun simctl io "$udid" screenshot --type=png "$1" >/dev/null 2>&1
}

fail() {
  echo "FAIL: $*" >&2
  screenshot "$out/failure.png" || true
  echo "--- last conformance and error lines of the simulator log:" >&2
  grep -F 'conformance:' "$log" | tail -n 20 >&2 || true
  errors | tail -n 5 >&2
  exit 1
}

# fail, after printing the colors that the last screen check saw.
screen_fail() {
  echo "--- colors down the screen at the last screen check (r,g,b top bottom):" >&2
  cat "$out/column.txt" >&2 || true
  fail "$@"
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

# Prints "screen WIDTH HEIGHT" and "name top bottom" for every probe color
# found on the screen: the longest run of rows with that color in a column at
# 10% of the width, which is inside the panels and left of their labels.
# simctl's screenshots are sRGB, like the probes' colors.
bands() {
  screenshot "$shots/screen.png"
  sips -s format bmp "$shots/screen.png" --out "$shots/screen.bmp" >/dev/null
  python3 - "$shots/screen.bmp" "$out/column.txt" <<'PY'
import struct, sys
d = open(sys.argv[1], 'rb').read()
off = struct.unpack_from('<I', d, 10)[0]
w, h, _, bpp, comp = struct.unpack_from('<iiHHI', d, 18)
top_down = h < 0
h = abs(h)
if comp in (3, 6):   # BI_BITFIELDS: the masks follow the 40-byte header
    masks = struct.unpack_from('<III', d, 54)
else:
    masks = (0xff0000, 0xff00, 0xff)
shifts = [(m & -m).bit_length() - 1 for m in masks]
size = bpp // 8
stride = (bpp * w + 31) // 32 * 4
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
column = []
for y in range(h):
    row = y if top_down else h - 1 - y
    i = off + row * stride + x * size
    v = int.from_bytes(d[i:i + size], 'little')
    column.append(tuple((v & m) >> s for m, s in zip(masks, shifts)))

def runs(ys):
    out = []
    for y in ys:
        if out and y == out[-1][1] + 1:
            out[-1][1] = y
        else:
            out.append([y, y])
    return out

# Every run of 10 or more rows of one color, for failure messages.
with open(sys.argv[2], 'w') as f:
    start = 0
    for y in range(1, h + 1):
        if y == h or column[y] != column[start]:
            if y - start >= 10:
                f.write('%d,%d,%d %d %d\n' % (column[start] + (start, y - 1)))
            start = y
print('screen', w, h)
for name, c in colors.items():
    ys = [y for y, px in enumerate(column) if all(abs(a - b) <= 6 for a, b in zip(px, c))]
    found = runs(ys)
    if found:
        top, bottom = max(found, key=lambda r: r[1] - r[0])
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
      screen_fail "screen: $3 (found: $(tr '\n' ' ' <<< "$found"))"
    fi
    sleep 0.5
  done
  echo "ok: screen: $3"
}

# Center of a probe's band on the boot screen.
center() {
  awk -v n="$1" '$1 == n { print int(($2 + $3) / 2) }' "$out/boot-bands.txt"
}

# Waits up to SECS for FILE, failing early if the tap server has exited.
wait_for() {
  local deadline=$((SECONDS + $2))
  until [ -e "$1" ]; do
    if ! kill -0 "$server_pid" 2>/dev/null; then
      tail -n 30 "$out/xcodebuild.log" >&2 || true
      server_pid=
      fail "the tap server (xcodebuild) exited; see xcodebuild.log"
    fi
    if [ "$SECONDS" -ge "$deadline" ]; then fail "$3"; fi
    sleep 0.2
  done
}

# Touches that have ended, and those that iOS cancelled. Lynx logs
# touchesEnded when a tap goes through and touchesCancelled when iOS cancels
# the touch, which it sometimes does to XCTest's taps on a loaded CI runner.
touch_ends() {
  grep -cE 'LynxTouchHandler: touches(Ended|Cancelled)' "$log" || true
}
cancelled_touches() {
  grep -cF 'LynxTouchHandler: touchesCancelled' "$log" || true
}

# Taps probe NAME. A cancelled touch fired no tap and changed nothing, so it
# taps again, up to 3 times. The caller's expect checks what the tap did.
tap() {
  local y attempt ends cancels deadline
  y=$(center "$1")
  [ -n "$y" ] || screen_fail "no $1 probe on the screen"
  for attempt in 1 2 3; do
    ends=$(touch_ends)
    cancels=$(cancelled_touches)
    tap_count=$((tap_count + 1))
    awk -v y="$y" -v h="$height" 'BEGIN { printf "0.5 %.5f\n", y / h }' > "$taps/next"
    mv "$taps/next" "$taps/$tap_count"
    # On a slow runner XCTest can spend over a minute finding the app
    # (about 30s per retry) before it taps, so allow 3 minutes.
    wait_for "$taps/$tap_count.done" 180 "the tap server did not tap $1"
    # If the touch's end never shows in the log, leave it to expect.
    deadline=$((SECONDS + 15))
    until [ "$(touch_ends)" -gt "$ends" ]; do
      [ "$SECONDS" -lt "$deadline" ] || return 0
      sleep 0.2
    done
    [ "$(cancelled_touches)" -gt "$cancels" ] || return 0
    echo "iOS cancelled the tap on $1 (try $attempt)"
  done
  fail "iOS cancelled 3 taps on $1 in a row"
}

# A new iPhone on the newest iOS runtime.
read -r runtime device_type <<EOF
$(xcrun simctl list -j runtimes available | python3 -c '
import json, re, sys
runtimes = [r for r in json.load(sys.stdin)["runtimes"]
            if r.get("isAvailable") and r["identifier"].split(".")[-1].startswith("iOS-")]
runtime = max(runtimes, key=lambda r: [int(p) for p in r["version"].split(".")])
def number(t):
    m = re.fullmatch(r"iPhone (\d+)", t["name"])
    return int(m.group(1)) if m else -1
phone = max(runtime["supportedDeviceTypes"], key=number)
print(runtime["identifier"], phone["identifier"])
')
EOF
echo "Simulator: $device_type on $runtime"
udid=$(xcrun simctl create conformance "$device_type" "$runtime")
xcrun simctl boot "$udid"
xcrun simctl bootstatus "$udid" -b > "$out/bootstatus.log" 2>&1
echo "Simulator booted"

xcrun simctl install "$udid" "$app"
xcrun simctl spawn "$udid" log stream --level debug --style compact \
  --predicate 'process == "MisoLynx"' > "$log" 2>&1 &
log_pid=$!

echo "Starting the tap server, which launches the app"
TEST_RUNNER_CONFORMANCE_TAPS="$taps" xcodebuild test-without-building \
  -xctestrun "$xctestrun" -destination "id=$udid" > "$out/xcodebuild.log" 2>&1 &
server_pid=$!
wait_for "$taps/ready" 300 "the tap server did not start the app in 5 minutes"

# The component mounts on both threads; the background thread's line means
# that taps are handled.
expect "conformance: count=0 dynamic=True last=boot" 180
expect "[main-thread.js] conformance: count=0 dynamic=True last=boot"
expect_screen has child "first paint shows every probe"
bands > "$out/boot-bands.txt"
for probe in increment toggle dynamic paint-shell read child; do
  grep -q "^$probe " "$out/boot-bands.txt" || screen_fail "no $probe probe on the first screen"
done
height=$(awk '$1 == "screen" { print $3 }' "$out/boot-bands.txt")
echo "Screen: $(awk '$1 == "screen" { print $2 "x" $3 }' "$out/boot-bands.txt")"
screenshot "$out/1-boot.png"

tap increment; expect "conformance: count=1 dynamic=True last=bts: increment"
tap increment; expect "conformance: count=2 dynamic=True last=bts: increment"
tap increment; expect "conformance: count=3 dynamic=True last=bts: increment"

tap toggle; expect "conformance: count=3 dynamic=False last=bts: toggle dynamic"
expect_screen lacks dynamic "dynamic child removed"
screenshot "$out/2-dynamic-removed.png"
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

screenshot "$out/3-end.png"
if [ -n "$(errors)" ]; then fail "Lynx reported an error"; fi
echo "PASS: every conformance probe"
