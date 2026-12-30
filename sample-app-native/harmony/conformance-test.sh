#!/usr/bin/env bash
# Runs the conformance fixture (sample-app-native/Conformance.hs) in the
# HarmonyOS host on an OpenHarmony emulator, taps every probe, and checks the
# result of each tap through the `conformance: ...` lines the app logs and a few
# screen colors, like ../android/conformance-test.sh.
#
#   conformance-test.sh HAP [OUT_DIR]
#
# HAP is the host built with a conformance bundle; openharmony-hap.py makes the
# copy OpenHarmony accepts. OUT_DIR (default: conformance-out) receives
# screenshots, the device log and the emulator's log.
#
# EMULATOR is the images directory of an unpacked Oniro emulator, a QEMU build
# of OpenHarmony (github.com/eclipse-oniro4openharmony/device_board_oniro): the
# script boots it without a window (needs KVM and qemu-system-x86_64) and stops
# it at the end. Without EMULATOR it uses the device hdc is connected to. hdc,
# from the OpenHarmony SDK, is on the PATH or in HDC.
set -euo pipefail

hap=${1:?usage: conformance-test.sh HAP [OUT_DIR]}
out=${2:-conformance-out}
[ -f "$hap" ] || { echo "no HAP at $hap" >&2; exit 2; }
mkdir -p "$out"
out=$(cd "$out" && pwd)

hdc_bin=${HDC:-hdc}
package=io.dmj.miso
ability=EntryAbility
log="$out/hilog.txt"
target=
emulator_pid=
log_pid=
touch "$log"

# hdc reads stdin and ends lines with CRLF.
hdc() {
  timeout "${hdc_timeout:-60}" "$hdc_bin" ${target:+-t "$target"} "$@" < /dev/null 2>&1 | tr -d '\r'
}

cleanup() {
  if [ -n "$log_pid" ]; then kill "$log_pid" 2>/dev/null || true; fi
  if [ -n "$emulator_pid" ]; then
    kill "$emulator_pid" 2>/dev/null || true
    wait "$emulator_pid" 2>/dev/null || true
  fi
  timeout 20 "$hdc_bin" kill >/dev/null 2>&1 || true
}
trap cleanup EXIT

screenshot() {
  rm -f "$1"
  hdc shell uitest screenCap -p /data/local/tmp/conformance.png > /dev/null || return 1
  hdc file recv /data/local/tmp/conformance.png "$1" > /dev/null || return 1
  [ -s "$1" ]
}

fail() {
  echo "FAIL: $*" >&2
  screenshot "$out/failure.png" || true
  local pid
  pid=$(hdc shell pidof "$package" | grep -oE '^[0-9]+' || true)
  echo "--- app process: ${pid:-not running}; its last log lines and crash reports:" >&2
  if [ -n "$pid" ]; then awk -v p="$pid" '$3 == p' "$log" | tail -n 60 | cut -c1-300 >&2; fi
  hdc shell "ls -la /data/log/faultlog/faultlogger; cat /data/log/faultlog/faultlogger/*miso*" > "$out/faults.txt" || true
  head -n 60 "$out/faults.txt" | cut -c1-300 >&2 || true
  echo "--- last conformance lines of the device log:" >&2
  grep -F 'conformance:' "$log" | tail -n 20 >&2 || true
  if [ -s "$out/column.txt" ]; then
    echo "--- colors down the screen at the last screen check (r,g,b top bottom):" >&2
    cat "$out/column.txt" >&2
  fi
  exit 1
}

boot_emulator() {
  echo "Booting the emulator"
  target=127.0.0.1:55555
  # OpenHarmony closes an app whose main thread is busy for several seconds, as
  # MicroHs's is while it starts on a CI runner. run.sh has a factor for these
  # limits, but raises it only without KVM.
  sed 's/^timeout_ratio=1$/timeout_ratio=8/' "$EMULATOR/run.sh" > "$EMULATOR/run-slow.sh"
  grep -q '^timeout_ratio=8$' "$EMULATOR/run-slow.sh" || fail "run.sh has no timeout_ratio=1 to raise"
  # The screen is small, as the CPU renders it, but wide enough that the status
  # line does not wrap, which would move the probes.
  bash "$EMULATOR/run-slow.sh" --headless --audio none --gpu off --smp "$(nproc)" \
    --resolution 432x864 --connect "$target" "$EMULATOR" > "$out/emulator.log" 2>&1 < /dev/null &
  emulator_pid=$!
  local start=$SECONDS result
  until [ "$(hdc_timeout=10 hdc shell param get bootevent.boot.completed | tr -d ' \n')" = true ]; do
    if ! kill -0 "$emulator_pid" 2>/dev/null; then
      tail -n 60 "$out/emulator.log" >&2
      emulator_pid=
      fail "the emulator exited"
    fi
    if [ $((SECONDS - start)) -ge 300 ]; then fail "the emulator did not boot in 5 minutes"; fi
    # A connection made while the guest is starting can go stale: drop it and
    # connect again.
    timeout 10 "$hdc_bin" tconn "$target" -remove > /dev/null 2>&1 < /dev/null || true
    result=$(timeout 10 "$hdc_bin" tconn "$target" 2>&1 < /dev/null || true)
    echo "$((SECONDS - start))s: $result; $(timeout 10 "$hdc_bin" list targets -v 2>&1 < /dev/null | tr -d '\r' | tr '\n' ' ')" >> "$out/connect.log"
    sleep 3
  done
  echo "Emulator booted in $((SECONDS - start))s"
}

# Starts the app. The system refuses while the lock screen is up, which goes
# away with a swipe, so this tries until the app starts.
start_app() {
  local deadline=$((SECONDS + 180)) result
  while :; do
    hdc shell power-shell wakeup > /dev/null || true
    hdc shell power-shell timeout -o 86400000 > /dev/null || true
    hdc shell uinput -T -m 180 600 180 100 300 > /dev/null || true
    sleep 1
    result=$(hdc shell aa start -a "$ability" -b "$package" || true)
    if grep -q 'start ability successfully' <<< "$result"; then break; fi
    if [ "$SECONDS" -ge "$deadline" ]; then fail "the app did not start: $result"; fi
    sleep 2
  done
  echo "App started"
}

# Waits for the app to log TEXT, as a whole console line. Only the background
# thread's lines reach the log: Lynx 4.0.3 on HarmonyOS does not print the main
# thread's, so the MTS probes are checked on the screen.
expect() {
  local deadline=$((SECONDS + ${2:-60}))
  until grep -qF -- "\"$1\"" "$log"; do
    if [ "$SECONDS" -ge "$deadline" ]; then fail "timed out waiting for: $1"; fi
    sleep 0.5
  done
  echo "ok: $1"
}

# Prints "screen WIDTH HEIGHT" and "name top bottom" for every probe color found
# on the screen: the longest run of rows with that color in a column at 10% of
# the width, which is inside the panels and left of their labels. For the MTS
# read probe it also prints "read-label GREEN", how bright its label is. Prints
# nothing if the screenshot failed or arrived damaged; the callers try again.
bands() {
  screenshot "$out/screen.png" || return 0
  python3 - "$out/screen.png" "$out/column.txt" 2>> "$out/screenshot-errors.txt" <<'PY' || true
import struct, sys, zlib
d = open(sys.argv[1], 'rb').read()
if d[:8] != b'\x89PNG\r\n\x1a\n':
    sys.exit('not a PNG')
pos, idat = 8, b''
while pos + 12 < len(d):   # hdc can cut off the end, which holds no pixels
    size, kind = struct.unpack_from('>I4s', d, pos)
    body = d[pos + 8:pos + 8 + size]
    if kind == b'IHDR':
        w, h, depth, color, _, _, interlace = struct.unpack('>IIBBBBB', body)
    elif kind == b'IDAT':
        idat += body
    pos += 12 + size
if depth != 8 or color not in (2, 6) or interlace:
    sys.exit('unexpected PNG format: depth %d, color type %d' % (depth, color))
bpp = 3 if color == 2 else 4
raw, stride = zlib.decompressobj().decompress(idat), w * bpp
if len(raw) < h * (stride + 1):
    sys.exit('the screenshot is cut off')
x = w // 10
prev, column, brightest = bytearray(stride), [], []
for y in range(h):
    at = y * (stride + 1)
    kind, row = raw[at], bytearray(raw[at + 1:at + 1 + stride])
    for i in range(stride if kind else 0):
        a = row[i - bpp] if i >= bpp else 0
        b = prev[i]
        c = prev[i - bpp] if i >= bpp else 0
        if kind == 1:
            p = a
        elif kind == 2:
            p = b
        elif kind == 3:
            p = (a + b) // 2
        else:
            pa, pb, pc = abs(b - c), abs(a - c), abs(a + b - 2 * c)
            p = a if pa <= pb and pa <= pc else b if pb <= pc else c
        row[i] = (row[i] + p) & 255
    prev = row
    column.append(tuple(row[x * bpp:x * bpp + 3]))
    brightest.append(max(row[1::bpp]))
colors = {
    'increment': (70, 130, 180),   # steelblue
    'toggle': (46, 139, 87),       # seagreen
    'dynamic': (47, 79, 79),       # darkslategray, the dynamic child
    'paint-shell': (51, 65, 85),
    'painted': (245, 158, 11),     # set by the MTS paint probe
    'read': (147, 112, 219),       # mediumpurple
    'child': (75, 0, 130),         # indigo
}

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
    runs = []
    for y, px in enumerate(column):
        if all(abs(a - b) <= 6 for a, b in zip(px, c)):
            if runs and y == runs[-1][1] + 1:
                runs[-1][1] = y
            else:
                runs.append([y, y])
    if runs:
        top, bottom = max(runs, key=lambda r: r[1] - r[0])
        if bottom - top >= 20:
            print(name, top, bottom)
            # Green of its label (white, over a panel of green 112).
            if name == 'read':
                print('read-label', max(brightest[top:bottom + 1]))
PY
}

# Polls the screen until probe color NAME is (has) or is not (lacks) on it.
expect_screen() {
  local deadline=$((SECONDS + ${4:-30})) found
  while :; do
    found=$(bands)
    if [ "$1" = has ] && grep -q "^$2 " <<< "$found"; then break; fi
    if [ "$1" = lacks ] && grep -q '^screen ' <<< "$found" && ! grep -q "^$2 " <<< "$found"; then break; fi
    if [ "$SECONDS" -ge "$deadline" ]; then
      fail "screen: $3 (found: $(tr '\n' ' ' <<< "$found"))"
    fi
    sleep 0.5
  done
  echo "$found" > "$out/bands.txt"
  echo "ok: screen: $3"
}

# Taps the center of a probe's band on the boot screen.
tap() {
  local y
  y=$(awk -v n="$1" '$1 == n { print int(($2 + $3) / 2) }' "$out/boot-bands.txt")
  [ -n "$y" ] || fail "no $1 probe on the screen"
  hdc shell uinput -T -c "$width_half" "$y" > /dev/null
}

if [ -n "${EMULATOR:-}" ]; then boot_emulator; fi

echo "Installing $hap"
hdc uninstall "$package" > /dev/null || true
deadline=$((SECONDS + 120))
until result=$(hdc install -r "$hap") && grep -q 'install bundle successfully' <<< "$result"; do
  if [ "$SECONDS" -ge "$deadline" ]; then fail "the HAP did not install: $result"; fi
  sleep 5
done

# Keep every line: no flow control, and a buffer that outlasts a slow reader.
hdc shell "hilog -Q pidoff; hilog -Q domainoff; hilog -G 16M; hilog -r" > /dev/null || true
"$hdc_bin" ${target:+-t "$target"} shell hilog > "$log" 2>&1 < /dev/null &
log_pid=$!
start_app

# The background thread's line means that taps are handled.
expect "conformance: count=0 dynamic=True last=boot" 120
expect_screen has child "first paint shows every probe" 90
cp "$out/bands.txt" "$out/boot-bands.txt"
for probe in increment toggle dynamic paint-shell read child; do
  grep -q "^$probe " "$out/boot-bands.txt" || fail "no $probe probe on the first screen"
done
width_half=$(awk '$1 == "screen" { print int($2 / 2) }' "$out/boot-bands.txt")
echo "Screen: $(awk '$1 == "screen" { print $2 "x" $3 }' "$out/boot-bands.txt")"
cp "$out/screen.png" "$out/1-boot.png"

tap increment; expect "conformance: count=1 dynamic=True last=bts: increment"
tap increment; expect "conformance: count=2 dynamic=True last=bts: increment"
tap increment; expect "conformance: count=3 dynamic=True last=bts: increment"

tap toggle; expect "conformance: count=3 dynamic=False last=bts: toggle dynamic"
expect_screen lacks dynamic "dynamic child removed"
cp "$out/screen.png" "$out/2-dynamic-removed.png"
tap toggle; expect "conformance: count=3 dynamic=True last=bts: toggle dynamic"
expect_screen has dynamic "dynamic child inserted again"

tap paint-shell
expect_screen has painted "MTS-only background-color applied"

# The main thread sets the label's opacity from the count it read: 0.35 + 0.13
# for each, so 0.74 (green 218) for 3, and 0.35 (green 162) had it read 0.
tap read
deadline=$((SECONDS + 30))
while :; do
  green=$(bands | awk '$1 == "read-label" { print $2 }')
  if [ -n "$green" ] && [ "$green" -ge 212 ] && [ "$green" -le 224 ]; then break; fi
  if [ "$SECONDS" -ge "$deadline" ]; then fail "screen: MTS read the hydrated count (label green: ${green:-none}, not 218)"; fi
  sleep 0.5
done
echo "ok: screen: MTS read the hydrated count (label green $green)"

tap child; expect "conformance: child parentCount=3 childCount=1"
tap child; expect "conformance: child parentCount=3 childCount=2"

# The parent's new count reaches the child as props.
tap increment; expect "conformance: count=4 dynamic=True last=bts: increment"
tap child; expect "conformance: child parentCount=4 childCount=3"

screenshot "$out/3-end.png" || true
echo "PASS: every conformance probe"
