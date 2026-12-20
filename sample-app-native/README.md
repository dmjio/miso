# Miso Native Lynx samples

This package builds two executables with different purposes:

- `app-native` is the feature gallery. Build it with
  `nix build .#sample-app-native-bundle`.
- `app-native-conformance` is a deterministic, core-elements-only dual-thread
  fixture. Build it with
  `nix build .#sample-app-native-conformance-bundle`.

The conformance fixture keeps stable element IDs for first paint, a BTS event
and declarative update, dynamic subtree removal/reinsertion, MTS-only style
mutation, MTS hydrated-state access, and nested component state. It stays
separate from the gallery so an unavailable optional native behavior cannot
truncate the tree before these runtime invariants execute.

Both bundle derivations produce `main.lynx.bundle` and
`main.lynx.bundle.sha256`. To run either with the Android host, copy both files
from the same derivation into `android/app/src/main/assets/`; the Gradle
`preBuild` gate rejects a missing or mismatched pair. The HarmonyOS host reads
them from `harmony/entry/src/main/resources/rawfile/`, see `harmony/README.md`.

Each conformance probe logs a `conformance: ...` line, and
`android/conformance-test.sh` runs the fixture on an Android emulator (or an
attached device), taps every probe and checks those lines and the screen. CI
runs it for the GHC-JS and MicroHs builds. Locally:

```
./$(nix-build --no-out-link -A sample-app-native-android-conformance-test)/bin/conformance-test \
  $(nix-build --no-out-link -A sample-app-native-mhs-android)
```

Use `sample-app-native-conformance-android` for the GHC-JS build. Without an
attached device the test boots a headless emulator, which needs KVM.

`ios/conformance-test.sh` does the same on an iOS simulator, also in CI; see
`ios/README.md`.
`preBuild` gate rejects a missing or mismatched pair.

## Lynxtron (desktop)

`app-native-lynxtron` is a desktop sample for
[Lynxtron](https://github.com/lynx-family/lynxtron), an Electron-style host
that runs ordinary Lynx bundles in Node-managed windows. It exercises every
channel of `Miso.Native.Lynxtron` (request/reply, fire-and-forget, Node → card
events, and `contextBridge.exposeInLynxBTS` functions).

```bash
nix build .#sample-app-native-lynxtron-bundle     # => ./result/main.lynx.bundle
cd sample-app-native/desktop
npm install   # or: bun install — pulls @lynx-js/lynxtron + binary (macOS / Windows)
npm start     # or: bun run start — loads ../../result/main.lynx.bundle
```

`desktop/main.js` is the main process (`LynxWindow`, `lynxBridge.handle`,
`sendGlobalEvent`); `desktop/preload.js` exposes Node functions to the card.
Point `MISO_BUNDLE` at another bundle to host it instead.

`app-native-lynxtron-conformance` is the same bridge tested unattended. The
card probes every function of `Miso.Native.Lynxtron` on mount, including the
failure paths, and `desktop/conformance.js` exits 0 when they all pass:

```bash
nix build .#sample-app-native-lynxtron-conformance-bundle
cd sample-app-native/desktop
npm install && npm run conformance
```

CI runs it on Linux, macOS and Windows (the `test-lynxtron` job).
