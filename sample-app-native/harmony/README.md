# HarmonyOS host (Lynx)

Thin HarmonyOS host that loads and renders the same `main.lynx.bundle` as the
Android and iOS hosts. Modeled on the official
[integrating-lynx-demo-projects](https://github.com/lynx-family/integrating-lynx-demo-projects)
`HarmonyEmptyProject`, with Lynx pinned to 4.0.3 (PrimJS 4.0.0) like the other
two hosts. **Host-only, no native modules.**

The repository does not carry a bundle. CI copies the generated one into
`entry/src/main/resources/rawfile/` and checks its SHA-256 sidecar.

## What's here
```
AppScope/app.json5                         # bundle name io.dmj.miso, label, icon
build-profile.json5                        # product, SDK version 6.0.0(20), no signing
oh-package.json5                           # Lynx versions (overrides)
entry/oh-package.json5                     # Lynx 4.0.3 packages from OHPM
entry/src/main/module.json5
entry/src/main/ets/
  entryability/EntryAbility.ets            # LynxEnv.initialize + service registration
  pages/Index.ets                          # LynxView rendering main.lynx.bundle
  provider/TemplateResourceFetcher.ets     # loads the bundle from resources/rawfile
  provider/MediaResourceFetcher.ets
  provider/GenericResourceFetcher.ets      # images via ImageKnife
entry/src/main/resources/rawfile/main.lynx.bundle        # generated, ignored by Git
entry/src/main/resources/rawfile/main.lynx.bundle.sha256 # generated
```

## Build
You need Huawei's HarmonyOS command-line tools (`ohpm`, `hvigorw`): from
DevEco Studio, or the [ErBWs/ohos-sdk](https://github.com/ErBWs/ohos-sdk)
releases that CI uses (`ErBWs/setup-ohos`).

1. Build a bundle: `nix-build -A sample-app-native-bundle` (GHC-JS) or
   `nix-build -A sample-app-native-mhs-bundle` (MicroHs).
2. Copy `result/main.lynx.bundle` and `result/main.lynx.bundle.sha256` into
   `entry/src/main/resources/rawfile/`.
3. In this directory:
   ```
   ohpm install --all
   hvigorw assembleHap --mode module -p product=default -p buildMode=debug --no-daemon
   ```
   This gives `entry/build/default/outputs/default/entry-default-unsigned.hap`.

To install it on a device or emulator, sign it: open this directory in DevEco
Studio and let it create a debug signature (File > Project Structure > Signing
Configs). That needs a Huawei developer account.

## Conformance test
`conformance-test.sh` runs the conformance fixture (`../Conformance.hs`) on
Huawei's emulator (Linux with KVM, or any device `hdc` is connected to), like
`../android/conformance-test.sh`. The `test-harmony` job in CI shows the setup.
Huawei documents the emulator image download for mainland China only.

On a machine without a GPU, preload `headless-egl.c` into the emulator. Lynx
4.0.3 does not print the main thread's `console.log` in HarmonyOS's log, so the
test checks the main-thread probes on the screen.
