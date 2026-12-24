{
  ### Welcome to the Haskell Miso Flake ###
  description = "🍜 Haskell Miso flake 🍜";

  ## Config
  nixConfig = {

    # Miso's cachix cache
    extra-substituters = [
      "https://haskell-miso-cachix.cachix.org"
    ];
    extra-trusted-public-keys = [
      "haskell-miso-cachix.cachix.org-1:m8hN1cvFMJtYib4tj+06xkKt5ABMSGfe8W7s40x1kQ0="
    ];

  };

  # Miso's flake inputs
  inputs = {

    # Miso's nixpkgs hash, this is used for acquiring the GHCJS-9141 backend
    # and native backend
    nixpkgs.url =
      "github:nixos/nixpkgs?rev=d6524aaca2ff07876657ae2b323f24be4874944b";

    # Some light utils
    flake-utils.url = "github:numtide/flake-utils";

    # Miso uses this compiling for WebAssembly
    # The GitHub mirror of gitlab.haskell.org/haskell-wasm/ghc-wasm-meta:
    # CI runners often time out downloading from gitlab.haskell.org.
    ghc-wasm-meta.url =
      "github:haskell-wasm/ghc-wasm-meta";

    # dmj: (leave commented for now, we might cache our own copy of ghc-wasm if we need to)
    #
    # ghc-wasm-meta.inputs.nixpkgs.follows =
    #   "nixpkgs";

  };

  outputs = { self, nixpkgs, flake-utils, ... } @ inputs:

    {
      # Reusable for downstream flakes: `overlays.default = miso.overlays.default;`
      overlays.default = import ./nix/overlay.nix { ghcWasmMeta = inputs.ghc-wasm-meta; };
    } //

    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          # Miso's overlays (provides rspeedy, ghcNative, mkLynxBundle, ...)
          overlays = [ (import ./nix/overlay.nix { ghcWasmMeta = inputs.ghc-wasm-meta; }) ];
        };
        # The GHC of a cross package set, for a dev shell.  As a plain entry
        # in mkShell's `packages` (nativeBuildInputs) it gets spliced to the
        # GHC for the build platform, a native ghc, and the shell has no
        # javascript-unknown-ghcjs-ghc.
        crossGhc = hsPkgs: hsPkgs.ghc.__spliced.hostTarget or hsPkgs.ghc;
      in
      {
        # Reusable helpers for downstream flakes:
        #   miso.lib.${system}.ghcNative      -- the GHC-JS (LynxJS) package set,
        #                                        with miso-native, ready to
        #                                        callCabal2nix your own app
        #   miso.lib.${system}.mkLynxBundle   -- build a .lynx.bundle from it
        lib = {
          inherit (pkgs) mkLynxBundle;
          ghcNative = pkgs.pkgsCross.ghcjs.haskell.packages.ghcNative;
        };

        # Miso's packages
        packages = rec {
          # Default package is vanilla GHC 9.14.1 miso
          default = miso-ghc-9141;

          # GHCJS miso
          miso-ghcjs-9141 =
            pkgs.pkgsCross.ghcjs.haskell.packages.ghc9141.miso;

          # miso with -fnative (LynxJS dual-thread arch)
          miso-native-ghcjs-9141 =
            pkgs.pkgsCross.ghcjs.haskell.packages.ghcNative.miso-native;

          # GHC
          miso-ghc-9141 =
            pkgs.haskell.packages.ghc9141.miso;

          # Sample app (native / LynxJS)
          sample-app-native-ghcjs-9141 =
            pkgs.pkgsCross.ghcjs.haskell.packages.ghcNative.sample-app-native;

          # rspeedy (LynxJS bundle builder, wraps rspack)
          inherit (pkgs) rspeedy;

          # Lynx bundle for sample-app-native (built with the shared mkLynxBundle).
          # The showcase uses remote image URLs, so it only needs styles.css.
          sample-app-native-bundle = pkgs.mkLynxBundle {
            name = "sample-app-native-bundle";
            jsDrv = pkgs.pkgsCross.ghcjs.haskell.packages.ghcNative.sample-app-native;
            exeName = "app-native";
            styles = ./sample-app-native/styles.css;
          };

          # Core-elements-only dual-thread fixture for deterministic runtime
          # conformance. This is intentionally separate from the gallery.
          sample-app-native-conformance-bundle = pkgs.mkLynxBundle {
            name = "sample-app-native-conformance-bundle";
            jsDrv = pkgs.pkgsCross.ghcjs.haskell.packages.ghcNative.sample-app-native;
            exeName = "app-native-conformance";
            styles = ./sample-app-native/conformance.css;
          };

          # Lynxtron desktop sample: exercises the card <-> Node bridge
          # (Miso.Native.Lynxtron). Host it with sample-app-native/desktop.
          sample-app-native-lynxtron-bundle = pkgs.mkLynxBundle {
            name = "sample-app-native-lynxtron-bundle";
            jsDrv = pkgs.pkgsCross.ghcjs.haskell.packages.ghcNative.sample-app-native;
            exeName = "app-native-lynxtron";
            styles = ./sample-app-native/conformance.css;
          };

          # Self-checking fixture for Miso.Native.Lynxtron; run it with
          # sample-app-native/desktop/conformance.js.
          sample-app-native-lynxtron-conformance-bundle = pkgs.mkLynxBundle {
            name = "sample-app-native-lynxtron-conformance-bundle";
            jsDrv = pkgs.pkgsCross.ghcjs.haskell.packages.ghcNative.sample-app-native;
            exeName = "app-native-lynxtron-conformance";
            styles = ./sample-app-native/conformance.css;
          };

          # Util
          inherit (pkgs.haskell.packages.ghc9141)
            miso-from-html;

        };

        # Miso's dev shells
        devShells = rec {

          # Default GHC shell
          default =
            pkgs.haskell.packages.ghc9141.miso.env.overrideAttrs (drv: {
              buildInputs = with pkgs;
                drv.buildInputs ++
                  [ just bun ormolu cabal-install ghcid tailwindcss_4
                  ];
            });

          # Shell for hls dev: GHC 9.14.1, with haskell-language-server built
          # for it (see nix/hls.nix). The other tools don't depend on the
          # project's GHC, so they come prebuilt from nixpkgs.
          hls =
            let hlsPkgs = import ./nix/hls.nix pkgs;
            in hlsPkgs.miso.env.overrideAttrs (drv: {
              buildInputs = drv.buildInputs ++
                [ hlsPkgs.haskell-language-server
                  pkgs.just pkgs.bun pkgs.ormolu pkgs.cabal-install pkgs.ghcid pkgs.tailwindcss_4
                ];
            });

          # Shell for JavaScript / TypeScript development
          typescript =
            pkgs.mkShell {
              name = "The miso ${system} JavaScript / TypeScript shell";
              packages = with pkgs; [ bun ];
            };

          # WASM shell
          wasm-latest =
            pkgs.mkShell {
              name = "The miso ${system} GHC HEAD WASM shell";
              packages = with pkgs; [
                 inputs.ghc-wasm-meta.packages.${system}.all_gmp
                 gnumake bun
                 http-server
                 cabal-install
                 tailwindcss_4
                 ghciwatch
               ];
              shellHook = ''
                function build () {
                   wasm32-wasi-cabal build $1
                }
                function clean () {
                   wasm32-wasi-cabal clean
                }
                function update () {
                   wasm32-wasi-cabal update
                }
                function repl () {
                   wasm32-wasi-cabal repl $1 -finteractive \
                     --repl-options='-fghci-browser -fghci-browser-port=8080'
                }
                function repl-watch () {
                   ghciwatch --after-startup-ghci :main --after-reload-ghci :main --watch . --debounce 50ms --command 'wasm32-wasi-cabal repl app -finteractive --repl-options="-fghci$
                }
              '';
            };

          # MicroHs shell: mhs and mcabal (with a writable package database
          # that already contains miso, see nix/mhs/default.nix), emscripten
          # for the browser target, and node/bun/http-server to run the result.
          #
          #   nix develop .#mhs
          #   make -C sample-app mhs-mcabal   # the installed miso package
          #   make -C sample-app mhs          # miso from ../src (when hacking on miso)
          #   make -C sample-app serve-mhs
          mhs =
            let
              mhsVersion = pkgs.microhs.version;
              # mhs/mcabal look for packages in the (read-only) store copy of the
              # database, so add the writable one from the shell hook, unless a
              # package path was given explicitly or this is e.g. --version
              # (which mhs only accepts on its own).
              withPkgPath = exe: pkgs.writeShellScriptBin exe ''
                if [ $# -eq 1 ] && [ "''${1#--}" != "$1" ]; then
                  exec ${pkgs.microhs}/bin/${exe} "$@"
                fi
                case " $* " in
                  *" -a"*) exec ${pkgs.microhs}/bin/${exe} "$@" ;;
                  *)       exec ${pkgs.microhs}/bin/${exe} -a"$CABALDIR/mhs-${mhsVersion}" "$@" ;;
                esac
              '';
            in
            pkgs.mkShell {
              name = "The miso ${system} MicroHs shell";
              packages = with pkgs; [
                (withPkgPath "mhs")
                (withPkgPath "mcabal")
                microhs
                emscripten
                gnumake
                bun
                nodejs
                http-server
              ];
              shellHook = ''
                export CABALDIR=$PWD/.mcabal
                if [ ! -d "$CABALDIR" ]; then
                  echo "Copying the MicroHs package database (with miso) to $CABALDIR"
                  cp -r ${pkgs.miso-mhs}/lib/mcabal "$CABALDIR"
                  chmod -R u+w "$CABALDIR"
                fi
                # emcc needs a writable cache
                export EM_CACHE=$PWD/.emcache
                if [ ! -d "$EM_CACHE" ]; then
                  cp -r ${pkgs.emscripten}/share/emscripten/cache "$EM_CACHE"
                  chmod -R u+w "$EM_CACHE"
                fi
                echo "MicroHs ${mhsVersion} shell: packages in $CABALDIR (rm -rf it to reset)"
              '';
            };

          # WASM shell
          wasm =
            pkgs.mkShell {
              name = "The miso ${system} GHC WASM 9.14 shell";
              packages = with pkgs; [
                 inputs.ghc-wasm-meta.packages.${system}.all_9_14
                 gnumake bun
                 http-server
                 cabal-install
                 tailwindcss_4
                 ghciwatch
               ];
              shellHook = ''
                function build () {
                   wasm32-wasi-cabal build $1
                }
                function clean () {
                   wasm32-wasi-cabal clean
                }
                function update () {
                   wasm32-wasi-cabal update
                }
                function repl () {
                   wasm32-wasi-cabal repl $1 -finteractive \
                     --repl-options='-fghci-browser -fghci-browser-port=8080'
                }
                function repl-watch () {
                   ghciwatch --after-startup-ghci :main --after-reload-ghci :main --watch . --debounce 50ms --command 'wasm32-wasi-cabal repl app -finteractive --repl-options="-fghci-browser -fghci-browser-port=8080"'
                }
              '';
            };

          # GHCJS9141 shell
          ghcjs =
            pkgs.mkShell {
              name = "The miso ${system} GHC JS 9.14.1 shell";
              shellHook = ''
                export CC=${pkgs.emscripten}/bin/emcc
                mkdir -p ~/.emscripten_cache
                chmod u+rwX -R ~/.emscripten_cache
                cp -r ${pkgs.emscripten}/share/emscripten/cache ~/.emscripten_cache
                export EM_CACHE=~/.emscripten_cache

                function build () {
                   cabal build $1 \
                     --with-compiler=javascript-unknown-ghcjs-ghc \
                     --with-hc-pkg=javascript-unknown-ghcjs-ghc-pkg
                }
                function clean () {
                   cabal clean
                }
                function update () {
                   cabal update
                }
              '';
              packages = with pkgs; [
                 (crossGhc pkgsCross.ghcjs.haskell.packages.ghc9141)
                 bun
                 gnumake
                 http-server
                 cabal-install
                 nodejs
                 emscripten
                 tailwindcss_4
              ];
            };

          # GHCJS shell for building iOS / Android apps targeting LynxJS.org
          native =
            pkgs.mkShell {
              name = "The miso-native ${system} GHC JS 9.14.1 shell";
              shellHook = ''
                function build () {
                   cabal build $1 \
                     --with-compiler=javascript-unknown-ghcjs-ghc \
                     --with-hc-pkg=javascript-unknown-ghcjs-ghc-pkg
                }
                function clean () {
                   cabal clean
                }
                function update () {
                   cabal update
                }
              '';
              packages = with pkgs; [
                 (crossGhc pkgsCross.ghcjs.haskell.packages.ghcNative)
                 gnumake
                 http-server
                 cabal-install
                 emscripten
                 tailwindcss_4
                 rspeedy
                 bun
                 watchexec
                 just
              ];
            };
          };
      });
}
