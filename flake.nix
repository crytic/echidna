{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    foundry = {
      url = "github:shazow/foundry.nix/stable";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-utils.follows = "flake-utils";
    };
    flake-compat = {
      url = "github:edolstra/flake-compat";
      flake = false;
    };
    solc-pkgs = {
      url = "github:hellwolf/solc.nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-utils.follows = "flake-utils";
    };
  };

  outputs =
    {
      nixpkgs,
      flake-utils,
      solc-pkgs,
      foundry,
      ...
    }:
    flake-utils.lib.eachSystem (flake-utils.lib.defaultSystems ++ [ "x86_64-windows" ]) (
      system:
      let
        windows = system == "x86_64-windows";
        pkgs = import nixpkgs {
          system = if windows then "x86_64-linux" else system;
          overlays = [
            solc-pkgs.overlay
            foundry.overlay
          ];
        };

        # Match Stack. The locked nixpkgs ghc912 alias points to 9.12.5-rc4.
        hspkgs =
          ps:
          ps.haskell.packages.ghc9124.override {
            overrides = hfinal: hprev: {
              hevm = mkHevm ps hfinal;
              echidna = mkEchidna ps hfinal;

              # Match the Cabal library bundled with GHC 9.12.4.
              cabal-install = hprev.cabal-install_3_14_2_0;

              # GHC 9.12.4 panics while optimizing ghcide's Core.Shake.
              ghcide = ps.haskell.lib.appendConfigureFlag hprev.ghcide "--ghc-option=-O0";

              # Avoid invalid interface unfoldings from this compiler in HLS.
              hls-plugin-api = ps.haskell.lib.appendConfigureFlag hprev.hls-plugin-api "--ghc-option=-O0";

              # GHC 9.12 changes the generated Core for three inspection tests
              # in optics 0.4.2.1. Keep the remaining tests enabled.
              optics = ps.haskell.lib.overrideCabal hprev.optics (old: {
                testFlags = (old.testFlags or [ ]) ++ [
                  "--pattern=!/traverseOf_ (_Left % itraversed % _1 % ifolded)/ && !/iover (itraversed..itraversed)/ && !/iset (itraversed..)/"
                ];
              });
            } // pkgs.lib.optionalAttrs (system == "aarch64-linux" && !ps.stdenv.hostPlatform.isStatic) {
              # Give time-manager's test executable a 1 ms tick. The default
              # 10 ms tick can miss its 10 ms deadlines on virtual ARM CPUs.
              time-manager = ps.haskell.lib.appendConfigureFlag hprev.time-manager "--ghc-option=-with-rtsopts=-V0.001";
            };
          };

        hs = hspkgs pkgs;

        withStaticInterpreter = import ./nix/static-interpreter.nix {
          inherit pkgs;
          buildHaskellPackages = hs;
          hostHaskellPackages = hspkgs pkgs.pkgsStatic;
        };

        # Prefer the existing test compilers. ARM binaries start at 0.8.5
        # on macOS and 0.8.31 on Linux. Fall back to nixpkgs on other hosts.
        solc = solc-pkgs.mkDefault pkgs (
          pkgs.solc_0_5_7 or pkgs.solc_0_8_5 or pkgs.solc_0_8_31 or pkgs.solc
        );

        dependencies-static-macos = with pkgs; [
          (gmp.override { withStatic = true; })
          (secp256k1.overrideAttrs (attrs: {
            configureFlags = attrs.configureFlags ++ [ "--enable-static" ];
          }))
          (libff.override { enableStatic = true; })
          (ncurses.override { enableStatic = true; })
        ];

        hevmRev = "affa3e63555f7a8a94582afd887b32a88977970f";

        # Update the bounds for the pinned package set and use ram for
        # crypton 1.1's Data.ByteArray before cabal2nix resolves dependencies.
        hevmSource = pkgs.applyPatches {
          src = pkgs.fetchFromGitHub {
            owner = "argotorg";
            repo = "hevm";
            rev = hevmRev;
            hash = "sha256-8Ebk0OavdL3PGYSmGorbnd3DoL0AYb9RyptQhX20SZA=";
          };
          patches = [ ./nix/hevm-dependencies.patch ];
        };

        mkHevm =
          pkgs: hs:
          pkgs.lib.pipe
            (hs.callCabal2nix "hevm" hevmSource { inherit (pkgs) secp256k1; })
            (
              [
                pkgs.haskell.lib.compose.dontCheck
                (pkgs.haskell.lib.compose.appendConfigureFlag "--enable-optimization=2")
              ]
              ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isStatic [
                # Profiling hevm can crash the musl external interpreter.
                pkgs.haskell.lib.compose.disableLibraryProfiling
                withStaticInterpreter
              ]
            );

        mkEchidna =
          pkgs: hs:
          with pkgs;
          lib.pipe (hs.callCabal2nix "echidna" ./. { inherit (hs) hevm; }) [
            # FIXME: figure out solc situation, it conflicts with the one from
            # solc-select that is installed with slither, disable tests in the meantime
            haskell.lib.compose.dontCheck
            (haskell.lib.compose.addTestToolDepends [
              haskellPackages.hpack
              slither-analyzer
              solc
            ])
            (haskell.lib.compose.disableCabalFlag "static")
          ];

        echidna-static =
          with pkgs;
          if stdenv.hostPlatform.isLinux then
            lib.pipe (hspkgs pkgs.pkgsStatic).echidna [
              # Match hevm's release build; profiling libraries are not needed.
              haskell.lib.compose.disableLibraryProfiling
              (haskell.lib.compose.enableCabalFlag "static")
              withStaticInterpreter
            ]
          else
            lib.pipe hs.echidna [
              (haskell.lib.compose.appendConfigureFlags (
                map (drv: "--extra-lib-dirs=${stripDylib drv}/lib") dependencies-static-macos
              ))
            ];

        # "static" binary for distribution
        # on linux this is actually a real fully static binary
        # on macos this has everything except libcxx and libsystem
        # statically linked. we can be confident that these two will always
        # be provided in a well known location by macos itself.
        echidnaRedistributable =
          let
            grep = "${pkgs.gnugrep}/bin/grep";
            otool = "${pkgs.darwin.binutils.bintools}/bin/otool";
            install_name_tool = "${pkgs.darwin.binutils.bintools}/bin/install_name_tool";
            codesign_allocate = "${pkgs.darwin.binutils.bintools}/bin/codesign_allocate";
            codesign = "${pkgs.darwin.sigtool}/bin/codesign";
          in
          if pkgs.stdenv.hostPlatform.isDarwin then
            pkgs.runCommand "echidna-stripNixRefs" { } ''
              mkdir -p $out/bin
              cp ${echidna-static}/bin/echidna $out/bin/
              # rewrite /nix/... library paths to point to /usr/lib
              exe="$out/bin/echidna"
              chmod 777 "$exe"
              for lib in $(${otool} -L "$exe" | awk '/nix\/store/{ print $1 }'); do
                case "$lib" in
                  *libc++.*.dylib)    ${install_name_tool} -change "$lib" /usr/lib/libc++.dylib     "$exe" ;;
                  *libc++abi.*.dylib) ${install_name_tool} -change "$lib" /usr/lib/libc++abi.dylib  "$exe" ;;
                  *libffi.*.dylib)    ${install_name_tool} -change "$lib" /usr/lib/libffi.dylib     "$exe" ;;
                  *libiconv.2.dylib)  ${install_name_tool} -change "$lib" /usr/lib/libiconv.2.dylib "$exe" ;;
                  *libz.dylib)        ${install_name_tool} -change "$lib" /usr/lib/libz.dylib       "$exe" ;;
                esac
              done
              # check that no nix deps remain
              nixdeps=$(${otool} -L "$exe" | tail -n +2 | { ${grep} /nix/store -c || test $? = 1; })
              if [ ! "$nixdeps" = "0" ]; then
                echo "Nix deps remain in redistributable binary!"
                exit 255
              fi
              # re-sign binary
              CODESIGN_ALLOCATE=${codesign_allocate} ${codesign} -f -s - "$exe"
              chmod 555 "$exe"
            ''
          else
            echidna-static;

        # if we pass a library folder to ghc via --extra-lib-dirs that contains
        # only .a files, then ghc will link that library statically instead of
        # dynamically (even if --enable-executable-static is not passed to cabal).
        # we use this trick to force static linking of some libraries on macos.
        stripDylib =
          drv:
          pkgs.runCommand "${drv.name}-strip-dylibs" { } ''
            mkdir -p $out/lib
            cp -r ${drv}/* $out/
            rm -rf $out/**/*.dylib
          '';

      in
      if windows then {
        packages = import ./nix/windows.nix { inherit pkgs hspkgs hevmRev; };
      } else {
        packages = {
          inherit (hs) echidna;
          default = hs.echidna;
          echidna-redistributable = echidnaRedistributable;
        };

        devShells = with pkgs; {
          default = hs.shellFor {
            # Include test dependencies even though package builds skip the suite.
            packages = ps: [ (haskell.lib.doCheck ps.echidna) ];
            shellHook = ''
              # Prefer the pinned compiler over Slither's solc-select wrapper.
              export PATH="${solc}/bin:$PATH"
              hpack
            '';
            buildInputs = [
              libff
              secp256k1
              solc
              slither-analyzer
              hs.hlint
              hs.cabal-install
              hs.haskell-language-server
            ];
            withHoogle = true;
          };

          fuzz = mkShell {
            packages = [
              hs.echidna
              slither-analyzer
              # The ARM Linux builds of forge and cast link against libudev.
              (foundry-bin.overrideAttrs (old: lib.optionalAttrs (system == "aarch64-linux") {
                buildInputs = (old.buildInputs or [ ]) ++ [ udev ];
              }))
              bitwuzla
              cvc5
              z3
            ];
          };
        };
      }
    );
}
