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
    let
      forSystem = system: let
        pkgs = import nixpkgs {
          inherit system;
          overlays = [
            solc-pkgs.overlay
            foundry.overlay
          ];
        };

        # Select GHC for Echidna without changing the native build tools.
        hspkgs =
          ps:
          ps.haskell.packages.ghc9124.override {
            overrides = hfinal: hprev: {
              hevm = mkHevm ps hfinal;
              echidna = mkEchidna ps hfinal;

              # Cabal 3.18 requires a newer process than GHC 9.12 bundles.
              cabal-install = ps.haskell.lib.unmarkBroken (hprev.cabal-install_3_16_1_0.overrideScope (cself: csuper: {
                Cabal = cself.Cabal_3_16_1_0;
                Cabal-syntax = cself.Cabal-syntax_3_16_1_0;
                cabal-install-solver = csuper.cabal-install-solver_3_16_1_0.override {
                  Cabal = cself.Cabal;
                  Cabal-syntax = cself.Cabal-syntax;
                };
              }));

              # GHC 9.12.4 panics while optimizing ghcide's Core.Shake.
              ghcide = ps.haskell.lib.overrideCabal hprev.ghcide (old: {
                configureFlags = (old.configureFlags or [ ]) ++ [ "--ghc-option=-O0" ];
              });

              # Avoid invalid interface unfoldings from this compiler in HLS.
              hls-plugin-api = ps.haskell.lib.overrideCabal hprev.hls-plugin-api (old: {
                configureFlags = (old.configureFlags or [ ]) ++ [ "--ghc-option=-O0" ];
              });

              # GHC 9.12 changes the generated Core for three inspection tests
              # in optics 0.4.2.1. Keep the remaining tests enabled.
              optics = ps.haskell.lib.overrideCabal hprev.optics (old: {
                testFlags = (old.testFlags or [ ]) ++ [
                  "--pattern=!/traverseOf_ (_Left % itraversed % _1 % ifolded)/ && !/iover (itraversed..itraversed)/ && !/iset (itraversed..)/"
                ];
              });

            };
          };

        hs = hspkgs pkgs;

        withStaticInterpreter = import ./nix/static-interpreter.nix {
          inherit pkgs;
          buildHaskellPackages = hs;
          hostHaskellPackages = hspkgs pkgs.pkgsStatic;
        };

        # this is not perfect for development as it hardcodes solc to 0.5.7, test suite runs fine though
        # 0.5.7 is not available on aarch64 darwin so alternatively pick 0.8.5
        solc = solc-pkgs.mkDefault pkgs (pkgs.solc_0_5_7 or pkgs.solc_0_8_5);

        dependencies-static-macos = with pkgs; [
          (gmp.override { withStatic = true; })
          (secp256k1.overrideAttrs (attrs: {
            configureFlags = attrs.configureFlags ++ [ "--enable-static" ];
          }))
          (libff.override { enableStatic = true; })
          (ncurses.override { enableStatic = true; })
        ];

        hevmRev = "affa3e63555f7a8a94582afd887b32a88977970f";

        mkHevm =
          pkgs: hs:
          pkgs.lib.pipe
            (hs.callCabal2nix "hevm" (pkgs.fetchFromGitHub {
              owner = "argotorg";
              repo = "hevm";
              rev = hevmRev;
              sha256 = "sha256-8Ebk0OavdL3PGYSmGorbnd3DoL0AYb9RyptQhX20SZA=";
            }) { inherit (pkgs) secp256k1; })
            (
              [
                # crypton 1.1 uses ram's ByteArray class for digests.
                (drv: pkgs.haskell.lib.overrideCabal drv (old: {
                  patches = (old.patches or [ ]) ++ [ ./nix/hevm-crypton-1.1.patch ];
                  libraryHaskellDepends = old.libraryHaskellDepends ++ [ hs.ram ];
                }))
                # The remaining Cabal upper bounds predate newer nixpkgs.
                pkgs.haskell.lib.doJailbreak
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

      in {
        packages = {
          inherit (hs) echidna;
          default = hs.echidna;
          echidna-redistributable = echidnaRedistributable;
        };

        windowsPackages = pkgs.lib.optionalAttrs (system == "x86_64-linux") (import ./nix/windows.nix {
          inherit pkgs hspkgs hevmRev;
        });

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
              foundry-bin
              bitwuzla
              cvc5
              z3
            ];
          };
        };
      };

      linux = forSystem "x86_64-linux";
    in
    flake-utils.lib.eachSystem (flake-utils.lib.defaultSystems ++ [ "x86_64-windows" ]) (
      system:
      if system == "x86_64-windows" then
        { packages = linux.windowsPackages; }
      else
        builtins.removeAttrs (if system == "x86_64-linux" then linux else forSystem system) [ "windowsPackages" ]
    );
}
