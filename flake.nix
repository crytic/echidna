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
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs {
          inherit system;
          overlays = [
            solc-pkgs.overlay
            foundry.overlay
          ];
        };

        # Select GHC for Echidna without changing the native build tools.
        hspkgs = ps: ps.haskell.packages.ghc9124;

        devPackages = (hspkgs pkgs).override {
          overrides = final: prev: {
            # Keep Cabal and Hoogle compatible with GHC 9.12.4, as in hevm.
            cabal-install = final.cabal-install_3_14_2_0;
            # Profiling ghcide crashes GHC 9.12.4. Its consumers need matching builds.
            ghcide = pkgs.haskell.lib.disableLibraryProfiling prev.ghcide;
            hls-test-utils = pkgs.haskell.lib.disableLibraryProfiling prev.hls-test-utils;
            haskell-language-server = pkgs.haskell.lib.disableLibraryProfiling prev.haskell-language-server;
          };
        };

        withStaticInterpreter = import ./nix/static-interpreter.nix {
          inherit pkgs;
          buildHaskellPackages = hspkgs pkgs;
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

        hevm =
          pkgs:
          pkgs.lib.pipe
            ((hspkgs pkgs).callCabal2nix "hevm" (pkgs.fetchFromGitHub {
              owner = "argotorg";
              repo = "hevm";
              rev = "1b230527198c79295b678cc1e9649a7ddb90c38b";
              sha256 = "sha256-q9El3F7bhvYnK3SeFOvk5SUxqfeXPH/wcMo3n2FZZDE=";
            }) { secp256k1 = pkgs.secp256k1; })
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

        echidna =
          pkgs:
          with pkgs;
          lib.pipe ((hspkgs pkgs).callCabal2nix "echidna" ./. { hevm = hevm pkgs; }) ([
            # FIXME: figure out solc situation, it conflicts with the one from
            # solc-select that is installed with slither, disable tests in the meantime
            haskell.lib.compose.dontCheck
            (haskell.lib.compose.addTestToolDepends [
              haskellPackages.hpack
              slither-analyzer
              solc
            ])
            (haskell.lib.compose.disableCabalFlag "static")
          ]);

        echidna-static =
          with pkgs;
          if stdenv.hostPlatform.isLinux then
            lib.pipe (echidna pkgs.pkgsStatic) [
              # Match hevm's release build; profiling libraries are not needed.
              haskell.lib.compose.disableLibraryProfiling
              (haskell.lib.compose.enableCabalFlag "static")
              withStaticInterpreter
            ]
          else
            lib.pipe (echidna pkgs) [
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
      {
        packages.echidna = echidna pkgs;
        packages.default = echidna pkgs;

        packages.echidna-redistributable = echidnaRedistributable;

        devShells = with pkgs; {
          default = devPackages.shellFor {
            # Include test dependencies even though package builds skip the suite.
            packages = _: [ (haskell.lib.doCheck (echidna pkgs)) ];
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
              devPackages.hlint
              devPackages.cabal-install
              devPackages.haskell-language-server
            ];
            withHoogle = true;
          };

          fuzz = mkShell {
            packages = [
              (echidna pkgs)
              slither-analyzer
              foundry-bin
              bitwuzla
              cvc5
              z3
            ];
          };
        };
      }
    );
}
