{
  pkgs,
  hspkgs,
}:

let
  inherit (pkgs) lib;
  inherit (pkgs.haskell.lib)
    addBuildDepend
    appendConfigureFlags
    enableCabalFlag
    overrideCabal
    ;

  # Build GHC and its target libraries against the same static GMP.
  cross = import pkgs.path {
    localSystem.system = pkgs.stdenv.hostPlatform.system;
    crossSystem = lib.systems.examples.mingw-ucrt-x86_64;
    crossOverlays = [
      (
        _: prev:
        let
          stdenv = prev.stdenvAdapters.makeStaticLibraries prev.stdenv;
        in
        {
          gmp = prev.gmp.override {
            inherit stdenv;
            withStatic = true;
          };
          libffi = prev.libffi.override { inherit stdenv; };
        }
      )
    ];
  };

  libff = cross.libff.overrideAttrs (old: {
    # hevm's patch handles 32-bit unsigned long on 64-bit Windows.
    patches = (old.patches or [ ]) ++ [
      (pkgs.fetchpatch {
        url = "https://raw.githubusercontent.com/argotorg/hevm/affa3e63555f7a8a94582afd887b32a88977970f/.github/scripts/libff.patch";
        hash = "sha256-5KKyQH4qSftUCn3bXluJ6JaFRktvn01T60MPdUlL7mc=";
      })
    ];
    cmakeFlags = old.cmakeFlags ++ [
      "-DCURVE=ALT_BN128"
      # Re-exporting GMP from libff.dll conflicts with GHC's static GMP.
      "-DCMAKE_SHARED_LINKER_FLAGS=-Wl,--exclude-libs,libgmp.a"
    ];
    # libff disables CPU profiling on Windows for MSVC. MinGW needs the
    # same guard because its UCRT has no clock_gettime.
    postPatch = (old.postPatch or "") + ''
      substituteInPlace libff/common/profiling.cpp \
        --replace-fail '#if _MSC_VER' '#ifdef _WIN32'
    '';
    meta = old.meta // {
      platforms = lib.platforms.windows;
    };
  });

  basePackages = hspkgs cross;
  ghc = basePackages.ghc.overrideAttrs (old: {
    # The PE linker used by Template Haskell must measure PC64 offsets
    # from the end of the eight-byte field and preserve function types
    # when looking up DLL handles for imported symbols.
    patches = (old.patches or [ ]) ++ [
      ./ghc-pe-pc64.patch
      ./ghc-pe-import-type.patch
    ];

    # The cross overlay also reaches Hadrian's native bootstrap.
    hadrianFlags = old.hadrianFlags ++ [
      "stage0.ghci.cabal.configure.opts += --extra-include-dirs=${pkgs.libffi.dev}/include --extra-lib-dirs=${pkgs.libffi}/lib"
      "stage0.ghc-bignum.cabal.configure.opts += --extra-include-dirs=${pkgs.gmp.dev}/include --extra-lib-dirs=${pkgs.gmp}/lib"
    ];

    # Use Clang's integrated assembler for COFF split sections, including
    # iserv-proxy. Keep MinGW GCC for compiling C and linking. Clang does
    # not accept the .ident directive detected with GNU as.
    nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.makeWrapper ];
    postInstall = old.postInstall + ''
      ghc-settings-edit "$settingsFile" "target has .ident directive" NO
      wrapProgram "$out/bin/${basePackages.ghc.targetPrefix}${basePackages.ghc.haskellCompilerName}" \
        --add-flags "-pgma${pkgs.llvmPackages_21.clang-unwrapped}/bin/clang" \
        --add-flags "-opta--target=${cross.stdenv.hostPlatform.config}"
    '';
  });
  base = basePackages.override { inherit ghc; };

  # Nixpkgs runs Template Haskell with iserv-proxy. Keep its
  # profiled interpreter available while skipping profiling for the app.
  hs = base.extend (
    self: super: {
      iserv-proxy = overrideCabal base.iserv-proxy (_: {
        enableExternalInterpreter = false;
        # This revision exports the UCRT symbols required by MinGW-w64 14.
        src = pkgs.fetchFromGitHub {
          owner = "stable-haskell";
          repo = "iserv-proxy";
          rev = "81ceb247a0d9a04827d25fd3bab3eddaea74f267";
          hash = "sha256-r5BLoRwczv6a46oJdfnb/iSCyNUXEG+W/9xFbDu1PIU=";
        };
      });
      mkDerivation = args: super.mkDerivation (args // { enableLibraryProfiling = false; });

      # embedTemplate uses the Windows code page and corrupts UTF-8 coverage icons.
      # https://github.com/JustusAdam/mustache/issues/24
      mustache = overrideCabal super.mustache (old: {
        postPatch = (old.postPatch or "") + ''
          substituteInPlace src/Text/Mustache/Compile.hs \
            --replace-fail 'Data.Text.IO as TIO' 'Data.Text.IO.Utf8 as TIO'
        '';
      });

      # Nixpkgs generates its Hackage expressions on Unix, so select the
      # Windows dependencies for the certificate store and terminal.
      crypton-x509-system = addBuildDepend super.crypton-x509-system self.asn1-encoding;
      vty-crossplatform = super.vty-crossplatform.override { vty-unix = self.vty-windows; };
    }
  );

  # The Template Haskell interpreter also needs the DLLs at build time.
  # secp256k1 installs its DLL in bin and libff loads the MinGW C++ runtime.
  hevm = appendConfigureFlags (hs.hevm.override { inherit libff; }) [
    "--extra-lib-dirs=${cross.secp256k1}/bin"
    "--extra-lib-dirs=${cross.stdenv.cc.cc.lib}/${cross.stdenv.hostPlatform.config}/lib"
  ];
  hevm-static = enableCabalFlag (hs.hevm.override {
    libff = libff.override { enableStatic = true; };
    secp256k1 = cross.secp256k1.override {
      stdenv = cross.stdenvAdapters.makeStaticLibraries cross.stdenv;
    };
  }) "static-secp256k1";
  echidna-static = enableCabalFlag (hs.echidna.override { hevm = hevm-static; }) "static";

  inherit (cross.stdenv.cc) bintools;
  objdump = "${bintools}/bin/${bintools.targetPrefix}objdump";
in
{
  # Nixpkgs puts the MinGW runtime DLLs next to the regular executable.
  echidna = hs.echidna.override { inherit hevm; };

  # Ship just the executable. Reject Nix dependencies and non-system DLLs.
  echidna-redistributable =
    pkgs.runCommand "echidna-${echidna-static.version}-windows"
      {
        allowedReferences = [ ];
      }
      ''
        set -o pipefail
        install -Dm755 ${echidna-static}/bin/echidna.exe "$out/bin/echidna.exe"
        cd "$out/bin"
        ${objdump} -f echidna.exe | grep -F 'file format pei-x86-64'
        ${objdump} -p echidna.exe | awk '/DLL Name:/ { print tolower($3) }' > "$TMPDIR/imports"
        test -s "$TMPDIR/imports"
        while read -r dll; do
          case "$dll" in
            api-ms-win-crt-*.dll|advapi32.dll|crypt32.dll|dbghelp.dll|gdi32.dll|\
            kernel32.dll|ntdll.dll|ole32.dll|rpcrt4.dll|shell32.dll|\
            user32.dll|winmm.dll|ws2_32.dll) ;;
            *) echo "Unexpected Windows dependency: $dll" >&2; exit 1 ;;
          esac
        done < "$TMPDIR/imports"
      '';
}
