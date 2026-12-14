{
  pkgs,
  hspkgs,
  hevmRev,
}:

let
  inherit (pkgs) lib;
  inherit (pkgs.haskell.lib) overrideCabal enableCabalFlag;

  # Build GHC and its target libraries against the same static GMP.
  cross = import pkgs.path {
    localSystem.system = pkgs.stdenv.hostPlatform.system;
    crossSystem = lib.systems.examples.mingw-ucrt-x86_64;
    crossOverlays = [
      (
        final: prev:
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
  stdenv = cross.stdenvAdapters.makeStaticLibraries cross.stdenv;
  inherit (cross) gmp libffi;
  secp256k1 = cross.secp256k1.override { inherit stdenv; };
  libff =
    (cross.libff.override {
      inherit gmp;
      enableStatic = true;
    }).overrideAttrs
      (old: {
        # hevm's patch handles 32-bit unsigned long on 64-bit Windows.
        patches = (old.patches or [ ]) ++ [
          (pkgs.fetchpatch {
            url = "https://raw.githubusercontent.com/argotorg/hevm/${hevmRev}/.github/scripts/libff.patch";
            hash = "sha256-5KKyQH4qSftUCn3bXluJ6JaFRktvn01T60MPdUlL7mc=";
          })
        ];
        cmakeFlags = old.cmakeFlags ++ [ "-DCURVE=ALT_BN128" ];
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

  # The cross overlay also reaches Hadrian's native bootstrap. Give its
  # stage0 libraries the native headers and libraries explicitly.
  basePackages = hspkgs cross;
  ghc = basePackages.ghc.overrideAttrs (old: {
    # MinGW's 64-bit PC-relative COFF relocation is relative to the end of
    # its 8-byte field. GHC 9.12.4's PE runtime linker omits that offset.
    patches = (old.patches or [ ]) ++ [ ./ghc-pe-pc64.patch ];
    hadrianFlags = old.hadrianFlags ++ [
      "stage0.ghci.cabal.configure.opts += --extra-include-dirs=${pkgs.libffi.dev}/include --extra-lib-dirs=${pkgs.libffi}/lib"
      "stage0.ghc-bignum.cabal.configure.opts += --extra-include-dirs=${pkgs.gmp.dev}/include --extra-lib-dirs=${pkgs.gmp}/lib"
    ];
  });

  # GHC's COFF split sections need LLVM's integrated assembler. Clang does
  # not accept the .ident directive configured for GNU as, so adjust the
  # compiler settings without changing its target libraries.
  clangSettings = pkgs.runCommand "echidna-windows-ghc-settings" { } ''
    mkdir -p "$out/lib"
    libdir=$(${ghc}/bin/${ghc.targetPrefix}ghc --print-libdir)
    for file in "$libdir"/../*; do
      if [ "$(basename "$file")" != lib ]; then ln -s "$file" "$out/"; fi
    done
    for file in "$libdir"/*; do
      if [ "$(basename "$file")" = settings ]; then
        sed 's/"target has .ident directive","YES"/"target has .ident directive","NO"/' "$file" > "$out/lib/settings"
      else
        ln -s "$file" "$out/lib/"
      fi
    done
    grep -q '"target has .ident directive","NO"' "$out/lib/settings"
  '';

  # Apply the assembler choice to the base set as well: iserv-proxy and its
  # target dependencies are built there, before the app-specific extension.
  base = (basePackages.override { inherit ghc; }).extend (
    self: super: {
      mkDerivation =
        args:
        super.mkDerivation (
          args
          // {
            configureFlags = (args.configureFlags or [ ]) ++ [
              "--ghc-option=-B${clangSettings}/lib"
              "--ghc-option=-pgma${pkgs.llvmPackages_21.clang-unwrapped}/bin/clang"
              "--ghc-option=-opta--target=x86_64-w64-mingw32"
            ];
          }
        );
    }
  );

  iservSrc = pkgs.fetchFromGitHub {
    owner = "stable-haskell";
    repo = "iserv-proxy";
    rev = "81ceb247a0d9a04827d25fd3bab3eddaea74f267";
    hash = "sha256-r5BLoRwczv6a46oJdfnb/iSCyNUXEG+W/9xFbDu1PIU=";
  };

  # Nixpkgs runs Template Haskell with iserv-proxy. Keep its
  # profiled interpreter available while skipping profiling for the app.
  hs = base.extend (
    self: super: {
      iserv-proxy = overrideCabal base.iserv-proxy (old: {
        enableExternalInterpreter = false;
        src = iservSrc;
      });
      mkDerivation = args: super.mkDerivation (args // { enableLibraryProfiling = false; });

      hevm = overrideCabal (super.hevm.override { inherit gmp libff secp256k1; }) (old: {
        configureFlags = (old.configureFlags or [ ]) ++ [ "-fstatic-secp256k1" ];
      });

      # Read the coverage templates as UTF-8 regardless of the Windows code page.
      mustache = overrideCabal super.mustache (old: {
        postPatch = (old.postPatch or "") + ''
          substituteInPlace src/Text/Mustache/Compile.hs \
            --replace-fail 'Data.Text.IO as TIO' 'Data.Text.IO.Utf8 as TIO'
        '';
      });

      # Nixpkgs generates its Hackage expressions on Unix, so select the
      # Windows dependencies for the certificate store, terminal and zlib.
      crypton-x509-system = pkgs.haskell.lib.addBuildDepend super.crypton-x509-system self.asn1-encoding;
      vty-crossplatform = super.vty-crossplatform.override { vty-unix = self.vty-windows; };
      zlib = overrideCabal super.zlib (old: {
        libraryHaskellDepends = old.libraryHaskellDepends ++ [ self.zlib-clib ];
        libraryPkgconfigDepends = [ ];
        configureFlags = (old.configureFlags or [ ]) ++ [ "-fbundled-c-zlib" ];
      });
    }
  );

  echidna = overrideCabal (enableCabalFlag hs.echidna "static") (old: {
    configureFlags = (old.configureFlags or [ ]) ++ [
      "--extra-lib-dirs=${libffi}/lib"
      "--extra-lib-dirs=${gmp}/lib"
    ];
  });

  inherit (cross.stdenv.cc) bintools;
  objdump = "${bintools}/bin/${bintools.targetPrefix}objdump";
in
{
  inherit echidna;

  # Ship just the executable and reject imports of non-system DLLs.
  echidna-redistributable = pkgs.runCommand "echidna-${echidna.version}-windows" { } ''
    set -o pipefail
    install -Dm755 ${echidna}/bin/echidna.exe "$out/bin/echidna.exe"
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
