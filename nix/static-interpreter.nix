{
  pkgs,
  buildHaskellPackages,
  hostHaskellPackages,
}:

# Use a patched interpreter to run Template Haskell in the musl release builds.
package:
let
  inherit (pkgs.stdenv.hostPlatform) system;
in
if !(builtins.elem system [ "aarch64-linux" "x86_64-linux" ]) then
  package
else
  let
    arm64LinkerObject = pkgs.callPackage ./ghc-aarch64-linker.nix {
      inherit (hostHaskellPackages) ghc;
    };
    arm64Flags = pkgs.lib.optional (system == "aarch64-linux") "--ghc-option=${arm64LinkerObject}";
    interpreter = pkgs.haskell.lib.overrideCabal hostHaskellPackages.iserv-proxy (old: {
      enableLibraryProfiling = false;
      enableExecutableProfiling = false;
      configureFlags = (old.configureFlags or [ ]) ++ arm64Flags;
      # Expose musl's symbols to the x86_64 interpreter. See iserv-symbols.c.
      postPatch = (old.postPatch or "") + pkgs.lib.optionalString (system == "x86_64-linux") ''
        cp ${./iserv-symbols.c} cbits/symbols.x86_64-musl.c
      '';
    });
    wrapper = pkgs.writeShellScript "echidna-static-iserv" ''
      exec ${buildHaskellPackages.iserv-proxy}/bin/iserv-proxy "$@" --pipe \
        ${interpreter}/bin/iserv-proxy-interpreter tmp --stdio
    '';
  in
  pkgs.haskell.lib.appendConfigureFlags package [
    "--ghc-option=-pgmi"
    "--ghc-option=${wrapper}"
  ]
