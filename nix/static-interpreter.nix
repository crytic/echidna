{
  pkgs,
  buildHaskellPackages,
  hostHaskellPackages,
}:

# Use a patched build-time interpreter for the Linux musl releases. See
# iserv-symbols.c for the upstream source, crash diagnosis, and replacement's
# purpose. Override only this package's interpreter, leaving dependencies cached.
package:
if !pkgs.stdenv.hostPlatform.isLinux then
  package
else
  let
    interpreter = pkgs.haskell.lib.overrideCabal hostHaskellPackages.iserv-proxy (old: {
      enableLibraryProfiling = false;
      enableExecutableProfiling = false;
      # This path is inside iserv-proxy's unpacked source. Its Cabal file already
      # selects its musl symbol table by CPU architecture.
      postPatch = (old.postPatch or "") + ''
        cp ${./iserv-symbols.c} cbits/symbols.${pkgs.stdenv.hostPlatform.parsed.cpu.name}-musl.c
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
