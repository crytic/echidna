{ stdenvNoCC, fetchpatch, ghc }:

# GHC #27807: a long branch with an addend can crash a Template Haskell splice.
# GHC links explicit objects before the RTS archive, so iserv uses the fixed
# code and the rest of the toolchain can come from cache.
# Drop the backport once our GHC includes the upstream fix.
stdenvNoCC.mkDerivation {
  name = "ghc-aarch64-elf-reloc.o";
  src = "${ghc.src}/rts";
  patches = [
    (fetchpatch {
      url = "https://github.com/ghc/ghc/commit/c64fc3194b622d98d02052c2e1abb26b80ae0671.patch";
      includes = [ "rts/linker/elf_reloc_aarch64.c" ];
      hash = "sha256-2fswaStG3GkDyYBragaLPybcNRXUD34RwioX+zW39pM=";
    })
  ];
  patchFlags = [ "-p2" ];
  phases = [ "unpackPhase" "patchPhase" "buildPhase" ];
  # nativeBuildInputs can substitute the native GHC for the musl cross compiler.
  buildPhase = ''
    ${ghc}/bin/${ghc.targetPrefix}ghc -c linker/elf_reloc_aarch64.c -I. -optc-O2 -optc-DTHREADED_RTS -o "$out"
  '';
}
