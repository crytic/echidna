#!/bin/sh
set -eu

# During Template Haskell compilation, musl must find tinykeccak relative
# to the hevm shared library in Cabal's build directory.
sed -i '/^ghc-options:/,/^[^ ]/{s|^  hevm: .*|& -optl-Wl,-rpath,$ORIGIN/tinykeccak|;}' stack.yaml
