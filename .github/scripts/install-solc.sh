#!/bin/bash
set -eux -o pipefail

pip3 install solc-select --user

travis_retry() {
  "$@" || (sleep 2 && "$@") || (sleep 10 && "$@")
}

fetch_solc() {
  VER="$1"
  solc-select use "$VER" --always-install
}

fetch_all() {
  travis_retry fetch_solc "0.4.25"
  travis_retry fetch_solc "0.5.7"
  travis_retry fetch_solc "0.6.12"
  travis_retry fetch_solc "0.7.5"
}


if [ "${SOLC_VER:-}" == "" ]; then
  fetch_all
else
  travis_retry fetch_solc "$SOLC_VER"
fi
