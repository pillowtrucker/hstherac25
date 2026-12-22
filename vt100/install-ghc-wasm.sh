#!/bin/sh
# Use the same ghc-wasm-meta revision locally and in CI. Upstream setup replaces ~/.ghc-wasm.
set -eu

rev=5f0010a1fcad8bcbf6526be245d0aed0ff4b066e
src=$(mktemp -d)
trap 'rm -rf "$src"' EXIT

git init -q "$src"
git -C "$src" fetch -q --depth=1 https://github.com/haskell-wasm/ghc-wasm-meta.git "$rev"
git -C "$src" checkout -q --detach "$rev"
PREFIX="$HOME/.ghc-wasm" FLAVOUR=9.12 "$src/setup.sh"
