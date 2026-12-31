#!/usr/bin/env bash
# Builds the arm64 macOS binary for a release on this Mac, and with
# --upload adds it to the release.
#
#   scripts/build-macos-arm64.sh REF            build and check only
#   scripts/build-macos-arm64.sh TAG --upload   also upload to the release,
#                                               then sign it and update the
#                                               Homebrew tap on GitHub
#
# GitHub doesn't start arm64 macOS machines for this repository, so this
# script stands in for the macos-arm64 job of release.yml. It builds from
# a clean checkout of REF, never from the working tree. docs/release.md
# explains when to run it.
set -euo pipefail

usage="usage: scripts/build-macos-arm64.sh REF [--upload]"
ref=${1:?$usage}
upload=false
case "${2:-}" in
  "") ;;
  --upload) upload=true ;;
  *) echo "$usage" >&2; exit 2 ;;
esac

fail() { echo "error: $*" >&2; exit 1; }

[ "$(uname -s)" = Darwin ] && [ "$(uname -m)" = arm64 ] || fail "run this on an Apple silicon Mac"
command -v ghc >/dev/null && command -v cabal >/dev/null || fail "install GHC 9.10.3 and cabal with ghcup"
[ "$(ghc --numeric-version)" = 9.10.3 ] || fail "GHC is $(ghc --numeric-version); release builds use 9.10.3"

root=$(git rev-parse --show-toplevel)
out="$root/dist-release"
# The minimum macOS version the binary runs on. Dependencies are built
# for it too, in their own cabal store, so none needs a newer macOS.
export MACOSX_DEPLOYMENT_TARGET=15.0
store="${XDG_CACHE_HOME:-$HOME/.cache}/pantry/release-store-macos-$MACOSX_DEPLOYMENT_TARGET"

work=$(mktemp -d)
cleanup() {
  git -C "$root" worktree remove --force "$work/src" 2>/dev/null || true
  rm -rf "$work"
}
trap cleanup EXIT

git -C "$root" fetch --quiet --tags origin
git -C "$root" worktree add --quiet --detach "$work/src" "$ref"
cd "$work/src"

version=$(sed -n 's/^version: *//p' pantry.cabal)
if $upload && [ "$ref" != "v$version" ]; then
  fail "$ref isn't the tag v$version from pantry.cabal"
fi

echo "== testing $ref"
cabal --store-dir="$store" test all

echo "== building $ref for macOS $MACOSX_DEPLOYMENT_TARGET and later"
cabal --store-dir="$store" build exe:pantry
cp "$(cabal --store-dir="$store" list-bin exe:pantry)" "$work/pantry"
strip "$work/pantry"

echo "== checking the binary"
file "$work/pantry" | grep -q "arm64" || fail "the binary isn't arm64"
minos=$(otool -l "$work/pantry" | awk '/LC_BUILD_VERSION/ {found = 1} found && $1 == "minos" {print $2; exit}')
[ "$minos" = "$MACOSX_DEPLOYMENT_TARGET" ] || fail "the binary needs macOS $minos, not $MACOSX_DEPLOYMENT_TARGET"
# Only libraries that ship with macOS. Anything else, such as a library
# from Homebrew, would be missing on other Macs.
non_system_libs=$(otool -L "$work/pantry" | tail -n +2 | awk '{print $1}' | grep -v -E '^(/usr/lib/|/System/)' || true)
[ -z "$non_system_libs" ] || fail "the binary links libraries that don't ship with macOS: $non_system_libs"
[ "$("$work/pantry" --version)" = "$version" ] || fail "pantry --version doesn't print $version"

name="pantry-$version-arm64-macos"
mkdir -p "$out" "$work/$name"
cp "$work/pantry" LICENSE README.md "$work/$name/"
tar -C "$work" -czf "$out/$name.tar.gz" "$name"
(cd "$out" && shasum -a 256 "$name.tar.gz" > "$name.tar.gz.sha256")

echo "== built"
echo "macOS $minos or later, linked only to:"
otool -L "$work/pantry" | tail -n +2 | awk '{print "  " $1}'
cat "$out/$name.tar.gz.sha256"

if $upload; then
  echo "== uploading to the release $ref"
  gh release upload "$ref" "$out/$name.tar.gz" "$out/$name.tar.gz.sha256" --clobber
  # A signature of a file this upload replaced is wrong now. The run below
  # signs the new file.
  gh release delete-asset "$ref" "$name.tar.gz.minisig" --yes 2>/dev/null || true
  echo "== signing and updating the Homebrew tap"
  gh workflow run release.yml -f tag="$ref" -f platform=none
  echo "Started release.yml for $ref. Its homebrew job signs the file, adds"
  echo "release.json, and updates the formula."
else
  echo "To publish, run: scripts/build-macos-arm64.sh v$version --upload"
fi
