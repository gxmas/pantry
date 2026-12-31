#!/usr/bin/env bash
# Checks a published release the way a user gets it.
#
#   scripts/check-release.sh VERSION           such as 0.9.0
#   scripts/check-release.sh VERSION --brew    also check the Homebrew formula
#
# The script checks that the release vVERSION lists, for each of the
# three platforms, the .tar.gz with its .sha256 and .minisig, and also
# install.sh and release.json. It downloads every binary, checks its
# SHA-256 and its minisign signature against keys/minisign.pub, and checks
# that the signature's trusted comment is "pantry VERSION FILE" and that
# release.json holds the version. Then it runs the release's install.sh
# into a temporary folder and checks that the installed pantry prints
# VERSION. It reports every failed check, not only the first.
#
# --brew runs brew update and installs or upgrades gxmas/pantry/pantry,
# which changes this machine, then checks that brew's pantry prints
# VERSION. docs/release.md explains the whole release.
set -euo pipefail

usage="usage: scripts/check-release.sh VERSION [--brew]"
new="" check_brew=false
for arg in "$@"; do
  case $arg in
    --brew) check_brew=true ;;
    -*) echo "$usage" >&2; exit 2 ;;
    *) [ -z "$new" ] || { echo "$usage" >&2; exit 2; }; new=$arg ;;
  esac
done
[ -n "$new" ] || { echo "$usage" >&2; exit 2; }

fail() { echo "error: $*" >&2; exit 1; }

[[ $new =~ ^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$ ]] \
  || fail "$new isn't a version such as 0.9.0"
command -v gh >/dev/null || fail "install gh, the GitHub CLI"
command -v minisign >/dev/null || fail "install minisign"
if $check_brew; then
  command -v brew >/dev/null || fail "--brew needs Homebrew"
fi
if command -v sha256sum >/dev/null; then
  sha256() { sha256sum "$1" | cut -d' ' -f1; }
else
  sha256() { shasum -a 256 "$1" | cut -d' ' -f1; }
fi

root=$(git rev-parse --show-toplevel)
cd "$root"
public_key="$root/keys/minisign.pub"

tag="v$new"
platforms=(x86_64-linux arm64-macos x86_64-macos)

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

problems=0
ok() { echo "ok    $*"; }
bad() { echo "FAIL  $*"; problems=$((problems + 1)); }

assets=$(gh release view "$tag" --json assets --jq '.assets[].name') \
  || fail "can't read the release $tag"
has_asset() { grep -qxF -- "$1" <<<"$assets"; }

expected=(install.sh release.json)
for platform in "${platforms[@]}"; do
  file="pantry-$new-$platform.tar.gz"
  expected+=("$file" "$file.sha256" "$file.minisig")
done
missing=()
for name in "${expected[@]}"; do
  has_asset "$name" || missing+=("$name")
done
if [ ${#missing[@]} -eq 0 ]; then
  ok "the release lists all ${#expected[@]} files"
else
  bad "the release is missing: ${missing[*]}"
fi

# Checks the checksum and the signature of the binary for platform $1.
check_binary() {
  local file="pantry-$new-$1.tar.gz"
  has_asset "$file" || return 0
  if ! gh release download "$tag" --dir "$work" --pattern "$file" --pattern "$file.*" 2>/dev/null; then
    bad "$file: can't download it"
    return
  fi
  if [ -f "$work/$file.sha256" ]; then
    if [ "$(sha256 "$work/$file")" = "$(cut -d' ' -f1 "$work/$file.sha256")" ]; then
      ok "$file: SHA-256 matches"
    else
      bad "$file: SHA-256 doesn't match $file.sha256"
    fi
  fi
  [ -f "$work/$file.minisig" ] || return 0
  local output
  if ! output=$(minisign -V -p "$public_key" -m "$work/$file" 2>&1); then
    bad "$file: the signature doesn't verify with keys/minisign.pub"
    return
  fi
  if grep -qxF "Trusted comment: pantry $new $file" <<<"$output"; then
    ok "$file: signature and trusted comment"
  else
    bad "$file: the trusted comment isn't \"pantry $new $file\""
  fi
}
for platform in "${platforms[@]}"; do
  check_binary "$platform"
done

if has_asset release.json; then
  if gh release download "$tag" --dir "$work" --pattern release.json 2>/dev/null \
    && grep -q "\"version\": *\"$new\"" "$work/release.json"; then
    ok "release.json holds version $new"
  else
    bad "release.json doesn't hold version $new"
  fi
fi

if has_asset install.sh && gh release download "$tag" --dir "$work" --pattern install.sh 2>/dev/null; then
  if PANTRY_INSTALL_DIR="$work/bin" sh "$work/install.sh" >"$work/install.log" 2>&1; then
    installed=$("$work/bin/pantry" --version 2>&1 || true)
    if [ "$installed" = "$new" ]; then
      ok "install.sh installs pantry $new"
    else
      bad "install.sh installed a pantry whose --version prints \"$installed\", not $new"
    fi
  else
    bad "install.sh failed. Its output:"
    sed 's/^/      /' "$work/install.log"
  fi
elif has_asset install.sh; then
  bad "install.sh: can't download it"
fi

if $check_brew; then
  if brew update >/dev/null \
    && { brew upgrade gxmas/pantry/pantry 2>/dev/null || brew install gxmas/pantry/pantry; } >/dev/null \
    && [ "$("$(brew --prefix)/bin/pantry" --version)" = "$new" ]; then
    ok "Homebrew installs pantry $new"
  else
    bad "Homebrew doesn't install pantry $new"
  fi
fi

echo
if [ "$problems" -eq 0 ]; then
  echo "== release $tag passed every check"
else
  fail "release $tag failed $problems check(s)"
fi
