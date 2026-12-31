#!/usr/bin/env bash
# Signs the binaries of a GitHub release with the Pantry release key, and
# publishes release.json once every binary is signed.
#
#   scripts/sign-release.sh TAG
#
# For each pantry-VERSION-PLATFORM.tar.gz in the release that has no
# .minisig yet, the script downloads it, checks it against its .sha256,
# signs it with the trusted comment "pantry VERSION FILE", checks the
# signature against a public key in keys/, and uploads FILE.minisig. When
# all three binaries have a .minisig, it uploads release.json, which
# holds {"version": "VERSION"}. `pantry self update` treats a release
# without release.json as incomplete. Running the script again changes
# nothing.
#
# The secret key is read from the file MINISIGN_SECRET_KEY_FILE names, or
# from MINISIGN_SECRET_KEY, which holds the contents of an unencrypted
# minisign secret key file. release.yml runs this script after each
# upload. docs/release.md explains the key and how to sign by hand.
#
# gh picks the repository as usual: GH_REPO when set, or the current
# checkout's remote.
set -euo pipefail

usage="usage: scripts/sign-release.sh TAG"
[ $# -eq 1 ] || { echo "$usage" >&2; exit 2; }
tag=$1

fail() { echo "error: $*" >&2; exit 1; }

case "$tag" in
  v[0-9]*) version=${tag#v} ;;
  *) fail "$tag isn't a release tag such as v0.9.0" ;;
esac

command -v gh >/dev/null || fail "install gh, the GitHub CLI"
command -v minisign >/dev/null || fail "install minisign"
if command -v sha256sum >/dev/null; then
  sha256() { sha256sum "$1" | cut -d' ' -f1; }
elif command -v shasum >/dev/null; then
  sha256() { shasum -a 256 "$1" | cut -d' ' -f1; }
else
  fail "install sha256sum or shasum"
fi

keys_dir="$(cd "$(dirname "$0")/.." && pwd)/keys"
public_keys=()
for key in "$keys_dir"/*.pub; do
  [ -f "$key" ] && public_keys+=("$key")
done
[ ${#public_keys[@]} -gt 0 ] || fail "no public key in $keys_dir"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# The secret key stays in this folder, which only this user can read and
# which is removed on exit.
if [ -n "${MINISIGN_SECRET_KEY_FILE:-}" ]; then
  [ -r "$MINISIGN_SECRET_KEY_FILE" ] || fail "can't read MINISIGN_SECRET_KEY_FILE ($MINISIGN_SECRET_KEY_FILE)"
  secret_key=$MINISIGN_SECRET_KEY_FILE
elif [ -n "${MINISIGN_SECRET_KEY:-}" ]; then
  secret_key="$work/minisign.key"
  (umask 077 && printf '%s\n' "$MINISIGN_SECRET_KEY" > "$secret_key")
else
  fail "set MINISIGN_SECRET_KEY_FILE to the secret key file, or MINISIGN_SECRET_KEY to its contents"
fi

platforms=(x86_64-linux arm64-macos x86_64-macos)

# Prints the names of the release's assets, one per line.
list_assets() {
  gh release view "$tag" --json assets --jq '.assets[].name'
}

assets=$(list_assets) || fail "can't read the release $tag"
has_asset() { grep -qxF -- "$1" <<<"$assets"; }

# Uploads $1 to the release. Another run may have uploaded the same name
# in the meantime, which counts as done.
upload() {
  local name
  name=$(basename "$1")
  if gh release upload "$tag" "$1" >/dev/null; then
    echo "uploaded $name"
  elif list_assets | grep -qxF -- "$name"; then
    echo "$name was uploaded by another run"
  else
    fail "can't upload $name"
  fi
}

for platform in "${platforms[@]}"; do
  file="pantry-$version-$platform.tar.gz"
  has_asset "$file" || continue
  has_asset "$file.minisig" && continue
  if ! has_asset "$file.sha256"; then
    echo "warning: skipping $file, which has no .sha256 yet" >&2
    continue
  fi

  echo "== signing $file"
  gh release download "$tag" --dir "$work" --pattern "$file" --pattern "$file.sha256"
  expected=$(cut -d' ' -f1 "$work/$file.sha256")
  actual=$(sha256 "$work/$file")
  [ "$actual" = "$expected" ] || fail "$file has SHA-256 $actual, but $file.sha256 says $expected"

  minisign -S -s "$secret_key" -m "$work/$file" -x "$work/$file.minisig" \
    -t "pantry $version $file" </dev/null >/dev/null \
    || fail "minisign couldn't sign $file; the secret key must be an unencrypted Ed25519 key"

  # Pantry checks only Ed25519 signatures, whose second line starts with
  # "RU" (prehashed) or "RW" (legacy). minisign 2.x makes SLH-DSA keys
  # unless given -E.
  case "$(sed -n 2p "$work/$file.minisig")" in
    RU*|RW*) ;;
    *) fail "the secret key isn't an Ed25519 key; make one with minisign -G -E" ;;
  esac

  # A signature no key in keys/ accepts is useless to Pantry, so it is
  # never uploaded.
  verified=false
  for key in "${public_keys[@]}"; do
    if minisign -V -q -p "$key" -m "$work/$file" -x "$work/$file.minisig" 2>/dev/null; then
      verified=true
      break
    fi
  done
  $verified || fail "the secret key doesn't match any public key in $keys_dir"

  upload "$work/$file.minisig"
done

assets=$(list_assets) || fail "can't read the release $tag"
if has_asset release.json; then
  echo "release.json is already in $tag"
  exit 0
fi
missing=""
for platform in "${platforms[@]}"; do
  file="pantry-$version-$platform.tar.gz"
  if ! has_asset "$file" || ! has_asset "$file.minisig"; then
    missing="$missing $file"
  fi
done
if [ -n "$missing" ]; then
  echo "not uploading release.json yet; unsigned or missing:$missing"
  exit 0
fi
printf '{"version": "%s"}\n' "$version" > "$work/release.json"
upload "$work/release.json"
echo "$tag is complete"
