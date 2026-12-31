#!/usr/bin/env bash
# Tags a release on main and watches release.yml until it ends.
#
#   scripts/tag-release.sh VERSION      such as 0.9.0
#
# The script fetches origin and checks that pantry.cabal on origin/main
# holds VERSION, that the tag vVERSION doesn't exist yet, and that the
# CI run for origin/main passed. When that CI run is still going, it
# waits for it. Then it tags origin/main, pushes the tag, which starts
# release.yml, and watches that run until every job ends. Stopping the
# script with Ctrl-C stops only the watching, not the release. The macOS
# jobs can take up to an hour. docs/release.md explains the whole
# release.
set -euo pipefail

usage="usage: scripts/tag-release.sh VERSION"
[ $# -eq 1 ] || { echo "$usage" >&2; exit 2; }
new=$1

fail() { echo "error: $*" >&2; exit 1; }

# How long to wait for GitHub to start release.yml after the tag push.
run_lookup_tries=24
run_lookup_pause_seconds=5

[[ $new =~ ^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$ ]] \
  || fail "$new isn't a version such as 0.9.0"
command -v gh >/dev/null || fail "install gh, the GitHub CLI, signed in to GitHub"

root=$(git rev-parse --show-toplevel)
cd "$root"

tag="v$new"

git fetch --quiet origin main || fail "can't fetch main from origin"
sha=$(git rev-parse origin/main)
short=$(git rev-parse --short origin/main)

on_main=$(git show origin/main:pantry.cabal | sed -n 's/^version: *//p')
[ "$on_main" = "$new" ] \
  || fail "pantry.cabal on origin/main has version $on_main, not $new. Merge the release pull request first"

[ -z "$(git tag -l "$tag")" ] || fail "tag $tag already exists here"
status=0
git ls-remote --exit-code --tags origin "refs/tags/$tag" >/dev/null || status=$?
case $status in
  0) fail "tag $tag already exists on origin" ;;
  2) ;;
  *) fail "can't list the tags on origin" ;;
esac

ci=$(gh run list --workflow ci.yml --commit "$sha" --limit 1 \
  --json databaseId,status,conclusion,url \
  --jq '.[0] | select(.) | "\(.databaseId) \(.status) \(.conclusion) \(.url)"') \
  || fail "can't list the CI runs with gh"
[ -n "$ci" ] || fail "no CI run for $short on main yet. Run this script again when CI starts"
read -r ci_id ci_status ci_conclusion ci_url <<<"$ci"
if [ "$ci_status" != completed ]; then
  echo "== waiting for CI on $short: $ci_url"
  gh run watch "$ci_id" --exit-status >/dev/null || fail "CI failed on $short: $ci_url"
elif [ "$ci_conclusion" != success ]; then
  fail "CI on $short ended with $ci_conclusion: $ci_url"
fi
echo "== CI passed on $short"

git tag "$tag" origin/main
if ! git push --quiet origin "$tag"; then
  git tag -d "$tag" >/dev/null
  fail "can't push $tag to origin"
fi
echo "== pushed $tag at $short"

run=""
for _ in $(seq "$run_lookup_tries"); do
  run=$(gh run list --workflow release.yml --event push --branch "$tag" --limit 1 \
    --json databaseId,url --jq '.[0] | select(.) | "\(.databaseId) \(.url)"') || true
  [ -n "$run" ] && break
  sleep "$run_lookup_pause_seconds"
done
[ -n "$run" ] || fail "release.yml didn't start for $tag. Look at the Actions tab on GitHub"
read -r run_id run_url <<<"$run"

echo "== watching release.yml: $run_url"
if ! gh run watch "$run_id" --exit-status; then
  fail "release.yml failed for $tag: $run_url
When only the macos-arm64 job failed, see \"Build and upload the arm64
binary\" in docs/release.md. When signing failed, see \"When signing
fails\"."
fi

cat <<EOF

== release.yml finished for $tag

Next step: check the release.

     scripts/check-release.sh $new
EOF
