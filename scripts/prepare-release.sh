#!/usr/bin/env bash
# Prepares a release commit: sets the version and dates the changelog.
#
#   scripts/prepare-release.sh VERSION      such as 0.8.0
#
# The script sets `version` in pantry.cabal, updates the version shown in
# docs/cli.md and docs/getting-started.md, renames `## Unreleased` in
# CHANGELOG.md to `## VERSION - DATE` under a new empty `## Unreleased`,
# and commits. It doesn't push or tag. It prints the commands for that.
# docs/release.md explains the whole release.
set -euo pipefail

usage="usage: scripts/prepare-release.sh VERSION"
[ $# -eq 1 ] || { echo "$usage" >&2; exit 2; }
new=$1

fail() { echo "error: $*" >&2; exit 1; }

root=$(git rev-parse --show-toplevel)
cd "$root"

[[ $new =~ ^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$ ]] \
  || fail "$new isn't a version such as 0.8.0"

old=$(sed -n 's/^version: *//p' pantry.cabal)
[ -n "$old" ] || fail "pantry.cabal has no version line"

# Succeeds when version $1 is greater than version $2.
newer() {
  local -a first second
  IFS=. read -r -a first <<<"$1"
  IFS=. read -r -a second <<<"$2"
  local i
  for i in 0 1 2; do
    [ "${first[i]}" -gt "${second[i]}" ] && return 0
    [ "${first[i]}" -lt "${second[i]}" ] && return 1
  done
  return 1
}
newer "$new" "$old" || fail "$new isn't newer than the current version $old"

[ -z "$(git status --porcelain)" ] || fail "the worktree has uncommitted changes"

tag="v$new"
[ -z "$(git tag -l "$tag")" ] || fail "tag $tag already exists here"
status=0
git ls-remote --exit-code --tags origin "refs/tags/$tag" >/dev/null || status=$?
case $status in
  0) fail "tag $tag already exists on origin" ;;
  2) ;;
  *) fail "can't list the tags on origin" ;;
esac

# The lines between `## Unreleased` and the next `## ` heading must hold
# at least one entry.
awk '
  /^## / { if (inside) exit; if ($0 == "## Unreleased") { found = 1; inside = 1; next } }
  inside && NF { entries = 1 }
  END { exit !(found && entries) }
' CHANGELOG.md || fail "CHANGELOG.md has no entries under ## Unreleased"

# Dots in $old are literal in these patterns.
old_re=${old//./\\.}
cabal_re="^version: *$old_re\$"
cli_head_re="^\`pantry\` version $old_re\. "
cli_flag_re="such as \`$old_re\`, and exits"
tutorial_re="^   $old_re\$"
changelog_re='^## Unreleased$'

# Each line to update must match exactly once, so a reworded doc stops
# the script instead of keeping the old version. All of them are checked
# before any file changes.
for check in "pantry.cabal|$cabal_re" "docs/cli.md|$cli_head_re" \
             "docs/cli.md|$cli_flag_re" "docs/getting-started.md|$tutorial_re" \
             "CHANGELOG.md|$changelog_re"; do
  file=${check%%|*} pattern=${check#*|}
  count=$(grep -c -- "$pattern" "$file" || true)
  [ "$count" -eq 1 ] || fail "$file: expected 1 line matching '$pattern', found $count"
done

# Replaces the line that matches $2 in file $1 with $3.
replace_line() {
  PATTERN=$2 REPLACEMENT=$3 perl -pi -e \
    's/.*\n?/$ENV{REPLACEMENT}\n/ if /$ENV{PATTERN}/' "$1"
}

replace_line pantry.cabal "$cabal_re" "$(sed -n "s/^\(version: *\)$old_re\$/\1$new/p" pantry.cabal)"
replace_line docs/cli.md "$cli_head_re" \
  "$(sed -n "s/^\(\`pantry\` version \)$old_re\(\. .*\)/\1$new\2/p" docs/cli.md)"
replace_line docs/cli.md "$cli_flag_re" \
  "$(sed -n "s/\(such as \`\)$old_re\(\`, and exits.*\)/\1$new\2/p" docs/cli.md)"
replace_line docs/getting-started.md "$tutorial_re" "   $new"
replace_line CHANGELOG.md "$changelog_re" "## Unreleased

## $new - $(date +%Y-%m-%d)"

git add pantry.cabal docs/cli.md docs/getting-started.md CHANGELOG.md
git commit --quiet -m "Set the version to $new"

echo "== committed $(git rev-parse --short HEAD): Set the version to $new"
git --no-pager show --stat --format= HEAD
cat <<EOF

Next steps:

1. Get this commit onto main: push it, or open a pull request and merge it.

     git push origin HEAD

2. When it's on main, tag the commit on main and push the tag. Pushing the
   tag starts release.yml.

     git fetch origin
     git tag $tag origin/main
     git push origin $tag
EOF
