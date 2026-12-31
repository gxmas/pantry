#!/usr/bin/env bash
# Prepares a release commit: sets the version and dates the changelog.
#
#   scripts/prepare-release.sh VERSION        such as 0.9.0
#   scripts/prepare-release.sh VERSION --pr   also push and open the PR
#
# The script fetches origin, creates the branch release-VERSION from
# origin/main, sets `version` in pantry.cabal, updates the version shown
# in docs/cli.md and docs/getting-started.md, renames `## Unreleased` in
# CHANGELOG.md to `## VERSION - DATE` under a new empty `## Unreleased`,
# and commits. Without --pr it stays local and prints the commands to push
# and open the pull request. With --pr it runs them, using the new
# CHANGELOG section as the pull request's description; run with --pr again
# after a failed push or pull request to retry only those steps. It never
# tags. docs/release.md explains the whole release.
set -euo pipefail

usage="usage: scripts/prepare-release.sh VERSION [--pr]"
new="" open_pr=false
for arg in "$@"; do
  case $arg in
    --pr) open_pr=true ;;
    -*) echo "$usage" >&2; exit 2 ;;
    *) [ -z "$new" ] || { echo "$usage" >&2; exit 2; }; new=$arg ;;
  esac
done
[ -n "$new" ] || { echo "$usage" >&2; exit 2; }

fail() { echo "error: $*" >&2; exit 1; }

root=$(git rev-parse --show-toplevel)
cd "$root"

[[ $new =~ ^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$ ]] \
  || fail "$new isn't a version such as 0.9.0"
if $open_pr; then
  command -v gh >/dev/null || fail "--pr needs the gh command, signed in to GitHub"
fi

branch="release-$new"
tag="v$new"
subject="Set the version to $new"

# Pushes the branch and opens its pull request, unless one is open
# already. The description is the CHANGELOG section for the version.
# Exits with an error when the push or gh fails, or when CHANGELOG.md
# has no section for the version.
push_and_open_pr() {
  git push --quiet -u origin "$branch" || fail "can't push $branch to origin"
  local open_url
  open_url=$(gh pr list --head "$branch" --state open --json url --jq '.[0].url // empty') \
    || fail "can't list the pull requests with gh"
  if [ -n "$open_url" ]; then
    echo "== a pull request is already open: $open_url"
    return
  fi
  local section
  section=$(awk -v heading="## $new " '
    /^## / { if (inside) exit; if (index($0, heading) == 1) inside = 1 }
    inside
  ' CHANGELOG.md)
  [ -n "$section" ] || fail "CHANGELOG.md has no section for $new"
  gh pr create --base main --head "$branch" --title "$subject" --body-file - <<EOF
Sets the version to $new. After merging, tag the merge commit, which starts release.yml, then check the release:

\`\`\`sh
scripts/tag-release.sh $new
scripts/check-release.sh $new
\`\`\`

$section
EOF
}

[ -z "$(git status --porcelain)" ] || fail "the worktree has uncommitted changes"

# A second run with --pr retries the push and the pull request for a
# version commit this script already made.
if git rev-parse --verify --quiet "refs/heads/$branch" >/dev/null; then
  if $open_pr && [ "$(git log -1 --format=%s "$branch")" = "$subject" ]; then
    git switch --quiet "$branch"
    push_and_open_pr
    exit 0
  fi
  fail "branch $branch already exists"
fi

git fetch --quiet origin main || fail "can't fetch main from origin"

# Every check below reads origin/main, so nothing changes until they pass.
main_file() { git show "origin/main:$1"; }

old=$(main_file pantry.cabal | sed -n 's/^version: *//p')
[ -n "$old" ] || fail "pantry.cabal on origin/main has no version line"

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
newer "$new" "$old" || fail "$new isn't newer than $old, the version on origin/main"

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
main_file CHANGELOG.md | awk '
  /^## / { if (inside) exit; if ($0 == "## Unreleased") { found = 1; inside = 1; next } }
  inside && NF { entries = 1 }
  END { exit !(found && entries) }
' || fail "CHANGELOG.md on origin/main has no entries under ## Unreleased"

# Dots in $old are literal in these patterns.
old_re=${old//./\\.}
cabal_re="^version: *$old_re\$"
cli_head_re="^\`pantry\` version $old_re\. "
cli_flag_re="such as \`$old_re\`, and exits"
tutorial_re="^   $old_re\$"
changelog_re='^## Unreleased$'

# Each line to update must match exactly once, so a reworded doc stops
# the script instead of keeping the old version.
for check in "pantry.cabal|$cabal_re" "docs/cli.md|$cli_head_re" \
             "docs/cli.md|$cli_flag_re" "docs/getting-started.md|$tutorial_re" \
             "CHANGELOG.md|$changelog_re"; do
  file=${check%%|*} pattern=${check#*|}
  count=$(main_file "$file" | grep -c -- "$pattern" || true)
  [ "$count" -eq 1 ] || fail "$file: expected 1 line matching '$pattern' on origin/main, found $count"
done

git switch --quiet -c "$branch" --no-track origin/main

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
git commit --quiet -m "$subject"

echo "== committed $(git rev-parse --short HEAD) on $branch: $subject"
git --no-pager show --stat --format= HEAD

if $open_pr; then
  push_and_open_pr
  next="1. Merge the pull request."
else
  next="1. Read the dated section in CHANGELOG.md, then push the branch and
   open the pull request:

     scripts/prepare-release.sh $new --pr"
fi
cat <<EOF

Next steps:

$next

2. When it's merged, tag the commit on main, which starts release.yml,
   and watch the run:

     scripts/tag-release.sh $new

3. When release.yml ends, check the release:

     scripts/check-release.sh $new
EOF
