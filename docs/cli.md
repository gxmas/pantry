# Command-line reference

`pantry` version 0.8.0. This page lists the commands that exist today.
The [README](../README.md#roadmap) lists the ones still planned.

| Command | Does |
|---|---|
| [`pantry validate`](#pantry-validate) | Checks a catalog. |
| [`pantry catalog list`](#pantry-catalog-list) | Shows the catalogs you follow. |
| [`pantry catalog add`](#pantry-catalog-add) | Checks a catalog and follows it. |
| [`pantry catalog remove`](#pantry-catalog-remove) | Stops following a catalog. |
| [`pantry catalog update`](#pantry-catalog-update) | Fetches the latest commit of your catalogs. |
| [`pantry list`](#pantry-list) | Lists the entries in your catalogs. |
| [`pantry show`](#pantry-show) | Shows one entry in full. |
| [`pantry install`](#pantry-install) | Installs skills, agents, and hooks into Claude Code and Codex, and CLIs on your PATH. |
| [`pantry uninstall`](#pantry-uninstall) | Removes installed skills, agents, hooks, and CLIs. |
| [`pantry manifest init`](#pantry-manifest-init) | Writes a manifest that lists everything installed. |
| [`pantry status`](#pantry-status) | Shows which installs have an update or changed. |
| [`pantry upgrade`](#pantry-upgrade) | Installs the newer version of installed skills, agents, hooks, and CLIs. |
| [`pantry sync`](#pantry-sync) | Makes this machine match your manifest. |
| [`pantry store`](#pantry-store) | Copies a referenced entry into a catalog, so you can change it. |
| [`pantry drift`](#pantry-drift) | Shows how a catalog's stored copies differ from upstream. |
| [`pantry watch`](#pantry-watch) | Shows which entries upstream has changed since their commit. |
| [`pantry site`](#pantry-site) | Builds a browse page for a catalog. |
| [`pantry self update`](#pantry-self-update) | Replaces `pantry` with the latest release, or the version you name. |

`validate` prints problems on standard output. The other commands print
errors, warnings, problems, and notes on standard error.

Every command prints control characters other than newline and tab as
`\xHH`, such as `\x1b` for escape. Text from a catalog can't move the
cursor or rewrite what the terminal shows.

## Colors

Pantry colors a few words that carry a meaning:

| Output | Color |
|---|---|
| `error:` at the start of a line | red |
| `warning:` at the start of a line | yellow |
| `note:` at the start of a line | cyan |
| Table headers of `pantry list` and `pantry status`, such as `NAME` and `STATE` | bold |
| `STATUS` in `pantry list --plain` | `ready` green, `needs-work` yellow, `planned` dim |
| Catalog headings of `pantry list` | bold |
| Markers of `pantry list` and its legend | `!` yellow, `~` dim |
| `STATE` in `pantry status` | `up to date` green. `update available`, `unknown`, and `changed` yellow. Every other state red. |
| The diff of `pantry drift ENTRY` | file headers, a `--- ` line and the `+++ ` line after it, bold. Other added lines green, other removed lines red, `@@` lines cyan. |

Only the label gets color, not the rest of its line. A label can follow
spaces, as in the lines under `has problems:`. A state with two parts,
such as `entry removed, changed`, colors each part by its own meaning.

Pantry decides for standard output and standard error on their own. Each
gets colors when it goes to a terminal, `NO_COLOR` is unset or empty,
and `TERM` isn't `dumb`. So `pantry status | grep changed` prints plain
text, and an error on the screen is still red.

`--color WHEN` overrides that choice for both, before or after the
command name, such as `pantry --color never status` or
`pantry status --color always | less -R`:

| `WHEN` | Effect |
|---|---|
| `auto` | The default. Colors as described above. |
| `always` | Colors even into a pipe or a file, and even when `NO_COLOR` is set. |
| `never` | No colors. |

Pantry adds colors after it turns control characters into `\xHH`, so a
catalog can't add colors of its own.

## `pantry`

```
pantry [--color WHEN] COMMAND
pantry --version
pantry --help
```

| Option | Effect |
|---|---|
| `--color WHEN` | `auto`, `always`, or `never`. Every command accepts it. See [Colors](#colors). |
| `--version` | Prints the version, such as `0.8.0`, and exits with 0. |
| `-h`, `--help` | Prints help and exits with 0. Every command accepts it. |

With no command, `pantry` prints its help and exits with 1.

## `pantry validate`

```
pantry validate [DIR]
```

Checks the catalog in `DIR` against the [catalog format](catalog-format.md).

| Argument | Default | Meaning |
|---|---|---|
| `DIR` | `.` | The catalog directory, which holds `catalog.yaml`. |

Reads `DIR/catalog.yaml` and, for each stored entry, the folder its
`path` names. Writes nothing and doesn't use the network.

### Output

One line per problem on standard output, sorted by position:

```
FILE:LINE:COLUMN: error: MESSAGE
FILE: error: MESSAGE
FILE:LINE:COLUMN: warning: MESSAGE
FILE: warning: MESSAGE
```

- A problem is an error or a warning. An error makes the catalog invalid.
  A warning points at something to fix but leaves the catalog valid, and
  doesn't stop `pantry catalog add`, `pantry catalog update`,
  `pantry store`, `pantry site`, or any other command that checks a
  catalog. Those commands don't print warnings; run `pantry validate` to
  see them.
- `LINE` and `COLUMN` start at 1. `COLUMN` counts characters, not bytes.
- The forms without a position are for a problem with no position in the
  file, such as a missing `catalog.yaml`.
- Pantry reports every problem in one run. When `format` holds a value
  other than `1`, Pantry reports only that problem.

When the catalog is valid, after any warnings, one more line:

```
DIR/catalog.yaml: valid
```

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalog is valid. It may have warnings. |
| 1 | At least one error was found. |

## `pantry catalog list`

```
pantry catalog list
```

Prints the catalogs in the [subscriptions file](subscriptions.md), one
per line, sorted by name:

```
NAME  LOCATION
```

- For a catalog with a `url`, `LOCATION` is the URL, the ref in
  parentheses when there is one, and `at COMMIT` with the first 7
  characters of the fetched commit, or `not fetched`. A catalog whose
  `url` or `ref` changed since its last fetch is `not fetched`. For
  example:
  `https://github.com/gxmas/pantry-catalog (main) at cec9076`.
- For a catalog with a `path`, `LOCATION` is the absolute path.
- The names are padded to the same width.

When the subscriptions file doesn't exist, the command first creates it
with the `staples` catalog. It doesn't use the network.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalogs were listed. |
| 1 | The subscriptions file has problems. Pantry prints them in the same form as `pantry validate`. |

## `pantry catalog add`

```
pantry catalog add LOCATION [--name NAME] [--ref REF]
```

Checks a catalog and adds it to the [subscriptions file](subscriptions.md).
[Adding](subscriptions.md#adding) gives the steps and how Pantry picks
the name.

| Argument or option | Meaning |
|---|---|
| `LOCATION` | A git URL, such as `https://github.com/owner/repo` or `file:///absolute/path`, or a catalog directory. A location that contains `://` is a URL. |
| `--name NAME` | The name to give the catalog. Lowercase letters, digits, and hyphens, starting with a letter or a digit. |
| `--ref REF` | The branch or tag to follow. Only with a URL. |

For a URL, Pantry clones the repository with `git`, which must be
installed. Git never asks for a password. When a repository needs one,
set up a credential helper or an SSH key.

Pantry reads the subscriptions file again just before writing it, so an
edit you make while `git` clones stays in the file.

### Output

On success, one line on standard output:

```
added NAME: LOCATION
```

`LOCATION` has the same form as in `pantry catalog list`.

On failure, Pantry changes nothing and prints one of these on standard
error:

- `error: the catalog has problems, so Pantry didn't add it:`, followed
  by the problems in the same form as `pantry validate`. For a URL, each
  problem names the file under the URL.
- `error: a catalog named "NAME" already exists; choose another name with --name`
- `error: "NAME" isn't a valid catalog name; start with a lowercase letter or digit, use only lowercase letters, digits, and hyphens, and choose one with --name`
- `error: not a full URL: ...` or `error: --ref isn't allowed with a directory`
- `error: git failed: MESSAGE`, with what git printed.
- `error: git isn't installed; Pantry needs it to fetch catalogs`
- The subscriptions file's problems, in the same form as `pantry validate`.
  Pantry checks the file before it clones and again before it writes.
  When an edit during the clone left problems, the clone stays in the
  cache, and running `catalog add` again after you fix the file adds the
  catalog.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalog was added. |
| 1 | Nothing was added. |

## `pantry catalog remove`

```
pantry catalog remove NAME
```

Removes the catalog from the subscriptions file, the state file, and the
cache. [Removing](subscriptions.md#removing) gives the details. It
doesn't use the network.

On success, prints `removed NAME`. When no catalog has that name, prints
`error: no catalog named "NAME"; see pantry catalog list` on standard
error.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalog was removed. |
| 1 | Nothing was removed. |

## `pantry catalog update`

```
pantry catalog update [NAME...]
```

Fetches the latest commit of each named catalog, or of every catalog
when no name is given, and checks it.
[Updating](subscriptions.md#updating) gives the details. When a name is
unknown, Pantry fetches nothing and prints
`error: no catalog named "NAME"; see pantry catalog list` on standard
error.

### Output

One line per catalog on standard output, sorted by name. `OLD` and `NEW`
are the first 7 characters of a commit.

| Line | Meaning |
|---|---|
| `NAME: updated OLD -> NEW` | The catalog moved to a new commit. |
| `NAME: updated to NEW` | The first fetch of this catalog. |
| `NAME: up to date at OLD` | No new commit. |
| `NAME: kept OLD; the latest commit has problems:` | The latest commit failed the checks. Pantry kept `OLD`. The problems follow, one per line. |
| `NAME: not updated; the latest commit has problems:` | The same, for a catalog never fetched before, or whose recorded commit Pantry couldn't get back. The catalog is now not fetched. |
| `NAME: a local directory, nothing to fetch` | The catalog has a `path`. |
| `NAME: git failed: MESSAGE` | The fetch failed. `MESSAGE` is what git printed. |
| `NAME: git isn't installed; Pantry needs it to fetch catalogs` | Pantry couldn't run `git`. |

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Every catalog was updated, up to date, or local. |
| 1 | At least one catalog was kept back or failed, or a name was unknown. |

## `pantry list`

```
pantry list [--catalog NAME] [--type TYPE] [--tool TOOL] [--category NAME] [--ready] [--status STATUS]... [--all] [-l | --long | --names | --plain]
```

Lists the entries in your catalogs, planned entries included. Hidden
entries (`hidden: true`) and `retired` entries are left out unless you
give `--all`, in every format. Pantry
skips a catalog it can't read, as
[Catalogs that `list` and `show` skip](#catalogs-that-list-and-show-skip)
describes.

| Option | Keeps entries that |
|---|---|
| `--catalog NAME` | are in catalog `NAME`. |
| `--type TYPE` | have this `type`: `skill`, `agent`, `hook`, `script`, `library`, or `cli`. |
| `--tool TOOL` | list this tool in `works_with`: `claude-code`, `codex`, or `cursor`. |
| `--category NAME` | have this `category`. |
| `--ready` | have status `ready`. |
| `--status STATUS` | have this status: `experimental`, `ready`, `needs-work`, `broken`, `deprecated`, `retired`, or `planned`. Give it more than once to keep entries with any of the statuses. |
| `--all` | are hidden or `retired`, as well as every other entry. |

An entry must match every option given. `--status retired` lists nothing
without `--all`. An unknown `--status` value is an error that lists the
accepted values. When `--catalog` names a catalog
you don't follow, Pantry prints
`error: no catalog named "NAME"; see pantry catalog list` and exits with
1.

These options choose the format. Give at most one:

| Option | Format |
|---|---|
| none | Entries grouped by catalog, as Output below describes. |
| `-l`, `--long` | One card per entry, as [`--long` output](#--long-output) describes. |
| `--names` | Entry names only, as [`--names` output](#--names-output) describes. |
| `--plain` | One table row per entry, as [`--plain` output](#--plain-output) describes. |

The default format is for people and may change. Scripts that parse the
output should pass `--plain` or `--names`.

### Output

On standard output: a summary line, then a block for each catalog, then
a legend. Catalogs are sorted by name, and entries by name within a
catalog. When no entry matches, Pantry prints nothing on standard
output.

```
6 entries, 1 needs work, 1 planned

mine
  sharpen       claude-code         Rewrites your prompt to ask for a deeper ve…
! shipit   cli  claude-code, codex  Tags a release, writes the notes from the c…

staples                                                   for claude-code, codex
  brief-skill  Turns a skill idea, or a change to an existing skill, into a rea…
  plain        Rewords your last answer, or a file, link, or pasted text, so it…
  tldr         Shortens your last answer, or a file, link, or pasted text, keep…
~ write-skill  Writes, revises, and reviews skills for Claude Code and Codex.

! needs work   ~ planned
```

- The summary line gives the number of entries, then the number with
  each status other than `ready`, each only when it's above zero, in the
  order of the markers below, such as `18 entries, 2 need work, 1 broken`.
- Each catalog starts with a blank line and a heading with the catalog
  name. Rows show the entry name without the catalog.
- When every entry of a catalog has the same `works_with` tools, the
  heading ends with `for` and the tools joined by `, `, and rows don't
  show them. Otherwise each row shows its own tools, or `-` when it has
  none. When no entry of the catalog has tools, the heading shows none.
- A row shows its `type` only when it differs from the most common type
  in its catalog. On a tie, the most common type is the first in the
  order `skill`, `agent`, `hook`, `script`, `library`, `cli`.
- Each row starts with a marker, and a space for `ready`:

  | Marker | Status | Color |
  |---|---|---|
  | `?` | `experimental` | cyan |
  | `!` | `needs-work` | yellow |
  | `x` | `broken` | red |
  | `v` | `deprecated` | yellow |
  | `-` | `retired` | dim |
  | `~` | planned | dim |

  The legend at the end lists only the markers that appear, in this
  order. With no markers, there is no legend.
- With `--all`, the name of a hidden entry is dim.
- Each catalog's columns are padded on their own. The heading tools of
  every catalog end at the same column: the end of the longest row, or
  the screen width when that's smaller.
- The last column is the entry's `summary` when it has one, otherwise
  its `description`.
- When standard output is a terminal, each description is cut so its
  row fits the screen width, and ends with `…`. The width is `COLUMNS`
  when it's set, otherwise the width the terminal reports, otherwise 80.
  A row can still be wider when the columns before the description don't
  fit. When standard output isn't a terminal, nothing is cut.

### `--long` output

On standard output: one card per entry, with a blank line between
cards. Entries are sorted by catalog name and then by entry name. When
no entry matches, Pantry prints nothing on standard output.

```
mine/shipit                        cli · 1.4.0 · needs work · claude-code, codex
    Tags a release, writes the notes from the commits since the last tag, and
    pushes both to the remote, so a release takes one command.

staples/write-skill                                              skill · planned
    Writes, revises, and reviews skills for Claude Code and Codex.
```

- The first line has the full name, then the `type`, the `version` when
  the entry has one, the status, and the `works_with` tools joined by
  `, `, separated by ` · ` and right-aligned to the screen width. The
  status is colored as in the `--plain` table, and reads `needs work`
  for `needs-work`. An entry with no tools leaves them out, and one with
  no `version` leaves it out. When the line doesn't fit, two spaces
  separate the name from the rest.
- The full `description` follows, indented 4 spaces and wrapped at
  spaces to the screen width. A word longer than the line stays whole
  on a line of its own.
- The width is `COLUMNS` when it's set, otherwise the width the terminal
  reports, otherwise 80. Unlike the default format, `--long` wraps to
  this width whether or not standard output is a terminal.

### `--plain` output

A header line, then one line per entry on standard output, sorted by
catalog name and then by entry name. Each column is padded to its
longest value. When no entry matches, Pantry prints nothing on standard
output. This was the default output before 0.8.0, and it stays the same
byte for byte.

```
NAME                 TYPE   STATUS  TOOLS              DESCRIPTION
mine/sharpen         skill  ready   claude-code        Rewrites your prompt to ask for a deeper version of the task.
staples/brief-skill  skill  ready   claude-code,codex  Turns a skill idea, or a change to an existing skill, into a ready-to-use authoring prompt.
staples/plain        skill  ready   claude-code,codex  Rewords your last answer, or a file, link, or pasted text, so it reads clearly without cutting anything.
staples/tldr         skill  ready   claude-code,codex  Shortens your last answer, or a file, link, or pasted text, keeping facts, caveats, and open questions.
staples/write-skill  skill  ready   claude-code,codex  Writes, revises, and reviews skills for Claude Code and Codex.
```

- `NAME` is `CATALOG/ENTRY`.
- `STATUS` is `experimental`, `ready`, `needs-work`, `broken`,
  `deprecated`, `retired`, or `planned`.
- `TOOLS` is the `works_with` list joined by `,` with no space, or `-`
  when it's empty.
- `DESCRIPTION` isn't padded or cut.

### `--names` output

When standard output isn't a terminal, one `CATALOG/ENTRY` per line,
sorted by catalog name and then by entry name, with nothing else: no
headings, markers, legend, or escape codes, whatever `--color` says. Use
it in scripts and shell completion.

```
mine/sharpen
mine/shipit
staples/brief-skill
staples/plain
staples/tldr
staples/write-skill
```

When standard output is a terminal:

```
mine
  sharpen  shipit!

staples
  brief-skill  plain  tldr  write-skill~

! needs work   ~ planned
Run `pantry list -l` for descriptions.
```

- Each catalog has a heading with its name, and catalogs are separated
  by blank lines.
- Names appear without the catalog, indented two spaces and laid out in
  columns like `ls`: down the first column, then the next, using as
  many columns as fit the screen width. The width is found as for the
  default format. When even one column doesn't fit, each name gets its
  own line.
- An entry that isn't `ready` ends with its marker from the default
  format, such as `!` for `needs-work` and `~` for planned.
- After a blank line, the legend lists only the markers that appear,
  with no legend when there are none. The last line is always the hint
  to run `pantry list -l` for descriptions.

When no entry matches, Pantry prints nothing on standard output.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Every catalog was read or skipped with a note. |
| 1 | A catalog has problems, the subscriptions file has problems, or `--catalog` names an unknown catalog. |

## `pantry show`

```
pantry show NAME
```

Shows one entry in full.

| Argument | Meaning |
|---|---|
| `NAME` | `CATALOG/ENTRY`, or a bare `ENTRY` when only one catalog has an entry by that name. |

### Output

The entry's `CATALOG/ENTRY` on the first line, then one line per field
on standard output:

- Each line starts with two spaces and the field name, which ends with a
  colon.
- Every value starts at the same column, one space past the longest
  field name, `upstream commit:`. The column is the same for every entry.
- Pantry leaves out a field the entry doesn't have.
- Some fields hold one item per line, aligned under the first.

```
staples/plain
  description:     Rewords your last answer, or a file, link, or pasted text, so it reads clearly without cutting anything.
  type:            skill
  version:         1.2.0
  category:        reading
  status:          ready
  works with:      claude-code, codex
  invocation:      manual
  use when:        /plain
                   an answer is hard to follow
  requires:        tldr
  catalog:         staples at 46ad646
  install from:    the catalog, components/plain
```

The fields appear in this order:

| Field | Value |
|---|---|
| `description` | `description`. |
| `summary` | `summary`. |
| `type` | `type`. |
| `version` | `version`, as the catalog writes it. |
| `category` | `category`. |
| `tags` | `tags`, joined by `, `. |
| `status` | `experimental`, `ready`, `needs-work`, `broken`, `deprecated`, `retired`, or `planned`. |
| `replaced by` | `replaced_by`. |
| `hidden` | `yes` when `hidden` is `true`. Left out otherwise. |
| `works with` | `works_with`, joined by `, `. |
| `invocation` | `manual` or `auto`. |
| `use when` | `use_when`, one item per line. |
| `requires` | `requires`, joined by `, `. |
| `includes` | `includes`, one per line, as `TYPE NAME`, such as `hook self-review-check`. |
| `caveats` | `caveats`. |
| `catalog` | `CATALOG at COMMIT` for a catalog with a `url`, with the first 7 characters of the commit. `CATALOG in DIRECTORY` for a catalog with a `path`. |
| `install from` | `the catalog, PATH` for a stored entry. `upstream at COMMIT` for a referenced entry, with the first 7 characters of the commit. `not installable yet` for a planned entry. |
| `upstream` | `source.repo` and `source.path`, separated by a space. |
| `upstream commit` | `source.commit`, in full. |
| `upstream name` | `source.name`. |
| `license` | `source.license`. |
| `note` | `source.note`. |

When Pantry can't show the entry, it prints one of these on standard
error and exits with 1:

- `error: "ENTRY" is in more than one catalog; name one of: A/ENTRY, B/ENTRY`,
  with the catalogs sorted by name.
- `error: no entry named "NAME"; see pantry list`
- `error: no catalog named "CATALOG"; see pantry catalog list`, when
  `NAME` is `CATALOG/ENTRY`.

Pantry looks only in the catalogs it could read. It first prints why it
skipped the others, as
[Catalogs that `list` and `show` skip](#catalogs-that-list-and-show-skip)
describes.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The entry was shown. |
| 1 | The entry wasn't found or was ambiguous, or the subscriptions file has problems. |

## `pantry install`

```
pantry install NAME... [--tool TOOL] [--force] [--yes] [--no-manifest]
```

Installs each entry into the tools it works with, or, for a CLI, puts
its command on your PATH.
[Installs](installs.md) gives where the files go, what Pantry copies,
and the checks it runs first.

| Argument or option | Meaning |
|---|---|
| `NAME` | `CATALOG/ENTRY`, or a bare `ENTRY`, as for `pantry show`. |
| `--tool TOOL` | Install into this tool only: `claude-code` or `codex`. Not for a CLI. |
| `--force` | Replace a target folder, or a CLI's command, that Pantry didn't install, or whose files changed. Also install an entry with status `broken`. The two apply together: `--force` on a broken entry also replaces its folder. A `retired` entry can't be installed, even with `--force`. |
| `--yes` | Install without asking. |
| `--no-manifest` | Leave [the manifest](#install-and-the-manifest) as it is, for a one-off install. |

For a referenced entry, Pantry fetches upstream with `git`, unless the
commit is already in its cache.

### Output

Pantry first prints the plan on standard output, one block per entry:

```
install staples/tldr
  from: the catalog staples at 46ad646, components/tldr
  into: /home/you/.claude/skills/tldr (claude-code)
        /home/you/.agents/skills/tldr (codex)
```

- `from` is `the catalog CATALOG at COMMIT, PATH` or
  `the catalog CATALOG in DIRECTORY, PATH` for a stored entry, and
  `REPO PATH at COMMIT` for a referenced entry. `COMMIT` is the first 7
  characters of the commit.
- `into` lists each target folder and its tool, one per line. For a
  CLI, it lists the folder and the command:
  `into: /home/you/.local/share/pantry/cli/standup (command: /home/you/.local/bin/standup)`.
- For a referenced agent whose `source.name` differs from the entry's
  name, an `agent name:` line follows, such as `agent name: review-bot`.
  The agent shows up in the tool under that name.
- For an entry with status `needs-work`, a `caveats:` line follows,
  reading `none listed` when the entry has no `caveats`. For an entry
  with status `experimental`, `deprecated`, or `broken` (installed with
  `--force`), the line follows only when the entry has `caveats`.

Before the plan, Pantry prints a warning on standard error for each
entry with one of these statuses, and goes on:

- `warning: NAME is experimental and may change without notice`
- `warning: NAME is deprecated; use REPLACEMENT instead`, where
  `REPLACEMENT` is the entry's `replaced_by` as `CATALOG/ENTRY`, or
  `warning: NAME is deprecated: CAVEATS` when the entry has no
  `replaced_by`.

Then Pantry asks `Install? [y/N] ` and reads one line. Only `y` or `yes`
installs. The end of input, such as Ctrl-D, counts as no. With `--yes`, Pantry doesn't ask. When standard input isn't a
terminal and `--yes` isn't given, Pantry installs nothing and prints
`error: add --yes to install without asking`.

After installing, one line per entry:

```
installed staples/tldr for claude-code, codex
```

For a CLI, the line names the command:

```
installed team/standup as the command /home/you/.local/bin/standup
```

When the command's folder isn't on your `PATH`, Pantry prints a note
on standard error:

```
note: /home/you/.local/bin isn't on your PATH; add it to run standup by name
```

After installing a hook into Codex, Pantry prints a note on standard
error:

```
note: Codex runs mine/guard-rm only after you approve it: start Codex and trust it under "Hooks need review", or use /hooks
```

When a check fails, Pantry installs nothing, for any entry, and prints
one line per problem on standard error:

- `error: NAME is planned, so it can't be installed yet`
- `error: NAME is broken: CAVEATS; use --force to install it anyway`.
  Not with `--force`.
- `error: NAME is retired; use REPLACEMENT instead`, where `REPLACEMENT`
  is the entry's `replaced_by` as `CATALOG/ENTRY`, or
  `error: NAME is retired` when the entry has no `replaced_by`. Even
  with `--force`.
- `error: NAME is a TYPE; Pantry installs only skills, agents, hooks, and CLIs for now`
- `error: NAME doesn't work with TOOL`
- `error: NAME is a cli, which doesn't install into a tool; leave out --tool`
- `error: Pantry can't install into cursor yet`
- `error: NAME: no tool to install into; Pantry found neither Claude Code nor Codex`
- `warning: claude-code: ~/.claude doesn't exist but $XDG_CONFIG_HOME/claude does; set CLAUDE_CONFIG_DIR to use it`.
  This one is a warning: Pantry skips the tool and goes on.
- `error: NAME has no SKILL.md`
- `error: NAME contains a symlink, LINK; Pantry doesn't copy symlinks`.
  `LINK` is the path inside the folder, or `source.path` when the link is
  on the way to the folder.
- `error: NAME: SKILL.md is named "OTHER", not "ENTRY"`
- `error: NAME has no FILE, which TOOL needs`, where `FILE` is
  `agent.md` for `claude-code` or `agent.toml` for `codex`.
- `error: NAME: FILE isn't an agent TOOL loads: REASON`, where `TOOL` is
  `Claude Code` or `Codex`. `REASON` is one of:
  - `its frontmatter doesn't start on the first line`
  - `its frontmatter isn't valid YAML`
  - `it isn't valid TOML: MESSAGE`
  - `it has no FIELD`, where `FIELD` is `name`, `description`, or
    `developer_instructions`. A field that is empty or isn't a string
    counts as missing. In `agent.md`, a value YAML reads as a number,
    a boolean, or null isn't a string: write `name: "123"`, not
    `name: 123`.
- `error: NAME: FILE is named "OTHER", not "EXPECTED"`. `EXPECTED` is the
  entry's `source.name` when it sets one, and the entry's name otherwise.
- `error: NAME has no bin/ENTRY`
- `error: NAME: bin/ENTRY isn't executable`
- `error: NAME has no hooks/hooks.json`
- `error: NAME: hooks/hooks.json isn't a hook TOOL runs: REASON`, where
  `TOOL` is `Claude Code` or `Codex`, and `WHERE` names a place in the
  file, such as `hooks.PreToolUse[0].hooks[1]`, or `the file` itself.
  `REASON` is one of:
  - `it isn't valid JSON: MESSAGE`
  - `WHERE must be an object`, `WHERE must be a list`, or
    `WHERE must be a string`
  - `it has no hooks`
  - `WHERE has type "TYPE"; Pantry installs only "command" hooks`
  - `WHERE runs a file in FOLDER, which Pantry doesn't copy`
  - `Codex has no event "EVENT"`
  - `Codex ignores "FIELD" in WHERE`
  - `Codex doesn't set VARIABLE, which WHERE uses`
- `error: CODEX_HOME/hooks.json isn't a hooks file Codex reads: REASON`,
  with the path in full. Pantry doesn't change it.
- `error: NAME requires A, B, which aren't installed for TOOL`, or `which isn't` for one.
  For a CLI, the line ends at `installed`.
- `error: NAME: no license file in UPSTREAM or the folders above it`
- `error: FOLDER exists and Pantry didn't install it; use --force to replace it`
- `error: FOLDER changed since Pantry installed it; use --force to replace it`
- `error: FOLDER holds CATALOG/ENTRY; use --force to replace it`. The
  folder holds the same entry name from another catalog.
- For a CLI's command, the same three errors with the command's path in
  place of `FOLDER`.
- `error: NAME: copying failed: MESSAGE`. Pantry deleted what it had
  copied so far.
- The errors of `pantry show` for an unknown or ambiguous `NAME`.
  When no entry has the name and Pantry skipped a catalog that could
  hold it, Pantry says why instead:
  - For `CATALOG/ENTRY` in a skipped catalog, one line, such as
    `error: mine isn't fetched yet; run pantry catalog update` or
    `error: mine's fetched copy is missing; run pantry catalog update`.
    For a `path` catalog with problems, `error: mine has problems:`
    followed by the problems.
  - For a bare `ENTRY`, `error: no entry named "ENTRY"; see pantry list`,
    followed by one note per skipped catalog, as `pantry list` prints
    them.
- `error: git failed: MESSAGE` or `error: git isn't installed; Pantry needs it to fetch catalogs`

<a id="install-and-the-manifest"></a>

### The manifest

When you have a [manifest](manifest-proposal.md#the-manifest-file), at
`$XDG_CONFIG_HOME/pantry/manifest.yaml`, a successful install also adds
each entry to it, and the entry's catalog when the manifest doesn't
declare it. Pantry changes only the lines it has to, and records the
installs as coming from the manifest. When it changed the file, it
prints one more line on standard output:

```
updated the manifest, /home/you/.config/pantry/manifest.yaml
```

Without a manifest, `install` doesn't create one.

- Pantry matches the catalog by its location, and uses the short name the
  manifest gives it. A catalog it adds keeps its own name, or gets a free
  one, such as `staples-2`, when the manifest uses that name for another
  catalog.
- `--tool TOOL` gives a new entry `tools: [TOOL]`, and adds the tool to an
  entry that has a `tools` list. An entry listed without `tools` stays
  that way, because it already covers every tool. Installing without
  `--tool` removes the list.
- A manifest can't list one entry name from two catalogs. When `--force`
  replaces another catalog's entry, the new entry takes its place in the
  manifest. If the old one is still installed in another tool, the
  manifest stays as it is.
- A manifest identifies a catalog by where it is, not by your name for it.
  When you follow the same place, at the same `ref`, under two names, the
  manifest means the one whose name sorts first. Pantry installs an entry
  from the other one, but doesn't add it to the manifest or record it as
  coming from the manifest.

Pantry prints these on standard error. None of them changes the exit
code, because the install is already done:

- `note: catalog NAME is the folder DIR, so this manifest won't work on another machine`,
  when it adds a catalog with a `path`.
- `warning: NAME wasn't added to the manifest, because it lists OTHER, which is still installed`
- `warning: CATALOG/ENTRY wasn't added to the manifest, because the catalogs CATALOG and OTHER are in the same place`
- `warning: the manifest wasn't changed, because of these problems:`,
  followed by the problems in the manifest or the subscriptions file.
- `warning: couldn't update the manifest: MESSAGE`, such as when the file
  can't be written.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Every entry was installed. |
| 1 | Nothing was installed: a check failed, or you didn't confirm. |

## `pantry uninstall`

```
pantry uninstall NAME... [--tool TOOL] [--force] [--no-manifest]
```

Removes installed entries. Pantry finds `NAME` in the
[install record](installs.md#the-install-record), so it works after you
stop following the catalog.

| Argument or option | Meaning |
|---|---|
| `NAME` | `CATALOG/ENTRY`, or a bare `ENTRY` when only one installed catalog entry has that name. |
| `--tool TOOL` | Remove from this tool only. A CLI isn't installed for a tool, so it doesn't match. |
| `--force` | Delete the folder even when its files changed. For a Codex hook, also remove its groups from `hooks.json` when you edited them. For a CLI, also delete its command when you edited it. |
| `--no-manifest` | Leave [the manifest](#uninstall-and-the-manifest) as it is. |

### Output

One line per entry on standard output:

```
uninstalled staples/tldr from claude-code, codex
```

For a CLI:

```
uninstalled team/standup and the command /home/you/.local/bin/standup
```

When Pantry can't remove an entry, it removes nothing, for any entry,
and prints one of these on standard error:

- `error: NAME isn't installed`, or `error: NAME isn't installed for TOOL`
- `error: "ENTRY" is installed from more than one catalog; name one of: A/ENTRY, B/ENTRY`
- `error: FOLDER changed since Pantry installed it; use --force to delete it`,
  followed by one line per changed, added, or deleted file:
  `  changed: FILE`, `  added: FILE`, or `  deleted: FILE`. For a Codex
  hook, a group that isn't in `hooks.json` as Pantry wrote it adds
  `  changed: HOOKS_FILE (EVENT)`. For a CLI, a command you edited adds
  `  changed: COMMAND`, with its full path.
- `error: CODEX_HOME/hooks.json isn't a hooks file Codex reads: REASON`,
  as for `pantry install`.

After removing a Codex hook, Pantry prints a note on standard error for
each event where your other groups moved:

```
note: Codex will ask you to approve 1 PreToolUse hook again, because its place in hooks.json changed
```

When the installed folder is already gone, Pantry removes the entry from
the record and prints the usual line. So does a CLI whose command is
already gone.

<a id="uninstall-and-the-manifest"></a>

### The manifest

When you have a manifest, a successful uninstall also removes the entry
from it, and the record that the install came from the manifest. The
entry's catalog stays. With `--tool`, Pantry sets the entry's `tools` to
the tools it's still installed in, and removes the entry when none are
left. An entry the manifest doesn't list changes nothing in it. That
includes an entry from a catalog you follow under two names, when the
manifest means the other name.

Pantry prints the same `updated the manifest` line and warnings as
[`pantry install`](#install-and-the-manifest).

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Every entry was removed. |
| 1 | Nothing was removed. |

## `pantry manifest init`

```
pantry manifest init [--file PATH]
```

Writes a manifest, a file that lists the components you want and the
catalogs they come from. It lists every entry in the
[install record](installs.md#the-install-record), and changes no
install. Only this command creates a manifest.

| Option | Meaning |
|---|---|
| `--file PATH` | Write the manifest here. The default is `$XDG_CONFIG_HOME/pantry/manifest.yaml`. Pantry creates missing folders. |

Each entry is listed once, as `CATALOG/ENTRY`. An entry gets a `tools`
list when it's in fewer tools than `pantry install` would put it in
today. When Pantry can't read the entry's catalog, or the catalog no
longer has the entry, it gets a `tools` list when it isn't in every tool
Pantry finds. A CLI never gets one.

Each catalog an entry comes from is listed with its `url` and `ref`, or
its `path`, from the
[subscriptions file](subscriptions.md#the-subscriptions-file).

Pantry also records each install it lists as coming from the manifest,
in `$XDG_STATE_HOME/pantry/manifest-installs.yaml`. It does so with
`--file` as well.

Pantry never replaces a file. To start over, move the old manifest away
first.

### Output

One line on standard output:

```
wrote /home/you/.config/pantry/manifest.yaml: 2 components from 1 catalog
```

The manifest, for a skill in every tool, and another in Codex only:

```yaml
# The components you want, written by pantry manifest init.
format: 1
catalogs:
  mine:
    path: /home/you/my-catalog
components:
  - name: mine/plain
    tools: [codex]
  - mine/tldr
```

Notes go to standard error. A catalog with a `path` gets this one:

```
note: catalog mine is the folder /home/you/my-catalog, so this manifest won't work on another machine
```

An install that the manifest can't list stays installed, and isn't
recorded as coming from the manifest. Each gets one of these:

- `note: left out CATALOG/ENTRY, because you no longer follow the catalog CATALOG`
- `note: left out CATALOG/ENTRY, because OTHER/ENTRY has the same entry name`.
  A manifest can hold only one of them, and Pantry lists the one whose
  catalog name sorts first.
- `note: left out CATALOG/ENTRY, because the catalogs CATALOG and OTHER are in the same place`.
  A manifest identifies a catalog by where it is, not by your name for it.

When it writes nothing, Pantry prints why on standard error:

- `error: PATH already exists, so Pantry didn't write a manifest`
- `error: the manifest would have problems, so Pantry didn't write it:`,
  followed by the problems. This happens when the install record holds a
  name that isn't valid.
- the problems in the subscriptions file

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The manifest was written. |
| 1 | A file already exists at the path, the subscriptions file has problems, or the manifest couldn't be written. |

## `pantry status`

```
pantry status
```

Shows each install in the [install record](installs.md#the-install-record)
and whether it has an update or changed since Pantry installed it.
[Installs](installs.md#checking-for-updates) says how Pantry decides.
`status` reads only the files on disk. Run `pantry catalog update` first
to see the latest versions.

### Output

One line per install on standard output, sorted by catalog, entry, then
tool:

```
ENTRY          TOOL         VERSION  STATE
staples/plain  claude-code  1.2.0    changed
staples/tldr   claude-code  -        update available (0.3.0)
```

A CLI shows `-` in the TOOL column.

VERSION is the entry's `version` when Pantry installed it, as the
catalog wrote it. It shows `-` when the entry had no `version`, and for
installs that Pantry 0.7.0 and earlier recorded. When there's an update
and the catalog's entry has a `version`, the state names it, such as
`update available (0.3.0)`. Pantry doesn't compare versions: whether
there's an update depends only on the entry's files and commits.

| State | Meaning |
|---|---|
| `up to date` | The catalog has the version that's installed, and its files are as Pantry installed them. |
| `update available` | The catalog has a newer version. `pantry upgrade` installs it. |
| `changed` | Files in the folder changed, were added, or were deleted since Pantry installed it. For a CLI, also: its command changed or is gone, or `bin/ENTRY` lost its executable bit. |
| `update available, changed` | Both. `pantry upgrade` needs `--force`. |
| `update available (NEW)` | As `update available`, where `NEW` is the catalog entry's `version`. Also with `, changed`. |
| `unknown` | Pantry can't tell whether the catalog has a newer version. The install predates `source_commit`, and the upstream copy at the catalog's commit isn't in Pantry's cache, usually because the catalog moved to a commit Pantry hasn't fetched. `pantry upgrade` installs the catalog's version. |
| `unknown, changed` | Both. `pantry upgrade` needs `--force`. |
| `catalog removed` | You no longer follow the entry's catalog. |
| `catalog not fetched` | The catalog isn't fetched, or its fetched copy is missing. Run `pantry catalog update`. |
| `catalog has problems` | The entry's catalog is a `path` catalog that fails the checks of `pantry validate`. |
| `entry removed` | The catalog no longer has the entry. |
| `now planned` | The entry is planned, so it can't be installed. |
| `no longer a TYPE` | The entry's `type` isn't the install's anymore, such as `no longer a skill`. |
| `no longer works with TOOL` | The entry's `works_with` no longer lists the tool. |

A state about the catalog or the entry comes with `, changed` when the
files changed too, such as `entry removed, changed`.

When the catalog's entry has the status `broken`, `deprecated`, or
`retired`, a notice follows the state:

| Notice | Color | Meaning |
|---|---|---|
| `broken` | red | The entry is known not to work right now. `pantry upgrade` skips it unless `--force` is given. |
| `deprecated, use NAME` | yellow | The entry is being phased out, and the catalog names `NAME` to use instead. `pantry upgrade` still upgrades it. |
| `retired, use NAME` | red | The entry is no longer offered. `pantry upgrade` never upgrades it. |

Without `replaced_by`, the notice is just `deprecated` or `retired`. For
example: `update available, deprecated, use plain`, or
`up to date, retired`. The notice comes last, after the new version and
`changed`: `update available (0.2.0), deprecated, use plain`, or
`update available, changed, broken`.

When nothing is installed, Pantry prints `nothing installed`.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Pantry printed the states. |
| 1 | The subscriptions file has problems. |

## `pantry upgrade`

```
pantry upgrade [NAME...] [--force] [--yes]
```

Installs the catalog's newer version of installed entries, into the tools
they're installed for. Pantry finds `NAME` in the
[install record](installs.md#the-install-record). With no `NAME`, Pantry
upgrades every install whose state is `update available` or `unknown`.
[Installs](installs.md#upgrading) gives the rules.

The entry's status in the catalog also counts:

- `broken`: skipped unless `--force` is given.
- `retired`: never upgraded, even with `--force`.
- `deprecated`: upgraded, with a warning.

| Argument or option | Meaning |
|---|---|
| `NAME` | `CATALOG/ENTRY`, or a bare `ENTRY` when only one installed catalog entry has that name. |
| `--force` | Replace a folder whose files changed, and upgrade a `broken` entry. |
| `--yes` | Upgrade without asking. |

`upgrade` doesn't fetch catalogs. Run `pantry catalog update` first. For
a referenced entry, Pantry fetches upstream with `git`, unless the commit
is already in its cache.

### Output

Pantry first prints the plan on standard output, one block per entry:

```
upgrade staples/tldr
  from: the catalog staples at 08b2366, components/tldr, was 46ad646
  into: /home/you/.claude/skills/tldr (claude-code)
```

- `from` is the same as for [`pantry install`](#pantry-install), followed
  by `was OLD`. For a stored entry, `OLD` is the catalog commit at
  install time. For a referenced entry, `OLD` is the upstream commit at
  install time. `was` is left out when Pantry doesn't know the old
  commit, such as for a `path` catalog.
- `into` lists each folder to replace and its tool.

After upgrading a hook in Codex, Pantry prints the same approval note as
`pantry install`, because Codex asks again for each changed hook.

Then Pantry asks `Upgrade? [y/N] `, as `pantry install` asks, with the
same rules for `--yes`, standard input, and the end of input.

After upgrading, one line per entry:

```
upgraded staples/tldr for claude-code
```

For a CLI, the line has no tools: `upgraded team/standup`.

These lines go to standard output and don't stop the upgrade:

- `NAME is up to date`, for a named entry with nothing to upgrade.
- `nothing to upgrade`, when no entry has an update. Pantry doesn't ask.

These notes go to standard error and don't stop the upgrade:

- `note: NAME no longer works with TOOL; left FOLDER as it is`, for a tool
  the entry no longer lists. Pantry still upgrades the entry's other tools.
- `note: skipped NAME for TOOL: FOLDER changed since Pantry installed it; name it with --force to replace it`.
  Only without `NAME`. A named entry with changed files is an error.
- `note: skipped NAME: STATE`, for an install whose state is about its
  catalog or entry, such as `entry removed`. Only without `NAME`.
- `note: NAME is broken; use --force to upgrade it anyway`, for a
  `broken` entry with an update. Only without `NAME` and `--force`.
- `note: NAME is retired; use REPLACEMENT instead`, where `REPLACEMENT`
  is the entry's `replaced_by` as `CATALOG/ENTRY`, or
  `note: NAME is retired` when the entry has no `replaced_by`, for every
  installed `retired` entry, with or without an update. Only without
  `NAME`.

Before the plan, Pantry warns on standard error about each `deprecated`
entry it upgrades, as `pantry install` does:
`warning: NAME is deprecated; use REPLACEMENT instead`, or
`warning: NAME is deprecated: CAVEATS` when the entry has no
`replaced_by`.

When a check fails, Pantry upgrades nothing, for any entry, and prints
one line per problem on standard error:

- `error: NAME isn't installed`
- `error: "ENTRY" is installed from more than one catalog; name one of: A/ENTRY, B/ENTRY`
- `error: NAME can't be upgraded: STATE`, where `STATE` is one of the
  states about the catalog or the entry, such as `catalog removed`. A
  named entry that works with none of the tools it's installed for gets
  one line per tool, with `no longer works with TOOL`.
- `error: FOLDER changed since Pantry installed it; use --force to replace it`
- `error: NAME is broken; use --force to upgrade it anyway`, for a named
  `broken` entry with an update.
- `error: NAME is retired; use REPLACEMENT instead`, or
  `error: NAME is retired`, for a named `retired` entry, even with
  `--force`.
- The errors of [`pantry install`](#pantry-install) for the checks it
  runs on the new version, such as a missing `SKILL.md` or agent file, a missing
  license, a symlink, or `requires`.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Every entry was upgraded, or nothing needed it. |
| 1 | Nothing was upgraded: a check failed, or you didn't confirm. |

## `pantry sync`

```
pantry sync [--file PATH] [--yes] [--force] [--update]
```

Makes this machine match your [manifest](installs.md#the-manifest), the
file that lists the entries you want. Pantry follows the catalogs the
manifest needs, upgrades and installs its entries, and records which
installs came from it. An entry you already installed by hand from the
same catalog is adopted: recorded, without installing it again. Pantry
also uninstalls what came from the manifest and is no longer in it.

| Option | Meaning |
|---|---|
| `--file PATH` | Read this manifest instead of `$XDG_CONFIG_HOME/pantry/manifest.yaml`. |
| `--yes` | Sync without asking. Pantry then never reads standard input. |
| `--force` | Replace a target folder, or a CLI's command, that Pantry didn't install, that holds the same entry name from another catalog, or whose files changed. Also uninstall entries whose files changed, and install an entry with status `broken`. |
| `--update` | First fetch the latest commit of each catalog you follow that the manifest uses, as `pantry catalog update` does. |

When you remove an entry from the manifest, the next `sync` uninstalls
it. When you remove a tool from an entry's `tools`, or add a `tools` list
that leaves it out, `sync` uninstalls the entry from that tool. To remove
the last entry, write `components: []`. `sync` leaves these in place:

- An install that [didn't come from the manifest](installs.md#installs-from-the-manifest),
  such as one made with `pantry install --no-manifest`, or before you had
  a manifest.
- A copy whose files you changed, unless `--force` is given. The entry's
  other copies still go.
- A copy in a tool that the catalog dropped from `works_with`, or that
  isn't on this machine any more, while the entry is in the manifest and
  its `tools` list doesn't leave the tool out.
- An install from a catalog that the manifest wants at another `ref` than
  the one you follow.
- An install of an entry name that the manifest now lists from another
  catalog, for the same folder. Pantry reports it, and `--force` replaces
  it. This is also what happens after you rename a catalog, because the
  install keeps the old name.

Pantry keeps one record of what came from a manifest. So with `--file`,
`sync` uninstalls what came from your other manifest and isn't in this
one. `sync` never stops following a catalog.

Each entry succeeds or fails on its own. Pantry installs every entry that
passes the checks of [`pantry install`](#pantry-install), into every tool
or none, and reports the others. An entry goes in after the entries it
requires. When one of those fails and isn't installed already, Pantry
doesn't install the entry either.

Without `--update`, `sync` fetches only the catalogs it follows for the
first time, and upstream files for referenced entries, unless they're in
its cache. It reads the other catalogs at the commit last fetched. That
includes `staples` on a new machine: Pantry follows it from the start,
but hasn't fetched it, so run `pantry sync --update` the first time.

### Output

Pantry first prints the plan on standard output, one block for each
catalog to follow, and for each entry to upgrade, install, adopt, or
uninstall:

```
follow team
  from: https://git.example.com/team/catalog (main)
  for: team/standup
install staples/tldr
  from: the catalog staples at 8fe5d4f, components/tldr
  into: /home/you/.claude/skills/tldr (claude-code)
        /home/you/.agents/skills/tldr (codex)
adopt staples/plain
  installed in: /home/you/.claude/skills/plain
                /home/you/.agents/skills/plain
uninstall staples/recap
  from: /home/you/.claude/skills/recap (claude-code)
        /home/you/.agents/skills/recap (codex)
Pantry follows new catalogs first, then shows the plan with their entries and installs them without asking again.
```

- `follow` names the catalog as it will be in your subscriptions file,
  with its location, and the entries that need it. When the manifest's
  name for it is taken by another catalog, Pantry picks a free one, such
  as `team-2`. Entries are always shown with your name for the catalog.
- `upgrade` blocks are those of [`pantry upgrade`](#pantry-upgrade), and
  `install` blocks those of [`pantry install`](#pantry-install).
- `uninstall` lists each folder to delete and its tool, or for a CLI, its
  folder and command.

Then it asks `Sync? [y/N] `, once, under the rules of `pantry install` for
`--yes`, standard input, and the end of input. Answering no changes
nothing on disk, apart from what `--update` fetched and what Pantry keeps
in its cache.

When there are catalogs to follow, your yes covers their entries too.
Pantry can't show where those go until it has the catalogs, so it follows
them, prints the plan again with their entries, and carries it out:

```
followed team
install staples/tldr
  from: the catalog staples at 8fe5d4f, components/tldr
  into: /home/you/.claude/skills/tldr (claude-code)
        /home/you/.agents/skills/tldr (codex)
install team/standup
  from: the catalog team at 99e0074, components/standup
  into: /home/you/.claude/skills/standup (claude-code)
        /home/you/.agents/skills/standup (codex)
adopt staples/plain
  installed in: /home/you/.claude/skills/plain
                /home/you/.agents/skills/plain
uninstall staples/recap
  from: /home/you/.claude/skills/recap (claude-code)
        /home/you/.agents/skills/recap (codex)
```

After syncing, one line per entry:

```
adopted staples/plain
installed staples/tldr for claude-code, codex
installed team/standup for claude-code, codex
uninstalled staples/recap from claude-code, codex
```

An upgraded entry gets `upgraded NAME for TOOLS`, as for
`pantry upgrade`. An uninstalled CLI gets
`uninstalled NAME and the command COMMAND`, as for `pantry uninstall`. The notes about your `PATH` and about Codex hooks are
those of `pantry install` and `pantry uninstall`.

When there is nothing to do, Pantry prints `nothing to sync` and doesn't
ask.

With `--update`, Pantry prints a line for each catalog first, as
[`pantry catalog update`](#pantry-catalog-update) does. When a fetch
fails, or the latest commit has problems, Pantry prints
`error: CATALOG: ` and the reason on standard error, and goes on with the
commit it has. That alone doesn't change the exit code.

These notes go to standard error and don't stop an entry:

- `note: catalog NAME is the folder DIRECTORY, so this manifest won't work on another machine`,
  for a catalog with a `path`.
- `note: NAME: TOOL isn't on this machine`, for a tool in the entry's
  `tools`. Pantry still installs it into the others.
- `note: NAME: Pantry found none of the tools it works with`
- `note: NAME: Pantry can't install into cursor yet`
- `note: NAME no longer works with TOOL; left FOLDER as it is`
- `note: NAME is a CLI, which installs into no tool, so its tools list has no effect`
- `note: NAME is experimental and may change without notice`
- `note: NAME is deprecated; use REPLACEMENT instead`, or
  `note: NAME is deprecated: CAVEATS`. Pantry doesn't switch to the
  replacement.
- `note: claude-code: ~/.claude doesn't exist but $XDG_CONFIG_HOME/claude does; set CLAUDE_CONFIG_DIR to use it`

These messages, on standard error before the plan, are for entries that
Pantry leaves as they are:

- `note: skipped NAME: its files changed since Pantry installed it; use --force to replace or delete them`,
  followed by one line per file, as for `pantry uninstall`. Only when the
  entry has an update, or there is a copy to uninstall.
- `error: NAME: the manifest wants its catalog at "REF", and you follow it at "OTHER"`,
  or `at its default branch` for a catalog you follow without a `ref`.
  Change one of the two.
- `error: NAME: CATALOG/ENTRY is installed in its place; use --force to replace it`.
  The same entry name is installed from another catalog.
- `error: NAME: its catalog isn't followed`, after
  `error: couldn't follow CATALOG: REASON`.
- The errors of [`pantry install`](#pantry-install) and
  [`pantry upgrade`](#pantry-upgrade) for the checks that fail, such as
  for a `broken`, `retired`, or removed entry.

When copying or uninstalling an entry fails after you confirm, Pantry prints one of these
and goes on with the others:

- `error: NAME: REASON`, such as `error: NAME: copying failed: MESSAGE`
- `error: NAME: it requires OTHER, which couldn't be installed`
- `error: NAME: FOLDER changed since Pantry installed it; use --force to delete it`,
  for files that changed after Pantry printed the plan.
- `error: NAME: FILE isn't a hooks file Codex reads: REASON`, where
  `FILE` is Codex's `hooks.json`, for a hook to uninstall.
- `error: NAME: it's also installed in FOLDER, which the manifest didn't ask to remove; use pantry uninstall to remove both`.
  The entry changed its type, and you installed the new one by hand.

When there is no manifest, Pantry prints
`error: no manifest at PATH; create it, or name another file with --file`.
When the manifest has problems, Pantry prints all of them, in the same
form as `pantry validate`, and does nothing.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The machine matches the manifest. |
| 1 | No entry changed: the manifest is missing or has problems, every entry with something to do failed, or you didn't confirm. |
| 2 | Some entries changed and others didn't. Pantry lists the ones that didn't, with the reason. |

An entry that Pantry leaves as it is counts as failed. So when you run
`sync` again after exit code 2, it exits with 1 until you fix that entry
or take it out of the manifest. An entry that Pantry doesn't uninstall
because you changed its files counts too, until you use `--force`, run
`pantry uninstall`, or put it back in the manifest.

## `pantry store`

```
pantry store ENTRY [--dir DIR]
```

Turns a referenced entry of the catalog in `DIR` into a stored one, so
you can change it. Pantry copies the entry's files from upstream at
`source.commit` into `DIR/components/ENTRY`, and adds
`path: components/ENTRY` to the entry in `catalog.yaml`.

| Argument or option | Default | Meaning |
|---|---|---|
| `ENTRY` | none | The name of a referenced entry in the catalog. |
| `--dir DIR` | `.` | The catalog directory, which holds `catalog.yaml`. |

Pantry first runs the checks of `pantry validate`. It fetches upstream
with `git`, unless the commit is already in its cache.

Pantry copies the files `pantry install` would take from upstream, so
the stored entry installs the same files as before:

- A skill's folder.
- An agent's files. When `source.path` names one file, Pantry copies it
  as `agent.md` or `agent.toml`.
- A hook's folder, without the parts [Installs](installs.md#what-pantry-copies)
  lists as left out, such as `skills/` and `bin/`.
- The license, as `LICENSE`: the nearest license file in the upstream
  folder or the folders above it.

Pantry adds the `path` line right after the entry's `type` line, with
the same indentation. The rest of `catalog.yaml` stays byte for byte,
comments included. Pantry then reads the file again and checks that the
entry is stored. When it isn't, Pantry puts the old file back and
deletes the copy.

Pantry doesn't commit anything to git.

### Output

On success, one line on standard output:

```
stored ENTRY in components/ENTRY, from REPO PATH at COMMIT
```

`COMMIT` is the first 7 characters of `source.commit`.

When the entry is written in a form Pantry can't add a line to safely,
such as `{name: unslop, ...}` on one line, Pantry keeps the copy, leaves
`catalog.yaml` alone, and prints on standard error:

```
error: copied ENTRY to components/ENTRY, but couldn't add its path to catalog.yaml; add this line to the entry: path: components/ENTRY
```

When a check fails, Pantry changes nothing and prints one line on
standard error:

- The problems of `pantry validate`, after `error: DIR/catalog.yaml has problems:`.
- `error: no entry ENTRY in DIR/catalog.yaml`
- `error: ENTRY is already stored, in PATH`
- `error: ENTRY is planned, so there's nothing to copy from`
- `error: components/ENTRY already exists`
- The errors of `pantry install` for a symlink, a missing license, a
  failed copy, a single file whose type doesn't match `works_with`, or
  `git`.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The entry is stored. |
| 1 | A check failed, or Pantry couldn't add the `path` line. |

## `pantry drift`

```
pantry drift [ENTRY] [--dir DIR]
```

Shows how the stored copies of the catalog in `DIR` differ from upstream
at their `source.commit`: the catalog's local changes.

| Argument or option | Default | Meaning |
|---|---|---|
| `ENTRY` | every stored entry with a `source.commit` | The entry to compare. |
| `--dir DIR` | `.` | The catalog directory, which holds `catalog.yaml`. |

Pantry first runs the checks of `pantry validate`. It fetches upstream
with `git`, unless the commit is already in its cache. It compares the
copy with the files `pantry store` would copy from upstream, so parts
Pantry leaves out don't show as differences. It writes nothing in `DIR`.

### Output

With `ENTRY`, Pantry prints a diff on standard output, in the form of
`git diff`. Upstream's files are the old side, the copy the new side:

```
--- a/SKILL.md (https://github.com/cursor/plugins pstack/skills/unslop at bc697d0)
+++ b/components/unslop/SKILL.md
@@ -1,6 +1,6 @@
 ---
 name: unslop
-description: Cut AI tells from any writing.
+description: Cut AI tells from release notes and docs.
 disable-model-invocation: true
 ---
 
```

A file only in upstream has `+++ /dev/null`, and a file only in the copy
has `--- /dev/null`.

With no differences, one line:

```
ENTRY has no local changes
```

Without `ENTRY`, one line per stored entry, sorted by name:

```
restate: 1 file changed
sharpen: no local changes
unslop: 1 file changed
```

A stored entry without `source.commit` has nothing to compare with, and
Pantry skips it.

When a check fails, Pantry prints one line on standard error:

- The problems of `pantry validate`, after `error: DIR/catalog.yaml has problems:`.
- `error: no entry ENTRY in DIR/catalog.yaml`
- `error: ENTRY isn't stored, so there's nothing to compare`
- `error: ENTRY has no source.commit to compare with`
- The `git` errors of `pantry install`.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Pantry compared the entries, whether or not they differ. |
| 1 | A check failed, or Pantry couldn't fetch an upstream. |

## `pantry watch`

```
pantry watch [ENTRY] [--dir DIR]
```

Shows which entries of the catalog in `DIR` have upstream changes since
their `source.commit`.

| Argument or option | Default | Meaning |
|---|---|---|
| `ENTRY` | every entry with a `source.commit` | The entry to check. |
| `--dir DIR` | `.` | The catalog directory, which holds `catalog.yaml`. |

Pantry first runs the checks of `pantry validate`. For each upstream
repository, it fetches the latest commit of the default branch with
`git`. It counts the commits since `source.commit` that change
`source.path`. Commits that change only other parts of the repository
don't count. Stored and referenced entries are checked the same way. It
writes nothing in `DIR`.

### Output

One line per entry with new commits, sorted by name, on standard
output:

```
ENTRY: N new commits change PATH (OLD to NEW)
```

`OLD` is the first 7 characters of `source.commit`, and `NEW` of the
latest commit that changes `PATH`. When no entry has new commits:

```
no upstream changes
```

With `ENTRY` and no new commits:

```
ENTRY: no upstream changes
```

When a check fails, Pantry prints one line on standard error:

- The problems of `pantry validate`, after `error: DIR/catalog.yaml has problems:`.
- `error: no entry ENTRY in DIR/catalog.yaml`
- `error: ENTRY has no source.commit to compare with`
- `error: ENTRY: source.commit isn't on REPO's default branch`
- The `git` errors of `pantry install`.

When Pantry can't fetch one upstream, it prints the error, checks the
other entries, and exits with 1.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Pantry checked every entry, whether or not upstream changed. |
| 1 | A check failed, or Pantry couldn't fetch an upstream. |

## `pantry site`

```
pantry site [DIR] [--out OUT] [--repo-url URL] [--ref REF]
```

Builds one HTML page that lists the entries of the catalog in `DIR`, for
a catalog's maintainers to publish. The page leaves out hidden and
`retired` entries.

| Argument or option | Default | Meaning |
|---|---|---|
| `DIR` | `.` | The catalog directory, which holds `catalog.yaml`. |
| `--out OUT` | `_site` | The folder to write `index.html` into. |
| `--repo-url URL` | none | The catalog's git URL, such as `https://github.com/gxmas/pantry-catalog`. |
| `--ref REF` | `main` | The branch or tag that links to the catalog's files point at. |

Pantry first runs the checks of `pantry validate`. When the catalog has
problems, Pantry prints them the same way, writes nothing, and exits
with 1.

Otherwise Pantry writes `OUT/index.html`, creating `OUT` when it's
missing, and prints `wrote OUT/index.html` on standard output. It writes
the file through a temporary file beside it, and leaves the other files
in `OUT` alone. It doesn't use the network.

### The page

The page shows, in this order:

1. The catalog's name and its number of entries, not counting hidden
   and `retired` ones. The name is the catalog's `name`, or the name of
   `DIR` when the catalog sets none.
2. With `--repo-url`, the command to follow the catalog:
   `pantry catalog add URL`.
3. Filters by type, tool, category, and status, and a text search. Each
   filter offers only the values of the entries on the page. The filters
   need JavaScript. Without it, Pantry hides them, and the page lists
   every entry it shows.
4. One section per category that has entries, in the order of
   `categories`, with the category's meaning. Inside it, the entries,
   sorted by name.

Each entry shows:

- its name, which is also the anchor `#ENTRY`, so `index.html#tldr`
  links to it
- its type, status (`experimental`, `ready`, `needs-work`, `broken`,
  `deprecated`, or `planned`), tools, and invocation. The status stamp
  uses the colors of `pantry list`.
- its `description`, `use_when`, `tags`, and `caveats`
- `requires`, each a link to that entry's anchor. A hidden or `retired`
  entry has no anchor, so its name appears without a link.
- `includes`, as `TYPE NAME`
- where it comes from:
  - stored, with `--repo-url`: a link to `URL/tree/REF/PATH`
  - stored, without `--repo-url`: `PATH in this catalog`
  - with a `source`: a link to `REPO/tree/COMMIT/PATH`, shown as
    `REPO PATH at COMMIT`, with the first 7 characters of the commit.
    Without a commit, or when `REPO` isn't an `https` or `http` URL, the
    text appears without a link.
- `source.license`, `source.name`, and `source.note`, when set
- the command to install it, `pantry install CATALOG/ENTRY`, except for a
  planned entry, which shows `planned: not installable yet` instead

Links to files use GitHub's form, `/tree/REF/PATH`.

The page is one self-contained file: its CSS and JavaScript are inside
it, and it loads nothing from the network. Pantry escapes every value
from the catalog. The same catalog and options always give the same
file, byte for byte. The footer names the Pantry version that built it.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The page was written. |
| 1 | The catalog has problems, or the page couldn't be written. |

## `pantry self update`

```
pantry self update [--check] [--version X.Y.Z]
```

Replaces the running `pantry` with the latest complete release, or with
the version given. It works on a copy that [`install.sh`](install-script.md)
put in place, or that you unpacked from a release yourself.

| Option | Meaning |
|---|---|
| `--check` | Say whether a newer complete release exists, and change nothing. |
| `--version X.Y.Z` | Install this version, older or newer than this one, instead of the latest. A leading `v` is allowed. |

`--check` and `--version` can't be given together.

A release is complete once its `release.json` file is published, after
its files for every system are signed. Pantry reads the latest one from
`https://github.com/gxmas/pantry/releases/latest/download/release.json`.

Pantry doesn't replace a copy that a package manager or a build owns,
and downloads nothing for it, even with `--check`:

- A copy installed with Homebrew, whose path goes through a `Cellar`
  folder:
  `error: pantry was installed with Homebrew. Update it with: brew upgrade gxmas/pantry/pantry`
- A copy built from source, in a `dist-newstyle` folder or a cabal store:
  `error: this pantry was built from source. Update it by pulling the new version and rebuilding it`

To replace the binary, Pantry:

1. Creates a temporary folder named `.pantry-update…` in the binary's
   folder, so the last step is a rename on one file system. When the
   folder isn't writable, Pantry stops here.
2. Downloads the release file for this system, its `.sha256`, and its
   `.minisig` into that folder with `curl`, or `wget` when `curl` is
   missing.
3. Checks the file's SHA-256, and its [minisign](https://jedisct1.github.io/minisign/)
   signature against the public keys built into Pantry. The signature's
   trusted comment must name this exact file and version.
4. Unpacks the file, runs the new `pantry --version`, and checks that it
   prints the expected version.
5. Renames the new binary over the old one, executable.

When any step fails, the old binary stays as it was, and Pantry removes
the temporary folder.

Pantry follows links to find the binary, so for a link such as
`~/.local/bin/pantry`, it replaces the file the link points to.

### Output

On standard output, one line:

| Line | When |
|---|---|
| `updated pantry 0.9.0 to 0.9.1` | Pantry replaced the binary. |
| `pantry 0.9.1 is available (you have 0.9.0)` | With `--check`, a newer complete release exists. |
| `pantry 0.9.0 is the latest version` | No complete release is newer than this copy. Without `--version`, Pantry never installs an older release. |
| `pantry 0.9.0 is already installed` | `--version` names this copy's version. |

On an error, one line on standard error, among them:

| Message | When |
|---|---|
| `error: pantry VERSION is older than 0.9.0, the first release Pantry can check. Install it with install.sh and PANTRY_VERSION=VERSION; see …` | `--version` names a release from before releases were signed. [Install script](install-script.md) shows how to set `PANTRY_VERSION`. |
| `error: no pantry release is complete yet; try again later` | `release.json` is missing. |
| `error: the pantry VERSION release has no file for PLATFORM (URL); the release may not be complete yet, so try again later` | The release file, its `.sha256`, or its `.minisig` is missing, such as for macOS files still building, or a version with no release. |
| `error: can't write to DIR, the folder of pantry` | Pantry can't create files beside the binary. |
| `error: the SHA-256 of FILE doesn't match FILE.sha256 (…)` | The file is damaged, or isn't the one the release published. |
| `error: the signature of FILE was refused: REASON` | The signature is missing a part, is by a key Pantry doesn't know, doesn't match the file, or names another file or version. |
| `error: the downloaded pantry should print VERSION for --version, but …` | The new binary didn't run or printed another version. |
| `error: pantry needs curl or wget to download releases` | Neither is installed. |
| `error: no pantry binary for OS on ARCH. …` and `error: pantry needs macOS 15 or later; …` | Pantry publishes no binary for this system, as for [`install.sh`](install-script.md#errors). |

### Environment variables

| Variable | Default | Effect |
|---|---|---|
| `PANTRY_RELEASES_URL` | `https://github.com/gxmas/pantry/releases` | Where releases are, for a mirror or for testing. Pantry reads `PANTRY_RELEASES_URL/latest/download/release.json` and downloads `PANTRY_RELEASES_URL/download/vVERSION/FILE`. Only `https` and `file://` URLs work. Signatures are still checked against the keys built into Pantry. |

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Pantry replaced the binary, `--check` answered, or nothing needed replacing. |
| 1 | An error above. The binary is as it was. |

## Catalogs that `list` and `show` skip

`pantry list` and `pantry show` read every catalog in the
[subscriptions file](subscriptions.md). Neither uses the network:

- For a catalog with a `url`, Pantry reads the cache folder at the commit
  recorded in the state file.
- For a catalog with a `path`, Pantry reads the directory as it is now,
  after the same checks as `pantry validate`.

Pantry skips a catalog it can't read, prints why on standard error, and
reads the rest:

| Message | Meaning | Exit code |
|---|---|---|
| `note: NAME isn't fetched yet; run pantry catalog update` | No commit is recorded for the catalog, or its `url` or `ref` changed since the fetch. | 0 |
| `note: NAME's fetched copy is missing; run pantry catalog update` | A commit is recorded, but the cache folder is missing or isn't at that commit. | 0 |
| `error: NAME has problems:` | A `path` catalog fails the checks. The problems follow, one per line, in the same form as `pantry validate`. | 1 |

When the subscriptions file has problems, Pantry prints them and exits
with 1.

## Update notice

After a command, Pantry prints one line on standard error when a newer
release exists:

```
notice: pantry 0.9.1 is available (you have 0.9.0). Update with: pantry self update
```

A copy installed with Homebrew says `Update with: brew upgrade gxmas/pantry/pantry`
instead. A copy built from source prints nothing.

Pantry prints the notice only when all of these hold:

- standard error goes to a terminal;
- `CI` isn't set;
- `PANTRY_NO_UPDATE_NOTIFIER` is unset or empty. Set it to `1` to turn
  the notice off;
- the latest complete release is newer than this copy.

`pantry self update`, `--version`, and `--help` never print it.

Pantry checks for a new release at most once a day. It keeps the time of
the last check and the version it found in
`$XDG_CACHE_HOME/pantry/update-check.json`; within 24 hours of that check
it uses the cached version and contacts nothing. Otherwise it checks
while the command runs, with a 5 second limit, and waits at most 1
second more after the command ends. A check that hasn't finished by
then, or that fails, prints nothing and leaves the cache as it was.

The notice never changes a command's own output or exit code.

## Files

| Path | Holds | Read by | Changed by |
|---|---|---|---|
| `DIR/catalog.yaml` | a catalog | `validate`, `store`, `drift`, `watch`, and `site` | `store` adds a `path` line. |
| `DIR/components/ENTRY/` | a stored entry's files | `validate`, `drift`, and `site` | `store` creates it. |
| `OUT/index.html` | a catalog's browse page | nothing | `site` |
| `$XDG_CONFIG_HOME/pantry/catalogs.yaml` | the [subscriptions file](subscriptions.md#the-subscriptions-file) | every command except `validate`, `store`, `drift`, `watch`, and `site` | `catalog add`, `catalog remove`, and `sync`. Every command that reads it creates it when it's missing, except that `sync` waits until you confirm. |
| `$XDG_CONFIG_HOME/pantry/manifest.yaml` | your [manifest](installs.md#the-manifest), when you have one | `install`, `uninstall`, and `sync` | you, and `install` and `uninstall` without `--no-manifest`. `manifest init` writes a new one. |
| `$XDG_STATE_HOME/pantry/catalogs.yaml` | the [state file](subscriptions.md#the-state-file) | `catalog list`, `list`, `show`, and `sync` | `catalog add`, `catalog remove`, `catalog update`, and `sync` |
| `$XDG_CACHE_HOME/pantry/catalogs/NAME/` | a git clone of each catalog with a `url` | `list`, `show`, `install`, and `sync` | `catalog add`, `catalog update`, and `sync` write it. `catalog remove` deletes it. |
| `$XDG_STATE_HOME/pantry/installed.yaml` and `installed-cli.yaml` | the [install record](installs.md#the-install-record) | `install`, `uninstall`, and `sync` | `install`, `uninstall`, and `sync` |
| `$XDG_STATE_HOME/pantry/manifest-installs.yaml` | [which installs came from the manifest](installs.md#installs-from-the-manifest) | `install`, `uninstall`, `manifest init`, and `sync` | `install` and `uninstall`, when you have a manifest, `manifest init`, and `sync` |
| `$XDG_CACHE_HOME/pantry/sources/` | upstream repositories and folders fetched for entries with a `source` | `install`, `sync`, `store`, `drift`, and `watch` | `install`, `sync`, `store`, `drift`, and `watch` |
| `$XDG_CACHE_HOME/pantry/update-check.json` | the time of the last [update check](#update-notice) and the version it found | every command except `self update` | every command except `self update`, at most once a day |
| Each tool's skills, agents, and hooks folders | installed skills, agents, and hooks, as [Installs](installs.md#where-skills-go) describes | `install`, `upgrade`, `sync`, and `uninstall` | `install`, `upgrade`, `sync`, and `uninstall` |
| `$XDG_DATA_HOME/pantry/cli/ENTRY/` and `$PANTRY_BIN_DIR/ENTRY` | an installed CLI and its command, as [Installs](installs.md#where-skills-go) describes | `install`, `status`, `upgrade`, `sync`, and `uninstall` | `install`, `upgrade`, `sync`, and `uninstall` |
| `$CODEX_HOME/hooks.json` | Codex's hooks, yours and Pantry's | `install`, `status`, `upgrade`, `sync`, and `uninstall` | `install`, `upgrade`, `sync`, and `uninstall` add or remove Pantry's groups. |
| `$CODEX_HOME/hooks.json.pantry-backup` | `hooks.json` as it was before Pantry's last change | nothing | `install`, `upgrade`, `sync`, and `uninstall` |

When `XDG_CONFIG_HOME`, `XDG_STATE_HOME`, `XDG_CACHE_HOME`, or
`XDG_DATA_HOME` isn't set, Pantry uses `~/.config`, `~/.local/state`,
`~/.cache`, or `~/.local/share`. When `PANTRY_BIN_DIR` isn't set, it
uses `~/.local/bin`.
