# Installs

`pantry install` copies a skill into the folder each tool reads, and
records what it copied. `pantry uninstall` removes only what it recorded.
[The command-line reference](cli.md#pantry-install) gives the options and
output. [Design](design.md#where-installs-go) explains the choices.

Pantry installs skills only. Other types come later.

## Where skills go

Pantry installs user-wide, into one folder per tool:

| Tool | Skills folder | Pantry installs there when |
|---|---|---|
| `claude-code` | `$CLAUDE_CONFIG_DIR/skills/`, or `~/.claude/skills/` when `CLAUDE_CONFIG_DIR` isn't set | `$CLAUDE_CONFIG_DIR` or `~/.claude` exists |
| `codex` | `~/.agents/skills/` | `$CODEX_HOME` or `~/.codex` exists |

Each skill goes in `SKILLS_FOLDER/ENTRY/`, named after the entry. Pantry
creates the skills folder when it's missing.

Some cases have their own rules:

- When `CLAUDE_CONFIG_DIR` isn't set, `~/.claude` doesn't exist, and
  `$XDG_CONFIG_HOME/claude` does, Pantry warns and skips `claude-code`.
  Claude Code doesn't read `$XDG_CONFIG_HOME` on its own. To use that
  folder, set `CLAUDE_CONFIG_DIR` to it.
- Pantry never installs into `$CODEX_HOME/skills/`. Codex still reads
  that folder, but its documentation calls it deprecated.
- Pantry can't install into `cursor` yet.

## Which tools

By default, Pantry installs into each tool that is in the entry's
`works_with` and that Pantry finds, as the table above describes.
`--tool TOOL` installs into that tool only. The tool must be in the
entry's `works_with`.

## What Pantry copies

For a stored entry, Pantry copies the folder that `path` names, from the
catalog at its recorded commit, or from a `path` catalog's directory.

For a referenced entry, Pantry fetches `source.path` from `source.repo`
at `source.commit`, and copies that folder. When `source.path` is `.`,
Pantry fetches and copies the whole repository, without its `.git`
folder. Otherwise Pantry fetches only that folder and the license files
above it. Pantry keeps what it fetched in
`$XDG_CACHE_HOME/pantry/sources/` for the next install.

The installed folder always holds a license file:

- When the copied folder holds a license file, Pantry copies nothing
  else.
- Otherwise, Pantry copies the nearest license file from the folders
  above it, up to the repository's root, as `LICENSE`.
- When there is none, Pantry doesn't install the entry.

A license file is a file named `LICENSE`, `LICENSE.md`, `LICENSE.txt`,
`COPYING`, `COPYING.md`, or `COPYING.txt`.

## Checks before Pantry installs

Pantry installs nothing, and reports why, when any of these is true:

- The entry is planned, or its `type` isn't `skill`.
- No tool is left to install into.
- The folder has no `SKILL.md`.
- The folder contains a symlink, or `source.path` goes through one.
  Pantry never copies what a link points to.
- `SKILL.md` sets a `name` other than the entry's name. Both tools use
  that `name` as the command you type.
- The entry `requires` a skill from its catalog that isn't installed
  for the same tool, and isn't named in the same command. Pantry lists
  the missing entries. Required entries that are planned, or that aren't
  skills, don't count, because Pantry can't install them yet.
- The target folder exists and Pantry didn't install it. `--force`
  replaces the folder.
- The target folder holds an install of the same entry name from
  another catalog. `--force` replaces the folder.
- The target folder is an earlier install of this entry, and its files
  changed since Pantry installed them. `--force` replaces the folder.

For an entry with status `needs-work`, Pantry prints its `caveats` and
installs it.

When you name the same entry twice, such as `restate` and
`official/restate`, Pantry installs it once. When you name two entries
with the same name from different catalogs, Pantry installs neither,
because both would go in the same folder.

Pantry copies each entry into a new folder beside its target first. When
any copy fails, Pantry deletes those folders and installs nothing. Then
Pantry moves each folder into place, and records each install as soon as
its folder is in place.

## Uninstalling

`pantry uninstall NAME` looks up `NAME` in the install record, not in
your catalogs, so it works after you remove the catalog.

Pantry deletes the installed folder only when its files match the
record: no file changed, added, or deleted. Files inside a `.git` folder
count, so Pantry won't delete a repository you created there. A symlink
counts as a file, and Pantry compares where it points. Otherwise Pantry deletes
nothing and lists the differences. `--force` deletes the folder anyway.

## The install record

`$XDG_STATE_HOME/pantry/installed.yaml`, or
`~/.local/state/pantry/installed.yaml` when the variable isn't set.
Pantry writes the whole file each time. Don't edit it.

```yaml
format: 1
installs:
  - entry: restate
    catalog: official
    catalog_commit: cec90769d138b1fedc12e12530c281c6477fe295
    tool: claude-code
    folder: /home/you/.claude/skills/restate
    files:
      LICENSE: 3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f8091a2b3c4d5e6f708192a
      SKILL.md: 9f8e7d6c5b4a39281706f5e4d3c2b1a09f8e7d6c5b4a39281706f5e4d3c2b1a0
```

- Each install is one entry in one tool's folder.
- `catalog_commit` is the catalog's recorded commit at install time. A
  `path` catalog has none.
- `files` maps each file's path inside `folder` to its SHA-256 hash.
- A folder holds one install. Installing into a folder replaces any
  earlier install of that folder in the record.

A missing file means nothing is installed.
