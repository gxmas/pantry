# Installs

`pantry install` copies a skill, an agent, or a hook into the folder
each tool reads, or puts a CLI on your PATH, and records what it copied. `pantry status` compares each install with its
catalog, `pantry upgrade` installs newer versions, and `pantry uninstall`
removes only what Pantry recorded. `pantry sync` installs and upgrades
the entries your [manifest](#the-manifest) lists, and uninstalls the ones
you took out of it.
[The command-line reference](cli.md#pantry-install) gives the options and
output. [Design](design.md#where-installs-go) explains the choices.

Pantry installs skills, agents, hooks, and CLIs. Scripts and libraries
come later.

<a id="where-skills-go"></a>

## Where installs go

Pantry installs user-wide, into one folder per tool and type:

| Tool | Skills folder | Agents folder | Hooks folder | Pantry installs there when |
|---|---|---|---|---|
| `claude-code` | `$CLAUDE_CONFIG_DIR/skills/`, or `~/.claude/skills/` when `CLAUDE_CONFIG_DIR` isn't set | `$CLAUDE_CONFIG_DIR/agents/`, or `~/.claude/agents/` | the skills folder | `$CLAUDE_CONFIG_DIR` or `~/.claude` exists |
| `codex` | `~/.agents/skills/` | `$CODEX_HOME/agents/`, or `~/.codex/agents/` when `CODEX_HOME` isn't set | `$CODEX_HOME/pantry/hooks/`, or `~/.codex/pantry/hooks/` | `$CODEX_HOME` or `~/.codex` exists |

Each install goes in its own folder, `FOLDER/ENTRY/`, named after the
entry. Pantry creates the skills, agents, or hooks folder when it's
missing. Both tools also read agents from subfolders of their agents
folder, so each agent can have a folder of its own.

A hook also needs each tool to find it:

- **Claude Code** loads a folder in its skills folder that holds
  `.claude-plugin/plugin.json` as a plugin, named `ENTRY@skills-dir`, and
  runs the hooks in its `hooks/hooks.json`. Pantry writes that
  `plugin.json`, and never edits `settings.json`.
- **Codex** reads hooks from `$CODEX_HOME/hooks.json`, a file that also
  holds your own hooks. Pantry adds the hook's groups at the end of that
  file, and records which groups it added. The groups run the scripts in
  the hook's folder.

A CLI isn't read by either tool, so it installs once, not once per
tool:

| Part | Where | Default |
|---|---|---|
| The entry's folder | `$XDG_DATA_HOME/pantry/cli/ENTRY/` | `~/.local/share/pantry/cli/ENTRY/` |
| The command you run | `$PANTRY_BIN_DIR/ENTRY` | `~/.local/bin/ENTRY` |

The command is a small launcher that Pantry writes. It runs the
program in the entry's folder with the same arguments:

```sh
#!/bin/sh
exec '/home/you/.local/share/pantry/cli/standup/bin/standup' "$@"
```

So the program sees its real path in `$0` and finds the files beside
it. When the command's folder isn't on your `PATH`, Pantry says so after
installing. It never edits your shell's files.

Some cases have their own rules:

- When `CLAUDE_CONFIG_DIR` isn't set, `~/.claude` doesn't exist, and
  `$XDG_CONFIG_HOME/claude` does, Pantry warns and skips `claude-code`.
  Claude Code doesn't read `$XDG_CONFIG_HOME` on its own. To use that
  folder, set `CLAUDE_CONFIG_DIR` to it.
- Pantry never installs into `$CODEX_HOME/skills/`. Codex still reads
  that folder, but its documentation calls it deprecated.
- Pantry can't install into `cursor` yet.
- An organization's managed settings can stop Claude Code from loading
  plugins from the skills folder, through `strictPluginOnlyCustomization`
  or `strictKnownMarketplaces`. Claude Code then skips the hook without
  an error. When `/status` in Claude Code lists `Enterprise managed
  settings`, ask your administrator.

## Which tools

By default, Pantry installs into each tool that is in the entry's
`works_with` and that Pantry finds, as the table above describes.
`--tool TOOL` installs into that tool only. The tool must be in the
entry's `works_with`.

A CLI doesn't install into a tool, so `--tool` doesn't apply to it, and
Pantry installs it whether or not it finds the tools in its
`works_with`.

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

An agent's folder holds only two files: the tool's agent file and
`LICENSE`.

- Claude Code's folder gets `agent.md`, and Codex's gets `agent.toml`.
  Pantry copies nothing else from the entry's folder.
- When a referenced agent's `source.path` names one file, such as
  `agents/review-bot.md`, Pantry fetches that file and installs it as
  `agent.md` or `agent.toml`. Only the file's name changes.
- Pantry copies the license file as `LICENSE`, found the same way as for
  a skill: in the folder that holds the agent file, or in the nearest
  folder above it.

A hook's folder holds the entry's folder without the parts that Claude
Code would load as something other than a hook, listed in
[Hook files](catalog-format.md#hook-files). Pantry adds one file to
Claude Code's folder, `.claude-plugin/plugin.json`, holding
`{"name": "ENTRY"}`. Codex's folder gets the same files without
`plugin.json`.

A CLI's folder holds the entry's folder, as for a skill. Pantry makes
`bin/ENTRY` and the command executable, and keeps the executable bit of
the other files as the catalog has it.

For Codex, Pantry adds each group of `hooks/hooks.json` to
`$CODEX_HOME/hooks.json`, under the same event, after the groups already
there. Each command starts with `export CLAUDE_PLUGIN_ROOT='FOLDER'; `,
where `FOLDER` is the hook's folder, followed by the command as written:

```json
{"command":"export CLAUDE_PLUGIN_ROOT='/home/you/.codex/pantry/hooks/guard-rm'; \"${CLAUDE_PLUGIN_ROOT}\"/scripts/guard.sh","type":"command"}
```

Before each change to `$CODEX_HOME/hooks.json`, Pantry copies it to
`$CODEX_HOME/hooks.json.pantry-backup`, replacing the copy from the last
change. Then it writes the new file beside it and moves it into place,
so the file is never half written. Pantry writes the file in its own
layout, so the indentation and the order of fields can change. Codex's
approvals don't depend on either.

Codex runs a hook only after you approve it. When you next start Codex,
it lists the new hooks under "Hooks need review". Choose to trust them
there, or later with `/hooks`. Codex asks again whenever a hook's
command, matcher, or event changes, which includes each upgrade.

## Checks before Pantry installs

Pantry installs nothing, and reports why, when any of these is true:

- The entry is planned, or its `type` is `script` or `library`.
- The entry's status is `retired`. `--force` doesn't change this.
- The entry's status is `broken`, and `--force` isn't given. With
  `--force`, Pantry installs it, and still runs every other check.
- No tool is left to install into. This doesn't apply to a CLI.
- `--tool` is given for a CLI.
- A skill's folder has no `SKILL.md`.
- An agent has no file for a tool Pantry installs it into: `agent.md`
  for Claude Code, or `agent.toml` for Codex.
- An agent file isn't one its tool loads, as
  [Agent files](catalog-format.md#agent-files) describes. Both tools
  skip such a file without saying so.
- An agent file sets a `name` other than the entry's `source.name`, when
  the entry sets one, or the entry's name otherwise.
- A CLI has no `bin/ENTRY`, or it isn't executable.
- A hook has no `hooks/hooks.json`, or it fails a check in
  [Hook files](catalog-format.md#hook-files) for a tool Pantry installs
  it into.
- `$CODEX_HOME/hooks.json` exists and isn't a hooks file Codex reads,
  when Pantry installs a hook into Codex. Pantry doesn't change a file it
  can't read.
- The folder contains a symlink, or `source.path` goes through one.
  Pantry never copies what a link points to.
- `SKILL.md` sets a `name` other than the entry's name. Both tools use
  that `name` as the command you type.
- The entry `requires` an entry from its catalog that isn't installed
  for the same tool, and isn't named in the same command. Pantry lists
  the missing entries. For a CLI, an entry installed for any tool
  counts. A required CLI counts when it's installed. Required entries
  that are planned, scripts, or libraries don't count, because Pantry
  can't install them yet.
- The target folder exists and Pantry didn't install it. `--force`
  replaces the folder.
- The target folder holds an install of the same entry name from
  another catalog. `--force` replaces the folder.
- For a CLI, the same three rules apply to the command: it exists and
  Pantry didn't write it, it belongs to an install from another
  catalog, or it changed since Pantry wrote it. `--force` replaces it.
- The target folder is an earlier install of this entry, and its files
  changed since Pantry installed them. `--force` replaces the folder.

For an entry with status `needs-work`, Pantry prints its `caveats` and
installs it. For an entry with status `experimental` or `deprecated`,
Pantry prints a warning, prints its `caveats` when it has some, and
installs it. The warning for a deprecated entry names its `replaced_by`.

`--force` has two meanings, and they apply together: it replaces a
target folder as the checks above describe, and it installs a `broken`
entry. Installing a broken entry with `--force` also replaces its
folder when that is needed.

These rules apply to every entry named in the command, including one
named because another entry `requires` it. Pantry doesn't install a
required entry you didn't name.

When you name the same entry twice, such as `tldr` and
`staples/tldr`, Pantry installs it once. When you name two entries
with the same name from different catalogs, Pantry installs neither,
because both would go in the same folder.

Pantry copies each entry into a new folder beside its target first. When
any copy fails, Pantry deletes those folders and installs nothing. Then
Pantry moves each folder into place, and records each install as soon as
its folder is in place.

## Checking for updates

`pantry status` gives each install a state. It reads the install record,
your catalogs at their recorded commits, and Pantry's caches. It doesn't
fetch anything.

Pantry first looks for the entry:

- When you no longer follow the catalog, the state is `catalog removed`.
- When the catalog can't be read, the state is `catalog not fetched` or
  `catalog has problems`, as for
  [`pantry list`](cli.md#catalogs-that-list-and-show-skip).
- When the catalog has no entry with that name, the state is
  `entry removed`.
- When the entry is planned, has a different `type` than the install,
  or no longer lists the install's tool in `works_with`, the state says
  so.

Otherwise Pantry decides whether the catalog has a newer version:

- **Stored entry.** Pantry lists the files `pantry install` would copy
  into the install's folder now, with their SHA-256 hashes, and compares them with the record. Any
  difference is an update. A catalog commit that doesn't touch the
  entry's folder isn't one.
- **Referenced entry.** Pantry compares the entry's `source.commit` with
  the install's `source_commit`. A different commit is an update.
- **Referenced entry installed before Pantry recorded `source_commit`.**
  Pantry compares file hashes, as for a stored entry, using the upstream
  copy at the entry's `source.commit` in `$XDG_CACHE_HOME/pantry/sources/`.
  When that copy isn't there, the state is `unknown`. That happens after
  the catalog moves to an upstream commit Pantry hasn't fetched, because
  `pantry catalog update` fetches only the catalog.

Separately, Pantry compares the folder with the record, the same way
`pantry uninstall` does. Any changed, added, or deleted file makes the
install `changed`. For a Codex hook, so does a recorded group that is no
longer in `$CODEX_HOME/hooks.json` exactly as Pantry wrote it. For a
CLI, so does a command that changed or is gone, and a `bin/ENTRY` that
lost its executable bit.

## Upgrading

`pantry upgrade` installs the catalog's current version of an entry over
an install that has an update. It follows the rules of `pantry install`,
with these differences:

- Pantry finds the entry from the install record, and installs into the
  tools the record lists for it, not every tool it finds. Use
  `pantry install` to add a tool.
- When the entry no longer lists a tool in `works_with`, Pantry leaves
  that tool's folder as it is and prints a note. When you name an entry
  that lists none of the tools it's installed for, Pantry reports an
  error, because nothing can be upgraded.
- The folder must be an install of the same entry from the same catalog.
  When its files changed, `--force` replaces it.
- Pantry runs every check of `pantry install` on the new version, so a
  new version that adds a `requires`, or loses its `SKILL.md`, isn't
  installed.

With no `NAME`, Pantry upgrades every install whose state is
`update available` or `unknown`. It skips installs whose files changed,
and installs whose catalog or entry can't be installed, with a note for
each. A named entry with one of those problems is an error, and Pantry
upgrades nothing.

For a Codex hook, Pantry removes the old groups from
`$CODEX_HOME/hooks.json` and adds the new ones at the end.

For a CLI, Pantry writes the new command beside the old one and renames
it into place, so it's never half written. A program that is running
during the upgrade keeps the files it already opened.

Pantry upgrades the way it installs: it copies every new version beside
its folder first, and installs nothing when a copy fails. Then it moves
each folder into place and updates the record.

## Uninstalling

`pantry uninstall NAME` looks up `NAME` in the install record, not in
your catalogs, so it works after you remove the catalog.

Pantry deletes the installed folder only when its files match the
record: no file changed, added, or deleted. Files inside a `.git` folder
count, so Pantry won't delete a repository you created there. A symlink
counts as a file, and Pantry compares where it points. Otherwise Pantry deletes
nothing and lists the differences. `--force` deletes the folder anyway.

For a CLI, Pantry also deletes the command, by the same rule: only when
it is as Pantry wrote it, unless you add `--force`.

For a Codex hook, Pantry also removes the recorded groups from
`$CODEX_HOME/hooks.json`. When a recorded group isn't there exactly as
Pantry wrote it, Pantry deletes nothing and says so. With `--force`,
Pantry removes every group with a command that starts with the hook's
`export CLAUDE_PLUGIN_ROOT=` prefix.

Codex records each approval by the hook's place in `hooks.json`, such
as the third `PreToolUse` group. Removing a group moves each later group
of the same event up one place, and Codex asks you to approve those
again. Pantry prints a note naming how many groups moved for each
event.

## The manifest

The manifest lists the entries you want on this machine, and
[`pantry sync`](cli.md#pantry-sync) installs them. It's at
`$XDG_CONFIG_HOME/pantry/manifest.yaml`, or
`~/.config/pantry/manifest.yaml` when the variable isn't set. You can
write it, or have [`pantry manifest init`](cli.md#pantry-manifest-init)
write it. [`pantry install`](cli.md#install-and-the-manifest) and
[`pantry uninstall`](cli.md#uninstall-and-the-manifest) keep it up to
date. Pantry works without one.

```yaml
format: 1
catalogs:
  staples: https://github.com/gxmas/pantry-catalog
  team: {url: https://git.example.com/team/catalog, ref: main}
components:
  - staples/tldr
  - team/standup
  - name: team/code-reviewer
    tools: [claude-code]
```

- `format`: required. Must be `1`.
- `catalogs`: required. Maps a short name to a catalog's location: a git
  URL, a block with `url` and an optional `ref`, or a block with `path`,
  a directory that is absolute or starts with `~/`. The short names mean
  something only in this file. Pantry finds the catalog you follow by its
  location, whatever you named it.
- `components`: required. Each item is `CATALOG/ENTRY`, or a block with
  `name` and an optional `tools`. Without `tools`, the entry goes into
  every tool in its `works_with` that Pantry finds. An entry listed twice
  installs once. Two entries with the same name from different catalogs
  are an error, because both would go in the same folder.
- Unknown fields are errors.

When a catalog in the manifest has no `ref`, `sync` accepts the one you
follow. When it has a `ref` and you follow another, `sync` reports it and
leaves that catalog's entries as they are.

## Installs from the manifest

`$XDG_STATE_HOME/pantry/manifest-installs.yaml`, or
`~/.local/state/pantry/manifest-installs.yaml` when the variable isn't
set, records which installs came from the manifest. `pantry sync` adds
each install it makes, and each one it adopts. When an entry leaves the
manifest, `sync` uninstalls only installs recorded here, and removes
their records. `pantry manifest init`
adds each install it lists. When you have a manifest, `pantry install`
adds the installs it lists there, and `pantry uninstall` removes the
records of what it uninstalls. Don't edit it.

```yaml
format: 1
installs:
  - folder: "/home/you/.agents/skills/plain"
    catalog: "staples"
    entry: "plain"
```

- `folder` is the install's `folder` in
  [the install record](#the-install-record).
- `catalog` is your name for the catalog, not the manifest's.
- It's a file of its own because Pantry 0.7.0 and earlier can't read an
  `installed.yaml` with a field they don't know.

A missing file means no install came from the manifest.

## The install record

`$XDG_STATE_HOME/pantry/installed.yaml`, or
`~/.local/state/pantry/installed.yaml` when the variable isn't set.
Pantry writes the whole file each time. Don't edit it.

```yaml
format: 1
installs:
  - entry: "sharpen"
    type: skill
    version: "1.2.0"
    catalog: "team"
    catalog_commit: 902a16f2841e2264a29270a5add8bfa4c3d52a35
    source_commit: bf0c7cd80abdbf7fe47b634978a7d1b4071f71a7
    tool: claude-code
    folder: "/home/you/.claude/skills/sharpen"
    files:
      "LICENSE": bc957ca6bee02792566a1a028d105e02e247c6e77cf057061674273da77b200e
      "SKILL.md": aac4f8e6a1ffd70e3763314db37d3c2eb0cfea08bc63e98907aca6dae0343031
```

- Each install is one entry in one tool's folder.
- `type` is `skill`, `agent`, or `hook`. Records written by Pantry 0.2.0 and
  earlier have none, and Pantry reads them as `skill`.
- `version` is the entry's `version` at install time. Pantry writes it
  only when the entry has one. Records written by Pantry 0.7.0 and
  earlier have none, and `pantry status` shows `-` for them until you
  upgrade the entry.
- `catalog_commit` is the catalog's recorded commit at install time. A
  `path` catalog has none.
- `source_commit` is the upstream commit Pantry fetched, for a referenced
  entry. Stored entries have none. Installs made by Pantry 0.1.0 have
  none either.
- `files` maps each file's path inside `folder` to its SHA-256 hash.
- `hooks` is set only for a Codex hook. It holds, as one line of JSON,
  the groups Pantry added to `$CODEX_HOME/hooks.json`, by event, as
  Pantry wrote them.
- A folder holds one install. Installing into a folder replaces any
  earlier install of that folder in the record.

A CLI is recorded in a file of its own beside it,
`installed-cli.yaml`, in the same layout without `type` and `tool`, and
with two more fields:

```yaml
format: 1
installs:
  - entry: "standup"
    catalog: "team"
    catalog_commit: 063cd8d4427c0afe564f017d17b34bcda061d4e3
    folder: "/home/you/.local/share/pantry/cli/standup"
    command: "/home/you/.local/bin/standup"
    command_sha256: 9e920484da29ef4815686e58c83a316ff1ece4357f530c8fbfc03dd741a3a5a1
    files:
      "LICENSE": 2fefc0b869f438d11be002ad884224a1b04f87ecabc9c4bc1bd030a63d408437
      "bin/standup": 04d3ddd2809791fb52fd7b76f986ef8cca5bdcd7ead191d3fa856ec1236847d6
      "prompt.md": a8f74f8d58ff62c28802c3b119766b946388dface5391db8291cdba224cf0384
```

- `command` is the launcher Pantry wrote, and `command_sha256` its
  hash.
- Pantry 0.6.0 and earlier treat an install record they can't read as
  empty, and would rewrite it without your other installs. A separate
  file keeps `installed.yaml` readable by them.

Pantry 0.7.0 and earlier can't read a record that has `version` in it.
They reject fields they don't know, treat the whole file as empty, and
their next `pantry install` rewrites it without your other installs.
Once Pantry 0.8.0 or later has installed or upgraded an entry that has a
`version`, don't go back to an older Pantry. Records without any
`version` stay readable by older versions.

A missing file means nothing is installed.
