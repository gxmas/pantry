# Catalog format

A catalog is a directory holding a `catalog.yaml` and the folders of its
stored components. It can live in a git repository or a local folder. This
page documents format version 1. [Design](design.md) explains why the
format works this way, and [Write a catalog](write-a-catalog.md) walks
through writing one.

A catalog can hold other files too, such as tests or a README. Install
copies only each entry's `path`, so files outside every `path` never
reach users.

## Top level

```yaml
format: 1
name: staples
categories:
  reading: Make an answer or a document easier to read.
components:
  - name: tldr
    ...
```

- `format`: the format version. Pantry refuses a catalog whose version it
  doesn't know instead of misreading it, and reports nothing else about
  it. When `format` is missing, Pantry reports that and checks the rest as
  format 1.
- `name`: optional. The short name the catalog suggests for itself, used
  in `catalog/name` and as its key in the user's
  [subscriptions file](subscriptions.md). Lowercase letters, digits, and
  hyphens, starting with a letter or a digit. `pantry catalog add` uses
  the first of these that exists: the name the user passes, this field,
  and the last part of the catalog's URL or directory. When another
  catalog the user follows has that name, Pantry asks for a different
  one.
- `categories`: every category this catalog uses, each with a one-line
  meaning. Each catalog defines its own. May be empty.
- `components`: the entries. May be empty.

`format`, `categories`, and `components` are required. Unknown fields are
errors at every level, so a typo like `cateogry:` is caught instead of
ignored.

## Entry fields

Listed in the order a reader decides with them. Fields not marked
optional are required for every entry, whatever its `type`.

- `name`: what you install it as. Unique within the catalog. Lowercase
  letters, digits, and hyphens, starting with a letter or a digit, so the
  name is safe to use as a folder name.
- `type`: `skill` | `agent` | `hook` | `script` | `library` | `cli`
  - `cli`: a program you install on your PATH and run by name.
  - `script`: a file that runs inside a project or component and isn't
    installed on its own, often called by something else.
- `version`: optional. The entry's own version, as a string, such as
  `1.2.0`. Pantry records it at install time and shows it in
  `pantry status`, `pantry list --long`, and `pantry show`. Pantry never
  compares versions: it still decides whether an update exists from the
  entry's files and commits, so changing `version` without changing the
  files is not an update. Pantry 0.8.0 is the first version that reads
  `version`, and older versions reject a catalog that uses it, so say in
  your catalog's notes which version it needs before you add one.
- `category`: one key from `categories`.
- `tags`: optional. A list of extra labels for themes that cut across
  categories.
- `path`: optional. Directory holding the files, relative to the
  catalog's root, such as `components/tldr`. Install copies from here. It
  must stay inside the catalog: no absolute paths, and no `..` that
  climbs above the catalog's root. Nothing inside it can be a symlink,
  because install would copy what the link points to. It must hold a
  `LICENSE` file. For a
  `skill`, it must also hold a `SKILL.md`. When that file's frontmatter
  sets `name`, the `name` must equal the entry's `name`. For an `agent`,
  see [Agent files](#agent-files). For a `hook`, see
  [Hook files](#hook-files). For a `cli`, see [CLI files](#cli-files).
  Together with `source.commit`, it sets how an entry installs:
  - stored: has `path`. Install reads the catalog. Local edits allowed.
  - referenced: no `path`, has `source.commit`. Install fetches upstream
    at that commit, unchanged.
  - planned: neither. Listed but not installable yet.
- `status`: required for stored and referenced entries, omitted for
  planned ones. One of:
  - `experimental`: works, but its behavior or interface may change
    without notice.
  - `ready`: installs and works.
  - `needs-work`: installs, but has known problems, described in
    `caveats`.
  - `broken`: known not to work right now. Needs `caveats` saying what's
    broken. `pantry validate` warns when an entry that isn't broken
    `requires` a broken one.
  - `deprecated`: still works, but is being phased out. Needs
    `replaced_by`, or `caveats` saying why.
  - `retired`: no longer offered, and kept so that people who have it
    installed hear about it. Needs `replaced_by`, or `caveats` saying why.
    Other entries can't `requires` a retired entry, unless they're
    retired too.
- `works_with`: a list of the tools it runs in today: `claude-code`,
  `codex`, `cursor`. For planned entries, the tools upstream runs in.
  Stored and referenced entries must name at least one tool. Planned
  entries may leave the list empty.
- `invocation`: `manual` (you start it, such as with `/tldr`) | `auto` (the
  model starts it when the request matches).
- `description`: what you get, in one line.
- `summary`: optional. A short label for `pantry list`, which shows it
  instead of `description` when it's set. Keep it to 60 characters or
  less: `pantry validate` warns about a longer one, but the catalog stays
  valid. Pantry 0.8.0 is the first version that reads `summary`, and older
  versions reject a catalog that uses it, so say in your catalog's notes
  which version it needs before you add one.
- `use_when`: optional. A list of requests or situations it's meant
  for.
- `requires`: optional. Other entries in the same catalog it needs
  installed. A required entry may be planned. To mention an entry from
  another catalog, use `caveats`.
- `includes`: optional. Hooks and scripts that ship inside this entry and
  aren't installed on their own, as `{type, name}` pairs, where `type` is
  `hook` or `script`.
- `caveats`: optional. What a reader should know before installing.
- `replaced_by`: optional. The name of an entry in the same catalog to use
  instead, as `requires` names entries. Allowed only on `deprecated` and
  `retired` entries, and can't name the entry itself.
- `hidden`: optional. `true` or `false`, default `false`. Marks an entry
  to leave out of listings, such as a helper that other entries
  `requires`. Other entries can still `requires` a hidden entry.
- `source`: optional. Omit for entries written in the catalog itself,
  which use the catalog's license.
  - `license`: the license the upstream item is under, as an
    [SPDX license expression](https://spdx.org/licenses/), such as `MIT` or
    `MIT OR Apache-2.0`. Identifiers must be on the SPDX license list, or
    use `LicenseRef-`. Pantry bundles a copy of the list, refreshed with
    `scripts/gen-spdx.sh`.
  - `repo`: full URL of the upstream repo, including its scheme and
    host, such as `https://github.com/cursor/plugins`. The scheme must be
    `https`, `http`, `ssh`, `git`, or `file`.
  - `path`: upstream directory, relative to that repo's root. `.` means
    the root itself. No absolute paths, and no `..`. For a referenced
    `agent`, it can name one file instead. See
    [Agent files](#agent-files).
  - `commit`: optional. A full 40-character lowercase commit hash. For
    stored entries, the upstream commit the copy started from. For
    referenced entries, the commit install fetches. Omit for planned.
  - `name`: optional. Upstream name, when it differs from `name`.
  - `note`: optional. Why the copy differs from upstream, and rework
    still to do.

## Tests for a component

Keep tests for a component outside its `path`, in `evals/<name>/` at the
catalog root. Install never copies them, and `pantry validate` ignores
them.

For a skill tested with `claude plugin eval`, make `evals/<name>/` a
plugin wrapper:

- `.claude-plugin/plugin.json` with a name such as `<name>-eval`.
- `skills/<name>`, a symlink to `../../../<path>`. The symlink rule for
  `path` doesn't apply here, because the wrapper is outside it.
  `claude plugin eval` follows the link, so a run tests the component as
  it is in the clone, uncommitted edits included.
- `evals/<case>/` folders with a `prompt.md` and `graders/`.

Add `evals/**/results/` to the catalog's `.gitignore`. When the tests
pass, set the entry's `status` to `ready`.

## Example: an entry with parts that aren't installed on their own

```yaml
- name: self-review
  type: skill
  category: workflow
  path: components/self-review
  status: ready
  works_with: [claude-code]
  invocation: auto
  description: Checks the agent's changes against your rules before each turn ends.
  includes:
    - {type: hook, name: self-review-check}
    - {type: script, name: hook.py}
```

## Agent files

An agent is one file per tool, in that tool's format. Pantry installs
the file unchanged and doesn't convert one format into the other.

| Tool | File | Format |
|---|---|---|
| `claude-code` | `agent.md` | Markdown. The frontmatter starts on the first line, between `---` lines, and sets `name` and `description`. The body is the agent's instructions. |
| `codex` | `agent.toml` | TOML that sets `name`, `description`, and `developer_instructions`, each a string. |

Both tools know the agent by the `name` inside the file, not by the
file's name.

A stored agent's folder holds `LICENSE` and the files for its
`works_with`. `pantry validate` checks that:

- `agent.md` is there exactly when `works_with` lists `claude-code`, and
  `agent.toml` exactly when it lists `codex`.
- Each file is one its tool loads: it parses, and sets each field the
  table names.
- The `name` in each file equals the entry's `name`.

A referenced agent's `source.path` names one of these:

- A folder laid out like a stored agent's, with `agent.md`,
  `agent.toml`, or both.
- One file. A path ending in `.md` is a Claude Code agent, so
  `works_with` must be `[claude-code]`. A path ending in `.toml` is a
  Codex agent, so `works_with` must be `[codex]`.

Pantry checks a referenced agent's files when it installs them, with the
same rules, except for the name. The `name` in each file must equal
`source.name` when the entry sets it, and the entry's `name` otherwise,
because Pantry can't rename an upstream agent.

## Example: agents

A stored agent for both tools:

```yaml
- name: code-reviewer
  type: agent
  category: review
  path: components/code-reviewer
  status: ready
  works_with: [claude-code, codex]
  invocation: auto
  description: Reviews your changes for bugs before you commit.
```

```
components/code-reviewer/
  agent.md
  agent.toml
  LICENSE
```

A referenced agent that is one file upstream, with another name there:

```yaml
- name: code-reviewer
  type: agent
  category: review
  status: ready
  works_with: [claude-code]
  invocation: auto
  description: Reviews your changes for bugs before you commit.
  source:
    license: MIT
    repo: https://github.com/example/agents
    path: agents/review-bot.md
    commit: 0123456789abcdef0123456789abcdef01234567
    name: review-bot
```

The agent shows up in Claude Code as `review-bot`.

## Hook files

A hook runs a command when something happens in a session, such as
before the agent runs a Bash command. A hook entry's folder holds:

- `hooks/hooks.json`: the hooks, in the format of a Claude Code plugin's
  `hooks/hooks.json`.
- The scripts the hooks run, in any folder other than the ones listed
  below, such as `scripts/`.
- `LICENSE`.

`hooks/hooks.json` holds one object. Its `hooks` field maps each event
to a list of groups. A group has an optional `matcher`, a string, and a
`hooks` list of handlers. A handler is an object whose `type` is
`command` and whose `command` is the shell command to run:

```json
{
  "hooks": {
    "PreToolUse": [
      {
        "matcher": "Bash",
        "hooks": [
          {"type": "command", "command": "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/guard.sh"}
        ]
      }
    ]
  }
}
```

A command finds the hook's own files through `${CLAUDE_PLUGIN_ROOT}`,
the folder Pantry installed the hook into. Claude Code fills it in
itself. For Codex, Pantry sets it before the command. Put the variable
in double quotes, so a path with spaces stays one word.

Pantry checks `hooks/hooks.json` against each tool in `works_with`:

- It parses as JSON and has the shape above, with at least one handler.
- Every handler's `type` is `command`. Pantry doesn't install the other
  types, `http`, `mcp_tool`, `prompt`, and `agent`, yet.
- No command runs a file in a folder Pantry doesn't copy, such as
  `${CLAUDE_PLUGIN_ROOT}/bin/guard.sh`.
- For `codex`:
  - Every event is one Codex has: `PreModelRequest`,
    `PostModelRequest`, `PreToolUse`, `PermissionRequest`,
    `PostToolUse`, `PreCompact`, `PostCompact`, `SessionStart`,
    `SessionEnd`, `UserPromptSubmit`, `SubagentStart`, `SubagentStop`,
    `Stop`, and `Interrupt`.
  - Every handler field is one Codex reads: `type`, `command`,
    `commandWindows`, `timeout`, `async`, `statusMessage`, and
    `onFailure`. Codex ignores other fields, such as `args`, `shell`, and
    `if`, so the hook would run differently there.
  - No command uses `CLAUDE_PLUGIN_DATA`, `CLAUDE_PROJECT_DIR`, or a
    `CLAUDE_PLUGIN_OPTION_` variable. Codex doesn't set them.

Claude Code also loads other parts of a plugin folder, such as skills,
agents, and MCP servers. So a hook's folder can't hold these, and
`pantry validate` rejects a stored hook that does:

- `.claude-plugin/`
- `skills/`, or a `SKILL.md` at the top of the folder
- `commands/`
- `agents/`
- `.mcp.json`
- `.lsp.json`
- `output-styles/`
- `workflows/`
- `themes/`
- `monitors/`
- `bin/`, which Claude Code adds to the Bash tool's `PATH`

A referenced hook's `source.path` names a folder laid out the same way,
such as a Claude Code plugin's root. Pantry checks its `hooks/hooks.json`
when it installs it, and leaves out the folders above when it copies
it. So you can point at an upstream plugin and install only its hooks.

## Example: hooks

A stored hook for both tools:

```yaml
- name: guard-rm
  type: hook
  category: safety
  path: components/guard-rm
  status: ready
  works_with: [claude-code, codex]
  invocation: auto
  description: Stops the agent from running rm -rf on your home folder.
```

```
components/guard-rm/
  hooks/hooks.json
  scripts/guard.sh
  LICENSE
```

## CLI files

A `cli` is a program you install on your PATH and run by name. A stored
`cli`'s folder holds:

- `bin/NAME`, where `NAME` is the entry's `name`: the program you run.
  It must be a regular file with its executable bit set, in git, or on
  disk for a `path` catalog.
- Any other files the program reads, which it finds from its own
  location, such as `"$(dirname "$0")/../share"`.
- `LICENSE`.

`pantry validate` checks that `bin/NAME` is there and is executable. A
referenced `cli`'s `source.path` names a folder laid out the same way.
Pantry checks it when it installs it.

A `cli` installs once, not once per tool. Its `works_with` lists the
tools it's meant to run with, and must name at least one, as for any
stored or referenced entry.

## Example: a CLI

A stored CLI that starts a Claude Code session with its own
instructions:

```yaml
- name: standup
  type: cli
  category: workflow
  path: components/standup
  status: ready
  works_with: [claude-code]
  invocation: manual
  description: Opens a Claude Code session that drafts your standup notes.
  requires: [git-summary]
```

```
components/standup/
  bin/standup
  prompt.md
  LICENSE
```

`bin/standup` reads `prompt.md` from the folder above its own:

```sh
#!/bin/sh
here="$(cd "$(dirname "$0")/.." && pwd)"
exec claude --append-system-prompt "$(cat "$here/prompt.md")" "$@"
```
