# Catalog format

A catalog is a directory holding a `catalog.yaml` and the folders of its
stored components. It can live in a git repository or a local folder. This
page documents format version 1. [Design](design.md) explains why the
format works this way, and [Write a catalog](write-a-catalog.md) walks
through writing one.

## Top level

```yaml
format: 1
name: official
categories:
  explanation: Help you understand code, decisions, goals, or ideas.
components:
  - name: restate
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
- `category`: one key from `categories`.
- `tags`: optional. A list of extra labels for themes that cut across
  categories.
- `path`: optional. Directory holding the files, relative to the
  catalog's root, such as `components/restate`. Install copies from here. It
  must stay inside the catalog: no absolute paths, and no `..` that
  climbs above the catalog's root. Nothing inside it can be a symlink,
  because install would copy what the link points to. It must hold a
  `LICENSE` file. For a
  `skill`, it must also hold a `SKILL.md`. When that file's frontmatter
  sets `name`, the `name` must equal the entry's `name`. For an `agent`,
  see [Agent files](#agent-files).
  Together with `source.commit`, it sets how an entry installs:
  - stored: has `path`. Install reads the catalog. Local edits allowed.
  - referenced: no `path`, has `source.commit`. Install fetches upstream
    at that commit, unchanged.
  - planned: neither. Listed but not installable yet.
- `status`: `ready` (installs and works) | `needs-work` (installs, but has
  known problems, described in `caveats`). Required for stored and referenced
  entries, omitted for planned ones.
- `works_with`: a list of the tools it runs in today: `claude-code`,
  `codex`, `cursor`. For planned entries, the tools upstream runs in.
  Stored and referenced entries must name at least one tool. Planned
  entries may leave the list empty.
- `invocation`: `manual` (you start it, such as with `/sharpen`) | `auto` (the
  model starts it when the request matches).
- `description`: what you get, in one line.
- `use_when`: optional. A list of requests or situations it's meant
  for.
- `requires`: optional. Other entries in the same catalog it needs
  installed. A required entry may be planned.
- `includes`: optional. Hooks and scripts that ship inside this entry and
  aren't installed on their own, as `{type, name}` pairs, where `type` is
  `hook` or `script`.
- `caveats`: optional. What a reader should know before installing.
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
