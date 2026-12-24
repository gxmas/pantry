# Catalog format

A catalog is a directory holding a `catalog.yaml` and the folders of its
stored components. It can live in a git repo or a local folder. This page
documents format version 1.

## Top level

```yaml
format: 1
name: official
categories:
  explanation: Help you understand code, decisions, goals, or ideas.
components:
  - name: teach
    ...
```

- `format`: the format version. Pantry refuses a catalog whose version it
  doesn't know instead of misreading it, and reports nothing else about
  it. When `format` is missing, Pantry reports that and checks the rest as
  format 1.
- `name`: optional. The short name the catalog suggests for itself, used
  in `catalog/name` and as its key in the user's subscriptions. Lowercase
  letters, digits, and hyphens. `pantry catalog add` uses the first of:
  the name the user passes, this field, the last part of the catalog's
  URL or path. If that name is already taken by another subscription,
  Pantry asks for a different one.
- `categories`: every category this catalog uses, each with a one-line
  meaning. Each catalog defines its own. May be empty.
- `components`: the entries. May be empty.

`format`, `categories` and `components` are required. Unknown fields are
errors at every level, so a typo like `cateogry:` is caught instead of
ignored.

## Entry fields

Listed in the order a reader decides with them. Fields not marked
optional are required for every entry, whatever its `type`.

- `name`: what you install it as. Unique within the catalog. Lowercase
  letters, digits, and hyphens, so it is safe to use as a folder name.
- `type`: `skill` | `agent` | `hook` | `script` | `library` | `cli`
  - `cli`: a program you install on your PATH and run by name.
  - `script`: a file that runs inside a project or component and isn't
    installed on its own, often called by something else.
- `category`: one key from `categories`.
- `tags`: optional. Extra labels for themes that cut across categories.
- `path`: optional. Directory holding the files, relative to the
  catalog's root, e.g. `components/teach`. Install copies from here. It
  must stay inside the catalog: no absolute paths, and no `..` that
  climbs above the catalog's root. It must hold a `LICENSE` file.
  Together with `source.commit`, it sets how an entry installs:
  - stored: has `path`. Install reads the catalog. Local edits allowed.
  - referenced: no `path`, has `source.commit`. Install fetches upstream
    at that commit, unchanged.
  - planned: neither. Listed but not installable yet.
- `status`: `ready` (installs and works) | `needs-work` (installs, but has
  known problems; see `caveats`). Required for stored and referenced
  entries, omitted for planned ones.
- `works_with`: a list of the tools it runs in today: `claude-code`,
  `codex`, `cursor`. For planned entries, the tools upstream runs in.
  Stored and referenced entries must name at least one tool. Planned
  entries may leave the list empty.
- `invocation`: `manual` (you start it, e.g. `/sharpen`) | `auto` (the
  model starts it when the request matches).
- `description`: what you get, in one line.
- `use_when`: optional. Requests or situations it's meant for.
- `requires`: optional. Other entries in the same catalog it needs
  installed. A required entry may be planned.
- `includes`: optional. Hooks and scripts that ship inside this entry and
  aren't installed on their own, as `{type, name}` pairs, where `type` is
  `hook` or `script`.
- `caveats`: optional. What a reader should know before installing.
- `source`: optional. Omit for entries written in the catalog itself,
  which use the catalog's license.
  - `license`: the license the upstream item is under, as an
    [SPDX license expression](https://spdx.org/licenses/), e.g. `MIT` or
    `MIT OR Apache-2.0`. Identifiers must be on the SPDX license list, or
    use `LicenseRef-`. Pantry bundles a copy of the list, refreshed with
    `scripts/gen-spdx.sh`.
  - `repo`: full URL of the upstream repo, including its scheme and
    host, e.g. `https://github.com/cursor/plugins`.
  - `path`: upstream directory, relative to that repo's root.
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

## Design decisions

- **One flat list.** All entries sit under `components` with a `type`
  field. Every type has the same fields, a reader can filter by `type`, and
  a new type needs no format change. Split by type only if types start to
  need their own fields.
- **One entry per thing you install.** A hook or script that only ships
  inside a skill goes in that skill's `includes`, not in its own entry.
  This keeps `name` unique.
- **Categories are defined once per catalog.** Readers see the full menu,
  and entries can't invent new ones. `tags` cover themes that cut across
  categories.
- **How an entry installs comes from its fields.** `path` and
  `source.commit` decide whether an entry is stored, referenced, or
  planned. No separate field records it, so the two can't disagree.
- **`status` says whether it works.** Whether an entry can be installed at
  all comes from the fields above, so `status` only covers quality.
- **The copy is the record of local changes.** Most components are prose,
  and local edits are small. Patch files would need updating with every
  upstream change and add little. The edits are the diff between upstream
  at `source.commit` and the copy, and `source.note` says why.
- **Provenance stays out of the reader's way.** It lives in `source`,
  after the fields a reader decides with.
- **Each stored entry carries its license file.** Licenses like MIT
  require the holder's copyright notice to ship with every copy, and that
  notice differs per project. So a stored entry keeps a `LICENSE` in its
  `path`: the upstream license file for a copy, or the catalog's license
  for an entry written in the catalog. Install copies only the entry's
  folder, so the notice goes with it.

## Open questions

- **`requires` across catalogs.** Version 1 only resolves names within the
  same catalog.
