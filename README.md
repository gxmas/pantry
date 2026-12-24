# Pantry

Pantry installs reusable components from catalogs you choose. A component
can be a skill, an agent, a hook, a script, a library, or a CLI, from any
source: GitHub, GitLab, another host, or the catalog itself. Pantry starts with a default catalog, and you can add others,
remove them, or write your own.

The catalog format is documented in
[docs/catalog-format.md](docs/catalog-format.md). The default catalog lives
in its own repo, [gxmas/pantry-catalog](https://github.com/gxmas/pantry-catalog).

## Why "pantry"

A pantry holds many kinds of ingredients, stocked from many suppliers, that
you combine into your own work. The name also follows Haskell Stack's
[Pantry](https://github.com/commercialhaskell/pantry) library, which records
where each package comes from and pins it to an exact version. A Stack Git
dependency is a repo, a commit, and a subdirectory. A catalog entry's
`source` block records the same three things.

## Concepts

- **Catalog:** a `catalog.yaml` plus the folders of its stored components,
  in a git repo or a local folder.
- **Subscriptions:** the catalogs you use, each with a short name, a
  location, and a ref to follow. The default catalog is the first one, and
  you can remove it.
- **Install record:** what Pantry installed, where, from which catalog and
  catalog commit, with a hash of the files. It lets Pantry update and
  uninstall cleanly and spot your local edits before overwriting them.

## Commands (planned)

Browse and install:

- `pantry list` / `search` / `show <name>`: filter by type, category, tool,
  and status.
- `pantry install <name>`: resolves `requires` and places the files where
  each tool expects them.
- `pantry status`: what's installed, out of date, or edited locally, and
  which folders Pantry chose for each tool.
- `pantry update` / `uninstall`

Manage catalogs:

- `pantry catalog add <url|path> [--name <name>]` / `remove` / `list`:
  without `--name`, Pantry uses the name the catalog suggests, then the
  last part of its URL or path. The default catalog suggests `official`.
- `pantry catalog update`: fetch the latest version of each catalog.
- `pantry catalog new <path>`: start a catalog of your own.

Maintain a catalog you own:

- `pantry entry add` / `edit` / `remove`
- `pantry vendor <repo> <path>`: copy an upstream component at a commit,
  with its `LICENSE`, and write its entry.
- `pantry validate`: check the catalog. Run it in the catalog's CI.
- `pantry drift`: show the diff between upstream at `source.commit` and
  each stored copy.
- `pantry watch`: report when upstream moved past the pin. Updating is a
  three-way merge of the old upstream, the copy, and the new upstream.
- `pantry site`: build a static browse page for the catalog.

## Names across catalogs

A bare `name` works when exactly one catalog has it. When two catalogs use
the same name, write `catalog/name`. Pantry asks instead of picking by
priority, so it never chooses silently.

## Where things go

Pantry installs into the folder each tool actually reads, user-wide by
default:

1. The tool's own variable if set: `CLAUDE_CONFIG_DIR` for Claude Code,
   `CODEX_HOME` for Codex.
2. Otherwise the tool's default: `~/.claude` or `~/.codex`.
3. If the default doesn't exist but `$XDG_CONFIG_HOME/claude` (or
   `/codex`) does, Pantry warns and doesn't install, since the tool likely
   can't see that folder.

Pantry's own files follow the XDG base directories:

- `$XDG_CONFIG_HOME/pantry/`: settings, the subscriptions file, and the
  table of install folders per tool and type.
- `$XDG_STATE_HOME/pantry/`: the commit fetched for each catalog, and the
  install record.
- `$XDG_CACHE_HOME/pantry/`: fetched catalogs and upstream checkouts.

[docs/subscriptions.md](docs/subscriptions.md) describes the subscriptions
file and when Pantry goes online.

## Trust

Adding a catalog means trusting its authors. Skills are instructions the
model follows, and hooks run code on your machine. Before installing,
Pantry shows what will run and which catalog commit it came from.

## Build and distribution

- Written in Haskell.
- CI builds and tests on every push and pull request, on Ubuntu only.
  GitHub often fails to provide a macOS machine, and a missing one would
  mark the run as failing.
- A separate release workflow, run only when a version is tagged, builds
  binaries for macOS (arm64, x86_64) and Linux (x86_64, static with musl)
  and attaches them to the release. A slow macOS machine there delays
  that one release, not everyday CI.
- A Homebrew tap installs those binaries.
- Haskell users can also build from source with `cabal`.

## Development

Needs GHC 9.10.3 and cabal 3.14 or later, for example through `ghcup`.

```sh
cabal build
cabal test
cabal run pantry -- --help
```

## First version

1. `validate`
2. `list` / `show` and `catalog add` / `remove` / `list` / `update`
3. `install` / `uninstall` for skills in Claude Code and Codex, with the
   install record.
4. `site`

Then hooks and agents, then the remaining maintainer commands.

## Open questions

- **Codex's skills folder.** Confirm Codex's current user-wide skills
  location against its docs before coding the install table.
- **Install steps per type.** A skill is a folder. A Claude Code hook also
  needs an entry in `settings.json`, which uninstall must remove.

## License

[MIT](LICENSE).
