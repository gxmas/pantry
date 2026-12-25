# Pantry

Pantry installs reusable components from catalogs you choose. A component
can be a skill, an agent, a hook, a script, a library, or a CLI, from any
source: GitHub, GitLab, another host, or the catalog itself. Pantry starts
with a [default catalog](https://github.com/gxmas/pantry-catalog), and you
can add others, remove them, or write your own.

## Status

Pantry is early. Today it can:

- check a catalog with `pantry validate`, which reports every problem
  with its line and column
- follow catalogs from git or from a directory with `pantry catalog add`,
  `list`, `remove`, and `update`
- browse the entries of all your catalogs with `pantry list` and
  `pantry show`

- install skills into Claude Code and Codex with `pantry install`, and
  remove them with `pantry uninstall`
- build a browse page for a catalog with `pantry site`

It installs only skills so far. See the [roadmap](#roadmap).

## Documentation

- [Getting started](docs/getting-started.md): build Pantry, write a
  catalog, follow it, and install from it.
- [Write a catalog](docs/write-a-catalog.md)
- [Manage your catalogs](docs/manage-catalogs.md)
- [Install skills](docs/install-skills.md)
- [Command-line reference](docs/cli.md)
- [Catalog format](docs/catalog-format.md)
- [Subscriptions](docs/subscriptions.md)
- [Installs](docs/installs.md)
- [Design](docs/design.md): why Pantry works the way it does.

## Roadmap

The first version, in order:

1. `pantry validate`. Done.
2. `pantry catalog list`. Done.
3. `pantry catalog add`, `remove`, and `update`, which fetch catalogs with
   git. Done.
4. `pantry list` and `pantry show <name>`, across all your catalogs. Done.
5. `pantry install` and `uninstall` for skills in Claude Code and Codex,
   with a record of what was installed. Done.
6. `pantry site`, which builds a browse page for a catalog. Done.

After that: hooks and agents, `pantry status`, and commands for catalog
maintainers: `pantry vendor`, `pantry drift`, and `pantry watch`. A tagged
release will publish binaries for macOS and Linux and a Homebrew tap.

## Development

You need GHC 9.10.3, cabal 3.14 or later, and git. `ghcup` installs GHC
and cabal. The tests create git repositories in temporary folders, so
they need git too.

```sh
cabal build
cabal test
cabal run pantry -- --help
```

A change that adds or changes behavior updates the docs in the same
commit. [docs/README.md](docs/README.md#keeping-these-docs-current) lists
which page each kind of change goes in.

## License

[MIT](LICENSE).
