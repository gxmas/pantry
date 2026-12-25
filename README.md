# Pantry

Pantry installs reusable components from catalogs you choose. A component
can be a skill, an agent, a hook, a script, a library, or a CLI, from any
source: GitHub, GitLab, another host, or the catalog itself. Pantry starts
with a [default catalog](https://github.com/gxmas/pantry-catalog), and you
can add others, remove them, or write your own.

## Status

Pantry is early. Today it can:

- check a catalog with `pantry validate`, reporting every problem with its
  line and column
- show the catalogs you follow with `pantry catalog list`

It can't install anything yet. See the [roadmap](#roadmap).

## Documentation

- [Getting started](docs/getting-started.md): build Pantry and check your
  first catalog.
- [Write a catalog](docs/write-a-catalog.md)
- [Command-line reference](docs/cli.md)
- [Catalog format](docs/catalog-format.md)
- [Subscriptions file](docs/subscriptions.md)
- [Design](docs/design.md): why Pantry works the way it does.

## Roadmap

The first version, in order:

1. `pantry validate`. Done.
2. `pantry catalog list`. Done.
3. `pantry catalog add`, `remove`, and `update`, which fetch catalogs with
   git. Done.
4. `pantry list` and `pantry show <name>`, across all your catalogs.
5. `pantry install` and `uninstall` for skills in Claude Code and Codex,
   with a record of what was installed.
6. `pantry site`, which builds a browse page for a catalog.

After that: hooks and agents, `pantry status`, and commands for catalog
maintainers: `pantry vendor`, `pantry drift`, and `pantry watch`. A tagged
release will publish binaries for macOS and Linux and a Homebrew tap.

## Development

You need GHC 9.10.3 and cabal 3.14 or later, for example through `ghcup`.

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
