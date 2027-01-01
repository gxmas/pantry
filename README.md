# Pantry

Pantry installs reusable components from catalogs you choose. A component
can be a skill, an agent, a hook, a script, a library, or a CLI, from any
source: GitHub, GitLab, another host, or the catalog itself. Pantry starts
with a [default catalog](https://github.com/gxmas/pantry-catalog), and you
can add others, remove them, or write your own.

## Install

On macOS or Linux, run this as yourself, not as root:

```sh
curl --proto '=https' --tlsv1.2 -sSfL https://github.com/gxmas/pantry/releases/latest/download/install.sh | sh
```

It puts `pantry` in `~/.local/bin`, and tells you the line to add when
that folder isn't on your PATH. [Install script](docs/install-script.md)
says what it does and how to pick the version or the folder.

With [Homebrew](https://brew.sh):

```sh
brew install gxmas/pantry/pantry
```

Or download the file for your system from the
[latest release](https://github.com/gxmas/pantry/releases/latest), unpack
it, and put `pantry` on your PATH:

- Linux on x86_64, any distribution: `pantry-VERSION-x86_64-linux.tar.gz`.
  The binary is static.
- macOS 15 or later on Apple silicon: `pantry-VERSION-arm64-macos.tar.gz`.
- macOS 15 or later on Intel: `pantry-VERSION-x86_64-macos.tar.gz`.

macOS blocks a file downloaded with a browser until you run
`xattr -d com.apple.quarantine pantry`. Pantry needs `git` to fetch
catalogs.

## Status

Pantry is early. Today it can:

- check a catalog with `pantry validate`, which reports every problem
  with its line and column
- follow catalogs from git or from a directory with `pantry catalog add`,
  `list`, `remove`, and `update`
- browse the entries of all your catalogs with `pantry list` and
  `pantry show`
- install skills, agents, and hooks into Claude Code and Codex, and CLIs
  on your PATH, with `pantry install`, keep them current with `pantry status` and
  `pantry upgrade`, and remove them with `pantry uninstall`
- keep the components you want in one file, a manifest, and make any
  machine match it with `pantry sync`
- build a browse page for a catalog with `pantry site`
- update itself with `pantry self update`, when `install.sh` installed it

It doesn't install scripts or libraries yet. See the [roadmap](#roadmap).

## Documentation

- [Getting started](docs/getting-started.md): install Pantry, write a
  catalog, follow it, and install from it.
- [Write a catalog](docs/write-a-catalog.md)
- [Manage your catalogs](docs/manage-catalogs.md)
- [Install skills](docs/install-skills.md)
- [Use a manifest](docs/use-a-manifest.md): set up a second machine from
  one file.
- [Command-line reference](docs/cli.md)
- [Install script](docs/install-script.md)
- [Catalog format](docs/catalog-format.md)
- [Subscriptions](docs/subscriptions.md)
- [Installs](docs/installs.md)
- [Design](docs/design.md): why Pantry works the way it does.
- [Changelog](CHANGELOG.md): what changed in each release.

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
7. `pantry status` and `pantry upgrade`, which find and install newer
   versions of installed skills. Done.
8. Agents for Claude Code and Codex, with the same commands. Done.
9. Hooks for Claude Code and Codex, with the same commands. Done.
10. Commands for catalog maintainers: `pantry store` copies a referenced
    entry into the catalog so you can change it, `pantry drift` shows how
    stored copies differ from upstream, and `pantry watch` shows which
    entries upstream has changed. Done.
11. Colored output, with `--color` to choose when. Done.
12. CLIs on your PATH, with the same commands. Done.
13. A manifest of the components you want, with `pantry manifest init` and
    `pantry sync`. Done.

Ideas for later:

- A command that converts a Claude Code agent, `agent.md`, into a Codex
  agent, `agent.toml`.
- Project installs: `pantry install --project` puts skills and agents
  in a repository's `.claude/skills` and `.agents/skills`, for everyone
  who works in it.

## Development

You need GHC 9.10.3, cabal 3.14 or later, and git. `ghcup` installs GHC
and cabal. The tests create git repositories in temporary folders, so
they need git too.

```sh
cabal build
cabal test
cabal run pantry -- --help
```

[Release a new version](docs/release.md) gives the steps for a release,
including the arm64 macOS binary, which you build on a Mac.

A change that adds or changes behavior updates the docs in the same
commit. [docs/README.md](docs/README.md#keeping-these-docs-current) lists
which page each kind of change goes in.

## License

[MIT](LICENSE).
