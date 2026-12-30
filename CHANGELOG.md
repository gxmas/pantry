# Changelog

This file lists the changes in each release of Pantry. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions
follow [Semantic Versioning](https://semver.org/). Before 1.0.0, a minor
version can change the catalog format or a command.

## Unreleased

### Added

- `pantry validate` can report warnings as well as errors, as
  `FILE:LINE:COLUMN: warning: MESSAGE`. Only errors make a catalog
  invalid: with warnings alone, `pantry validate` prints them, then
  `DIR/catalog.yaml: valid`, and exits with 0. Other commands that check
  a catalog, such as `pantry catalog add`, `pantry store`, and
  `pantry site`, stop only on errors and don't print warnings.
- Catalog entries can have the statuses `experimental`, `broken`,
  `deprecated`, and `retired`, and the optional fields `replaced_by` and
  `hidden`. `pantry show` prints `replaced by` and `hidden`, and
  `pantry list` colors the new statuses. Install and list filtering
  don't act on them yet. Pantry 0.7.0 and earlier reject a catalog that
  uses them.
- `pantry validate` requires `caveats` on a `broken` entry, and
  `replaced_by` or `caveats` on a `deprecated` or `retired` one. It
  rejects `replaced_by` on any other entry, a `replaced_by` that names
  the entry itself or an entry not in the catalog, and a `requires`
  that names a `retired` entry from an entry that isn't retired. It
  warns about a `requires` that names a `broken` entry from an entry
  that isn't broken.
- `pantry list --plain` prints the table `pantry list` prints now. Scripts
  that parse `pantry list` can pass it and keep the same output when the
  default changes.
- `pantry site` shows a stamp and a status filter option for
  `experimental`, `broken`, and `deprecated` entries.
- `pantry status` adds a notice to STATE when the catalog marks an
  installed entry `broken` (red), `deprecated` (yellow), or `retired`
  (red), naming `replaced_by` when set, for example
  `update available, deprecated, use plain`.

### Changed

- `pantry site` leaves out hidden and `retired` entries. The entry count
  and the filters cover only the entries shown, and a `requires` naming
  a left-out entry shows as text without a link.
- **Breaking:** `pantry list` prints entries grouped by catalog by
  default: a summary line, a bold heading per catalog (with its tools
  when every entry shares them), names without the catalog prefix, and
  a type only when it differs from the catalog's most common type. A
  marker column flags entries that aren't ready (`!` needs work, `~`
  planned), and a legend at the bottom lists the markers that appear. In
  a terminal, descriptions are cut to the screen width with `…`. Scripts
  that parse `pantry list` should switch to `pantry list --plain`, which
  prints the old table byte for byte.
- `pantry upgrade` skips `broken` entries unless `--force` is given, and
  never upgrades `retired` entries: it prints
  `NAME is retired; use REPLACEMENT instead`. It still upgrades
  `deprecated` entries, with a warning.

## 0.7.0 - 2026-12-27

### Added

- `pantry install`, `status`, `upgrade`, and `uninstall` handle entries
  of type `cli`. Pantry copies the folder to
  `$XDG_DATA_HOME/pantry/cli/ENTRY/` and writes a launcher,
  `~/.local/bin/ENTRY`, or `$PANTRY_BIN_DIR/ENTRY`, that runs its
  `bin/ENTRY`. CLIs are recorded in `installed-cli.yaml`, so Pantry
  0.6.0 and earlier can still read `installed.yaml`.

### Changed

- `pantry validate` requires a stored `cli` to have an executable
  `bin/NAME`. A catalog with a stored `cli` that has none now fails
  validation, and Pantry skips it until the file is added.

## 0.6.0 - 2026-12-26

### Changed

- The default catalog is now named `staples`, and offers four skills:
  `brief-skill`, `write-skill`, `tldr`, and `plain`. Pantry gives the
  name only to a new subscriptions file. An existing file keeps
  `official`, which points at the same catalog.

### Fixed

- The message for a missing `requires` entry says "which isn't
  installed" for one entry, instead of "which aren't".

## 0.5.0 - 2026-12-25

### Added

- Colored output. `error:`, `warning:`, and `note:` labels, the headers
  and states of `pantry list` and `pantry status`, and the diff of
  `pantry drift ENTRY` get color when they go to a terminal.
  `--color auto|always|never` overrides that, and `NO_COLOR` and
  `TERM=dumb` turn it off.
- An install script.
  `curl --proto '=https' --tlsv1.2 -sSfL https://github.com/gxmas/pantry/releases/latest/download/install.sh | sh`
  checks the SHA-256 of the binary and puts `pantry` in `~/.local/bin`.
  `PANTRY_INSTALL_DIR` and `PANTRY_VERSION` choose another folder or
  version. See [Install script](docs/install-script.md).

### Changed

- `pantry install` says why it can't find an entry when the catalog that
  could hold it was skipped, such as a catalog that isn't fetched yet.
- `pantry catalog add` and `pantry catalog remove` read the subscriptions
  file again just before writing it. An edit you make during a long
  clone stays. When that edit leaves the file with problems, or adds a
  catalog with the same name, Pantry writes nothing and says why.

## 0.4.0 - 2026-12-25

### Added

- Commands for catalog maintainers, each with `--dir DIR`:
  - `pantry store ENTRY` copies a referenced entry from upstream into
    `components/ENTRY` and adds its `path` line to `catalog.yaml`, so
    you can change the copy.
  - `pantry drift` shows how stored copies differ from upstream at their
    `source.commit`, as a diff.
  - `pantry watch` lists entries whose upstream default branch has new
    commits that change their `source.path`.

## 0.3.0 - 2026-12-25

### Added

- `pantry install`, `status`, `upgrade`, and `uninstall` handle agents.
  An agent goes to `~/.claude/agents` for Claude Code and to
  `$CODEX_HOME/agents` for Codex.
- The same commands handle hooks. Claude Code loads a hook as a plugin
  from its skills folder. For Codex, Pantry adds the hook's groups to
  `$CODEX_HOME/hooks.json`, keeps a backup, and prints how to approve
  them.

### Fixed

- `pantry upgrade NAME` exits with 1 when the entry no longer works with
  any tool it's installed for, instead of printing "nothing to upgrade".

## 0.2.0 - 2026-12-25

### Added

- `pantry status` shows, for each install, whether the catalog has a
  newer version and whether its files changed since Pantry installed
  them.
- `pantry upgrade` installs the newer version of installed skills. It
  skips installs whose files changed unless you pass `--force`.

## 0.1.0 - 2026-12-25

The first release.

### Added

- `pantry validate` checks a catalog and reports every problem with its
  line and column.
- `pantry catalog list`, `add`, `remove`, and `update` manage the
  catalogs you follow, from git or from a folder. The default catalog,
  `official`, is followed from the start.
- `pantry list` and `pantry show` browse the entries of all your
  catalogs.
- `pantry install` and `pantry uninstall` install skills into Claude Code
  and Codex, user-wide, and keep a record of what they installed.
- `pantry site` builds a static browse page for a catalog.
- Binaries for Linux on x86_64 (static), and for macOS 15 or later on
  Apple silicon and Intel, plus a Homebrew formula in
  `gxmas/homebrew-pantry`.
