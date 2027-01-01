# Changelog

This file lists the changes in each release of Pantry. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions
follow [Semantic Versioning](https://semver.org/). Before 1.0.0, a minor
version can change the catalog format or a command.

## Unreleased

## 0.10.0 - 2027-01-01

### Added

- `pantry manifest init` writes a manifest, a file that lists the
  components you want and the catalogs they come from, from what is
  installed now. It records those installs as coming from the manifest,
  and refuses when the file already exists. `--file PATH` writes it
  somewhere else.
- When you have a manifest, `pantry install` adds each entry it installs
  to it, with the entry's catalog, and `pantry uninstall` removes it.
  With `--tool`, both keep the entry's `tools` list up to date.
  `--no-manifest` leaves the manifest as it is. Without a manifest,
  nothing changes.
- `pantry sync` makes a machine match your manifest, by default
  `$XDG_CONFIG_HOME/pantry/manifest.yaml`. It shows a plan and asks once,
  then follows the catalogs the manifest needs, installs and upgrades
  each entry, and adopts the ones you already installed by hand. One
  failing entry doesn't stop the others: `sync` reports it, and exits
  with 2 when other entries changed or 1 when none did. `--file` reads
  another manifest, `--update` fetches its catalogs first, `--yes` skips
  the question, and `--force` replaces changed folders and installs
  broken entries.
- `pantry sync` uninstalls an entry you take out of the manifest, and
  removes it from a tool you take out of its `tools` list. It removes only
  installs that came from the manifest, and skips one whose files you
  changed unless you give `--force`.

## 0.9.0 - 2026-12-31

### Added

- `pantry self update` replaces a copy of Pantry that `install.sh` put
  in place with the latest release, or with the version `--version`
  names. It checks the file's SHA-256 and its minisign signature against
  keys built into Pantry, and runs the new binary before swapping it in.
  Any failure leaves the old binary as it was. `--check` only says
  whether a newer release exists. Copies installed with Homebrew are
  pointed to `brew upgrade gxmas/pantry/pantry`, and copies built from
  source to a rebuild. It refuses versions older than 0.9.0, the first
  signed release. `PANTRY_RELEASES_URL` points it at a mirror.
- After a command, Pantry prints one line on standard error when a newer
  release exists, pointing to `pantry self update`, or to `brew upgrade`
  for Homebrew copies. It checks at most once a day and keeps the result
  in `$XDG_CACHE_HOME/pantry/update-check.json`. It prints nothing when
  standard error isn't a terminal, `CI` is set,
  `PANTRY_NO_UPDATE_NOTIFIER` is set, or the copy was built from source.
  The command's output and exit code never change.
- Each release file now has a minisign signature beside it, such as
  `pantry-0.9.0-x86_64-linux.tar.gz.minisig`, made with the key in
  `keys/minisign.pub`. Each release also gets `release.json`, holding
  `{"version": "VERSION"}`, once all three files are signed. Check a
  file with `minisign -V -p minisign.pub -m FILE`.

## 0.8.0 - 2026-12-30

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
  `pantry list` colors the new statuses. Pantry 0.7.0 and earlier
  reject a catalog that uses them.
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
- `pantry list -l`/`--long` prints one card per entry. The first line
  has the full name, with the type, status, and tools right-aligned. The
  full description follows, wrapped to the terminal width (80 when
  output isn't a terminal) and indented 4 spaces.
- `pantry list --names` prints entry names only. In a terminal, names
  are grouped by catalog and laid out in columns like `ls`, with a `!`
  or `~` suffix on entries that aren't ready, the legend, and a hint to
  run `pantry list -l` for descriptions. When piped, it prints one
  `catalog/name` per line with no markers, headings, or escape codes,
  whatever `--color` says.
- Catalog entries can set an optional `summary`, a short label of 60
  characters or less. The default `pantry list` shows it in place of
  `description`, and `pantry show` prints it after `description`.
  `pantry list --long` and `--plain` keep showing `description`.
  `pantry validate` warns about a summary longer than 60 characters, but
  the catalog stays valid. Older versions of Pantry reject unknown
  fields, so catalogs need this release before they use `summary`.
- `pantry list --status STATUS` keeps entries with that status. Give it
  more than once to match any of the statuses. It accepts
  `experimental`, `ready`, `needs-work`, `broken`, `deprecated`,
  `retired`, and `planned`.
- `pantry list --all` lists hidden and `retired` entries. The grouped
  layout shows hidden names dim.
- The grouped `pantry list` marks `experimental` `?`, `broken` `x`,
  `deprecated` `v`, and `retired` `-`, in color. The summary line and
  the legend count and list each one that appears, and `--names` uses
  the same markers as suffixes.
- Catalog entries can set an optional `version` string. `pantry status`
  has a new VERSION column, with `-` for entries without one and for
  installs recorded before this release. An update names the new
  version, such as `update available (0.2.0)`, before `changed` and any
  notice. `pantry list --long` shows the version after the type, and
  `pantry show` prints a `version:` line. Pantry never compares
  versions: updates are still decided from files and commits. Pantry
  0.7.0 and earlier reject catalogs that use `version`.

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
  prints the old table byte for byte, or to `pantry list --names`.
- `pantry upgrade` skips `broken` entries unless `--force` is given, and
  never upgrades `retired` entries: it prints
  `NAME is retired; use REPLACEMENT instead`. It still upgrades
  `deprecated` entries, with the same warning as `pantry install`.
- `pantry install` refuses an entry with status `broken` unless
  `--force` is given, and refuses a `retired` entry even with `--force`,
  naming its `replaced_by`. `--force` now has two meanings, and they
  apply together: it replaces a target folder, and it installs a broken
  entry.
- `pantry install` warns before the plan when an entry is
  `experimental` or `deprecated`. The deprecated warning names its
  `replaced_by` as `CATALOG/ENTRY` when it has one, or its caveats. The
  plan's `caveats:` line also appears for experimental, deprecated, and
  broken entries that have caveats.
- `pantry list` leaves out hidden and `retired` entries in every
  format, `--plain` included, unless `--all` is given.
- Pantry records an entry's `version` in `installed.yaml` and
  `installed-cli.yaml` when the entry has one. Pantry 0.7.0 and earlier
  can't read a record that contains it: they treat the file as empty,
  and their next `pantry install` rewrites it without your other
  installs. After this release installs or upgrades a versioned entry,
  don't go back to an older Pantry. Records with no versioned installs
  stay readable by older versions.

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
