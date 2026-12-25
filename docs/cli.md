# Command-line reference

`pantry` version 0.1.0.0. This page lists the commands that exist today.
The [README](../README.md#roadmap) lists the ones still planned.

| Command | Does |
|---|---|
| [`pantry validate`](#pantry-validate) | Checks a catalog. |
| [`pantry catalog list`](#pantry-catalog-list) | Shows the catalogs you follow. |
| [`pantry catalog add`](#pantry-catalog-add) | Checks a catalog and follows it. |
| [`pantry catalog remove`](#pantry-catalog-remove) | Stops following a catalog. |
| [`pantry catalog update`](#pantry-catalog-update) | Fetches the latest commit of your catalogs. |

`validate` prints problems on standard output. The `catalog` commands
print errors and problems on standard error.

## `pantry`

```
pantry COMMAND
pantry --version
pantry --help
```

| Option | Effect |
|---|---|
| `--version` | Prints the version, such as `0.1.0.0`, and exits with 0. |
| `-h`, `--help` | Prints help and exits with 0. Every command accepts it. |

With no command, `pantry` prints its help and exits with 1.

## `pantry validate`

```
pantry validate [DIR]
```

Checks the catalog in `DIR` against the [catalog format](catalog-format.md).

| Argument | Default | Meaning |
|---|---|---|
| `DIR` | `.` | The catalog directory, which holds `catalog.yaml`. |

Reads `DIR/catalog.yaml` and, for each stored entry, the folder its
`path` names. Writes nothing and doesn't use the network.

### Output

When the catalog is valid, one line on standard output:

```
DIR/catalog.yaml: valid
```

Otherwise, one line per problem on standard output, sorted by position:

```
FILE:LINE:COLUMN: error: MESSAGE
FILE: error: MESSAGE
```

- `LINE` and `COLUMN` start at 1. `COLUMN` counts characters, not bytes.
- The second form is for a problem with no position in the file, such as
  a missing `catalog.yaml`.
- Every problem is reported in one run. When `format` holds a value other
  than `1`, that is the only problem reported.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalog is valid. |
| 1 | At least one problem was found. |

## `pantry catalog list`

```
pantry catalog list
```

Prints the catalogs in the [subscriptions file](subscriptions.md), one
per line, sorted by name:

```
NAME  LOCATION
```

- For a catalog with a `url`, `LOCATION` is the URL, the ref in
  parentheses when there is one, and `at COMMIT` with the first 7
  characters of the fetched commit, or `not fetched`. For example:
  `https://github.com/gxmas/pantry-catalog (main) at cec9076`.
- For a catalog with a `path`, `LOCATION` is the absolute path.
- The names are padded to the same width.

When the subscriptions file doesn't exist, the command first creates it
with the `official` catalog. It doesn't use the network.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalogs were listed. |
| 1 | The subscriptions file has problems. Pantry prints them in the same form as `pantry validate`. |

## `pantry catalog add`

```
pantry catalog add LOCATION [--name NAME] [--ref REF]
```

Checks a catalog and adds it to the [subscriptions file](subscriptions.md).
[Adding](subscriptions.md#adding) gives the steps and how Pantry picks
the name.

| Argument or option | Meaning |
|---|---|
| `LOCATION` | A git URL, such as `https://github.com/owner/repo` or `file:///absolute/path`, or a catalog directory. A location that contains `://` is a URL. |
| `--name NAME` | The name to give the catalog. Lowercase letters, digits, and hyphens, starting with a letter or a digit. |
| `--ref REF` | The branch or tag to follow. Only with a URL. |

For a URL, Pantry clones the repository with `git`, which must be
installed. Git never asks for a password. When a repository needs one,
set up a credential helper or an SSH key.

### Output

On success, one line on standard output:

```
added NAME: LOCATION
```

`LOCATION` has the same form as in `pantry catalog list`.

On failure, Pantry changes nothing and prints one of these on standard
error:

- `error: the catalog has problems, so Pantry didn't add it:`, followed
  by the problems in the same form as `pantry validate`. For a URL, each
  problem names the file under the URL.
- `error: a catalog named "NAME" already exists; choose another name with --name`
- `error: "NAME" isn't a valid catalog name; start with a lowercase letter or digit, use only lowercase letters, digits, and hyphens, and choose one with --name`
- `error: not a full URL: ...` or `error: --ref isn't allowed with a directory`
- `error: git failed: MESSAGE`, with what git printed.
- `error: git isn't installed; Pantry needs it to fetch catalogs`
- The subscriptions file's problems, in the same form as `pantry validate`.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalog was added. |
| 1 | Nothing was added. |

## `pantry catalog remove`

```
pantry catalog remove NAME
```

Removes the catalog from the subscriptions file, the state file, and the
cache. [Removing](subscriptions.md#removing) gives the details. It
doesn't use the network.

On success, prints `removed NAME`. When no catalog has that name, prints
`error: no catalog named "NAME"; see pantry catalog list` on standard
error.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalog was removed. |
| 1 | Nothing was removed. |

## `pantry catalog update`

```
pantry catalog update [NAME...]
```

Fetches the latest commit of each named catalog, or of every catalog
when no name is given, and checks it.
[Updating](subscriptions.md#updating) gives the details. When a name is
unknown, Pantry fetches nothing and prints
`error: no catalog named "NAME"; see pantry catalog list` on standard
error.

### Output

One line per catalog on standard output, sorted by name. `OLD` and `NEW`
are the first 7 characters of a commit.

| Line | Meaning |
|---|---|
| `NAME: updated OLD -> NEW` | The catalog moved to a new commit. |
| `NAME: updated to NEW` | The first fetch of this catalog. |
| `NAME: up to date at OLD` | No new commit. |
| `NAME: kept OLD; the latest commit has problems:` | The latest commit failed the checks. Pantry kept `OLD`. The problems follow, one per line. |
| `NAME: not updated; the latest commit has problems:` | The same, for a catalog never fetched before. |
| `NAME: a local directory, nothing to fetch` | The catalog has a `path`. |
| `NAME: git failed: MESSAGE` | The fetch failed. `MESSAGE` is what git printed. |
| `NAME: git isn't installed; Pantry needs it to fetch catalogs` | Pantry couldn't run `git`. |

### Exit codes

| Code | Meaning |
|---|---|
| 0 | Every catalog was updated, up to date, or local. |
| 1 | At least one catalog was kept back or failed, or a name was unknown. |

## Files

| Path | Used by | Access |
|---|---|---|
| `DIR/catalog.yaml` | `validate` | read |
| `$XDG_CONFIG_HOME/pantry/catalogs.yaml` | `catalog` commands | read. Created on first run. Written by `add` and `remove`. |
| `$XDG_STATE_HOME/pantry/catalogs.yaml` | `catalog` commands | read by `list`. Written by `add`, `remove`, and `update`. |
| `$XDG_CACHE_HOME/pantry/catalogs/NAME/` | `catalog add`, `remove`, and `update` | a git clone of each catalog with a `url`. Written by `add` and `update`, deleted by `remove`. |

When `XDG_CONFIG_HOME`, `XDG_STATE_HOME`, or `XDG_CACHE_HOME` isn't set,
Pantry uses `~/.config`, `~/.local/state`, or `~/.cache`.
