# Command-line reference

`pantry` version 0.1.0.0. This page lists the commands that exist today.
The [README](../README.md#roadmap) lists the ones still planned.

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

- `LOCATION` is the URL followed by the ref in parentheses, such as
  `https://github.com/gxmas/pantry-catalog (main)`, or the absolute path
  of a local catalog.
- The names are padded to the same width.

When the subscriptions file doesn't exist, the command creates it with
the `official` catalog first. Doesn't use the network.

### Exit codes

| Code | Meaning |
|---|---|
| 0 | The catalogs were listed. |
| 1 | The subscriptions file has problems, printed in the same form as `pantry validate`. |

## Files

| Path | Used by | Access |
|---|---|---|
| `DIR/catalog.yaml` | `validate` | read |
| `$XDG_CONFIG_HOME/pantry/catalogs.yaml` | `catalog list` | read, created on first run |

When `XDG_CONFIG_HOME` isn't set, Pantry uses `~/.config`.
