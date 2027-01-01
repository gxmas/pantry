# Subscriptions

The catalogs you follow are listed in one file, which you can edit by
hand. Pantry keeps what it fetched in two other places.
[Design](design.md#your-files) explains the split.

| File | Holds | Written by |
|---|---|---|
| `$XDG_CONFIG_HOME/pantry/catalogs.yaml` | the subscriptions file: each catalog's name, location, and branch to follow | you, `pantry catalog add`, `pantry catalog remove`, and `pantry sync` |
| `$XDG_STATE_HOME/pantry/catalogs.yaml` | the state file: the commit fetched for each catalog | Pantry only |
| `$XDG_CACHE_HOME/pantry/catalogs/NAME/` | the cache: a git clone of each catalog with a `url` | Pantry only. Safe to delete. |

When an `XDG_*` variable isn't set, Pantry uses its XDG default:
`~/.config`, `~/.local/state`, or `~/.cache`.

## The subscriptions file

```yaml
format: 1
catalogs:
  staples:
    url: https://github.com/gxmas/pantry-catalog
    ref: main
  mine:
    path: ~/code/my-catalog
```

- `format`: required. Must be `1`. When it's missing, Pantry reports that
  and checks the rest as format 1. When it's another value, Pantry reports
  only that, since a newer format may hold fields this version doesn't
  know.
- `catalogs`: required. A mapping from catalog name to location. May be
  empty. Order doesn't matter.
- A catalog name uses lowercase letters, digits, and hyphens, and starts
  with a letter or a digit.
- Each catalog has exactly one of `url` and `path`:
  - `url`: a git repository, as a full URL with a scheme and a host, such
    as `https://github.com/gxmas/pantry-catalog`. The one form without a
    host is `file:///absolute/path`, for a repository on this machine. A
    URL can't contain spaces.
  - `ref`: optional, and only with `url`. The branch or tag to follow.
    Without it, Pantry follows the repository's default branch.
  - `path`: a catalog directory on this machine, absolute or starting with
    `~/`. Pantry reads it in place and never fetches it.
- Unknown fields are errors at every level, and so is a key written twice.

The rules have these consequences:

- A URL in scp form, such as `git@github.com:owner/repo`, isn't a full
  URL. Write `ssh://git@github.com/owner/repo` instead.
- Only `~/` is expanded. `~other/x` is a relative path, so it's an error.
- Pantry reports a `ref` next to a `path`, a bad catalog name, an unknown
  field, and a repeated key at the key. It reports other bad values at
  the value.

Pantry checks this file each time it reads it. It reports problems in the
same `FILE:LINE:COLUMN: error: MESSAGE` form as `pantry validate`, and
changes nothing until they're fixed.

### First run

When the subscriptions file doesn't exist, Pantry creates it with one
catalog:

```yaml
format: 1
catalogs:
  staples:
    url: https://github.com/gxmas/pantry-catalog
    ref: main
```

Removing `staples` leaves the file in place, so `staples` doesn't come
back. Deleting the file brings back this default.

Pantry 0.5.0 and earlier named this catalog `official`. A file written
by those versions keeps that name. It's the same catalog, and Pantry
records installs under the name you gave, so keep the name to keep
`status` and `upgrade` working for what you installed.

## The state file

Pantry writes the whole file each time. Don't edit it.

```yaml
format: 1
catalogs:
  staples:
    commit: 3f9c2a7d0b1e4f5a6c8d9e0f1a2b3c4d5e6f7a8b
    url: https://github.com/gxmas/pantry-catalog
    ref: main
```

It lists each catalog with a `url` that Pantry has fetched: the full
hash of the commit fetched, and the `url` and `ref` it was fetched from.
`ref` is left out when the catalog has none. When you change a catalog's
`url` or `ref` in the subscriptions file, Pantry treats the catalog as
not fetched until the next update. A missing file means nothing has been
fetched. Pantry treats a file it can't read the same way, and writes a
new one on the next add or update.

## How the commands change these files

`pantry catalog add`, `remove`, and `update` change the three places
above. The [command-line reference](cli.md#pantry-catalog-add) gives
their options and output.

### Adding

`pantry catalog add LOCATION` takes a URL or a directory:

- A location that contains `://` is a URL, and follows the `url` rules.
- Any other location is a directory. Pantry expands a leading `~/`, and
  makes a relative directory absolute against the current directory.
- `--ref` sets the branch or tag to follow. It isn't allowed with a
  directory.

Pantry checks the catalog before it adds it:

1. For a URL, Pantry clones the latest commit of the ref into a new
   folder in the cache. For a directory, Pantry reads the directory.
2. Pantry runs the same checks as `pantry validate`. When the catalog has
   problems, Pantry deletes the clone, reports the problems, and adds
   nothing.
3. Pantry takes the name from the first of these that exists: `--name`,
   the catalog's own `name`, and the last part of the URL or directory
   without a trailing `.git`. When the name breaks the naming rule, or
   another catalog has it, Pantry deletes the clone and adds nothing.
4. Pantry reads the subscriptions file again, since you may have edited
   it during the clone. When the file now has problems, or now has a
   catalog with the name, Pantry adds nothing and reports it.
5. For a URL, Pantry moves the clone to `NAME/` in the cache and records
   its commit in the state file.
6. Pantry adds the catalog to the subscriptions file as it is now, so
   your edit stays.

When `--name` is given, Pantry checks it before it clones anything.

### Removing

`pantry catalog remove NAME` deletes the catalog from the subscriptions
file, its commit from the state file, and its folder from the cache. It
never deletes a `path` catalog's directory.

### Updating

`pantry catalog update` updates every catalog. `pantry catalog update
NAME...` updates only the named ones, in name order. When a name is
unknown, Pantry updates nothing.

For each catalog with a `url`:

1. Pantry fetches the latest commit of its ref into its cache folder.
   When the cache folder is missing, Pantry clones the catalog again.
2. Pantry runs the same checks as `pantry validate` on that commit.
3. When the catalog passes, Pantry records the new commit, with the
   `url` and `ref`. When it has problems, Pantry puts the cache folder
   back at the recorded commit, fetching that commit again from the
   recorded `url` when the folder was missing. Pantry keeps that commit
   and reports the problems. A bad push to a catalog doesn't change what
   you have.
4. When there is no recorded commit, or Pantry can't get it back,
   Pantry deletes the cache folder and the recorded commit. The catalog
   is then not fetched.

A catalog with a `path` has nothing to fetch, and Pantry says so.

### How Pantry edits the subscriptions file

Pantry reads the file again just before it writes, and edits the file as
it is then. When the file has problems at that point, Pantry writes
nothing. When a catalog to remove is no longer in the file, Pantry
leaves the file alone.

To add a catalog, Pantry appends a block at the end of the file, indented
like the catalogs already there. To remove one, Pantry deletes the
catalog's lines. Every other line stays as it was, comments included.

Pantry reads the edited text back before it writes it. It rewrites the
whole file instead, and drops its comments, in these cases:

- `catalogs` is written in flow style, such as `catalogs: {}`.
- `catalogs` isn't the last key in the file.
- The removed catalog was the last one. The new file holds
  `catalogs: {}`.
- The edited text doesn't read back as the expected list of catalogs.

## When Pantry goes online

Only `pantry catalog add`, `pantry catalog update`, and `pantry sync`
fetch catalogs. `pantry sync` fetches the ones it follows for the first
time, and the others only with `--update`.
`pantry catalog list`, `pantry list`, and `pantry show` read only the
files on disk. `pantry list` and `pantry show` read each catalog at the
commit recorded in the state file, so they give the same answer until the
next update. The planned `pantry install` will do the same.
