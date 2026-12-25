# Subscriptions

The catalogs you follow are listed in one file, which you can edit by
hand. Pantry keeps what it fetched in separate files.
[Design](design.md#your-files) explains the split.

| File | Holds | Written by |
|---|---|---|
| `$XDG_CONFIG_HOME/pantry/catalogs.yaml` | your catalogs: name, location, branch to follow | you, or `pantry catalog add` and `remove` |
| `$XDG_STATE_HOME/pantry/catalogs.yaml` | the commit last fetched for each catalog | Pantry only |
| `$XDG_CACHE_HOME/pantry/catalogs/<name>/` | the fetched copy | Pantry only. Safe to delete |

When an `XDG_*` variable isn't set, Pantry uses the XDG default:
`~/.config`, `~/.local/state`, `~/.cache`.

## The subscriptions file

```yaml
format: 1
catalogs:
  official:
    url: https://github.com/gxmas/pantry-catalog
    ref: main
  mine:
    path: ~/code/my-catalog
```

- `format`: required. Must be `1`. When it's missing, Pantry reports that
  and checks the rest as format 1. When it's another value, Pantry reports
  only that, since a newer format may hold fields this version doesn't
  know.
- `catalogs`: required. A mapping from catalog name to its location. May be
  empty. Order doesn't matter.
- A catalog name uses lowercase letters, digits, and hyphens, and starts
  with a letter or digit, like the
  `name` a catalog suggests for itself.
- Each catalog has exactly one of:
  - `url`: a git repository, as a full URL with scheme and host, e.g.
    `https://github.com/gxmas/pantry-catalog`. The one URL without a host
    is a local repository, written `file:///absolute/path`. A URL can't
    contain spaces. Pantry fetches the repository with git.
    `ref` is optional: the branch or tag to follow. Without it, Pantry
    follows the repository's default branch.
  - `path`: a catalog directory on this machine, absolute or starting with
    `~/`. Pantry reads it in place, with no fetching, so every edit shows
    up right away. `ref` isn't allowed with `path`.
- Unknown fields are errors at every level, and so is a key written twice.

Some details the rules above imply:

- A URL in scp form, such as `git@github.com:owner/repo`, isn't a full
  URL. Write `ssh://git@github.com/owner/repo` instead.
- Only `~/` is expanded. `~other/x` is a relative path, so it's an error.
- A `ref` next to a `path`, a bad catalog name, an unknown field, and a
  repeated key are each reported at the key. Other bad values are
  reported at the value.

Pantry checks this file whenever it reads it, and reports problems in the
same `file:line:column: error: message` form as `pantry validate`.

## First run

When `$XDG_CONFIG_HOME/pantry/catalogs.yaml` doesn't exist, Pantry creates
it with one catalog:

```yaml
format: 1
catalogs:
  official:
    url: https://github.com/gxmas/pantry-catalog
    ref: main
```

Removing `official` leaves the file in place, so it doesn't come back.
Deleting the whole file resets to this default.

## Adding, removing, and updating catalogs

`pantry catalog add`, `remove`, and `update` change this file and the two
beside it. [The command-line reference](cli.md#pantry-catalog-add) gives
their options and output.

### Adding

`pantry catalog add LOCATION` takes a URL or a directory.

- A URL is anything containing `://`. It follows the `url` rules above.
- Anything else is a directory. A relative directory is made absolute
  against the current directory, and `~/` is expanded.
- `--ref` sets the branch or tag to follow. It isn't allowed with a
  directory.

Pantry checks the catalog before adding it:

1. For a URL, Pantry clones the repository at the latest commit of the
   ref into the cache. For a directory, Pantry reads it in place.
2. Pantry runs the same checks as `pantry validate`. When the catalog has
   problems, Pantry adds nothing, deletes the clone, and reports them.
3. Pantry picks the name from the first of these that exists: `--name`,
   the catalog's own `name`, and the last part of the URL or directory,
   without a trailing `.git`. The name must use lowercase letters,
   digits, and hyphens, and start with a letter or digit. When it doesn't, or when another catalog already
   has that name, Pantry adds nothing and asks for `--name`.
4. Pantry adds the catalog to the subscriptions file and, for a URL,
   records the fetched commit in the state file.

The subscriptions file gets a new block at its end, indented like the
catalogs already there, so the rest of the file, comments included, stays
as it was. When `catalogs` is written in flow style (`{...}`) or isn't the
last key in the file, Pantry rewrites the whole file instead, which drops
its comments.

### Removing

`pantry catalog remove NAME` deletes the catalog's lines from the
subscriptions file, its commit from the state file, and its folder from
the cache. The rest of the subscriptions file stays as it was. When the
removed catalog was the last one, or the file uses flow style, Pantry
rewrites the whole file instead, with `catalogs: {}` when none are left.

### Updating

`pantry catalog update` updates every catalog that has a `url`.
`pantry catalog update NAME...` updates only those. For each one:

1. Pantry fetches the latest commit of its ref.
2. Pantry runs the same checks as `pantry validate` on it.
3. When the catalog passes, Pantry records the new commit. When it has
   problems, Pantry keeps the commit it had and reports the problems, so
   a bad push to a catalog doesn't break your setup.

A catalog with a `path` has nothing to fetch, and Pantry says so. When its
cache folder is missing, Pantry clones the catalog again.

## The state file

`$XDG_STATE_HOME/pantry/catalogs.yaml`, or `~/.local/state/pantry/catalogs.yaml`
when the variable isn't set. Pantry writes it whole each time. Don't edit
it.

```yaml
format: 1
catalogs:
  official:
    commit: 3f9c2a7d0b1e4f5a6c8d9e0f1a2b3c4d5e6f7a8b
```

It lists each catalog with a `url` that Pantry has fetched, and the full
commit hash fetched. A missing file means nothing has been fetched.

## When Pantry goes online

Only `pantry catalog add` and `pantry catalog update` fetch. `list`, `show`
and `install` read the commit recorded in the state file, so they work
offline and give the same answer until the next update. If the cache is
deleted, Pantry fetches the recorded commit again.
