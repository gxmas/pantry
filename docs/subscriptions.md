# Subscriptions

The catalogs you use are listed in one file you can edit by hand. Pantry
keeps what it fetched apart from that list, so the list can be copied or
synced between machines and everything else rebuilt from it.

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
- A catalog name uses lowercase letters, digits, and hyphens, like the
  `name` a catalog suggests for itself.
- Each catalog has exactly one of:
  - `url`: a git repository, as a full URL with scheme and host, e.g.
    `https://github.com/gxmas/pantry-catalog`. Pantry fetches it with git.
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

## When Pantry goes online

Only `pantry catalog add` and `pantry catalog update` fetch. `list`, `show`
and `install` read the commit recorded in the state file, so they work
offline and give the same answer until the next update. If the cache is
deleted, Pantry fetches the recorded commit again.
