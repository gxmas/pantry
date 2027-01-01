# Proposal: manifests

Status: agreed design, not built. When the feature ships, its parts move
into [design.md](design.md), [cli.md](cli.md), and
[installs.md](installs.md), and this page goes away.

## The problem

Catalogs are for the people who write components. A catalog says where
each component comes from, which version it is, and how it installs.

A user has no file that says which components they want. Today they
follow catalogs in `catalogs.yaml` and run `pantry install` one entry at a
time. What they chose exists only in which catalogs they follow and in
the install record. To set up a second machine, they repeat every step.

A manifest is the user's list of the components they want. Each line
names an entry in a catalog and adds nothing to it. A catalog never
knows who lists its entries. Catalog authors edit catalogs, and users
edit manifests.

## The manifest file

`$XDG_CONFIG_HOME/pantry/manifest.yaml`, or
`~/.config/pantry/manifest.yaml` when the variable isn't set.

```yaml
format: 1
catalogs:
  staples: https://github.com/gxmas/pantry-catalog
  team: {url: https://git.example.com/team/catalog, ref: main}
components:
  - staples/tldr
  - team/standup
  - name: team/code-reviewer
    tools: [claude-code]
```

- `format`: required. Must be `1`, and Pantry handles a missing or
  unknown value the way it does for a catalog.
- `catalogs`: maps a short name to a catalog location. A location is a
  URL, or a block with `url` and `ref`, or a block with `path`.
- `components`: each item is `CATALOG/ENTRY`, or a block with `name` and
  optional `tools`.
- Unknown fields are errors.

## `pantry sync`

`pantry sync` makes the machine match the manifest. It prints a plan,
asks, and then adds catalogs, installs, upgrades, and uninstalls. `--yes`
skips the question. `--file PATH` reads another manifest.

## Decisions

### A manifest names catalogs by URL

Each user picks their own catalog names, so `staples/tldr` on one
machine can be `gx/tldr` on another. `requires` stays inside one catalog
for the same reason. A manifest that used local names couldn't move to
another machine or go to another person.

So the manifest gives each catalog's URL, and its short names mean
something only inside the manifest. Pantry matches each URL to a catalog
the user follows, whatever the user named it.

- A `path` catalog is allowed. `sync` warns that the manifest won't work
  on another machine.
- When the manifest gives no `ref`, it accepts the one the user follows.
  A catalog the user doesn't follow yet is followed at its default branch.
- When the manifest gives a `ref` and the followed catalog's differs, `sync`
  reports the conflict and changes nothing for that catalog.

### The manifest sits on top of the subscriptions file

`catalogs.yaml` stays. The manifest doesn't replace it.

- `sync` follows each catalog the manifest needs that the user doesn't
  follow yet, and shows that step in the plan. When the manifest's short
  name is taken by another catalog, Pantry picks a free name.
- Catalogs the user follows but the manifest doesn't use stay followed,
  because the user may still browse them.
- Removing the last entry from a catalog doesn't unfollow it.

### Removing an entry uninstalls it

The manifest says what the user wants, so an entry that leaves the
manifest leaves the machine at the next `sync`, with two limits:

- `sync` removes only installs it made. An install made with
  `--no-manifest`, or before the manifest existed, stays.
- Uninstall's rules still apply. When the user edited an install's
  files, `sync` skips it with a note, unless `--force` is given.

Pantry records which installs came from the manifest in a new state
file, `$XDG_STATE_HOME/pantry/manifest-installs.yaml`, not in
`installed.yaml`. Pantry 0.7.0 and earlier treat an `installed.yaml`
holding an unknown field as empty, and their next install rewrites it
without the user's other installs. CLIs went into `installed-cli.yaml`
for the same reason.

### `install` and `uninstall` edit the manifest

When a manifest exists, `pantry install` adds each entry it installs to
the manifest, and adds the entry's catalog when the manifest doesn't
list it. `pantry uninstall` removes the entry from the manifest.
`--no-manifest` leaves the manifest as it is, for a one-off install. The
manifest then stays the one record of what the user wants.

Pantry edits the manifest line by line, as it edits `catalogs.yaml`, so
the user's comments and layout survive.

When no manifest exists, `install` and `uninstall` work as they do
today and don't create one. A user who wants a manifest runs
`pantry manifest init`, which writes one that lists every current
install, with the catalogs they come from. It also records those
installs as coming from the manifest, so removing one from the manifest
later uninstalls it. `manifest init` refuses when
a manifest already exists. Pantry only writes a manifest when the user
asks for one, so a user who never wants a manifest never gets one.

### No pinning in the first version

An entry in the manifest installs what its catalog holds at the commit
Pantry last fetched. Two machines that fetched on different days can get
different versions. Pantry never compares `version` strings, so a pin
would have to be a catalog commit or a lock file. The first version
follows the catalogs. A lock file can come later, if teams need
identical setups.

### One failing entry doesn't stop the rest

`pantry install a b c` installs nothing when one entry fails a check.
For a manifest of thirty entries, one broken entry would then block the
other twenty-nine. So `sync` installs every entry that passes its checks,
reports the others, and exits with code 2. Each entry still installs all
or nothing, into every tool or none.

| Code | Meaning |
|---|---|
| 0 | The machine matches the manifest. |
| 1 | Nothing changed: the manifest has problems, a check failed for every entry, or you didn't confirm. |
| 2 | Some entries changed and others didn't. Pantry lists the ones that didn't, with the reason. |

`install` and `upgrade` already use 1 for "nothing was done," so a
script can tell a partial `sync` apart from one that did nothing.

### `sync` adopts matching hand installs

When the manifest lists an entry that is already installed from the same
catalog entry, but not by the manifest, `sync` records the install as
coming from the manifest. It doesn't reinstall it, and upgrades it when
the catalog has a newer version. Otherwise removing the entry from the
manifest later would leave the install in place, and the manifest would
no longer decide what is installed. An install of the same entry name
from another catalog isn't adopted, and follows install's rule: `sync`
reports it and replaces it only with `--force`.

### `sync` matches each entry's tools

After `sync`, an entry is installed in the tools the manifest asks for.
Adding a tool to `tools`, or dropping the list, installs the entry into
the missing tools, even when it's already installed elsewhere. Without
`tools`, a tool that a catalog adds to `works_with` gets the entry at the
next `sync` that sees the updated catalog.

Dropping a tool from `tools` uninstalls the entry from that tool, with the
limits that apply to removing an entry: only installs the manifest made,
and no edited files without `--force`. This follows the manifest only.
When a catalog drops a tool from `works_with`, or a tool is no longer
found on the machine, `sync` leaves that install alone.

`install --tool` and `uninstall --tool` keep the entry's `tools` list up
to date, so the next `sync` doesn't undo them.

## Cases that follow current rules

- **The entry changed in its catalog.** When the entry is removed,
  retired, or planned, `sync` reports it and leaves any install of it
  alone. When it's deprecated, `sync` warns and names `replaced_by`, and
  doesn't switch to the replacement. When it's broken, `sync` skips it
  unless `--force` is given.
- **`requires`.** When a listed entry requires an entry the manifest
  doesn't list, `sync` refuses that entry and names the one to add.
  Pantry doesn't install what the user didn't name.
- **Two catalogs, one entry name.** Both entries would install into the
  same folder, so checking the manifest fails.
- **The same entry listed twice.** Pantry installs it once.
- **Tools.** Without `tools`, an entry installs into every tool in its
  `works_with` that Pantry finds. When a listed tool isn't on the
  machine, `sync` skips it with a note, because a shared manifest will
  reach machines without it.
- **Fetching.** `sync` goes online to follow new catalogs and to fetch
  upstream files for referenced entries. It updates catalogs the user
  already follows only with `--update`.
- **Folders Pantry didn't create.** `sync` never replaces one without
  `--force`, as `install` doesn't.

## Left for later

- Several manifests at once, such as a team manifest and a personal one.
  `--file PATH` covers reading another file for now.
- Reading a manifest from a URL.
- Manifests for one project. Pantry installs only user-wide today.
- A lock file.
