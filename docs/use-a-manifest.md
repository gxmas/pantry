# Use a manifest

A manifest is one file that lists the components you want and the
catalogs they come from. This guide shows how to start one, set up a
second machine from it, and remove an entry. For every option and
message, see [`pantry sync`](cli.md#pantry-sync) and
[`pantry manifest init`](cli.md#pantry-manifest-init). For the file's
fields, see [Installs](installs.md#the-manifest).

The manifest is `~/.config/pantry/manifest.yaml`, or
`$XDG_CONFIG_HOME/pantry/manifest.yaml` when that variable is set.

## Start a manifest

1. Write one from what you have installed:

   ```sh
   pantry manifest init
   ```

   With `tldr` and `plain` installed from the default catalog, you see:

   ```
   wrote /home/you/.config/pantry/manifest.yaml: 2 components from 1 catalog
   ```

2. Open the file. Each entry is on its own line:

   ```yaml
   # The components you want, written by pantry manifest init.
   format: 1
   catalogs:
     staples:
       url: https://github.com/gxmas/pantry-catalog
       ref: main
   components:
     - staples/plain
     - staples/tldr
   ```

If Pantry notes that a catalog is a folder, the manifest won't work on
another machine. Put that catalog in a git repository and follow it by
its URL first.

You can also write the file by hand, then run `pantry sync`. Pantry
installs what's missing, and adopts the entries you already installed
from the same catalogs.

## Add an entry

Install it as usual. Pantry adds it to the manifest:

```sh
pantry install staples/write-skill --tool codex
```

After the install, you see:

```
installed staples/write-skill for codex
updated the manifest, /home/you/.config/pantry/manifest.yaml
```

Because of `--tool`, the new lines name the tool:

```yaml
  - name: staples/write-skill
    tools: [codex]
```

For an install that the manifest shouldn't list, add `--no-manifest`.

## Set up a second machine

1. [Install Pantry](../README.md#install) on the second machine.

2. Copy `manifest.yaml` to `~/.config/pantry/` there. You can keep it in a
   dotfiles repository.

3. Sync:

   ```sh
   pantry sync --update
   ```

   `--update` fetches the manifest's catalogs that you already follow.
   You need it the first time, because Pantry follows `staples` from the
   start but hasn't fetched it.

4. Read the plan, then type `y`:

   ```
   staples: updated to 6c1dba8
   install staples/plain
     from: the catalog staples at 6c1dba8, components/plain
     into: /home/you/.claude/skills/plain (claude-code)
           /home/you/.agents/skills/plain (codex)
   install staples/tldr
     from: the catalog staples at 6c1dba8, components/tldr
     into: /home/you/.claude/skills/tldr (claude-code)
           /home/you/.agents/skills/tldr (codex)
   install staples/write-skill
     from: the catalog staples at 6c1dba8, components/write-skill
     into: /home/you/.agents/skills/write-skill (codex)
   Sync? [y/N] y
   installed staples/plain for claude-code, codex
   installed staples/tldr for claude-code, codex
   installed staples/write-skill for codex
   ```

5. Run `pantry sync` again to check. When the machine matches the
   manifest, you see `nothing to sync`.

When the manifest names other catalogs, the plan starts with a `follow`
block for each, and your yes covers their entries too.

A manifest doesn't pin versions. Each machine gets what its catalogs held
when it last fetched them. To bring a machine up to date, run
`pantry sync --update` there.

## Remove an entry

1. Delete the entry's line from the manifest, such as `- staples/plain`.
   If it was the last one, write `components: []`.

2. Sync, read the plan, and type `y`:

   ```sh
   pantry sync
   ```

   ```
   uninstall staples/plain
     from: /home/you/.claude/skills/plain (claude-code)
           /home/you/.agents/skills/plain (codex)
   Sync? [y/N] y
   uninstalled staples/plain from claude-code, codex
   ```

3. Copy the changed manifest to your other machines, and run
   `pantry sync` on each.

`pantry uninstall staples/plain` does the first two steps in one: it
uninstalls the entry and takes it out of the manifest.

`sync` uninstalls only what came from the manifest. An entry you installed
with `--no-manifest` stays.

## Fix an entry that sync skips

When `pantry sync` can't do everything, it does the rest, says why it left
an entry alone, and exits with code 2. For a skill whose files you
changed, you see this before the plan:

```
note: skipped staples/tldr: its files changed since Pantry installed it; use --force to replace or delete them
  changed: SKILL.md
```

Keep a copy of any change you want, then run `pantry sync --force`.
`--force` applies to every entry in the plan, so read the plan before you
type `y`.
