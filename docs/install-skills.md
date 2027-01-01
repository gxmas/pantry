# Install skills

This guide shows how to install a skill into Claude Code and Codex, keep
it current, and remove it. For every option and message, see the
[command-line reference](cli.md#pantry-install). For where the files go
and what Pantry checks, see [Installs](installs.md).

## Install a skill

1. Find the entry, and check that its `works with` line lists your tool:

   ```sh
   pantry show staples/tldr
   ```

2. Install it:

   ```sh
   pantry install staples/tldr
   ```

3. Read the plan. It shows where the skill comes from and each folder it
   goes into. Type `y` to install.

To install several skills, name them all: `pantry install tldr
plain`. If any of them fails a check, Pantry installs none of them.

Some skills need another skill installed first. `pantry show` lists them
on its `requires` line. `plain` requires `tldr`, so install them
together or install `tldr` first.

To install from a script, add `--yes`. Pantry doesn't ask.

## Install into one tool

Add `--tool`:

```sh
pantry install staples/tldr --tool codex
```

Without `--tool`, Pantry installs into every tool in the entry's
`works_with` that it finds on your machine.

## Keep a manifest up to date

If you have a manifest, `~/.config/pantry/manifest.yaml`, Pantry adds
each entry you install to it and removes each entry you uninstall. With
`--tool`, it keeps the entry's `tools` list up to date too. For a one-off
install that the manifest shouldn't list, add `--no-manifest`:

```sh
pantry install staples/tldr --no-manifest
```

See [the command-line reference](cli.md#install-and-the-manifest) for
what Pantry changes in the file.

## Use Claude Code with XDG folders

If Pantry warns that `~/.claude` doesn't exist but
`$XDG_CONFIG_HOME/claude` does, set `CLAUDE_CONFIG_DIR` to that folder in
your shell profile:

```sh
export CLAUDE_CONFIG_DIR="$XDG_CONFIG_HOME/claude"
```

Claude Code and Pantry both read the variable, so skills go where Claude
Code loads them.

## Replace a skill folder you already have

If Pantry says a folder exists and Pantry didn't install it, the skill
came from somewhere else.

1. Check what's in the folder, and keep a copy if you need it.
2. Install with `--force`:

   ```sh
   pantry install staples/tldr --force
   ```

## Keep your skills current

1. Fetch the latest catalogs:

   ```sh
   pantry catalog update
   ```

2. See which skills have an update:

   ```sh
   pantry status
   ```

3. Upgrade them all:

   ```sh
   pantry upgrade
   ```

   Or name the ones you want: `pantry upgrade staples/tldr`.

4. Read the plan. It shows the old and the new commit for each skill.
   Type `y` to upgrade.

Pantry skips a skill whose files you changed, and says so. To replace
your changes with the new version, keep a copy of anything you need, then
name the skill with `--force`:

```sh
pantry upgrade staples/tldr --force
```

## Remove a skill

```sh
pantry uninstall staples/tldr
```

To remove it from one tool only, add `--tool codex`.

If Pantry says the folder changed since it installed it, it lists each
changed, added, or deleted file and removes nothing. Keep any change you
want, then run the command again with `--force`.
