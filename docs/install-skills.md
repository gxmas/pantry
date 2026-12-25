# Install skills

This guide shows how to install a skill into Claude Code and Codex, and
how to remove it. For every option and message, see the
[command-line reference](cli.md#pantry-install). For where the files go
and what Pantry checks, see [Installs](installs.md).

## Install a skill

1. Find the entry, and check that its `works with` line lists your tool:

   ```sh
   pantry show official/restate
   ```

2. Install it:

   ```sh
   pantry install official/restate
   ```

3. Read the plan. It shows where the skill comes from and each folder it
   goes into. Type `y` to install.

To install several skills, name them all: `pantry install restate
unslop`. If any of them fails a check, Pantry installs none of them.

To install from a script, add `--yes`. Pantry doesn't ask.

## Install into one tool

Add `--tool`:

```sh
pantry install official/restate --tool codex
```

Without `--tool`, Pantry installs into every tool in the entry's
`works_with` that it finds on your machine.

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
   pantry install official/restate --force
   ```

## Get a newer version of an installed skill

1. Fetch the latest catalogs:

   ```sh
   pantry catalog update
   ```

2. Install the skill again. Pantry replaces the folder when you haven't
   changed its files.

## Remove a skill

```sh
pantry uninstall official/restate
```

To remove it from one tool only, add `--tool codex`.

If Pantry says the folder changed since it installed it, it lists each
changed, added, or deleted file and removes nothing. Keep any change you
want, then run the command again with `--force`.
