# Install CLIs

This guide shows how to install a CLI, run it, and remove it. CLIs
upgrade the same way skills do, so [Install skills](install-skills.md)
covers the rest. For where the files go, see [Installs](installs.md).

## Install a CLI

1. List the CLIs in your catalogs:

   ```sh
   pantry list --type cli
   ```

2. Read the CLI's `caveats`. They name what it needs, such as other
   programs, and any setup command to run after installing:

   ```sh
   pantry show CATALOG/CLI
   ```

3. Install it:

   ```sh
   pantry install CATALOG/CLI
   ```

4. Read the plan, then type `y` to install. The plan shows the folder
   and the command:

   ```
   install team/standup
     from: the catalog team at 063cd8d, components/standup
     into: /home/you/.local/share/pantry/cli/standup (command: /home/you/.local/bin/standup)
   ```

## Run it

Type its name, such as `standup`. When Pantry printed a note that the
command's folder isn't on your `PATH`, either run it by its full path,
or add the folder to `PATH` in your shell's startup file, such as
`~/.zshrc`:

```sh
export PATH="$HOME/.local/bin:$PATH"
```

To put commands somewhere else, set `PANTRY_BIN_DIR` before you install.
Pantry records where it put each command, so `upgrade` and `uninstall`
find it without the variable.

## Remove a CLI

Run `pantry uninstall CATALOG/CLI`. Pantry deletes the folder and the
command. Files the CLI wrote elsewhere, such as its config, stay.
