# Install hooks

This guide shows how to install a hook into Claude Code and Codex,
approve it in Codex, and remove it. Hooks upgrade the same way skills
do, so [Install skills](install-skills.md) covers the rest. For where
the files go, see [Installs](installs.md).

## Install a hook

1. List the hooks in your catalogs:

   ```sh
   pantry list --type hook
   ```

2. Check that the hook's `works with` line lists your tool:

   ```sh
   pantry show CATALOG/HOOK
   ```

3. Install it:

   ```sh
   pantry install CATALOG/HOOK
   ```

4. Read the plan, then type `y` to install. The plan shows each folder
   the hook goes into, one per tool:

   ```
   install demo/guard-rm
     from: the catalog demo at 4c8d02a, components/guard-rm
     into: /home/you/.claude/skills/guard-rm (claude-code)
           /home/you/.codex/pantry/hooks/guard-rm (codex)
   ```

   For Codex, Pantry also adds the hook to `~/.codex/hooks.json`, after
   your own hooks, and reminds you to approve it:

   ```
   note: Codex runs demo/guard-rm only after you approve it: start Codex and trust it under "Hooks need review", or use /hooks
   ```

## Approve the hook in Codex

Codex doesn't run a hook until you trust it.

1. Start Codex. It shows "Hooks need review" and lists the new hook.
2. Choose to trust the hooks and continue. To decide later, continue
   without trusting them, and use `/hooks` when you're ready.

Codex asks again after each `pantry upgrade` of the hook, because its
command or matcher changed.

## Check that Claude Code loads the hook

Claude Code loads the hook as a plugin named `HOOK@skills-dir`, with
nothing to approve. Start a new session if Claude Code was running
during the install.

- Run `/plugin` and look for `guard-rm@skills-dir`.
- Run `/hooks` to see the hook under its event, such as `PreToolUse`.

When neither shows the hook, run `/status`. If it lists `Enterprise
managed settings`, your organization may block plugins in the skills
folder. Ask your administrator.

## Remove a hook

Run `pantry uninstall CATALOG/HOOK`. Pantry deletes the hook's folders
and removes only its own entries from `~/.codex/hooks.json`.

Codex records each approval by the hook's place in `hooks.json`. When
your own hooks come after the removed one, they move up, and Codex asks
you to approve them again. Pantry says so:

```
note: Codex will ask you to approve 1 PreToolUse hook again, because its place in hooks.json changed
uninstalled demo/guard-rm from claude-code, codex
```

## Undo Pantry's last change to hooks.json

Before each change, Pantry copies `~/.codex/hooks.json` to
`~/.codex/hooks.json.pantry-backup`. To put the file back as it was:

```sh
cp ~/.codex/hooks.json.pantry-backup ~/.codex/hooks.json
```

Then run `pantry status`. An install whose entries are no longer in
`hooks.json` as Pantry wrote them shows `changed`.
