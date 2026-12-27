# Write a catalog

This guide shows how to start a catalog, add each kind of entry, check
the catalog on every push, and publish a page that lists its entries. For each field and rule, see
[Catalog format](catalog-format.md).

## Start the catalog

1. Create a git repository with a `catalog.yaml` at its root:

   ```yaml
   format: 1
   name: my-team

   categories:
     explanation: Help you understand code, decisions, goals, or ideas.
     writing: Improve or produce prose.

   components: []
   ```

   `name` is the short name users get when they add your catalog. Use
   lowercase letters, digits, and hyphens, and start with a letter or
   digit.

2. Add a `LICENSE` file at the root. Entries you write in the catalog
   itself use it.

## Add an entry

How an entry installs depends on two fields, `path` and `source.commit`.
Pick the kind that fits.

### Point at upstream without changes (referenced)

Use a referenced entry when you take a component from another repository
as it is. Install fetches it from upstream at the commit you pin.

```yaml
  - name: sharpen
    type: skill
    category: writing
    status: ready
    works_with: [claude-code, codex]
    invocation: manual
    description: Rewrites your prompt to ask for a deeper version of the task.
    source:
      license: MIT
      repo: https://github.com/cursor/plugins
      path: pstack/skills/sharpen
      commit: bf0c7cd80abdbf7fe47b634978a7d1b4071f71a7
```

- `source.commit` must be the full 40-character hash.
- `source.license` must be an SPDX license expression, such as `MIT` or
  `MIT OR Apache-2.0`.

### Keep a copy in the catalog (stored)

Use a stored entry when you change a component, or write your own.

1. Put the files in a folder of the catalog, such as `components/restate/`.
2. Put a `LICENSE` file in that folder. For a copy, use the upstream
   license file. For your own component, use the catalog's license.
3. Add the entry with `path`:

   ```yaml
     - name: restate
       type: skill
       category: explanation
       path: components/restate
       status: ready
       works_with: [claude-code, codex]
       invocation: manual
       description: Has the agent say back what it thinks you want and why.
       source:
         license: MIT
         repo: https://github.com/cursor/plugins
         path: pstack/skills/in-your-own-words
         commit: 37a77f767cd0a409a746e00bff005f6a9166d218
         name: in-your-own-words
         note: The copy renames the skill from in-your-own-words to restate.
   ```

   - For a copy, `source.commit` is the upstream commit the copy started
     from. Your changes are the difference between upstream at that commit
     and the folder.
   - Use `source.note` to say why the copy differs.
   - For a component you wrote, leave out `source`.

### Add an agent

An agent is one file per tool: `agent.md` for Claude Code and
`agent.toml` for Codex.
[Agent files](catalog-format.md#agent-files) gives what each must hold.

To keep a copy in the catalog:

1. Put the files in a folder, such as `components/code-reviewer/`, with
   a `LICENSE` file. Add only the files for the tools you list in
   `works_with`.
2. Set `name` in each file to the entry's name.
3. Add the entry with `type: agent` and `path`, as for a stored skill.

To point at an agent that is one file upstream, set `source.path` to
that file. A `.md` file needs `works_with: [claude-code]`, and a `.toml`
file needs `works_with: [codex]`. When the `name` inside the file
differs from the entry's name, set `source.name` to it:

```yaml
  - name: code-reviewer
    type: agent
    category: review
    status: ready
    works_with: [claude-code]
    invocation: auto
    description: Reviews your changes for bugs before you commit.
    source:
      license: MIT
      repo: https://github.com/example/agents
      path: agents/review-bot.md
      commit: 0123456789abcdef0123456789abcdef01234567
      name: review-bot
```

Pantry checks the upstream file when someone installs it, not when you
run `pantry validate`.

### Add a hook

A hook is a `hooks/hooks.json` file in the format of a Claude Code
plugin, plus the scripts it runs.
[Hook files](catalog-format.md#hook-files) gives what the file must hold
and which folders a hook can't have.

To keep a copy in the catalog:

1. Put `hooks/hooks.json`, the scripts, and a `LICENSE` file in a
   folder, such as `components/guard-rm/`. Keep the scripts out of
   `bin/`, such as in `scripts/`.
2. In each command, find the scripts through
   `"${CLAUDE_PLUGIN_ROOT}"`, such as
   `"${CLAUDE_PLUGIN_ROOT}"/scripts/guard.sh`.
3. Add the entry with `type: hook` and `path`, as for a stored skill.
   List `codex` in `works_with` only when the hook uses events and
   fields Codex has.

To point at the hooks of an upstream Claude Code plugin, set
`source.path` to the plugin's folder. Pantry installs only the hooks and
the files they run, not the plugin's skills, agents, or MCP servers.
Pantry checks the upstream `hooks/hooks.json` when someone installs it,
not when you run `pantry validate`.

### Add a CLI

A CLI is a program people install on their PATH and run by name.
[CLI files](catalog-format.md#cli-files) gives the folder's layout.

To keep a copy in the catalog:

1. Put the program in `bin/`, named after the entry, such as
   `components/standup/bin/standup`, and make it executable:

   ```sh
   chmod +x components/standup/bin/standup
   ```

   Git keeps the executable bit when you commit.
2. Put the files it reads beside it, and a `LICENSE` file. Have the
   program find them from its own path, such as
   `"$(dirname "$0")/../prompt.md"`, because Pantry runs it from the
   folder it installs it in.
3. Add the entry with `type: cli` and `path`, as for a stored skill.
   List in `works_with` the tools it runs with.

Pantry runs nothing when it installs. If the program needs setup, such
as a config file, give it a command for that, such as `standup setup`,
and say so in `caveats`.

Pantry 0.6.0 and earlier list a CLI but don't install it. If people
following your catalog may have an older Pantry, start the entry's
`caveats` with the version it needs, such as `Needs Pantry 0.7.0 or
later.`

### List something you plan to add (planned)

Leave out `path`, `status`, and `source.commit`. The entry shows up in the
catalog but can't be installed.

## Check the catalog

1. Run `pantry validate` in the catalog directory:

   ```sh
   pantry validate
   ```

2. Fix each line it reports, then run it again until you see
   `./catalog.yaml: valid`.

## Check the catalog on every push

Copy the workflow from the default catalog,
[`.github/workflows/validate.yml`](https://github.com/gxmas/pantry-catalog/blob/main/.github/workflows/validate.yml),
into the same path in your repository. On every push to `main` and on
every pull request, it downloads the Linux binary of the latest Pantry
release, checks its checksum, and runs `pantry validate .`.

The workflow uses the latest release because that's what people who
follow your catalog install. When a new release adds a check that your
catalog fails, CI fails on the next push. Fix the catalog before you
push to the branch your users follow.

## Try your catalog before you publish it

1. Follow the catalog from its directory:

   ```sh
   pantry catalog add ~/code/my-team-catalog
   ```

   Pantry runs the same checks as `pantry validate`, and adds nothing if
   the catalog has problems. It reads the directory in place, so each
   edit shows up right away.

2. See your entries the way users will:

   ```sh
   pantry list --catalog my-team
   pantry show my-team/restate
   ```

   `pantry list` prints each `description` on one line, uncut, so keep
   descriptions short.

3. After you publish the catalog, follow the published copy instead:

   ```sh
   pantry catalog remove my-team
   pantry catalog add https://github.com/my-org/my-team-catalog
   ```

Users who follow your catalog get a new commit when they run
`pantry catalog update`. If the new commit fails the checks, they keep
the previous one, so check the catalog in CI before you push to the
branch they follow.

## Publish a browse page

`pantry site` builds one HTML page that lists every entry, with the
commands to follow the catalog and install each entry.

1. Build the page:

   ```sh
   pantry site --repo-url https://github.com/my-org/my-team-catalog
   ```

   Pantry checks the catalog first, and writes `_site/index.html`. With
   `--repo-url`, the page shows the command to follow the catalog and
   links each stored entry to its folder.

2. Open `_site/index.html` in a browser to check it.

3. Add `_site/` to `.gitignore`.

To publish the page on every push to `main`, copy the "Build the browse
page" and upload steps, and the `deploy` job, from the default catalog's
[workflow](https://github.com/gxmas/pantry-catalog/blob/main/.github/workflows/validate.yml).
Then, in your repository's **Settings**, under **Pages**, set
**Source** to **GitHub Actions**.

If your default branch isn't `main`, add `--ref` with its name, so the
links to stored entries point at the right branch.
