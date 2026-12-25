# Getting started: write a catalog and install from it

In this tutorial you build Pantry from source, write a catalog with one
skill in it, and let `pantry validate` find a mistake in it. Then you
fetch the default catalog, follow your own, browse the entries of both,
and install your skill into Claude Code. It takes about fifteen minutes,
most of it the first build.

You need GHC 9.10.3, cabal 3.14 or later, and git. `ghcup` installs the
first two.

## Build Pantry

1. Clone the repository and build it:

   ```sh
   git clone https://github.com/gxmas/pantry.git
   cd pantry
   cabal build
   ```

   The first build downloads and compiles the dependencies. Later builds
   take seconds.

2. Make a `pantry` command for this shell session:

   ```sh
   alias pantry="$(cabal list-bin pantry)"
   ```

3. Check that it runs:

   ```sh
   pantry --version
   ```

   You see the version:

   ```
   0.1.0.0
   ```

## Write a catalog

A catalog is a directory with a `catalog.yaml` in it.

1. Go back to the directory above `pantry` and create a catalog directory:

   ```sh
   cd ..
   mkdir my-catalog
   ```

2. Create `my-catalog/catalog.yaml` with this content:

   ```yaml
   format: 1
   name: mine

   categories:
     writing: Improve or produce prose.

   components:
     - name: sharpen
       type: skill
       category: writing
       works_with: [claude-code]
       invocation: manual
       description: Rewrites your prompt to ask for a deeper version of the task.
   ```

   The entry has no `path` and no `source.commit`, so it's a planned
   entry: listed, but not installable yet.

3. Check the catalog:

   ```sh
   pantry validate my-catalog
   ```

   You see:

   ```
   my-catalog/catalog.yaml: valid
   ```

## Point the entry at upstream, with a mistake

1. Add these lines to the end of the `sharpen` entry. Keep the indentation
   at four spaces, in line with `description:`. The license is misspelled
   on purpose.

   ```yaml
       status: ready
       source:
         license: MTI
         repo: https://github.com/cursor/plugins
         path: pstack/skills/sharpen
         commit: bf0c7cd80abdbf7fe47b634978a7d1b4071f71a7
   ```

   With `source.commit` set and no `path`, the entry is now referenced:
   install will fetch the skill from upstream at that commit. A referenced
   entry needs a `status`, which is why you added one.

2. Check the catalog again:

   ```sh
   pantry validate my-catalog
   ```

   You see the line and column of the mistake:

   ```
   my-catalog/catalog.yaml:16:16: error: "license": unknown SPDX license "MTI" (SPDX license list v3.29.0)
   ```

   `pantry validate` exits with code 1 when it finds a problem, so scripts
   and CI can stop on it.

3. Change `MTI` to `MIT` and check once more. You see
   `my-catalog/catalog.yaml: valid`.

## Follow catalogs

Pantry keeps a list of the catalogs you follow. It starts with one, the
default catalog.

1. List your catalogs:

   ```sh
   pantry catalog list
   ```

   On the first run, Pantry creates `~/.config/pantry/catalogs.yaml` with
   the default catalog in it. You see:

   ```
   official  https://github.com/gxmas/pantry-catalog (main) not fetched
   ```

2. Fetch the default catalog:

   ```sh
   pantry catalog update
   ```

   Pantry clones the catalog with git, checks it, and prints the commit it
   fetched:

   ```
   official: updated to cec9076
   ```

   You likely see a newer commit than the `cec9076` in this tutorial.

3. Follow the catalog you wrote:

   ```sh
   pantry catalog add my-catalog
   ```

   Pantry checks the catalog and names it `mine`, from the `name` in its
   `catalog.yaml`. You see the full path of your directory:

   ```
   added mine: /home/you/my-catalog
   ```

4. List your catalogs again:

   ```sh
   pantry catalog list
   ```

   You see both. The default catalog now shows the commit Pantry fetched:

   ```
   mine      /home/you/my-catalog
   official  https://github.com/gxmas/pantry-catalog (main) at cec9076
   ```

## Browse the entries

1. List the entries in all your catalogs:

   ```sh
   pantry list
   ```

   Each entry shows as `CATALOG/ENTRY`. Your `sharpen` is next to the
   default catalog's:

   ```
   NAME              TYPE   STATUS  TOOLS              DESCRIPTION
   mine/sharpen      skill  ready   claude-code        Rewrites your prompt to ask for a deeper version of the task.
   official/restate  skill  ready   claude-code,codex  Has the agent say back what it thinks you want and why, so you can correct it before it starts.
   official/sharpen  skill  ready   claude-code,codex  Rewrites your prompt to ask for a deeper version of the task, not a bigger one.
   official/unslop   skill  ready   claude-code,codex  Removes AI-sounding patterns from writing.
   ```

2. Show your entry in full:

   ```sh
   pantry show sharpen
   ```

   Two catalogs have a `sharpen`, so Pantry asks which one:

   ```
   error: "sharpen" is in more than one catalog; name one of: mine/sharpen, official/sharpen
   ```

3. Name the catalog too:

   ```sh
   pantry show mine/sharpen
   ```

   You see every field of the entry. `install from` says where a future
   `pantry install` will get it: upstream, at the pinned commit.

   ```
   mine/sharpen
     description:     Rewrites your prompt to ask for a deeper version of the task.
     type:            skill
     category:        writing
     status:          ready
     works with:      claude-code
     invocation:      manual
     catalog:         mine in /home/you/my-catalog
     install from:    upstream at bf0c7cd
     upstream:        https://github.com/cursor/plugins pstack/skills/sharpen
     upstream commit: bf0c7cd80abdbf7fe47b634978a7d1b4071f71a7
     license:         MIT
   ```

## Install your skill

You need Claude Code installed, so that `~/.claude` exists. If you
already have a skill folder named `sharpen`, Pantry refuses to replace
it, and you can skip this section.

1. Install the skill:

   ```sh
   pantry install mine/sharpen
   ```

   Pantry fetches the skill from upstream at the pinned commit, shows
   where it comes from and where it goes, and asks:

   ```
   install mine/sharpen
     from: https://github.com/cursor/plugins pstack/skills/sharpen at bf0c7cd
     into: /home/you/.claude/skills/sharpen (claude-code)
   Install? [y/N]
   ```

2. Type `y` and press Enter. You see:

   ```
   installed mine/sharpen for claude-code
   ```

3. List the installed folder:

   ```sh
   ls ~/.claude/skills/sharpen
   ```

   You see the skill and the license Pantry copied in from upstream:

   ```
   LICENSE
   SKILL.md
   ```

   In a new Claude Code session, `/sharpen` runs the skill.

## Clean up

1. Remove the skill:

   ```sh
   pantry uninstall mine/sharpen
   ```

   You see `uninstalled mine/sharpen from claude-code`.

2. Stop following your catalog:

   ```sh
   pantry catalog remove mine
   ```

   You see `removed mine`. The `my-catalog` directory stays on disk.

## Next steps

- [Write a catalog](write-a-catalog.md) covers stored entries, licenses,
  and running `pantry validate` in CI.
- [Manage your catalogs](manage-catalogs.md) covers adding catalogs from
  git, following a branch, updates, and finding entries.
- [Install skills](install-skills.md) covers choosing a tool, replacing
  an existing folder, and removing skills you changed.
- [Design](design.md) explains why entries are stored, referenced, or
  planned.
