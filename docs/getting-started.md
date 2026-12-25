# Getting started: write and check your first catalog

In this tutorial you build Pantry from source, write a catalog with one
skill in it, and let `pantry validate` find a mistake in it. It takes
about ten minutes, most of it the first build.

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

## See the catalogs you follow

1. List your catalogs:

   ```sh
   pantry catalog list
   ```

   On the first run, Pantry creates `~/.config/pantry/catalogs.yaml` with
   the default catalog in it, and lists it:

   ```
   official  https://github.com/gxmas/pantry-catalog (main) not fetched
   ```

1. Fetch the catalogs:

   ```sh
   pantry catalog update
   ```

   Pantry clones the default catalog, checks it, and prints the commit it
   fetched:

   ```
   official: updated to cec9076
   ```

   The commit you see is likely newer. Run `pantry catalog list` again,
   and the line ends with `at` and the same commit.

## Next steps

- [Write a catalog](write-a-catalog.md) covers stored entries, licenses,
  and running `pantry validate` in CI.
- [Catalog format](catalog-format.md) lists every field and rule.
- [Design](design.md) explains why entries are stored, referenced, or
  planned.
