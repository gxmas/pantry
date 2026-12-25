# Write a catalog

This guide shows how to start a catalog, add each kind of entry, and
check the catalog on every push. For each field and rule, see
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

Until Pantry publishes release binaries, CI builds it from source. Copy
the workflow from the default catalog,
[`.github/workflows/validate.yml`](https://github.com/gxmas/pantry-catalog/blob/main/.github/workflows/validate.yml),
into the same path in your repository. It builds Pantry from
`gxmas/pantry` `main` and runs `pantry validate .` on every push to `main`
and on every pull request. The first run takes about three minutes.

## Try your catalog before you publish it

To follow a catalog from a directory on your machine, add it to
`~/.config/pantry/catalogs.yaml` with `path`:

```yaml
format: 1
catalogs:
  official:
    url: https://github.com/gxmas/pantry-catalog
    ref: main
  my-team:
    path: ~/code/my-team-catalog
```

Pantry reads a `path` catalog in place, so every edit shows up right away.
Run `pantry catalog list` to confirm it's there.
