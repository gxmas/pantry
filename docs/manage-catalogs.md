# Manage your catalogs

This guide shows how to follow a catalog, keep it up to date, find
entries in it, and stop following it. For every option and message, see
the [command-line reference](cli.md). For the files these commands
change, see [Subscriptions](subscriptions.md).

To add or update a catalog from a URL, you need `git` installed. It uses
your usual git setup, so private repositories work the same way they do
with `git clone`.

## Follow a catalog from git

1. Add the catalog by its URL:

   ```sh
   pantry catalog add https://github.com/owner/repo
   ```

   Pantry clones the repository, checks the catalog, and prints its name
   and the commit it fetched.

2. If Pantry says the name is taken or isn't valid, choose a name:

   ```sh
   pantry catalog add https://github.com/owner/repo --name team
   ```

To follow a branch or tag other than the default branch, add `--ref`:

```sh
pantry catalog add https://github.com/owner/repo --ref stable
```

For SSH, write the URL as `ssh://git@github.com/owner/repo`. The short
form `git@github.com:owner/repo` isn't accepted.

## Follow a catalog in a directory

Use a directory for a catalog you're writing. Pantry reads it in place,
so each edit shows up right away, and there is nothing to update.

```sh
pantry catalog add ~/code/my-catalog
```

## Get the latest commits

1. Update every catalog:

   ```sh
   pantry catalog update
   ```

   To update only some, name them: `pantry catalog update official team`.

2. Read the line for each catalog. If a line says `kept`, the latest
   commit of that catalog has problems. Pantry keeps using the commit it
   had, and lists the problems below the line. Tell the catalog's
   maintainers, and run the update again after they fix it.

## Find an entry

1. List the entries that match what you need:

   ```sh
   pantry list --tool codex --ready
   ```

   To narrow further, add `--catalog`, `--type`, or `--category`.

2. Show one entry in full:

   ```sh
   pantry show official/restate
   ```

   If only one catalog has an entry by that name, the bare name works:
   `pantry show restate`.

If `pantry list` notes that a catalog isn't fetched yet or that its
fetched copy is missing, run `pantry catalog update`. If it reports that
a catalog in a directory has problems, fix them in that directory. The
problems use the same form as `pantry validate`.

## Stop following a catalog

```sh
pantry catalog remove team
```

Pantry deletes the catalog's fetched copy. A catalog in a directory
stays on disk.

## Get the default catalog back

- If you removed only `official`, add it again:

  ```sh
  pantry catalog add https://github.com/gxmas/pantry-catalog --ref main
  ```

- To start over with only the default catalog, delete
  `~/.config/pantry/catalogs.yaml`. Pantry writes the default file on the
  next run.

## Edit the list by hand

You can edit `~/.config/pantry/catalogs.yaml` in any editor. Run
`pantry catalog list` afterwards. If the file has a mistake, Pantry
prints the line and column of each problem. Run `pantry catalog update`
to fetch any catalog you added by hand.

## Fix a broken fetched copy

Delete the catalog's folder in `~/.cache/pantry/catalogs/`, then run
`pantry catalog update`. Pantry clones the catalog again.
