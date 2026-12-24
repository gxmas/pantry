# Pantry documentation

Start with the tutorial if you're new to Pantry. Use the guides for a
task, the reference to look something up, and the design page to learn
why Pantry works the way it does.

## Tutorial

- [Getting started](getting-started.md): build Pantry, write a catalog,
  and let `pantry validate` find a mistake in it.

## How-to guides

- [Write a catalog](write-a-catalog.md): add stored, referenced, and
  planned entries, and check the catalog on every push.

## Reference

- [Command-line reference](cli.md): every command, its output, and its
  exit codes.
- [Catalog format](catalog-format.md): every field and rule in
  `catalog.yaml`.
- [Subscriptions file](subscriptions.md): the file that lists the
  catalogs you follow.

## Explanation

- [Design](design.md): why entries are stored, referenced, or planned,
  how licenses travel, and why the checks work the way they do.

## Keeping these docs current

A change that adds or changes behavior updates the docs in the same
commit:

- a new command or option goes in [cli.md](cli.md)
- a new catalog field or rule goes in [catalog-format.md](catalog-format.md)
- a new decision or tradeoff goes in [design.md](design.md)
- a change to what a user types or sees updates the tutorial and guides
  that show it

Every command output shown in these docs comes from running the command
at the commit that changes it.
