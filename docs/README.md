# Pantry documentation

Start with the tutorial if you're new to Pantry. Use the guides for a
task, the reference to look something up, and the design page to learn
why Pantry works the way it does.

## Tutorial

- [Getting started](getting-started.md): install Pantry, write a catalog,
  let `pantry validate` find a mistake in it, follow the catalog, and
  install a skill from it.

## How-to guides

- [Write a catalog](write-a-catalog.md): add stored, referenced, and
  planned entries, check the catalog on every push, and publish a browse
  page.
- [Manage your catalogs](manage-catalogs.md): follow catalogs from git or
  a directory, update them, find entries, and stop following them.
- [Install skills](install-skills.md): install into one tool or both,
  replace a folder, keep skills current, and remove skills, including
  ones you changed.
- [Install agents](install-agents.md): install an agent, and find it in
  each tool.
- [Install hooks](install-hooks.md): install a hook, approve it in
  Codex, check it in Claude Code, and remove it.
- [Install CLIs](install-clis.md): put a CLI on your PATH, set it up,
  and remove it.
- [Use a manifest](use-a-manifest.md): list the components you want in
  one file, set up a second machine from it, and remove an entry.
- [Change an entry that comes from upstream](change-upstream-entries.md):
  store a copy of a referenced entry, see how it differs from upstream,
  and find upstream changes.
- [Release a new version](release.md): for maintainers. Tag a release,
  build the arm64 macOS binary on a Mac when GitHub doesn't, and update
  the Homebrew tap.

## Reference

- [Command-line reference](cli.md): every command, its output, and its
  exit codes.
- [Install script](install-script.md): what `install.sh` does, its
  environment variables, its messages, and its exit codes.
- [Catalog format](catalog-format.md): every field and rule in
  `catalog.yaml`.
- [Installs](installs.md): where `pantry install` puts skills and CLIs, what it
  copies, the checks it runs, how `status` and `upgrade` work, the
  manifest, and the install record.
- [Subscriptions](subscriptions.md): the file that lists the catalogs you
  follow, the state file, the cache, and how the `catalog` commands
  change them.

## Explanation

- [Design](design.md): why entries are stored, referenced, or planned,
  how licenses travel, why the checks work the way they do, how Pantry
  fetches catalogs and edits your files, where installs go, how installs
  stay current, how the manifest works, why the
  browse page is one static file, and how releases are built.

## Keeping these docs current

A change that adds or changes behavior updates the docs in the same
commit:

- a new command or option goes in [cli.md](cli.md)
- a new catalog field or rule goes in [catalog-format.md](catalog-format.md)
- a new decision or tradeoff goes in [design.md](design.md)
- a change to a Pantry file, such as the subscriptions file or the state
  file, goes in [subscriptions.md](subscriptions.md), or in
  [installs.md](installs.md) for installs
- a change to what a user types or sees updates the tutorial and guides
  that show it

Every command output shown in these docs comes from running the command
at the commit that changes it.
