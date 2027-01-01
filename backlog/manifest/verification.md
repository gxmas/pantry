# Manifest: verification plan

This page checks the work against the manifest proposal, now part of
[docs/design.md](../../docs/design.md#the-manifest), not against
what the code ends up doing. Write the tests from the proposal, and mark
anything it doesn't settle with a `SPEC GAP:` comment, as
`test/Pantry/InstallSpec.hs` does. The checks below are planned. None has
been run.

## Resources and limits

- The tests are hspec, run with `cabal test all --test-show-details=direct`,
  which is what CI runs. Git catalogs are scratch repositories reached through
  `file://localhost/...` URLs, as in `test/Pantry/InstallFixtures.hs`. No
  network is needed.
- The check against an older Pantry needs the Pantry 0.7.0 release binary
  from GitHub. When it can't be downloaded, the byte comparison of
  `installed.yaml` stands in for it.
- Moving a manifest to a second machine is simulated with two XDG roots whose
  subscriptions files give the same URL different local names.
- No test here shows whether Codex asks to approve hooks again after `sync`
  moves them, or whether Claude Code loads what `sync` installed. Those need a
  manual run of each tool. Private catalogs that need credentials aren't
  covered.

## Requirements and checks

| Requirement | Check and what passing looks like |
|---|---|
| The manifest file is checked like a catalog | One fixture per problem: no `format`, an unknown `format`, an unknown field, a malformed `CATALOG/ENTRY`, an entry naming a catalog that `catalogs` doesn't declare, and two entries with the same name from different catalogs. Each problem is reported with its line and column, and one file with several problems reports all of them in one run. With an unknown `format`, that's the only problem reported. |
| Catalogs match by URL, not name | Root A follows the URL as `staples` and root B follows it as `gx`. Both run `sync` on the same manifest and end up with the same installs. Neither subscriptions file changes. |
| A branch mismatch is reported | The manifest's `ref: dev` differs from the subscription's `main`. `sync` reports the conflict, installs nothing from that catalog, and leaves `catalogs.yaml` byte-identical. With no `ref` in the manifest, there's no conflict, and `sync` uses the subscription as it is. |
| `sync` follows catalogs it needs | The manifest names a URL the user doesn't follow. The plan shows the catalog to follow, and after confirming, `catalogs.yaml` has the new block with the user's comments still there. When the short name is taken by another URL, Pantry picks a free name. Catalogs the manifest doesn't use stay followed. |
| Plan first, then confirm | Answering no changes nothing on disk: compare hashes of the state folder, config folder, and tool folders before and after. `--yes` skips the question. `--file PATH` reads that file and leaves the default manifest alone. |
| Running `sync` twice changes nothing | After a successful `sync`, a second `sync` has an empty plan, exits 0, and writes nothing, judged by file hashes and modification times. This catches a `sync` that reinstalls everything every time. |
| `sync` matches each entry's tools | With X installed in Claude Code only, add `codex` to its `tools`: `sync` installs it into Codex. Drop `codex`: `sync` removes the Codex copy only. An edited copy, or one made with `--no-manifest`, stays. Without `tools`, adding a tool to `works_with` installs into it. Dropping one from `works_with` removes nothing. |
| `install --tool` and `uninstall --tool` keep `tools` current | After each, `sync` has an empty plan. |
| `sync` upgrades | Move the catalog to a commit that changes one entry. `sync` upgrades that entry only. An entry whose files were edited is skipped with a note, and `--force` replaces it. |
| One failing entry doesn't block the rest | A manifest with three good entries and one broken one. The three are installed and recorded, the broken one is reported with its reason, and `sync` exits 2. The failed entry leaves no folder, no record, and no Codex hook groups. |
| Exit codes | 0 when the machine matches the manifest. 1 when nothing changed: the manifest has problems, every entry failed, or the user didn't confirm. 2 when some entries changed and others didn't. |
| `sync` adopts matching hand installs | Install X by hand with `--no-manifest`, then add X to the manifest. `sync` records X in `manifest-installs.yaml` and leaves X's files untouched, with the same hashes and modification times. Remove X from the manifest and `sync` again: X is uninstalled. When X is installed from another catalog instead, `sync` reports the conflict and changes nothing without `--force`. |
| Removing an entry uninstalls it, only if the manifest made it | Install X through `sync` and Y with `--no-manifest`, then remove both from the manifest. `sync` uninstalls X and leaves Y, folder and record. With X's files edited, X is skipped with a note, and `--force` removes it. |
| The "came from the manifest" record stays out of `installed.yaml` | After `sync`, `manifest-installs.yaml` holds the records. `installed.yaml` is byte-identical to what a plain `pantry install` of the same entries writes. The Pantry 0.7.0 binary runs `pantry status` on that state folder and lists every install. |
| Catalogs already followed aren't fetched | Follow a `file://` catalog, then delete the repository it came from. `sync` still works from the cache. `sync --update` reports the fetch failure. |
| `install` and `uninstall` edit the manifest | With a manifest present, `install X` adds `CATALOG/X`, plus a catalog block when the manifest lacks one, and records X as coming from the manifest. `uninstall X` removes the line and the record. `--no-manifest` changes neither. Installing from a `path` catalog writes a `path` block and warns that the manifest won't work on another machine. |
| No manifest means no change from today | The whole existing test suite passes with no test edited, and `install` and `uninstall` create no manifest file. |
| `manifest init` | Installs from a git catalog and a `path` catalog. The written manifest lists each install once, with the tools it's in, and declares each catalog by URL or `path`. Every listed install is recorded as coming from the manifest. A `sync` straight after has an empty plan. A second `init` refuses and leaves the file byte-identical. |
| Edits keep comments | With a manifest holding comments, blank lines and an unusual order, `install` and `uninstall` change only the affected lines. Forcing the fallback, when the edited text doesn't read back as the expected manifest, rewrites the whole file, and the result still parses. |
| Existing rules still apply under `sync` | A retired, removed, or planned entry is reported and its install stays. A deprecated entry warns and names `replaced_by`, and `sync` doesn't switch to it. A broken entry is skipped, and installs with `--force`. An entry whose requirement isn't listed is refused, and the message names the entry to add. The same entry listed twice installs once. A listed tool missing from the machine is skipped with a note. A folder Pantry didn't create isn't replaced without `--force`. |
| Docs | `docs/cli.md` has `sync`, `manifest init`, `--no-manifest`, and their exit codes. `docs/installs.md` has the state file and the manifest file. `docs/design.md` has the decisions. The proposal page is deleted. Each command output shown in the docs comes from running the command. Checked by review. |

## What passing tests won't show

- A message saying "installed" doesn't prove the install happened. Each check
  reads the files on disk and the records, not Pantry's output.
- A passing existing suite only shows that nothing broke. It says nothing
  about the new behavior.
- The 0.7.0 check covers only the install record. It doesn't test how 0.7.0
  behaves when a manifest file exists. It should ignore the file, because it
  never reads it.
