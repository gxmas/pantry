# Manifest: PR slices

Ten PRs, in order. Merging any prefix of them leaves `main` building and
passing its tests. Each section is a prompt to paste into a fresh
coding-agent session.

The slices assume `installRecordFile` and `cliRecordFile` are the only things
that write into `takeDirectory (dirsState dirs)`, so `manifest-installs.yaml`
can go there without a name clash.

```text
DEPENDENCY MAP
PR 1  Manifest file: types, parser, checks         depends on: none
PR 2  Manifest line edits                          depends on: 1
PR 3  Manifest-installs state file                 depends on: none (parallel with 1, 2)
PR 4  Match a manifest to the subscriptions        depends on: 1 (parallel with 2, 3)
PR 5  Plan a sync (no command yet)                 depends on: 3, 4
PR 6  pantry sync: follow, install, upgrade, adopt depends on: 5
PR 7  pantry sync uninstalls removed entries       depends on: 6
PR 8  install and uninstall edit the manifest      depends on: 2, 3, 4 (parallel with 5, 6, 7)
PR 9  pantry manifest init                         depends on: 2, 5 (parallel with 6, 7, 8)
PR 10 Docs cutover, delete the proposal            depends on: 1 to 9

Every PR: the spec is docs/manifest-proposal.md, and the acceptance checks are
in issues/manifest/verification.md. Write tests from the spec, not from the
code, and mark anything the spec doesn't settle with a "SPEC GAP:" comment, as
test/Pantry/InstallSpec.hs does. New library modules go in exposed-modules and
new test modules in the test-suite's other-modules in pantry.cabal
(test/Spec.hs uses hspec-discover). Follow the rule in docs/README.md: a change
to behavior updates the docs in the same commit.
PRs 6, 8 and 9 each add a constructor to Command in src/Pantry/Cli.hs. When
they run in parallel, the one that merges later rebases on the others.
Verify every PR with: cabal test all --test-show-details=direct


=== PR 1: Manifest file: types, parser, checks ===

Goal:
Add src/Pantry/Manifest.hs, which reads and checks the manifest file at
$XDG_CONFIG_HOME/pantry/manifest.yaml, defined in the "The manifest file"
section of docs/manifest-proposal.md. Model it on src/Pantry/Subscriptions.hs:
the same HsYAML decoding through Pantry.Yaml, positioned Diagnostics from
Pantry.Diagnostic, and the same format handling: a missing format is reported
and the rest is checked as format 1, and an unknown format is the only problem
reported. If docs/manifest-proposal.md and issues/ aren't on main yet, commit
them in this PR. Add test/Pantry/ManifestSpec.hs, with fixtures under
test/fixtures/manifest-*.

Contract / Interface:
  module Pantry.Manifest
    ( Manifest (..), ManifestCatalog (..), ManifestComponent (..)
    , manifestFile, readManifest, parseManifest ) where

  data Manifest = Manifest
    { manifestCatalogs   :: [ManifestCatalog]      -- sorted by short name
    , manifestComponents :: [ManifestComponent]    -- in file order
    }
  data ManifestCatalog = ManifestCatalog
    { mcName     :: Text               -- short name, meaningful only in this file
    , mcLocation :: Pantry.Subscriptions.Location   -- reuse GitUrl / LocalPath
    }
  data ManifestComponent = ManifestComponent
    { compCatalog :: Text              -- a short name from manifestCatalogs
    , compEntry   :: Text
    , compTools   :: Maybe [Tool]      -- Nothing: every tool found
    , compPos     :: Pos               -- where the item starts, for messages
    }
  manifestFile  :: IO FilePath        -- getXdgDirectory XdgConfig "pantry" </> "manifest.yaml"
  readManifest  :: FilePath -> IO (Either [Diagnostic] (Maybe Manifest))
                                       -- Right Nothing when the file doesn't exist.
                                       -- Never creates the file.
  parseManifest :: FilePath -> FilePath -> BL.ByteString -> Either [Diagnostic] Manifest
                                       -- path for messages, home for "~/", bytes

Checks, all reported in one run with line and column: unknown fields at every
level; a catalog short name that isn't a safe name (the same rule as catalog
names); a location written as a URL string, a block with url and optional ref,
or a block with path, with exactly one of url and path; a component written as
CATALOG/ENTRY or as a block with name and optional tools; a component whose
CATALOG isn't in catalogs; an unknown tool; and two components with the same
ENTRY from different catalogs. The same CATALOG/ENTRY listed twice isn't an
error. Keep one copy.

Out of scope:
- Writing or editing the manifest file (PR 2).
- Matching catalogs to catalogs.yaml, or reading any catalog (PR 4).
- Any CLI command or flag.
- Warning about path catalogs. That warning belongs to sync (PR 6).

Constraints:
- No existing module changes behavior. Only pantry.cabal and new files change.
- Every value stays text (failsafe schema), as in the other parsers.

Verify:
- ManifestSpec has one fixture per problem in the list above, and asserts each
  diagnostic's line and column, plus one fixture with several problems that
  asserts all of them in one run.
- A fixture using all three location forms and both component forms parses to
  the expected Manifest value.
- readManifest on a missing path returns Right Nothing and creates no file.


=== PR 2: Manifest line edits ===

Goal:
Add functions to src/Pantry/Manifest.hs that edit the manifest text line by
line, keeping the user's comments and layout, the same way appendSubscription
and deleteSubscription in src/Pantry/Subscriptions.hs edit catalogs.yaml. Each
edit parses its result with parseManifest. When the result doesn't read back
as the expected Manifest, the edit renders the whole file from the Manifest
value instead. Extend test/Pantry/ManifestSpec.hs.

Contract / Interface:
  renderManifestFile :: Manifest -> Text
  appendManifestCatalog   :: ManifestCatalog   -> Text -> Maybe Text
  appendManifestComponent :: ManifestComponent -> Text -> Maybe Text
  deleteManifestComponent :: Text -> Text -> Text -> Maybe Text   -- catalog, entry, file
  editManifest :: FilePath -> (Manifest -> Manifest) -> (Text -> Maybe Text) -> IO (Either [Diagnostic] ())
    -- Reads the file, applies the line edit, checks it reads back as
    -- (f old), and falls back to renderManifestFile (f old) otherwise.
    -- Writes beside the file and renames into place.
  emptyManifestText :: Text   -- "format: 1\ncatalogs: {}\ncomponents: []\n"

Out of scope:
- Deciding when to edit. No command calls these yet (PRs 8 and 9).
- Deleting catalogs from the manifest. Nothing in the spec removes one.
- Sorting or reformatting lines the edit doesn't touch.

Constraints:
- The bytes outside the edited lines stay identical.
- The file is never half written: write a temporary file and rename it.

Verify:
- With a fixture holding comments, blank lines, quoted keys and an unusual
  order: append a catalog, append a component, delete a component. Each result
  differs from the input only in the affected lines (compare line lists), and
  parses to the expected Manifest.
- For a fixture the line edit can't handle, editManifest falls back to
  renderManifestFile, and the result parses.
- renderManifestFile round-trips through parseManifest, tested with QuickCheck
  or a table of values.


=== PR 3: Manifest-installs state file ===

Goal:
Add src/Pantry/ManifestState.hs, which reads and writes
manifest-installs.yaml beside installed.yaml, in takeDirectory (dirsState dirs).
The file records which installs came from the manifest. It is a separate file
because Pantry 0.7.0 and earlier treat an installed.yaml holding an unknown
field as empty, and rewrite it without the user's other installs. Add
test/Pantry/ManifestStateSpec.hs.

Contract / Interface:
  module Pantry.ManifestState
    ( Managed (..), managedFile, readManaged, writeManaged
    , addManaged, removeManagedFolders ) where

  data Managed = Managed
    { managedFolder  :: FilePath   -- identifies the install. A folder holds one install.
    , managedCatalog :: Text       -- local catalog name, as in Installed
    , managedEntry   :: Text
    } deriving (Eq, Ord, Show)

  managedFile :: Dirs -> FilePath
  readManaged :: Dirs -> IO [Managed]        -- [] when missing or unreadable
  writeManaged :: Dirs -> [Managed] -> IO ()  -- sorted, whole file, temporary file then rename
  addManaged :: Dirs -> [Managed] -> IO ()    -- union, replacing the same folder
  removeManagedFolders :: Dirs -> [FilePath] -> IO ()

  File layout:
    format: 1
    installs:
      - folder: "/home/you/.claude/skills/tldr"
        catalog: "staples"
        entry: "tldr"

Out of scope:
- Calling these from install, uninstall or sync (PRs 6 to 9).
- Any change to installed.yaml, installed-cli.yaml, or the Installed type.
- Cleaning records whose folder no longer exists. Readers filter against
  readInstalls.

Constraints:
- installed.yaml and installed-cli.yaml stay byte-identical to what current
  code writes.

Verify:
- Round trip: write then read gives the same sorted list.
- addManaged replaces a record with the same folder.
- A missing file and an unparsable file both read as [].
- A test installs through runInstall, calls addManaged, and asserts that
  installed.yaml's bytes equal those of the same install made without
  addManaged.


=== PR 4: Match a manifest to the subscriptions ===

Goal:
Add src/Pantry/ManifestResolve.hs, a pure module that maps each catalog in a
Manifest to a catalog the user follows, by location rather than by name, as
the "A manifest names catalogs by URL" section of docs/manifest-proposal.md
describes. Add test/Pantry/ManifestResolveSpec.hs.

Contract / Interface:
  data CatalogMatch
    = Followed Text                 -- the local name in catalogs.yaml
    | ToFollow Text Location        -- a free local name to add it under, and the location
    | RefConflict Text (Maybe Text) (Maybe Text)
                                    -- local name, manifest ref, subscription ref
  data ResolvedComponent = ResolvedComponent
    { rcComponent :: ManifestComponent
    , rcLocalName :: Text           -- local catalog name, once followed
    }
  resolveManifest :: [Subscription] -> Manifest
                  -> (Map Text CatalogMatch, [ResolvedComponent], [ResolvedComponent])
    -- matches by manifest short name; components whose catalog is Followed or
    -- ToFollow; components whose catalog has a RefConflict
  sameLocation :: Location -> Location -> Bool
    -- GitUrl compares URLs after dropping a trailing "/" and ".git"; LocalPath
    -- compares normalised absolute paths. Refs are compared separately.
  freeName :: [Text] -> Text -> Text
    -- the preferred name if free, else name-2, name-3, and so on

Out of scope:
- Running git, adding catalogs, or touching any file (PR 6 does the adding).
- Reading catalogs or entries.
- Matching URLs across hosts or schemes, such as ssh versus https.

Constraints:
- Pure functions only, no IO.

Verify:
- The same manifest resolved against {staples -> URL} and against {gx -> URL}
  gives Followed "staples" and Followed "gx".
- A URL no one follows gives ToFollow with the manifest's short name, or with
  freeName's result when another URL has that name.
- The same URL with a different ref gives RefConflict, and its components land
  in the third list.
- sameLocation treats "https://h/r" and "https://h/r.git/" as equal.


=== PR 5: Plan a sync (no command yet) ===

Goal:
Add src/Pantry/Sync.hs with planSync, which compares a resolved manifest with
the machine and returns what pantry sync would do. It doesn't change anything.
It covers follow, install, upgrade, adopt and per-entry problems, as the
"pantry sync" and "Decisions" sections of docs/manifest-proposal.md describe.
It reuses planInstall and planOne from src/Pantry/Install.hs, installStatus
from src/Pantry/Upgrade.hs, and readManaged from Pantry.ManifestState. Add
test/Pantry/SyncSpec.hs, reusing the scratch-repository fixtures in
test/Pantry/InstallFixtures.hs (file://localhost URLs).

Contract / Interface:
  data SyncRequest = SyncRequest { syncForce :: Bool }
  data SyncPlan = SyncPlan
    { syncFollow    :: [(Text, Location)]       -- local name, location
    , syncInstall   :: [PlanItem]
    , syncUpgrade   :: [UpgradeItem]
    , syncAdopt     :: [Managed]                -- hand installs matching a listed entry
    , syncUninstall :: [Installed]              -- always [] in this PR; PR 7 fills it
    , syncSkipped   :: [(Text, SyncSkip)]       -- CATALOG/ENTRY, reason
    , syncNotes     :: [Text]                   -- missing tools, path catalog warning
    }
  data SyncSkip
    = SkipInstall [InstallProblem] | SkipUpgrade [UpgradeProblem]
    | SkipRefConflict (Maybe Text) (Maybe Text) | SkipNotFollowedYet
    | SkipEdited [FileChange] | SkipForeignInstall Text   -- the other catalog
  syncPlanIsEmpty :: SyncPlan -> Bool
  planSync :: Dirs -> Env -> SyncRequest -> Manifest -> IO SyncPlan

Rules:
- An entry whose catalog is ToFollow can't be planned until that catalog is
  fetched. planSync lists the catalog in syncFollow and the entry as
  SkipNotFollowedYet. PR 6 follows the catalogs, then calls planSync again.
- Per-entry isolation: call planInstall with every entry to install. Drop each
  entry named in a problem, plus every entry that requires a dropped one, and
  call it again until no problems are left. Dropped entries go in syncSkipped
  with their problems.
- An entry already installed from the same catalog entry: when it's in the
  managed records, upgrade it if it has an update. When it isn't, adopt it
  (syncAdopt), and also upgrade it if it has an update. An entry with the same
  name installed from another catalog is SkipForeignInstall, unless syncForce.
- Edited installs with an update are SkipEdited, unless syncForce.
- compTools narrows the tools. A listed tool that isn't on the machine adds a
  note and isn't a problem.
- A LocalPath catalog in the manifest adds a note that the manifest won't work
  on another machine.

Out of scope:
- Running anything, asking questions, or any CLI (PR 6).
- Uninstalls (PR 7).
- Fetching catalogs or calling updateCatalogs.

Constraints:
- planInstall, planUpgrade and runInstall keep their signatures and behavior.
  Existing tests pass unchanged.

Verify:
- Three good entries and one broken: three in syncInstall, one in syncSkipped.
- An entry requiring another that fails: both skipped, the requiring one with
  a reason naming the other.
- A hand-installed entry that's listed: in syncAdopt, not in syncInstall.
- The same name from another catalog: SkipForeignInstall.
- A fully synced machine: syncPlanIsEmpty is True.
- A manifest catalog no one follows: in syncFollow, with its entries
  SkipNotFollowedYet.


=== PR 6: pantry sync: follow, install, upgrade, adopt ===

Goal:
Add the pantry sync command to src/Pantry/Cli.hs (a new Sync constructor in
Command) and runSync to src/Pantry/Sync.hs. sync reads the manifest, follows
new catalogs with addCatalog from src/Pantry/Catalogs.hs, calls planSync
again, prints the plan, asks, then upgrades, installs, and records adopted and
newly installed entries with addManaged. Document the command, its options,
output and exit codes in docs/cli.md, and the manifest and state files in
docs/installs.md. Extend test/Pantry/SyncSpec.hs and add sync cases to
test/Pantry/CliSpec.hs.

Contract / Interface:
  Command: Sync { syncFile :: Maybe FilePath, syncYes :: Bool
                , syncForceFlag :: Bool, syncUpdate :: Bool }
  CLI: pantry sync [--file PATH] [--yes] [--force] [--update]
  runSync :: Dirs -> SyncPlan -> IO SyncResult
  data SyncResult = SyncResult
    { resultDone :: [Text], resultFailed :: [(Text, Text)] }  -- CATALOG/ENTRY, reason
  Exit codes: 0 when the machine matches the manifest; 1 when nothing changed
  (the manifest has problems, every entry failed, or the user didn't confirm);
  2 when some entries changed and others didn't.

Rules:
- No manifest file: print where sync looked, exit 1.
- --update calls updateCatalogs on the followed catalogs the manifest uses,
  before planning. Without it, sync fetches nothing except catalogs it follows
  for the first time and upstream sources for referenced entries.
- Following a catalog is part of the plan, and happens only after the user
  confirms. After following, call planSync again and show the new plan.
- Run each entry's runInstall separately, in requires order, so one failed
  copy affects only that entry.
- Answering no changes nothing on disk.

Out of scope:
- Uninstalling entries missing from the manifest (PR 7).
- Changing pantry install, uninstall, or any existing command (PR 8).
- A lock file or pinning.
- Reading a manifest from a URL.

Constraints:
- Existing commands and their exit codes don't change.
- installed.yaml stays readable by Pantry 0.7.0: no new fields.
- Non-interactive use: with --yes, sync never reads standard input.

Verify:
- Two XDG roots following the same file:// URL as "staples" and "gx": sync
  --yes installs the same entries in both, and neither catalogs.yaml changes.
- Answering no: hashes of the config, state and tool folders are identical
  before and after.
- Running sync --yes twice: the second run prints an empty plan, exits 0, and
  changes no file (compare hashes and modification times).
- One broken entry out of four: exit 2, three installed and recorded in
  manifest-installs.yaml, the broken one reported with its reason.
- Delete the upstream repository of a followed file:// catalog: sync still
  works, and sync --update reports the fetch failure.
- Manual check: download the Pantry 0.7.0 release binary, run
  `pantry status` against the test state folder after sync, and confirm it
  lists every install.


=== PR 7: pantry sync uninstalls removed entries ===

Goal:
Extend planSync and runSync in src/Pantry/Sync.hs so that an install recorded
in manifest-installs.yaml whose CATALOG/ENTRY is no longer in the manifest is
uninstalled, as the "Removing an entry uninstalls it" section of
docs/manifest-proposal.md describes. Use uninstall from src/Pantry/Install.hs,
and removeManagedFolders from Pantry.ManifestState. Update docs/cli.md.

Contract / Interface:
  SyncPlan.syncUninstall :: [Installed]   -- now filled
  An edited install reuses SkipEdited [FileChange].
  The plan lists uninstalls under their own heading, and the output names any
  Codex hook groups that moved (HooksMoved), as pantry uninstall does.

Rules:
- Only installs recorded in manifest-installs.yaml are candidates. An install
  made with --no-manifest, or before the manifest existed, stays.
- An edited install is skipped with a note. With --force it's removed.
- Match installs by folder against the managed records, and compare local
  catalog names through resolveManifest, so a user who renamed a catalog
  doesn't lose installs.

Out of scope:
- Unfollowing catalogs that no manifest entry uses any more.
- Changing pantry uninstall.
- Pruning managed records whose folder is gone. Skip them without a message.

Constraints:
- Exit codes keep the meanings PR 6 gave them. A skipped edited uninstall
  counts as a failed entry (exit 2 when other changes happened).

Verify:
- Install Y with pantry install before any manifest file exists. Then write a
  manifest listing only X and run sync --yes, which installs X. Remove X from
  the manifest and run sync --yes again: X is uninstalled, and Y's folder and
  record stay. No install runs while a manifest exists, so this check holds
  whether or not PR 8 has merged.
- The same with X's files edited: X is skipped with a note, and sync --yes
  --force removes it.
- Adopt a hand install through sync, remove it from the manifest, run sync:
  it's uninstalled.


=== PR 8: install and uninstall edit the manifest ===

Goal:
Change pantry install and pantry uninstall in src/Pantry/Cli.hs so that, when
a manifest file exists, install adds CATALOG/ENTRY (and the catalog's block,
when the manifest lacks it) and records the install with addManaged, and
uninstall removes the line and the record. Add --no-manifest to both. Use
editManifest and the append and delete functions from Pantry.Manifest,
freeName from Pantry.ManifestResolve for the catalog's short name, and the
subscription's Location for its block. Update docs/cli.md and
docs/install-skills.md.

Contract / Interface:
  Command: Install gains a Bool for --no-manifest; Uninstall gains a Bool
  for --no-manifest.
  CLI: pantry install NAME... [--no-manifest]
       pantry uninstall NAME... [--no-manifest]

Rules:
- No manifest file: behave exactly as today and don't create one.
- A catalog the manifest already declares under another short name, matched
  with sameLocation: reuse that short name.
- A LocalPath catalog: write a path block, and print a note that the manifest
  won't work on another machine.
- Edit the manifest only after the install or uninstall succeeds. A failed
  install leaves the manifest unchanged.
- Uninstalling an entry the manifest doesn't list changes nothing in the
  manifest.

Out of scope:
- pantry upgrade. It doesn't change what's wanted.
- pantry manifest init (PR 9).
- Changing the checks, plan, or output of install or uninstall, apart from one
  line saying the manifest changed.

Constraints:
- Every existing test in InstallSpec, InstallCliSpec, InstallAgentSpec,
  InstallHookSpec and CliSpec passes with no test edited.
- The bytes of the manifest outside the edited lines stay identical.

Verify:
- With a manifest holding comments: install X adds one component line (and a
  catalog block when needed) and a managed record. Every other line is
  unchanged.
- uninstall X removes the line and the record.
- install X --no-manifest changes neither file.
- Without a manifest: install and uninstall create no manifest file.
- A failing install (a folder Pantry didn't create, no --force) leaves the
  manifest byte-identical.


=== PR 9: pantry manifest init ===

Goal:
Add pantry manifest init to src/Pantry/Cli.hs (a new ManifestInit
constructor). It writes a manifest listing every current install from
readInstalls, grouped into one component per CATALOG/ENTRY, with each
catalog's location taken from catalogs.yaml, and records every listed install
with addManaged, as the "install and uninstall edit the manifest" section of
docs/manifest-proposal.md describes. Use renderManifestFile from
Pantry.Manifest. Update docs/cli.md.

Contract / Interface:
  Command: ManifestInit (Maybe FilePath)   -- --file PATH
  CLI: pantry manifest init [--file PATH]
  Exit codes: 0 when the manifest was written; 1 when a manifest already exists
  or catalogs.yaml can't be read.

Rules:
- An entry installed into fewer tools than it would install into today gets a
  tools list naming the tools it's in. Otherwise the component has no tools.
- An install whose catalog is no longer followed is left out, and listed in a
  note.
- A LocalPath catalog gets a path block and the note that the manifest won't
  work on another machine.
- Refuse, without writing, when the file exists.

Out of scope:
- Merging into an existing manifest.
- Running sync afterwards.
- Writing comments into the generated file apart from a single header line.

Constraints:
- No change to any existing command.
- Writes the file by creating a temporary file and renaming it.

Verify:
- Installs from a git catalog and a path catalog, one skill in one tool only:
  the manifest declares both catalogs, lists each entry once, gives the skill a
  tools list, and every install is in manifest-installs.yaml.
- planSync from Pantry.Sync, run on the written manifest, returns a plan for
  which syncPlanIsEmpty is True.
- A second manifest init exits 1 and leaves the file byte-identical.


=== PR 10: Docs cutover, delete the proposal ===

Goal:
Move what docs/manifest-proposal.md decided into the maintained docs and
delete the proposal page. Add the decisions and their reasons to
docs/design.md: catalogs named by URL, the manifest on top of the
subscriptions file, the separate state file and the 0.7.0 reason for it, sync
adopting hand installs, partial success and exit code 2, and no pinning. Add a
how-to guide, docs/use-a-manifest.md (start a manifest, sync it on a second
machine, remove an entry), and link it from docs/README.md and README.md
(Documentation, Status and Roadmap). Update the links in issues/README.md.

Contract / Interface:
- No code changes.
- docs/manifest-proposal.md is deleted.

Out of scope:
- Any code or test change.
- Rewording the docs that earlier PRs already updated, except to fix
  contradictions.
- Documenting features left for later (several manifests, manifest URLs,
  per-project manifests, lock files) beyond one "not yet" line.

Constraints:
- Every command output shown in the new guide comes from running the command
  at this commit, as docs/README.md requires.

Verify:
- grep -rn "manifest-proposal" docs README.md issues returns nothing.
- Every decision heading in the deleted page has a matching paragraph in
  docs/design.md (checked by review).
- cabal test all --test-show-details=direct passes.
```
