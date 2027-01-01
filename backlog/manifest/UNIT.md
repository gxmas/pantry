---
status: ready
repos:
  pantry: { path: ../.., base: backlog-and-manifest }
settings:
  max_agents: 4
  budgets: { cost_usd: 25 }
---
Add a user's manifest of the components they want, and `pantry sync`, to
Pantry, a Haskell CLI.

The spec is docs/manifest-proposal.md, and the acceptance checks are in
backlog/manifest/verification.md. Write tests from the spec, not from the code,
and mark anything the spec doesn't settle with a "SPEC GAP:" comment, as
test/Pantry/InstallSpec.hs does. New library modules go in exposed-modules and
new test modules in the test-suite's other-modules in pantry.cabal
(test/Spec.hs uses hspec-discover). Follow the rule in docs/README.md: a change
to behavior updates the docs in the same commit.

Specs call items "PR 1" to "PR 10"; those are items pr01 to pr10. The specs
assume installRecordFile and cliRecordFile are the only things that write into
`takeDirectory (dirsState dirs)`, so manifest-installs.yaml can go there
without a name clash.
