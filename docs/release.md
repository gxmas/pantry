# Release a new version

A release publishes three binaries on GitHub and updates the Homebrew
formula in [gxmas/homebrew-pantry](https://github.com/gxmas/homebrew-pantry).
GitHub builds all three. The arm64 macOS job built for the first time
for v0.3.0. Before that, GitHub never started an arm64 macOS machine for
this repository, so you may still need to build that binary on an Apple
silicon Mac.
[Design](design.md#build-and-release) explains the choices.

You need:

- push access to gxmas/pantry
- an Apple silicon Mac with GHC 9.10.3, cabal, git, and `gh`, signed in to
  GitHub
- the `HOMEBREW_TAP_TOKEN` secret set in gxmas/pantry, with write access
  to gxmas/homebrew-pantry

## Tag the release

1. Commit the new version, on a clean worktree:

   ```sh
   scripts/prepare-release.sh 0.2.0
   ```

   The script sets `version` in `pantry.cabal` and updates the version
   shown in [cli.md](cli.md) and the [tutorial](getting-started.md). In
   [CHANGELOG.md](../CHANGELOG.md), it renames `Unreleased` to the version
   and today's date, such as `0.2.0 - 2026-12-25`, and starts a new empty
   `Unreleased` section. Then it commits. It stops without changing
   anything when the version isn't newer than the current one, the
   worktree has changes, `Unreleased` is empty, or the tag exists. It
   also stops when a line it updates was reworded, so update the script
   with the docs.
2. Push the commit to main, or merge it through a pull request.
3. Tag the commit on main and push the tag:

   ```sh
   git fetch origin
   git tag v0.2.0 origin/main
   git push origin v0.2.0
   ```

   The tag must be `v` followed by the version in `pantry.cabal`, or
   `release.yml` stops.

`release.yml` publishes the release with the Linux binary and
`install.sh`, with the version written in, within a few minutes. The arm64 macOS binary follows when GitHub starts a machine
for it, and the Intel macOS binary in about 25 to 60 minutes. When all
three are there, `release.yml` updates the formula.

## Build and upload the arm64 binary

Do this only when the `macos-arm64` job fails. It fails after 15 minutes
when GitHub starts no machine for it.

1. When the release exists, build the arm64 binary from the tag:

   ```sh
   scripts/build-macos-arm64.sh v0.2.0
   ```

   The script checks out the tag in a temporary folder, runs the tests,
   and builds for macOS 15 and later. It stops when the binary isn't
   arm64, needs a newer macOS, or links a library that doesn't ship with
   macOS. The first run takes about 10 minutes, because it builds every
   dependency. When it succeeds, it ends with the libraries and the
   checksum:

   ```
   == built
   macOS 15.0 or later, linked only to:
     /usr/lib/libSystem.B.dylib
     /usr/lib/libiconv.2.dylib
     /usr/lib/libffi.dylib
     /usr/lib/libcharset.1.dylib
   5e69a79c3ac01c8b53f0ee6b52df7cdb4f69e9b8c645884a1761d8517bb670c8  pantry-0.1.0-arm64-macos.tar.gz
   ```

2. Run it again with `--upload`:

   ```sh
   scripts/build-macos-arm64.sh v0.2.0 --upload
   ```

   The script builds again, adds the file and its `.sha256` to the
   release, and runs `release.yml` with `platform` set to `none`. That run
   updates the Homebrew formula, because all three binaries are now in the
   release.

## Check the release

1. Open the release on GitHub. It lists three `.tar.gz` files, each with
   a `.sha256` file, and `install.sh`.
2. Check the install script in a throwaway folder:

   ```sh
   curl --proto '=https' --tlsv1.2 -sSfL https://github.com/gxmas/pantry/releases/latest/download/install.sh | PANTRY_INSTALL_DIR=/tmp/pantry-check sh
   /tmp/pantry-check/pantry --version
   ```
3. Check the formula:

   ```sh
   brew update
   brew upgrade gxmas/pantry/pantry || brew install gxmas/pantry/pantry
   pantry --version
   ```

## When a GitHub build fails

- **The Intel macOS job fails or never starts.** Run `release.yml` by
  hand, with the tag and `platform` set to `x86_64`:

  ```sh
  gh workflow run release.yml -f tag=v0.2.0 -f platform=x86_64
  ```

  The run rebuilds the Intel binary, adds it to the release, and updates
  the formula when all three binaries are there.
- **The Linux job fails.** No release exists yet. Fix the problem, delete
  the tag, and tag again:

  ```sh
  git push origin :refs/tags/v0.2.0
  git tag -f v0.2.0 FIXED_COMMIT
  git push origin v0.2.0
  ```

- **The `macos-arm64` job succeeds.** It adds the arm64 binary itself.
  Skip the arm64 steps.
