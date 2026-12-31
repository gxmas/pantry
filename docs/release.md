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
- `minisign`, for `scripts/check-release.sh`
- the `HOMEBREW_TAP_TOKEN` secret set in gxmas/pantry, with write access
  to gxmas/homebrew-pantry
- the `MINISIGN_SECRET_KEY` secret set in gxmas/pantry. See
  [The release key](#the-release-key).

## Tag the release

1. Commit the new version, on a clean worktree:

   ```sh
   scripts/prepare-release.sh 0.2.0
   ```

   The script fetches main from origin and creates the branch
   `release-0.2.0` from `origin/main`, so a stale local main doesn't
   matter. On that branch, it sets `version` in `pantry.cabal` and
   updates the version shown in [cli.md](cli.md) and the
   [tutorial](getting-started.md). In [CHANGELOG.md](../CHANGELOG.md), it
   renames `Unreleased` to the version and today's date, such as
   `0.2.0 - 2026-12-25`, and starts a new empty `Unreleased` section.
   Then it commits. It stops without changing anything when the version
   isn't newer than the one on `origin/main`, the worktree has changes,
   `Unreleased` is empty, the branch exists, or the tag exists. It also
   stops when a line it updates was reworded, so update the script with
   the docs.
2. Read the dated section in `CHANGELOG.md`, then push the branch and
   open the pull request:

   ```sh
   scripts/prepare-release.sh 0.2.0 --pr
   ```

   With `--pr`, the script needs the `gh` command, signed in to GitHub.
   The pull request body is the new CHANGELOG section, under a line that
   names the commands of step 4 and the check. If the push or `gh` fails,
   run the same command again. It skips the commit and retries only the
   push and the pull request. Pass `--pr` in step 1 to do both steps at
   once.
3. Merge the pull request.
4. Tag the commit on main:

   ```sh
   scripts/tag-release.sh 0.2.0
   ```

   The script fetches main from origin and checks that `pantry.cabal` on
   `origin/main` holds the version, that the tag `v0.2.0` doesn't exist
   yet, and that CI passed on that commit. While CI is still running, it
   waits. Then it tags `origin/main`, pushes the tag, which starts
   `release.yml`, and watches that run until every job ends. When the
   push fails, it deletes the local tag, so you can run it again.
   Stopping the script with Ctrl-C stops only the watching. Follow the
   run on GitHub instead, then go on to
   [Check the release](#check-the-release).

   To tag by hand, the tag must be `v` followed by the version in
   `pantry.cabal`, or `release.yml` stops:

   ```sh
   git fetch origin
   git tag v0.2.0 origin/main
   git push origin v0.2.0
   ```

`release.yml` publishes the release with the Linux binary and
`install.sh`, with the version written in, within a few minutes. The arm64 macOS binary follows when GitHub starts a machine
for it, and the Intel macOS binary in about 25 to 60 minutes. After each
upload, `release.yml` runs `scripts/sign-release.sh`, which adds a
`.minisig` signature beside each new `.tar.gz`. When all three are
signed, the script adds `release.json`, and `release.yml` updates the
formula. `pantry self update` ignores a release until its
`release.json` exists.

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
   signs the file, adds `release.json`, and updates the Homebrew formula,
   because all three binaries are now in the release. When the upload
   replaces a file, the script deletes the file's old `.minisig` first, so
   the run signs the new one.

## Check the release

Run the check script when `release.yml` ends. It needs `gh` and
`minisign`:

```sh
scripts/check-release.sh 0.2.0
```

The script prints one line per check and fails when any check fails:

- The release lists three `.tar.gz` files, each with a `.sha256` and a
  `.minisig` file, `install.sh`, and `release.json`. When `release.json`
  is missing, see [When signing fails](#when-signing-fails).
- Each `.tar.gz` matches its `.sha256`. Its signature verifies with
  `keys/minisign.pub`, with the trusted comment
  `pantry 0.2.0 pantry-0.2.0-PLATFORM.tar.gz`.
- `release.json` holds the version.
- The release's `install.sh` installs pantry into a temporary folder,
  and `pantry --version` prints the version.

Add `--brew` to also check the formula. It runs `brew update` and
installs or upgrades `gxmas/pantry/pantry` on your Mac.

To check by hand:

1. Open the release on GitHub. It lists three `.tar.gz` files, each with
   a `.sha256` and a `.minisig` file, `install.sh`, and `release.json`.
   When `release.json` is missing, see
   [When signing fails](#when-signing-fails).
2. Check a signature:

   ```sh
   gh release download v0.2.0 --pattern 'pantry-*-x86_64-linux.tar.gz*' --dir /tmp/pantry-sig
   minisign -V -p keys/minisign.pub -m /tmp/pantry-sig/pantry-0.2.0-x86_64-linux.tar.gz
   ```

   minisign prints `Trusted comment: pantry 0.2.0 pantry-0.2.0-x86_64-linux.tar.gz`.
3. Check the install script in a throwaway folder:

   ```sh
   curl --proto '=https' --tlsv1.2 -sSfL https://github.com/gxmas/pantry/releases/latest/download/install.sh | PANTRY_INSTALL_DIR=/tmp/pantry-check sh
   /tmp/pantry-check/pantry --version
   ```
4. Check the formula:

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

## When signing fails

Each signing step stops the job with a message, and the formula doesn't
change. The usual causes:

- **`MINISIGN_SECRET_KEY` isn't set.** Set it as in
  [Set the secret](#set-the-secret), then run `release.yml` by hand with
  `platform` set to `none`, or sign by hand.
- **The secret key doesn't match any public key in `keys/`.** The
  secret holds the wrong key. The script never uploads a signature that
  no key in `keys/` accepts.
- **A `.tar.gz` doesn't match its `.sha256`.** The file was damaged or
  replaced without its checksum. Upload both again, then sign.

## The release key

Pantry checks every file it downloads in `pantry self update` against the
minisign public keys built into it. The release key is an Ed25519
minisign key with ID `7E832E7BAE2AAE4F`.

- The public key is [keys/minisign.pub](../keys/minisign.pub).
  `scripts/sign-release.sh` accepts a signature only when a `.pub` file
  in `keys/` verifies it.
- The secret key is the file `~/.config/pantry-release/minisign.key` on
  the maintainer's Mac, unencrypted. Keep a copy offline. GitHub holds
  a copy in the `MINISIGN_SECRET_KEY` secret. Anyone with the secret key
  can sign a release that Pantry accepts.

minisign 2.x makes SLH-DSA keys unless given `-E`. Pantry checks only
Ed25519 signatures, and the Ubuntu `minisign` package that `release.yml`
installs only reads Ed25519 keys, so always make release keys with
`-E`.

### Set the secret

The secret holds the contents of the secret key file:

```sh
gh secret set MINISIGN_SECRET_KEY --repo gxmas/pantry < ~/.config/pantry-release/minisign.key
```

`release.yml` passes it only to the signing steps. `sign-release.sh`
writes it to a file in a temporary folder that only the job can read,
and deletes the folder when it exits.

### Sign by hand

To sign a release from your Mac, for example when the secret wasn't set
during a release:

```sh
MINISIGN_SECRET_KEY_FILE=~/.config/pantry-release/minisign.key scripts/sign-release.sh v0.2.0
```

The script needs `gh`, signed in to GitHub, and `minisign`
(`brew install minisign`). For each `.tar.gz` without a `.minisig`, it
downloads the file, checks it against its `.sha256`, signs it with the
trusted comment `pantry VERSION FILE`, and uploads the signature. When all
three files are signed, it uploads `release.json`, holding
`{"version": "0.2.0"}`. Running it again changes nothing. Afterwards, run
`release.yml` with `platform` set to `none` to update the formula.

### Rotate the key

A Pantry binary trusts only the keys built into it. Switching the secret
first would leave every installed Pantry rejecting the next release, so
rotate in this order:

1. Make a new key pair, Ed25519 and unencrypted:

   ```sh
   minisign -G -E -W -p minisign-new.pub -s ~/.config/pantry-release/minisign-new.key
   ```

2. Add the public key to `keys/` beside the old one, for example as
   `keys/minisign-KEYID.pub`, and to the keys built into Pantry. Keep
   the old key.
3. Release. That release still has signatures by the old key, and
   trusts both keys.
4. Switch the secret to the new key, as in
   [Set the secret](#set-the-secret). Later releases have signatures by
   the new key.
5. When the old key is retired, remove it from `keys/` and from Pantry
   in a later release.

A Pantry older than the release in step 3 rejects releases signed with
the new key. Its users update with `install.sh` or Homebrew instead.
When the old key leaks, skip waiting: remove it from Pantry in the same
release that adds the new one, and switch the secret right after.
