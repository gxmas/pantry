# Install script

`install.sh` downloads the `pantry` binary for your system from a GitHub
release, checks it, and puts it in a folder. Each release has its own
copy, so the latest one is always at:

```sh
curl --proto '=https' --tlsv1.2 -sSfL https://github.com/gxmas/pantry/releases/latest/download/install.sh | sh
```

`-L` makes `curl` follow GitHub's redirect from `latest` to the release's
own copy. Without it, `sh` gets an empty script and does nothing.

Run it as yourself, not as root. It needs a POSIX `sh`, `curl` or `wget`,
`tar`, and `sha256sum` or `shasum`.

To update a copy that `install.sh` put in place, run
[`pantry self update`](cli.md#pantry-self-update), from release 0.9.0
on. It downloads the new release into the same folder and checks its
signature as well as its SHA-256. Running `install.sh` again also works,
and is the way to install a version older than 0.9.0, with
`PANTRY_VERSION`.

## What it does

1. Picks the binary for your system:

   | System | File |
   |---|---|
   | Linux on x86_64, WSL2 included | `pantry-VERSION-x86_64-linux.tar.gz` |
   | macOS 15 or later on Apple silicon | `pantry-VERSION-arm64-macos.tar.gz` |
   | macOS 15 or later on Intel | `pantry-VERSION-x86_64-macos.tar.gz` |

   On an Apple silicon Mac, it picks the arm64 file even when the shell
   runs under Rosetta.
2. Downloads the file and the `.sha256` file beside it, and checks that
   the SHA-256 of the file matches.
3. Unpacks `pantry` into the install folder, creating the folder when it
   doesn't exist. A `pantry` already in that folder is replaced.
4. Prints what it did, and what you need to do next.

It never edits your shell files and never asks a question, so it runs
the same in a terminal and in CI.

## Environment variables

| Variable | Default | Effect |
|---|---|---|
| `PANTRY_VERSION` | The version of the release the script came from | The version to install, such as `0.4.0`. A leading `v` is allowed. |
| `PANTRY_INSTALL_DIR` | `$HOME/.local/bin` | The folder to put `pantry` in. |
| `PANTRY_DOWNLOAD_URL` | `https://github.com/gxmas/pantry/releases/download` | Where releases are, for a mirror. The script downloads `PANTRY_DOWNLOAD_URL/vVERSION/FILE`. |

Set a variable for the `sh` that runs the script:

```sh
curl --proto '=https' --tlsv1.2 -sSfL https://github.com/gxmas/pantry/releases/latest/download/install.sh | PANTRY_VERSION=0.4.0 sh
```

The copy of `install.sh` in the repository has no version written in it,
so it needs `PANTRY_VERSION`.

## Output

Progress and results go to standard output:

```
downloading pantry 0.5.0 for arm64-macos
installed pantry 0.5.0 in /home/you/.local/bin/pantry
```

When `pantry` was already in the folder, the last line is instead:

```
replaced pantry 0.4.0 with 0.5.0 in /home/you/.local/bin/pantry
```

Notes go to standard error, after the result:

- When the install folder isn't on your PATH, the line to add, for the
  shell in `$SHELL`:

  ```
  note: /home/you/.local/bin isn't on your PATH. Add this line to /home/you/.zshrc:
    export PATH="/home/you/.local/bin:$PATH"
  ```

  For bash the file is `~/.bashrc`. For fish it's
  `~/.config/fish/config.fish`, with the line
  `fish_add_path /home/you/.local/bin`. For any other shell, the note
  shows the `export` line without naming a file.
- When another `pantry` comes first on your PATH, such as one Homebrew
  installed:

  ```
  warning: your PATH runs /opt/homebrew/bin/pantry, not /home/you/.local/bin/pantry
  ```

- When `git` isn't installed: `note: pantry needs git to fetch catalogs`.

## Errors

On an error, the script prints one line on standard error, installs
nothing, and exits with 1:

| Message | When |
|---|---|
| `error: no pantry binary for OS on ARCH. Build it from source: https://github.com/gxmas/pantry#development` | The system isn't in the table above, such as Linux on aarch64 or FreeBSD. |
| `error: pantry needs macOS 15 or later; this is macOS VERSION` | macOS 14 or older. |
| `error: set PANTRY_VERSION, such as PANTRY_VERSION=0.5.0; this copy of install.sh isn't from a release` | The repository copy, run without `PANTRY_VERSION`. |
| `error: couldn't download URL. A new release's macOS files can take an hour to appear. See https://github.com/gxmas/pantry/releases for the versions` | The download failed, such as for a version with no release, or a macOS file of a release still building. |
| `error: the SHA-256 of FILE doesn't match FILE.sha256` | The file is damaged or isn't the one the release published. |
| `error: install.sh needs curl or wget` | Neither is installed. |
| `error: install.sh needs sha256sum or shasum` | Neither is installed. |
| `error: can't write to DIR` | The install folder can't be created or written. |

## Exit codes

| Code | Meaning |
|---|---|
| 0 | `pantry` is installed. |
| 1 | An error above. `pantry` in the install folder is as it was. |
