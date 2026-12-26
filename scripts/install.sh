#!/bin/sh
# Installs the pantry binary for this system from a GitHub release.
# docs/install-script.md describes what it does, its environment
# variables, its messages, and its exit codes.
set -eu

# release.yml writes the release's version here, such as "0.5.0".
PANTRY_RELEASE_VERSION=""

releases_page="https://github.com/gxmas/pantry/releases"
download_url="${PANTRY_DOWNLOAD_URL:-https://github.com/gxmas/pantry/releases/download}"
install_dir="${PANTRY_INSTALL_DIR:-$HOME/.local/bin}"

fail() {
	echo "error: $1" >&2
	exit 1
}

has() {
	command -v "$1" >/dev/null 2>&1
}

# Downloads URL $1 to file $2.
fetch() {
	if has curl; then
		curl --proto '=https,file' --tlsv1.2 -fsSL -o "$2" "$1"
	else
		wget -q -O "$2" "$1"
	fi
}

# Prints the SHA-256 of file $1.
sha256() {
	if has sha256sum; then
		sha256sum "$1" | cut -d ' ' -f 1
	else
		shasum -a 256 "$1" | cut -d ' ' -f 1
	fi
}

# Prints the platform part of the file name, such as arm64-macos.
platform() {
	os=$(uname -s)
	arch=$(uname -m)
	case "$os" in
	Linux)
		case "$arch" in
		x86_64 | amd64) echo x86_64-linux ;;
		*) no_binary "$os" "$arch" ;;
		esac
		;;
	Darwin)
		macos=$(sw_vers -productVersion)
		if [ "${macos%%.*}" -lt 15 ]; then
			fail "pantry needs macOS 15 or later; this is macOS $macos"
		fi
		# Under Rosetta, uname -m says x86_64 on Apple silicon too.
		if [ "$arch" = arm64 ] || [ "$(sysctl -n hw.optional.arm64 2>/dev/null || true)" = 1 ]; then
			echo arm64-macos
		elif [ "$arch" = x86_64 ]; then
			echo x86_64-macos
		else
			no_binary "$os" "$arch"
		fi
		;;
	*) no_binary "$os" "$arch" ;;
	esac
}

no_binary() {
	fail "no pantry binary for $1 on $2. Build it from source: https://github.com/gxmas/pantry#development"
}

# Prints the note that says how to put the install folder on PATH.
path_note() {
	case "${SHELL:-}" in
	*/zsh) startup="$HOME/.zshrc" line="export PATH=\"$install_dir:\$PATH\"" ;;
	*/bash) startup="$HOME/.bashrc" line="export PATH=\"$install_dir:\$PATH\"" ;;
	*/fish) startup="$HOME/.config/fish/config.fish" line="fish_add_path $install_dir" ;;
	*) startup="" line="export PATH=\"$install_dir:\$PATH\"" ;;
	esac
	if [ -n "$startup" ]; then
		echo "note: $install_dir isn't on your PATH. Add this line to $startup:" >&2
	else
		echo "note: $install_dir isn't on your PATH. Add this line to your shell's startup file:" >&2
	fi
	echo "  $line" >&2
}

has curl || has wget || fail "install.sh needs curl or wget"
has sha256sum || has shasum || fail "install.sh needs sha256sum or shasum"

version="${PANTRY_VERSION:-$PANTRY_RELEASE_VERSION}"
version="${version#v}"
[ -n "$version" ] || fail "set PANTRY_VERSION, such as PANTRY_VERSION=0.5.0; this copy of install.sh isn't from a release"

target=$(platform)
file="pantry-$version-$target.tar.gz"
url="$download_url/v$version/$file"

mkdir -p "$install_dir" 2>/dev/null && [ -w "$install_dir" ] || fail "can't write to $install_dir"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

echo "downloading pantry $version for $target"
fetch "$url" "$work/$file" 2>/dev/null ||
	fail "couldn't download $url. A new release's macOS files can take an hour to appear. See $releases_page for the versions"
fetch "$url.sha256" "$work/$file.sha256" 2>/dev/null ||
	fail "couldn't download $url.sha256. A new release's macOS files can take an hour to appear. See $releases_page for the versions"

read -r expected _ <"$work/$file.sha256" || true
[ "$(sha256 "$work/$file")" = "${expected:-}" ] ||
	fail "the SHA-256 of $file doesn't match $file.sha256"

mkdir "$work/unpacked"
folder="pantry-$version-$target"
tar -xzf "$work/$file" -C "$work/unpacked" "$folder/pantry" || fail "couldn't unpack $file"

dest="$install_dir/pantry"
old=""
if [ -x "$dest" ]; then
	old=$("$dest" --version 2>/dev/null || true)
fi
# Copy next to the destination first, so the rename that replaces an old
# pantry happens within one file system.
cp "$work/unpacked/$folder/pantry" "$dest.new.$$" 2>/dev/null || fail "can't write to $install_dir"
chmod 755 "$dest.new.$$"
mv -f "$dest.new.$$" "$dest" || fail "can't write to $install_dir"

if [ -n "$old" ]; then
	echo "replaced pantry $old with $version in $dest"
else
	echo "installed pantry $version in $dest"
fi

case ":$PATH:" in
*":$install_dir:"*) ;;
*) path_note ;;
esac
first=$(command -v pantry 2>/dev/null || true)
if [ -n "$first" ] && [ "$first" != "$dest" ]; then
	echo "warning: your PATH runs $first, not $dest" >&2
fi
has git || echo "note: pantry needs git to fetch catalogs" >&2
