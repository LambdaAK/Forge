#!/bin/sh
# Install Forge:
#   curl -fsSL https://raw.githubusercontent.com/LambdaAK/Forge/HEAD/install.sh | sh
#
# FORGE_PREFIX   where to install (default: ~/.local, so ~/.local/bin/forge)
# FORGE_VERSION  a version, such as 0.3.0 (default: the latest)
# FORGE_URL      another place to download from
set -eu

fail() {
  echo "error: $1" >&2
  exit 1
}

# All of it is in a function, so that half a download does nothing.
main() {
  prefix=${FORGE_PREFIX:-$HOME/.local}
  releases=https://github.com/LambdaAK/Forge/releases
  if [ -n "${FORGE_URL:-}" ]; then url=$FORGE_URL
  elif [ -n "${FORGE_VERSION:-}" ]; then url=$releases/download/v${FORGE_VERSION#v}
  else url=$releases/latest/download
  fi

  case "$(uname -s)-$(uname -m)" in
    Darwin-arm64) target=macos-arm64 ;;
    Linux-x86_64) target=linux-x86_64 ;;
    *) fail "there is no download for $(uname -s) $(uname -m); to build Forge from source, see https://github.com/LambdaAK/Forge" ;;
  esac
  archive=forge-$target.tar.gz

  work=$(mktemp -d)
  trap 'rm -rf "$work"' EXIT
  for file in "$archive" "$archive.sha256"; do
    if command -v curl >/dev/null; then curl -fsSL "$url/$file" -o "$work/$file"
    elif command -v wget >/dev/null; then wget -q "$url/$file" -O "$work/$file"
    else fail "this needs curl or wget"
    fi || fail "could not download $url/$file"
  done
  (
    cd "$work"
    if command -v sha256sum >/dev/null; then sha256sum -c "$archive.sha256"
    else shasum -a 256 -c "$archive.sha256"
    fi >/dev/null 2>&1
  ) || fail "the download is damaged: its checksum is wrong"
  tar -xzf "$work/$archive" -C "$work"

  mkdir -p "$prefix/bin"
  for tool in forge forge_ide; do
    # Moved into place, so that a running forge is not overwritten.
    cp "$work/forge-$target/bin/$tool" "$prefix/bin/.$tool.new"
    mv -f "$prefix/bin/.$tool.new" "$prefix/bin/$tool"
  done
  echo "Installed $("$prefix/bin/forge" version) in $prefix/bin"

  case ":$PATH:" in
    *":$prefix/bin:"*) ;;
    *) echo "Add it to your PATH, in ~/.zshrc or ~/.bashrc:  export PATH=\"$prefix/bin:\$PATH\"" ;;
  esac
  echo "\`forge run\` and \`forge repl\` work now. \`forge build\` also needs Clang and the Boehm garbage collector:"
  case $target in
    macos-*) echo "  xcode-select --install; brew install bdw-gc" ;;
    linux-*) echo "  Debian, Ubuntu: sudo apt install clang libgc-dev"
             echo "  Fedora:         sudo dnf install clang gc-devel" ;;
  esac
}

main
