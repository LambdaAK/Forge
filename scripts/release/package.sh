#!/bin/sh
# Make the download for this computer: scripts/release/package.sh [FOLDER]
# writes FOLDER/forge-<system>.tar.gz (default folder: dist) and its checksum.
set -eu
cd "$(dirname "$0")/../.."
out=${1:-dist}

case "$(uname -s)-$(uname -m)" in
  Darwin-arm64) target=macos-arm64 ;;
  Linux-x86_64) target=linux-x86_64 ;;
  *) echo "no download is made for $(uname -s) $(uname -m)" >&2; exit 1 ;;
esac

# Dune does not notice a change of these variables: its own build folder, and
# nothing from the shared cache.
export DUNE_BUILD_DIR=_build_release DUNE_CACHE=disabled
case $target in
  macos-*) export MACOSX_DEPLOYMENT_TARGET=13.0 ;;
  # Static, so that it runs on every distribution, old ones too.
  linux-*) export OCAMLPARAM='_,ccopt=-static' ;;
esac
dune build --profile release bin/forge.exe bin/forge_ide.exe

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
dir=$work/forge-$target
mkdir -p "$dir/bin" "$out"
for tool in forge forge_ide; do
  exe=$dir/bin/$tool
  install -m 755 "$DUNE_BUILD_DIR/default/bin/$tool.exe" "$exe"
  case $target in
    macos-*)
      if otool -L "$exe" | tail -n +2 | grep -v /usr/lib/libSystem; then
        echo "$tool needs a library that a Mac may not have" >&2; exit 1
      fi
      otool -l "$exe" | grep -q 'minos 13.0' || { echo "$tool does not run on macOS 13" >&2; exit 1; } ;;
    linux-*)
      if readelf -d "$exe" | grep NEEDED; then echo "$tool is not static" >&2; exit 1; fi ;;
  esac
done
cp LICENSE CHANGELOG.md "$dir/"
cp -R examples "$dir/examples"

archive=forge-$target.tar.gz
tar -czf "$out/$archive" -C "$work" "forge-$target"
cd "$out"
if command -v sha256sum >/dev/null; then sha256sum "$archive"; else shasum -a 256 "$archive"; fi > "$archive.sha256"
echo "wrote $out/$archive"
