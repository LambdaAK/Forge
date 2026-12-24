#!/bin/sh
# Try an installed forge, in a new folder: scripts/release/try.sh FORGE run|build
set -eu
forge=$1
examples=$(cd "$(dirname "$0")/../../examples" && pwd)
cd "$(mktemp -d)"
cp "$examples"/*.forge .
echo 'let () = println (sum [1, 2, 3])' > sum.forge
"$forge" version
for file in *.forge; do
  name=${file%.forge}
  "$forge" run "$file" > "$name.run" < /dev/null
  if [ "$2" = build ]; then
    "$forge" build "$file"
    "./$name" > "$name.built" < /dev/null
    cmp "$name.run" "$name.built"
  fi
done
test "$(cat sum.run)" = 6
if [ "$2" = run ]; then
  # Without Clang, it says what to install.
  if "$forge" build sum.forge 2> message; then echo "it was built?" >&2; exit 1; fi
  cat message
  grep -q "to install it" message
fi
echo "$2: right"
