#!/bin/sh
# The public surface is the list of exposed modules of the main library in
# hinsight.cabal. This check keeps that list in step with docs/api-modules.txt,
# so widening or narrowing the API shows in a diff, and checks that every module
# under src is named in the cabal file exactly once (exposed or other).
#
#   sh scripts/check-api.sh          compare, exit 1 on a difference
#   sh scripts/check-api.sh --write  rewrite docs/api-modules.txt from the cabal file
set -u
cd "$(dirname "$0")/.." || exit 2

stanza() {
  # $1: the field to print (exposed-modules or other-modules) of the main library
  awk -v field="$1:" '
    /^[A-Za-z]/ { inlib = ($0 == "library"); infield = 0; next }
    !inlib { next }
    $1 == field { infield = 1; next }
    /^  [A-Za-z-]+:/ { infield = 0; next }
    infield && NF == 1 { print $1 }
  ' hinsight.cabal | sort
}

exposed=$(stanza exposed-modules)
other=$(stanza other-modules)
actual=$(find src -name '*.hs' | sed 's|^src/||; s|\.hs$||; s|/|.|g' | sort)
listed=$(printf '%s\n%s\n' "$exposed" "$other" | sed '/^$/d' | sort)

if [ "${1:-}" = "--write" ]; then
  printf '%s\n' "$exposed" > docs/api-modules.txt
  echo "wrote docs/api-modules.txt"
  exit 0
fi

status=0
if [ "$actual" != "$listed" ]; then
  echo "modules under src and modules named in hinsight.cabal differ:"
  printf '%s\n' "$actual" > .api-actual.tmp
  printf '%s\n' "$listed" > .api-listed.tmp
  diff .api-actual.tmp .api-listed.tmp
  rm -f .api-actual.tmp .api-listed.tmp
  status=1
fi
if [ "$(printf '%s\n' "$exposed" | uniq -d)" != "" ] || [ "$(printf '%s\n' "$listed" | uniq -d)" != "" ]; then
  echo "a module is named twice in hinsight.cabal"
  status=1
fi
printf '%s\n' "$exposed" > .api-exposed.tmp
if ! diff -u docs/api-modules.txt .api-exposed.tmp > .api-diff.tmp; then
  echo "the exposed modules differ from docs/api-modules.txt (sh scripts/check-api.sh --write updates it):"
  cat .api-diff.tmp
  status=1
fi
rm -f .api-exposed.tmp .api-diff.tmp
[ "$status" -eq 0 ] && echo "public modules match docs/api-modules.txt ($(printf '%s\n' "$exposed" | wc -l | tr -d ' ') exposed, $(printf '%s\n' "$other" | sed '/^$/d' | wc -l | tr -d ' ') hidden)"
exit "$status"
