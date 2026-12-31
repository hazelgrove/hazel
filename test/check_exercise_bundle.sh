#!/bin/sh
# Check the shipped bytes, including any backup text. These fragments
# distinguish the reference answer, a mutant and hidden tests from the
# starter code, which also defines odd.
set -eu
bundle=${1:-_build/default/src/web/www/hazel.js}
test -s "$bundle"
for fragment in 'then odd(-x)' 'fun x -> false\nin' 'odd(42)) end'; do
  if LC_ALL=C grep -Fq "$fragment" "$bundle"; then
    echo "Exercise text readable in $bundle: $fragment" >&2
    exit 1
  else
    test "$?" = 1
  fi
done
