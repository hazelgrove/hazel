#!/usr/bin/env bash
# Offline test of check-interfaces.sh against fixture trees: a valid tree
# passes, and each kind of broken tree fails naming the culprit. The fixture
# allowlist and shared interfaces are read from the script itself, so this
# needs no update when they change.
set -euo pipefail

scripts=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
check="$scripts/check-interfaces.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

fail() { echo "FAIL: $*" >&2; exit 1; }

# The non-comment, non-blank lines of the check script's NAME='...' list.
list() {
  sed -n "/^$1='\$/,/^'\$/p" "$check" |
    sed -e "/^$1='\$/d" -e "/^'\$/d" -e '/^#/d' -e '/^[[:space:]]*$/d'
}
allowed=$(list ALLOWLIST)
shared=$(list SHARED_INTERFACES)
[ -n "$allowed" ] || fail "could not read ALLOWLIST from $check"
[ -n "$shared" ] || fail "could not read SHARED_INTERFACES from $check"

# A fresh valid tree, in $root: every allowlisted .re, every shared .rei,
# and one ordinary module with its interface.
n=0
fixture() {
  n=$((n + 1))
  root="$tmp/tree$n"
  for f in $allowed $shared src/foo/Bar.re src/foo/Bar.rei; do
    mkdir -p "$root/$(dirname "$f")"
    : > "$root/$f"
  done
}

# Runs the given command, which must fail; expect_named then checks its output.
expect_failure() {
  if "$@" > "$tmp/out" 2>&1; then
    cat "$tmp/out" >&2
    fail "$what: check passed"
  fi
}
expect_named() {
  grep -Fq -- "$1" "$tmp/out" || { cat "$tmp/out" >&2; fail "$what: output does not name $1"; }
}

what="valid tree"
fixture
bash "$check" "$root" > "$tmp/out" 2>&1 || { cat "$tmp/out" >&2; fail "$what: check failed"; }

what="unpaired module"
fixture
: > "$root/src/foo/Orphan.re"
expect_failure bash "$check" "$root"
expect_named src/foo/Orphan.re

nl='
'
first_allowed=${allowed%%"$nl"*}
first_shared=${shared%%"$nl"*}

what="unpaired module with glob characters"
fixture
glob_name="${first_allowed%/*.re}/*.re"
: > "$root/$glob_name"
expect_failure bash "$check" "$root"
expect_named "$glob_name"

what="missing shared interface"
fixture
rm "$root/$first_shared"
expect_failure bash "$check" "$root"
expect_named "$first_shared"

what="allowlisted module deleted"
fixture
rm "$root/$first_allowed"
expect_failure bash "$check" "$root"
expect_named "$first_allowed (no such file)"

what="allowlisted module gained an interface"
fixture
: > "$root/${first_allowed}i"
expect_failure bash "$check" "$root"
expect_named "$first_allowed (has ${first_allowed}i)"

# find lists a valid tree but fails: the check must not trust the partial list.
what="failing find"
fixture
mkdir -p "$tmp/bin"
printf '#!/bin/sh\necho %s\nexit 1\n' "$first_allowed" > "$tmp/bin/find"
chmod +x "$tmp/bin/find"
expect_failure env PATH="$tmp/bin:$PATH" bash "$check" "$root"

# Exported CDPATH must not pollute relative `cd` lookups in either script:
# 1. check-interfaces.sh explicit relative ROOT arg (decoy dir of same name in CDPATH)
# 2. check-interfaces.sh default repo-root lookup (relative script path)
# 3. test-check-interfaces.sh own script-dir lookup (relative script path)
what="exported CDPATH"
fixture
mkdir -p "$root/scripts" "$tmp/decoy/$(basename "$root")/src"
cp "$check" "$root/scripts/check-interfaces.sh"
(cd "$tmp" && env CDPATH="$tmp/decoy" bash "$check" "$(basename "$root")") > "$tmp/out" 2>&1 || { cat "$tmp/out" >&2; fail "$what (relative arg): check failed"; }
(cd "$root" && env CDPATH="$root" bash scripts/check-interfaces.sh) > "$tmp/out" 2>&1 || { cat "$tmp/out" >&2; fail "$what (default root): check failed"; }
if [ -z "${TEST_CHECK_INTERFACES_NESTED:-}" ]; then
  cp "$0" "$root/scripts/test-check-interfaces.sh"
  (cd "$root" && env TEST_CHECK_INTERFACES_NESTED=1 CDPATH="$root" bash scripts/test-check-interfaces.sh) > "$tmp/out" 2>&1 || { cat "$tmp/out" >&2; fail "$what (test script self-lookup): check failed"; }
fi

echo OK
