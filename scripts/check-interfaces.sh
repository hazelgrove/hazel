#!/usr/bin/env bash
# Every module under src/ has a curated interface: each src/**/*.re needs a
# sibling .rei exporting only what other modules use. The exceptions are
# listed in ALLOWLIST below, and the allowlist is checked too, so an entry
# that is deleted or gains a .rei has to come off it.
#
# Usage: check-interfaces.sh [REPO_ROOT]  (default: this script's repo; the
# argument lets scripts/test-check-interfaces.sh run it on fixture trees).
#
# Offline, needs no toolchain, and portable to bash 3.2 (macOS's /bin/bash):
# no associative arrays, no mapfile.
set -euo pipefail

ROOT=${1:-$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)}
CDPATH= cd -- "$ROOT"

# The .re files that deliberately have no .rei of their own, one per line.
ALLOWLIST='
# Executables and entrypoints: nothing links against them.
src/CLI/Cli.re
src/web/Main.re
src/web/Migrate_exercises.re
src/web/Worker.re
# Alternative implementations chosen by a dune (select ...); they share
# src/web/util/CoverageHook.rei.
src/web/util/CoverageHook.disabled.re
src/web/util/CoverageHook.enabled.re
# These private parts of Typ share its public interface, Typ.rei.
src/language/term/TypSyntax.re
src/language/term/TypSubstitution.re
src/language/term/TypBinding.re
src/language/term/TypDisplay.re
src/language/term/TypHead.re
src/language/term/TypNormal.re
src/language/term/TypSignature.re
src/language/term/TypScope.re
src/language/term/TypMeet.re
src/language/term/TypMessage.re
# Re-exports and functor instantiations: an interface would only restate the
# module they include, and fall out of date whenever it changes.
src/util/Util.re
src/language/Id.re
src/haz3lcore/Id.re
src/haz3lcore/lang/Sort.re
src/haz3lcore/lang/Token.re
src/haz3lcore/tiles/FormLabel.re
src/language/derivation/Drv.re
src/language/dynamics/DHPat.re
src/language/term/TempGrammar.re
'

# Interfaces shared by allowlisted .re files above, rather than paired with
# one. Nothing else notices if one is deleted, so check they exist.
SHARED_INTERFACES='
src/web/util/CoverageHook.rei
'

allowed=$(printf '%s\n' "$ALLOWLIST" | sed -e '/^#/d' -e '/^[[:space:]]*$/d')
nl='
'

# Match in-process rather than piping to `grep -q`, which closes stdin on the
# first hit and can trigger SIGPIPE under `set -o pipefail`.
is_allowed() {
  case "${nl}${allowed}${nl}" in
    *"${nl}$1${nl}"*) return 0 ;;
    *) return 1 ;;
  esac
}

status=0

# A standalone assignment, so set -e/pipefail stop the script if find or sort
# fails (inside a here-document their exit status would be ignored).
re_files=$(find src -name '*.re' | LC_ALL=C sort)

missing=''
while IFS= read -r re; do
  [ -n "$re" ] || continue
  if [ ! -f "${re}i" ] && ! is_allowed "$re"; then
    missing="$missing  $re
"
  fi
done <<EOF
$re_files
EOF

if [ -n "$missing" ]; then
  status=1
  echo "These modules have no interface file:" >&2
  printf '%s' "$missing" >&2
  cat >&2 <<'MSG'
Add a sibling .rei for each, exporting only what other modules use
(`make rei FILE=<path>` generates a starting point to trim). If one is a new
executable/entrypoint or a pure re-export shim, add it to ALLOWLIST in
scripts/check-interfaces.sh instead, under the matching comment.

MSG
fi

stale=''
while IFS= read -r re; do
  [ -n "$re" ] || continue
  if [ ! -f "$re" ]; then
    stale="$stale  $re (no such file)
"
  elif [ -f "${re}i" ]; then
    stale="$stale  $re (has ${re}i)
"
  fi
done <<EOF
$allowed
EOF

if [ -n "$stale" ]; then
  status=1
  echo "These ALLOWLIST entries in scripts/check-interfaces.sh are stale:" >&2
  printf '%s' "$stale" >&2
  echo "Remove them from ALLOWLIST." >&2
fi

shared_missing=''
while IFS= read -r rei; do
  [ -n "$rei" ] || continue
  if [ ! -f "$rei" ]; then
    shared_missing="$shared_missing  $rei
"
  fi
done <<EOF
$SHARED_INTERFACES
EOF

if [ -n "$shared_missing" ]; then
  status=1
  echo "These shared interfaces in SHARED_INTERFACES (scripts/check-interfaces.sh) are missing:" >&2
  printf '%s' "$shared_missing" >&2
  echo "Restore them, or if the allowlisted .re files sharing one are gone too, remove it." >&2
fi

if [ "$status" -eq 0 ]; then
  echo "check-interfaces: every src/**/*.re has a .rei or is allowlisted ($(printf '%s\n' "$allowed" | wc -l | tr -d ' ') allowlisted)."
fi
exit "$status"
