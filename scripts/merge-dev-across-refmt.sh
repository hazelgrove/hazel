#!/usr/bin/env bash
# usage: scripts/merge-dev-across-refmt.sh [TARGET]
#
# A branch that predates #3124 doesn't have this script yet; run dev's copy:
#   git fetch origin && bash <(git show origin/dev:scripts/merge-dev-across-refmt.sh)
#
# Merge TARGET (default: origin/dev, fetched first) into the current branch,
# carrying a branch that predates #3124's "Reformat with Reason 3.18" commit
# (REFMT_SHA below) across it without the formatting conflicts a plain
# `git merge` would hit in every file both sides touched:
#
#  1. merge REFMT_SHA~1, i.e. dev up to just before the reformat: only real
#     conflicts can come up here;
#  2. reformat the result with refmt 3.18 (`dune build @fmt --auto-promote`,
#     the same deterministic step REFMT_SHA is) and commit that;
#  3. merge REFMT_SHA with `-s ours`: the branch is already formatted, so
#     its tree is what the reformat would have produced, with no conflicts;
#  4. merge TARGET, for whatever landed after #3124.
#
# A branch that already contains REFMT_SHA just gets step 4. If a merge stops
# on conflicts, resolve them, commit, and run the script again: it carries on
# from where it stopped.
set -euo pipefail

# The "Reformat with Reason 3.18" commit of #3124 (pure `dune build @fmt
# --auto-promote` output, also listed in .git-blame-ignore-revs).
REFMT_SHA=9c023673f08fdcf94ab91ebec8218c1b353c9d3f
TARGET=${1:-origin/dev}

die() {
  echo "error: $*" >&2
  exit 1
}

cd "$(git rev-parse --show-toplevel)"

if git rev-parse -q --verify MERGE_HEAD > /dev/null; then
  die "a merge is in progress. Resolve it and commit (or \`git merge --abort\`), then re-run this script."
fi
if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
  die "the working tree has uncommitted changes; commit or stash them first."
fi

# origin/dev and the like: fetch that branch from its remote first.
remote=${TARGET%%/*}
if [ "$remote" != "$TARGET" ] && git remote | grep -qxF "$remote"; then
  git fetch "$remote" "${TARGET#*/}"
fi
git rev-parse -q --verify "$TARGET^{commit}" > /dev/null || die "no such commit: $TARGET"

# The branch already has the reformat (or TARGET doesn't): a plain merge.
if git merge-base --is-ancestor "$REFMT_SHA" HEAD 2> /dev/null \
  || ! git merge-base --is-ancestor "$REFMT_SHA" "$TARGET" 2> /dev/null; then
  exec git merge --no-edit "$TARGET"
fi

# Step 2 must produce exactly what REFMT_SHA did, so it needs the same refmt.
version="$(refmt --version 2> /dev/null || true)"
case "$version" in
  *" 3.18."*) ;;
  *)
    echo "error: this needs refmt 3.18 on PATH, but \`refmt --version\` says: '${version:-not found}'." >&2
    echo "Activate the OCaml 5.4.1 opam switch Hazel now uses, e.g.:" >&2
    echo "  eval \$(opam env --switch=hazel)" >&2
    echo "or create one and install the dependencies (see INSTALL.md):" >&2
    echo "  opam switch create hazel ocaml-base-compiler.5.4.1 && eval \$(opam env --switch=hazel) && make deps" >&2
    exit 1
    ;;
esac

echo "==> Merging ${REFMT_SHA:0:10}~1 (dev just before the Reason 3.18 reformat)"
if ! git merge --no-edit "${REFMT_SHA}~1"; then
  echo >&2
  echo "These conflicts are real ones, not formatting: resolve them, \`git add\` the" >&2
  echo "files and \`git commit\`, then re-run this script to continue." >&2
  exit 1
fi

echo "==> Reformatting with $version"
# refmt can need more than one pass to reach a fixed point; @fmt fails while
# it still promotes changes. Its diffs go to a log, shown only if it never
# passes.
log="$(git rev-parse --git-path merge-dev-across-refmt.log)"
formatted=no
for _ in 1 2 3 4; do
  if dune build --root . @fmt --auto-promote > "$log" 2>&1; then
    formatted=yes
    break
  fi
done
if [ "$formatted" = no ]; then
  cat "$log" >&2
  die "\`dune build @fmt\` still fails after 4 passes; fix the error above, commit, and re-run this script."
fi
if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
  git commit -q -a -m "Reformat with Reason 3.18"
  echo "Committed the reformat as $(git rev-parse --short HEAD)."
fi

echo "==> Merging ${REFMT_SHA:0:10} (the reformat itself) with -s ours"
git merge -s ours --no-edit "$REFMT_SHA" \
  -m "Merge Reason 3.18 reformat commit ($REFMT_SHA) via -s ours"

echo "==> Merging $TARGET"
if ! git merge --no-edit "$TARGET"; then
  echo >&2
  echo "Resolve these conflicts (from changes that landed after the reformat), \`git add\`" >&2
  echo "the files and \`git commit\`; the branch is then up to date with $TARGET." >&2
  exit 1
fi
