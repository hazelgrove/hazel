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
# from where it stopped. Commit step 1's merge with `git commit --no-verify`:
# step 2 formats the whole branch with Reason 3.18 anyway, and Hazel's
# pre-commit hook would do it first (`dune fmt` with refmt 3.18 rewrites the
# files the merge didn't touch) and then refuse the commit over those unstaged
# changes. The script's own commits up to step 3 skip the hooks too.
#
# Steps 2 and 3 need refmt 3.18 on PATH, i.e. the OCaml 5.4.1 opam switch with
# #3124's dependencies. `make deps` on a branch that predates #3124 installs
# that branch's (older) lock file instead, so set the switch up from a checkout
# of TARGET; the script prints how if refmt is missing.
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
    wt="$(dirname "$PWD")/hazel-reason-3.18"
    cat >&2 << EOF
error: this needs refmt 3.18 on PATH, but \`refmt --version\` says: '${version:-not found}'.
If you already have an opam switch with Hazel's OCaml 5.4.1 dependencies,
activate it (e.g. \`eval "\$(opam env --switch=SWITCH --set-switch)"\`) and re-run this script.

Otherwise don't run \`make deps\` here: this branch's hazel.opam.locked predates
#3124 (OCaml 5.2.0, Reason 3.15.0). Set up the switch from a checkout of
$TARGET, e.g. a temporary worktree, then come back to this branch:
  git worktree add --detach $(printf %q "$wt") $TARGET
  cd $(printf %q "$wt")
  opam switch create hazel-5.4.1 ocaml-base-compiler.5.4.1
  eval "\$(opam env --switch=hazel-5.4.1 --set-switch)" && make deps
  cd $(printf %q "$PWD")
and re-run this script in that shell. Once the merge is done, run \`make deps\`
here too (it points the switch's opam overlay back at this checkout) and
remove the worktree (git worktree remove $(printf %q "$wt")).
EOF
    exit 1
    ;;
esac

echo "==> Merging ${REFMT_SHA:0:10}~1 (dev just before the Reason 3.18 reformat)"
if ! git merge --no-edit --no-verify "${REFMT_SHA}~1"; then
  cat >&2 << 'EOF'

These conflicts are real ones, not formatting: resolve them, `git add` the
files and `git commit --no-verify`, then re-run this script to continue.
(--no-verify skips Hazel's pre-commit hook: with refmt 3.18 it would reformat
the files this merge didn't touch and refuse the commit. The next step formats
the whole branch with Reason 3.18 anyway. If a plain `git commit` already
stopped that way, discard the hook's unstaged reformatting with
`git restore .` before committing with --no-verify.)
EOF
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
  git commit -q -a --no-verify -m "Reformat with Reason 3.18"
  echo "Committed the reformat as $(git rev-parse --short HEAD)."
fi

echo "==> Merging ${REFMT_SHA:0:10} (the reformat itself) with -s ours"
git merge -s ours --no-edit --no-verify "$REFMT_SHA" \
  -m "Merge Reason 3.18 reformat commit ($REFMT_SHA) via -s ours"

echo "==> Merging $TARGET"
if ! git merge --no-edit "$TARGET"; then
  echo >&2
  echo "Resolve these conflicts (from changes that landed after the reformat), \`git add\`" >&2
  echo "the files and \`git commit\`; the branch is then up to date with $TARGET." >&2
  exit 1
fi
