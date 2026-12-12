#!/bin/sh
# Point the current opam switch at the package repositories Hazel needs, in
# addition to opam.ocaml.org (`default`). `make deps` and `make change-deps`
# run this; it only changes the current switch's repository selection
# (--this-switch), never other switches, and is safe to re-run.
#
#  - hazel-overlay-<checkout>: opam-overlay/ in this checkout, ranked first. It
#    shadows a few package versions with small patches (see
#    opam-overlay/README.md).
#  - hazel-janestreet-<commit>: Jane Street's own opam repository, which publishes
#    the v0.18 preview packages (Bonsai/virtual_dom for js_of_ocaml 6) that are
#    not on opam.ocaml.org yet. Pinned to a commit so `opam update` can't move
#    it; bump JANESTREET_COMMIT (and regenerate the lock file) to take a newer
#    preview. Ranked last.
#
# opam repository names are global (shared by all switches), so each name
# identifies its contents: the overlay's names the checkout it lives in and
# Jane Street's names the commit. Two checkouts (or branches pinning different
# previews) then never repoint each other's switches.
set -eu

OCAML_VERSION=5.4.1
JANESTREET_COMMIT=87ecbc30f3d92fc813c83c76a8f0155f83e8e8c3 # v0.18~preview.133.03+642
ROOT="$(cd "$(dirname "$0")/.." && pwd)"

have="$(opam var ocaml:version 2>/dev/null || true)"
if [ "$have" != "$OCAML_VERSION" ]; then
  switch="$(opam switch show 2>/dev/null || echo '?')"
  echo "error: Hazel needs OCaml $OCAML_VERSION, but the current opam switch ($switch) has '${have:-no OCaml}'." >&2
  echo "Create a switch for it first (see INSTALL.md), e.g.:" >&2
  echo "  opam switch create hazel ocaml-base-compiler.$OCAML_VERSION && eval \$(opam env --switch=hazel)" >&2
  exit 1
fi

# select_repo NAME URL RANK PREFIX: select repository NAME (at URL) for this
# switch at RANK, first deselecting (for this switch only) any other
# repository whose name starts with PREFIX, i.e. what this script selected
# before for another checkout or Jane Street commit, or under the fixed names
# it used to use.
select_repo() {
  for r in $(opam repository list --this-switch --short); do
    case "$r" in
      "$1") ;;
      "$4"*) opam repository remove "$r" --this-switch ;;
    esac
  done
  opam repository add "$1" "$2" --this-switch --rank="$3"
}

checkout_id="$(printf '%s' "$ROOT" | cksum | cut -d' ' -f1)"
select_repo "hazel-overlay-$checkout_id" "$ROOT/opam-overlay" 1 hazel-overlay
select_repo "hazel-janestreet-$(echo "$JANESTREET_COMMIT" | cut -c1-12)" \
  "git+https://github.com/janestreet/opam-repository.git#$JANESTREET_COMMIT" \
  -1 hazel-janestreet
opam repository list --this-switch
