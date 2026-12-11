#!/bin/sh
# Point the current opam switch at the package repositories Hazel needs, in
# addition to opam.ocaml.org (`default`). `make deps` and `make change-deps`
# run this; it only changes the current switch's repository selection
# (--this-switch), never other switches, and is safe to re-run.
#
#  - hazel-overlay: opam-overlay/ in this repository, ranked first. It shadows
#    a few package versions with small patches (see opam-overlay/README.md).
#  - hazel-janestreet: Jane Street's own opam repository, which publishes the
#    v0.18 preview packages (Bonsai/virtual_dom for js_of_ocaml 6) that are not
#    on opam.ocaml.org yet. Pinned to a commit so `opam update` can't move it;
#    bump JANESTREET_COMMIT (and regenerate the lock file) to take a newer
#    preview. Ranked last.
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

# add_repo NAME URL RANK. Repository names are global to opam, so a name that
# another checkout (or an older version of this script) registered is first
# pointed at URL; `add` then selects it for this switch at RANK.
add_repo() {
  if opam repository list --all --short | grep -qx "$1"; then
    opam repository set-url "$1" "$2"
  fi
  opam repository add "$1" "$2" --this-switch --rank="$3"
}

add_repo hazel-overlay "$ROOT/opam-overlay" 1
add_repo hazel-janestreet \
  "git+https://github.com/janestreet/opam-repository.git#$JANESTREET_COMMIT" -1
opam repository list --this-switch
