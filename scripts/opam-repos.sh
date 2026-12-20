#!/bin/sh
# Point the current opam switch at the package repositories Hazel needs, in
# addition to opam.ocaml.org (`default`). `make deps` and `make change-deps`
# run this (CI too, on top of the commits .github/opam-repositories.yml pins);
# it is safe to re-run.
#
#  - hazel-overlay-<switch>: opam-overlay/ in this checkout, ranked first. It
#    shadows a few package versions with small patches (see
#    opam-overlay/README.md).
#  - hazel-janestreet-<commit>: Jane Street's own opam repository, which publishes
#    the v0.18 preview packages (Bonsai/virtual_dom for js_of_ocaml 6) that are
#    not on opam.ocaml.org yet. Pinned to a commit so `opam update` can't move
#    it; bump JANESTREET_COMMIT (and regenerate the lock file) to take a newer
#    preview. Ranked last.
#
# opam repository names are global (shared by all switches), so each name says
# who may use it. The overlay's names the switch, so only this switch selects
# it, and pointing it at this checkout (set-url) never moves another switch;
# running this from another checkout just repoints this switch's overlay there.
# Jane Street's names the commit, so its contents never change under a switch.
# Selections only ever change for the current switch. Finally, any
# hazel-overlay*/hazel-janestreet* repository that no switch selects any more
# (an older selection, a removed switch, an older version of this script) is
# removed, so these names never pile up in the global configuration.
set -eu

OCAML_VERSION=5.4.1
JANESTREET_COMMIT=87ecbc30f3d92fc813c83c76a8f0155f83e8e8c3 # v0.18~preview.133.03+642
JANESTREET_URL="git+https://github.com/janestreet/opam-repository.git#$JANESTREET_COMMIT"
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OVERLAY_URL="file://$ROOT/opam-overlay"
export OPAMCOLOR=never # the table parsed below

have="$(opam var ocaml:version 2>/dev/null || true)"
if [ "$have" != "$OCAML_VERSION" ]; then
  switch="$(opam switch show 2>/dev/null || echo '?')"
  echo "error: Hazel needs OCaml $OCAML_VERSION, but the current opam switch ($switch) has '${have:-no OCaml}'." >&2
  echo "Create a switch for it first (see INSTALL.md), e.g.:" >&2
  echo "  opam switch create hazel ocaml-base-compiler.$OCAML_VERSION && eval \$(opam env --switch=hazel)" >&2
  exit 1
fi

switch="$(opam switch show)"
# A repository's name is also its directory under the opam root, so a local
# switch (named by its path) is named by the path's checksum instead.
case "$switch" in
  '' | *[!A-Za-z0-9_.-]*) switch_id="$(printf '%s' "$switch" | cksum | cut -d' ' -f1)" ;;
  *) switch_id="$switch" ;;
esac
overlay="hazel-overlay-$switch_id"
janestreet="hazel-janestreet-$(echo "$JANESTREET_COMMIT" | cut -c1-12)"

# Every configured repository, one per line: NAME URL [SELECTION...], where
# each SELECTION is a switch (as `name(rank/count)` or `name`) or <default>.
repos_table() {
  opam repository list --all | awk '!/^#/ && NF >= 2'
}

# Deselect, for this switch only, whatever this script selected before under
# another name: another switch's or checkout's overlay name, another Jane
# Street commit, or the fixed names hazel-overlay/hazel-janestreet it once used.
for r in $(opam repository list --this-switch --short); do
  case "$r" in
    "$overlay" | "$janestreet") ;;
    hazel-overlay* | hazel-janestreet*) opam repository remove "$r" --this-switch ;;
  esac
done

url="$(repos_table | awk -v n="$overlay" '$1 == n { print $2 }')"
if [ -z "$url" ]; then
  opam repository add "$overlay" "$OVERLAY_URL" --this-switch --rank=1
else
  if [ "$url" != "$OVERLAY_URL" ]; then
    # set-url is global, so first make sure the name really is this switch's
    # alone (a switch whose name collides with a local switch's checksum).
    # (Matched as text: a local switch's name may contain spaces.)
    others="$(repos_table | awk -v n="$overlay" -v s=" $switch(" '
      $1 == n {
        rest = substr($0, index($0, " " $2) + length($2) + 1)
        while ((i = index(rest, s)) > 0) {
          j = index(substr(rest, i), ")")
          rest = substr(rest, 1, i - 1) substr(rest, i + j)
        }
        sub(/^ +/, "", rest)
        if (rest != "") print rest
      }')"
    if [ -n "$others" ]; then
      echo "error: opam repository $overlay is also selected by: $others" >&2
      echo "Deselect it there (opam repository remove $overlay --on-switches=...) and re-run." >&2
      exit 1
    fi
    opam repository set-url "$overlay" "$OVERLAY_URL"
  fi
  opam repository add "$overlay" --this-switch --rank=1
fi
opam repository add "$janestreet" "$JANESTREET_URL" --this-switch --rank=-1

# Remove the hazel-* repositories no switch (and not the default selection)
# uses: with no selection left to change, --all-switches only drops the name
# from the global configuration.
for r in $(repos_table | awk 'NF == 2 && $1 ~ /^hazel-(overlay|janestreet)/ { print $1 }'); do
  opam repository remove "$r" --all-switches
done

opam repository list --this-switch
