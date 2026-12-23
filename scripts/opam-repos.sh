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
  echo "  opam switch create hazel ocaml-base-compiler.$OCAML_VERSION && eval \"\$(opam env --switch=hazel --set-switch)\"" >&2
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

# Every configured repository's name. Past the name, `--all`'s rows don't
# split into fields: they print URLs and local switches' paths (their names)
# verbatim, spaces included, and the default selection as `<default>` or, with
# several default repositories, `<default>(RANK/COUNT)`. So the default
# selection is read by name instead.
repositories() {
  opam repository list --all | awk '!/^#/ { print $1 }'
}

# The repositories new switches get by default, one name per line.
defaults="$(opam repository list --set-default --short)"

# Every switch's selection: one "REPOSITORY<tab>SWITCH" line per repository a
# switch selects.
selections() {
  switches="$(opam switch list --short)"
  [ -n "$switches" ] || return 0
  while IFS= read -r sw; do
    names="$(opam repository list --switch="$sw" --short)"
    [ -z "$names" ] || printf '%s\n' "$names" | while IFS= read -r r; do
      printf '%s\t%s\n' "$r" "$sw"
    done
  done <<EOF
$switches
EOF
}

# The URL of repository $1, which switch $2 selects: the switch's rows are
# RANK NAME URL, so the URL is all of the row after the name.
url_of() {
  opam repository list --switch="$2" | awk -v n="$1" '
    $2 == n { sub(/^ *[^ ]+ +[^ ]+ +/, ""); print; exit }'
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

repos="$(repositories)"
if ! printf '%s\n' "$repos" | awk -v n="$overlay" '$1 == n { f = 1 } END { exit !f }'; then
  opam repository add "$overlay" "$OVERLAY_URL" --this-switch --rank=1
else
  sel="$(selections)"
  users="$(printf '%s\n' "$sel" | awk -F '\t' -v n="$overlay" '$1 == n { print $2 }')"
  url=""
  [ -z "$users" ] || url="$(url_of "$overlay" "$(printf '%s\n' "$users" | head -n 1)")"
  if [ "$url" != "$OVERLAY_URL" ]; then
    # set-url is global, so first make sure the name really is this switch's
    # alone (a switch whose name collides with a local switch's checksum).
    others="$(
      printf '%s\n' "$defaults" | grep -qxF -e "$overlay" && echo '<default>'
      printf '%s\n' "$users" | grep -vxF -e "$switch" -e '' || true
    )"
    if [ -n "$others" ]; then
      echo "error: opam repository $overlay is also selected by:" >&2
      printf '%s\n' "$others" | sed 's/^/  /' >&2
      echo "Deselect it there (opam repository remove $overlay --on-switches=..., or --set-default for <default>) and re-run." >&2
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
used="$(selections)"
for r in $(repositories | grep -E '^hazel-(overlay|janestreet)'); do
  { printf '%s\n' "$used" | cut -f 1; printf '%s\n' "$defaults"; } | grep -qxF -e "$r" \
    || opam repository remove "$r" --all-switches
done

opam repository list --this-switch
