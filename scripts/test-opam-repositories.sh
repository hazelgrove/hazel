#!/usr/bin/env bash
# Offline smoke test of bump-opam-repositories.sh,
# fetch-opam-repositories.sh, when `make change-deps` runs the former, and
# which opam repositories opam-repos.sh leaves configured: `git ls-remote`,
# `curl`, `opam` and `dune` are stubbed.
set -euo pipefail

scripts=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

mkdir -p "$tmp/bin" "$tmp/work/.github" "$tmp/tarball/top"
cat > "$tmp/bin/git" <<STUB
#!/bin/sh
[ "\$1" = ls-remote ] || exec "$(command -v git)" "\$@"
case \$2 in
  https://github.com/o/a.git) printf '%040d\tHEAD\n' 1 ;;
  https://github.com/o/b.git) printf '%040d\tHEAD\n' 2 ;;
  *) exit 128 ;;
esac
STUB
echo 'opam-version: "2.0"' > "$tmp/tarball/top/repo"
tar -czf "$tmp/repo.tar.gz" -C "$tmp/tarball" top
printf '#!/bin/sh\ncat "%s"\n' "$tmp/repo.tar.gz" > "$tmp/bin/curl"
chmod +x "$tmp/bin/git" "$tmp/bin/curl"
export PATH="$tmp/bin:$PATH"

cd "$tmp/work"
git init -q
file=.github/opam-repositories.yml
old=$(printf '%040d' 9)
one=$(printf '%040d' 1)
two=$(printf '%040d' 2)
fail() { echo "FAIL: $*" >&2; exit 1; }

printf '# comment\na: https://github.com/o/a/archive/%s.tar.gz\nb: https://github.com/o/b/archive/HEAD.tar.gz\n' "$old" > $file
"$scripts/bump-opam-repositories.sh" > /dev/null
printf '# comment\na: https://github.com/o/a/archive/%s.tar.gz\nb: https://github.com/o/b/archive/%s.tar.gz\n' "$one" "$two" |
  diff - $file || fail "bump rewrite"

"$scripts/fetch-opam-repositories.sh" "$tmp/out" > "$tmp/mapping"
out=$(cd "$tmp/out" && pwd)
printf 'a: file://%s/a-%s\nb: file://%s/b-%s\n' "$out" "$one" "$out" "$two" |
  diff - "$tmp/mapping" || fail "fetch mapping"
test -f "$out/a-$one/repo" || fail "fetch extraction"

# A bad entry after a good one fails without touching the file.
for bad in "c: https://github.com/o/missing/archive/$old.tar.gz" \
  "c: git+https://github.com/o/a.git#$old"; do
  printf 'a: https://github.com/o/a/archive/%s.tar.gz\n%s\n' "$old" "$bad" > $file
  cp $file "$tmp/before"
  ! "$scripts/bump-opam-repositories.sh" > /dev/null 2>&1 || fail "accepted $bad"
  cmp $file "$tmp/before" || fail "file changed on $bad"
done

echo '# nothing' > $file
! "$scripts/bump-opam-repositories.sh" > /dev/null 2>&1 || fail "accepted an empty file"

# `make change-deps` repins only if the lock file it writes differs from HEAD,
# and never with SKIP_OPAM_REPO_BUMP set. The stub `opam lock` writes $LOCK
# plus a host- line, which the target strips before comparing.
cat > "$tmp/bin/opam" <<'STUB'
#!/bin/sh
[ "$1" != lock ] || printf '%s\nhost-arch\n' "$LOCK" > hazel.opam.locked
STUB
printf '#!/bin/sh\n' > "$tmp/bin/dune"
chmod +x "$tmp/bin/opam" "$tmp/bin/dune"
unset SKIP_OPAM_REPO_BUMP MAKEFLAGS MFLAGS MAKELEVEL

mkdir -p "$tmp/make/scripts"
cp "$scripts/../Makefile" "$tmp/make/"
printf '#!/bin/sh\necho yes > bumped\n' > "$tmp/make/scripts/bump-opam-repositories.sh"
printf '#!/bin/sh\n' > "$tmp/make/scripts/opam-repos.sh"
chmod +x "$tmp/make/scripts/bump-opam-repositories.sh" "$tmp/make/scripts/opam-repos.sh"
cd "$tmp/make"
git init -q
echo old > hazel.opam.locked
git add hazel.opam.locked
git -c user.name=test -c user.email=test@example.com -c commit.gpgsign=false \
  commit -q --no-verify -m lock

# Prints whether `make change-deps` ran the bump script.
change_deps() {
  echo no > bumped
  make change-deps > "$tmp/make.log" 2>&1 || { cat "$tmp/make.log" >&2; return 1; }
  cat bumped
}
got=$(LOCK=old change_deps)
[ "$got" = no ] || fail "bumped with an unchanged lock file"
got=$(LOCK=new change_deps)
[ "$got" = yes ] || fail "no bump with a changed lock file"
got=$(LOCK=new SKIP_OPAM_REPO_BUMP=1 change_deps)
[ "$got" = no ] || fail "bumped despite SKIP_OPAM_REPO_BUMP"

# opam-repos.sh, against an opam stub that keeps the global repository list
# and each switch's selection in $OPAMSTATE, behaving as opam 2.5 does for the
# commands the script runs. Two checkouts (A, B) of the script and three
# switches; afterwards, every hazel-* repository must be selected by some
# switch, and each switch's overlay must point at the checkout last run in it.
mkdir -p "$tmp/opambin" "$tmp/A/scripts" "$tmp/A/opam-overlay" \
  "$tmp/B/scripts" "$tmp/B/opam-overlay"
cp "$scripts/opam-repos.sh" "$tmp/A/scripts/"
cp "$scripts/opam-repos.sh" "$tmp/B/scripts/"
cat > "$tmp/opambin/opam" <<'STUB'
#!/usr/bin/env bash
# Global repositories: $OPAMSTATE/repos, "NAME URL" lines. A switch's
# selection: $OPAMSTATE/sel/<cksum of its name>, names in rank order, with
# its name in .../<cksum>.name.
set -euo pipefail
st=$OPAMSTATE sw=${OPAMSWITCH:?}
mkdir -p "$st/sel"; touch "$st/repos"
key() { printf '%s' "$1" | cksum | cut -d' ' -f1; }
sel="$st/sel/$(key "$sw")"; [ -f "$sel" ] || { : > "$sel"; echo "$sw" > "$sel.name"; }
url_of() { awk -v n="$1" '$1 == n { print $2 }' "$st/repos"; }
norm() { case $1 in /*) echo "file://$1" ;; *) echo "$1" ;; esac; }
deselect() { grep -vx "$2" "$1" > "$1.tmp" || true; mv "$1.tmp" "$1"; }
case "$1 $2" in
  "var ocaml:version") echo 5.4.1 ;;
  "switch show") echo "$sw" ;;
  "repository list")
    if [ "${3:-}" = --all ]; then
      echo '# Repository # Url # Switches(rank)'
      while read -r name url; do
        line="$name $url"
        while IFS= read -r f; do  # switches in name order
          s=${f%.name}; r=$(grep -nx "$name" "$s" | cut -d: -f1 || true)
          [ -z "$r" ] || line="$line $(cat "$f")($r/$(wc -l < "$s" | tr -d ' '))"
        done < <(for f in "$st"/sel/*.name; do printf '%s\t%s\n' "$(cat "$f")" "$f"; done | sort | cut -f2)
        echo "$line"
      done < "$st/repos"
    else cat "$sel"; fi ;;
  "repository add")
    name=$3; url=""; rank=""
    for a in "${@:4}"; do
      case $a in --rank=*) rank=${a#--rank=} ;; --this-switch) ;; *) url=$(norm "$a") ;; esac
    done
    have=$(url_of "$name")
    if [ -z "$have" ]; then
      [ -n "$url" ] || { echo "no such repository $name" >&2; exit 2; }
      echo "$name $url" >> "$st/repos"
    elif [ -n "$url" ] && [ "$url" != "$have" ]; then
      echo "$name is registered with a different address" >&2; exit 2
    fi
    deselect "$sel" "$name"
    if [ "$rank" = 1 ]; then { echo "$name"; cat "$sel"; } > "$sel.tmp"; mv "$sel.tmp" "$sel"
    else echo "$name" >> "$sel"; fi ;;
  "repository set-url")
    [ -n "$(url_of "$3")" ] || exit 2
    awk -v n="$3" -v u="$(norm "$4")" '$1 == n { $2 = u } 1' "$st/repos" > "$st/repos.tmp"
    mv "$st/repos.tmp" "$st/repos" ;;
  "repository remove")
    case $4 in
      --this-switch) deselect "$sel" "$3" ;;
      --all-switches)
        for f in "$st"/sel/*.name; do deselect "${f%.name}" "$3"; done
        awk -v n="$3" '$1 != n' "$st/repos" > "$st/repos.tmp"; mv "$st/repos.tmp" "$st/repos" ;;
      *) exit 2 ;;
    esac ;;
  *) echo "opam stub: unexpected $*" >&2; exit 2 ;;
esac
STUB
chmod +x "$tmp/opambin/opam"
export OPAMSTATE="$tmp/opamstate"
js="hazel-janestreet-$(sed -n 's/^JANESTREET_COMMIT=\([0-9a-f]\{12\}\).*/\1/p' "$scripts/opam-repos.sh")"
[ "$js" != hazel-janestreet- ] || fail "no JANESTREET_COMMIT in opam-repos.sh"
repos() { PATH="$tmp/opambin:$PATH" OPAMSWITCH=x opam repository list --all | sed 1d | sort; }
run() { # run CHECKOUT SWITCH
  PATH="$tmp/opambin:$PATH" OPAMSWITCH="$2" "$tmp/$1/scripts/opam-repos.sh" > "$tmp/repos.log" 2>&1 \
    || { cat "$tmp/repos.log" >&2; return 1; }
}
expect() { # expect WHAT, then the `opam repository list --all` rows on stdin
  sort > "$tmp/want"
  repos | diff - "$tmp/want" >&2 || fail "$1"
}
selection() { # the stub's selection file for switch $1
  echo "$OPAMSTATE/sel/$(printf '%s' "$1" | cksum | cut -d' ' -f1)"
}
A="file://$tmp/A/opam-overlay" B="file://$tmp/B/opam-overlay"
JS="git+https://github.com/janestreet/opam-repository.git#$(sed -n 's/^JANESTREET_COMMIT=\([0-9a-f]*\).*/\1/p' "$scripts/opam-repos.sh")"

# What older versions of the script left: sw1 using an overlay named by A's
# path, B's no longer used by any switch, sw2 using the fixed name at B.
mkdir -p "$OPAMSTATE/sel"
printf 'hazel-overlay-111 %s\nhazel-overlay-222 %s\nhazel-overlay %s\ndefault https://opam.ocaml.org\n' \
  "$A" "$B" "$B" > "$OPAMSTATE/repos"
printf 'hazel-overlay-111\ndefault\n' > "$(selection sw1)"; echo sw1 > "$(selection sw1).name"
printf 'hazel-overlay\ndefault\n' > "$(selection sw2)"; echo sw2 > "$(selection sw2).name"

run A sw1 || fail "A in sw1"
expect "A in sw1" <<EOF
default https://opam.ocaml.org sw1(2/3) sw2(2/2)
hazel-overlay $B sw2(1/2)
hazel-overlay-sw1 $A sw1(1/3)
$js $JS sw1(3/3)
EOF
run B sw1 || fail "B in sw1"  # repoints sw1's overlay only
expect "B in sw1" <<EOF
default https://opam.ocaml.org sw1(2/3) sw2(2/2)
hazel-overlay $B sw2(1/2)
hazel-overlay-sw1 $B sw1(1/3)
$js $JS sw1(3/3)
EOF
run A sw2 || fail "A in sw2"
run A sw2 || fail "A in sw2, again"
expect "A in sw2" <<EOF
default https://opam.ocaml.org sw1(2/3) sw2(2/3)
hazel-overlay-sw1 $B sw1(1/3)
hazel-overlay-sw2 $A sw2(1/3)
$js $JS sw1(3/3) sw2(3/3)
EOF

# `opam switch remove sw1`: its overlay goes at the next run in any switch.
# A local switch is named by its path, which is not usable as a name.
mv "$(selection sw1).name" "$(selection sw1).removed"
run B "$tmp/local switch" || fail "B in a local switch"
id=$(printf '%s' "$tmp/local switch" | cksum | cut -d' ' -f1)
[ "$(repos | grep -c '^hazel-overlay-sw1 ')" = 0 ] || fail "kept a removed switch's overlay"
repos | grep -qx "hazel-overlay-$id $B $tmp/local switch(1/2)" \
  || { repos >&2; fail "local switch overlay"; }
run A "$tmp/local switch" || fail "A in a local switch"
repos | grep -qx "hazel-overlay-$id $A $tmp/local switch(1/2)" \
  || { repos >&2; fail "local switch overlay, repointed"; }

# A name some other switch selects is never repointed.
echo hazel-overlay-sw3 >> "$(selection sw2)"
echo "hazel-overlay-sw3 $B" >> "$OPAMSTATE/repos"
before=$(repos)
! run A sw3 2> /dev/null || fail "repointed an overlay another switch selects"
[ "$(repos)" = "$before" ] || fail "changed repositories on refusing"

echo OK
