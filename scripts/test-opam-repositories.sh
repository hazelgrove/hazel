#!/usr/bin/env bash
# Offline smoke test of bump-opam-repositories.sh,
# fetch-opam-repositories.sh and when `make change-deps` runs the former:
# `git ls-remote`, `curl`, `opam` and `dune` are stubbed.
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

echo OK
