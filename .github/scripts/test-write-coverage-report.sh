#!/usr/bin/env bash
# Offline test of write-coverage-report.sh, in a temporary repository whose
# commit has a non-ASCII subject and author. `bisect-ppx-report` is stubbed.
set -euo pipefail

scripts=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
script="$scripts/write-coverage-report.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

fail() { echo "FAIL: $*" >&2; exit 1; }

# Like the real `coveralls [--git] FILE`: --git adds the commit's subject and
# author escaped as OCaml strings, which is not JSON when they are non-ASCII.
mkdir "$tmp/bin" "$tmp/repo"
cat > "$tmp/bin/bisect-ppx-report" <<'STUB'
#!/bin/sh
[ "$1" = coveralls ] || exit 2
shift
git=
for a; do
  case $a in --git) git=1 ;; *) out=$a ;; esac
done
{
  printf '{'
  [ -z "$git" ] ||
    printf '%s' '"git":{"head":{"author_name":"Ren\195\169e","message":"caf\195\169"}},'
  printf '"source_files":[{"name":"a.ml","coverage":[1,0,null]}]}'
} > "$out"
STUB
chmod +x "$tmp/bin/bisect-ppx-report"
export PATH="$tmp/bin:$PATH"

cd "$tmp/repo"
git init -q
export GIT_AUTHOR_NAME='Renée' GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME='Renée' GIT_COMMITTER_EMAIL=test@example.com
git -c commit.gpgsign=false commit -q --no-verify --allow-empty -m 'café'
id=$(git rev-parse HEAD)

bash "$script" report.json || fail "script failed"
node -e '
  const [file, id] = process.argv.slice(1);
  require("assert").deepStrictEqual(
    JSON.parse(require("fs").readFileSync(file, "utf8")),
    { git: { head: { id } },
      source_files: [{ name: "a.ml", coverage: [1, 0, null] }] });
' report.json "$id" || fail "wrong report"

for tool in git node; do
  mkdir "$tmp/no-$tool"
  printf '#!/bin/sh\nexit 1\n' > "$tmp/no-$tool/$tool"
  chmod +x "$tmp/no-$tool/$tool"
  ! PATH="$tmp/no-$tool:$PATH" bash "$script" "no-$tool.json" 2> /dev/null ||
    fail "succeeded although $tool failed"
  [ ! -e "no-$tool.json" ] || fail "left a report although $tool failed"
done

echo OK
