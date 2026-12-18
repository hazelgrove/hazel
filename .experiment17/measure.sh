# Run in an expendable checkout of this branch. Replaces src and test.
set -euo pipefail
[ "${GITHUB_ACTIONS:-}" = true ] || exit 1
temp=$(mktemp -d)
fetch() {
  mkdir "$temp/$1"
  curl -fsSL --retry 3 "https://codeload.github.com/hazelgrove/hazel/tar.gz/$2" | tar -xz --strip-components=1 -C "$temp/$1"
}
fetch exp 003843e50c773cb4115891fb9c432ce5127b15d5
fetch fix 460f67767f773932dbd7c9536f86e8d48dea84e6
fetch mod 6103a927accab1f916c0cec6c743e875be6dda06
cp -a test "$temp/original"
ulimit -s unlimited || ulimit -s 1000000
node -v
lscpu | grep 'Model name'
for kind in dev fixed mod; do
  if [ "$kind" = fixed ]; then
    rsync -a --delete "$temp/original/" test/
    cp "$temp/fix/src/language/statics/Ctx.re" src/language/statics/
  elif [ "$kind" = mod ]; then
    rsync -a --delete "$temp/mod/src/" src/
    rsync -a --delete "$temp/mod/test/" test/
  fi
  python3 .experiment17/build.py "$temp" "$kind"
  dune build test/haz3ltest.bc.js test/idb_stub.js --profile dev
  node --stack-size=500000 --require ./_build/default/test/idb_stub.js ./_build/default/test/haz3ltest.bc.js test -v StaticsAdapton 2>&1 | tee "$kind.log17"
done
