# Run in an expendable checkout of this branch. Replaces src and test.
set -euo pipefail
[ "${GITHUB_ACTIONS:-}" = true ] || exit 1
temp=$(mktemp -d)
fetch() {
  mkdir "$temp/$1"
  curl -fsSL --retry 3 "https://codeload.github.com/hazelgrove/hazel/tar.gz/$2" | tar -xz --strip-components=1 -C "$temp/$1"
}
fetch exp 003843e50c773cb4115891fb9c432ce5127b15d5
if [ "${1:-}" = engines ]; then
  fetch revised 3eae1f1591998a60888d2a746c58af9c2de5fe3c
  builds=(revised current)
else
  builds=(dev mod fixed)
  fetch fix 460f67767f773932dbd7c9536f86e8d48dea84e6
  fetch mod 6103a927accab1f916c0cec6c743e875be6dda06
fi
cp -a test "$temp/original"
cp -a src "$temp/devsrc"
cp -a hazel-programs "$temp/programs"
ulimit -s unlimited || ulimit -s 1000000
node -v
lscpu | grep 'Model name'
for kind in "${builds[@]}"; do
  rsync -a --delete "$temp/original/" test/
  if [ "$kind" = dev ] || [ "$kind" = fixed ]; then
    rsync -a --delete "$temp/devsrc/" src/
    rsync -a --delete "$temp/programs/" hazel-programs/
  fi
  if [ "$kind" = fixed ]; then
    rm -rf src/adapton_ml
    cp "$temp/fix/src/language/statics/Ctx.re" src/language/statics/
  elif [ "$kind" = mod ]; then
    rsync -a --delete "$temp/mod/hazel-programs/" hazel-programs/
    rsync -a --delete "$temp/mod/src/" src/
    rsync -a --delete "$temp/mod/test/" test/
  fi
  python3 .experiment17/build.py "$temp" "$kind"
  dune build test/haz3ltest.bc.js test/idb_stub.js --profile dev
  if [ "${SPACE_ONLY:-}" != 1 ]; then
    HAZEL_BENCH=1 node --stack-size=500000 --require ./_build/default/test/idb_stub.js ./_build/default/test/haz3ltest.bc.js test -v StaticsAdapton 2>&1 | tee "$kind.log17" | grep -v '\[SKIP\]'
  fi
  HAZEL_BENCH=1 node --expose-gc --trace-gc-nvp --stack-size=500000 --require ./.experiment17/memory.cjs --require ./_build/default/test/idb_stub.js ./_build/default/test/haz3ltest.bc.js test -v StaticsAdapton 2>&1 | python3 .experiment17/space.py | tee "$kind-space.log17"
done
