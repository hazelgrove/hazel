one() { # state program command
  local s=$1 p=$2 c=$3
  local a=$(date +%s.%N)
  out=$(cd $W/$s && NODE_OPTIONS="--max-old-space-size=4096" timeout 300 node --stack-size=8192 -r ./src/CLI/polyfill.js _build/default/src/CLI/cli.bc.js $c $TMPDIR/p3164/$p.hz 2>&1); rc=$?
  local b=$(date +%s.%N)
  printf '%-6s %-8s %-14s rc=%s %.1fs %s\n' $s $c $p $rc $(echo "$b - $a" | bc) "$(echo "$out" | tail -1 | cut -c1-60)"
}
for s in dev base sort f3287; do (for n in 125 250 500 1000 2000; do for k in value pattern function; do one $s $k-$n run; done; done) > $TMPDIR/t3164-$s.txt & done
wait
