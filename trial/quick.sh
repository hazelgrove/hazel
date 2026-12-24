#!/usr/bin/env bash
# The quick suite in N shards, two at a time (2.8 GB each): quick.sh OUT N FROM TO
out=$1 n=$2; mkdir -p "$out"; export out n
seq $3 $4 | xargs -P 2 -I{} bash -c 'HAZEL_TEST_SHARD={}/$n HAZEL_JUNIT_PATH=$out/{}.xml bash test/run_node.sh test -q > $out/{}.log 2>&1; echo "shard {} exit $?: $(grep -aoE "Test Successful.*run|[0-9]+ failures?.*" $out/{}.log | tail -1)"'
