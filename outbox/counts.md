# Performance Counts for Open Pull Requests

All counts are exact V8 block counts (via `bench/scaling/count_work.js`, release profile) or existing Hazel node/step/call counters, verified identical across two fresh runs. "Ordinary key" is one key (`Insert("1")`) typed in the middle of a 400-line Hazel program (`ord400.re`: editor edit + statics + syntax + incremental re-evaluation; `edit + re-eval = total` V8 blocks).

| PR | Situation | Before | After | Change | Ordinary key (400 lines, before -> after) | Judgment |
|---|---|---:|---:|---:|---|---|
| #4123 | `modules beside each other`, cold `eval` (n=64 / 2n=128) and `re-eval` (n=64 / 2n=128) | eval: 479,018 / 1,232,346; re-eval: 653,870 / 1,631,898 | eval: 300,994 / 629,112; re-eval: 576,208 / 1,239,867 | eval: -37.2% / -48.9%; re-eval: -11.9% / -24.0% | 23,311,074 -> 23,383,476 (+0.31%; edit 21,146,445 -> 21,147,504, re-eval 2,164,629 -> 2,235,972, +3.30%) | **gain**: when evaluating multi-module or multi-definition programs where earlier bindings stay live across later definitions (cold eval already -22.8% at 8 modules and -48.9% at 128; re-eval -11.9% at 64 and -24.0% at 128; small +3.3% re-eval overhead on a flat chain) |
