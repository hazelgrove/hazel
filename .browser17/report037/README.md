# Report 37 review snapshot

See [the shared DefStatics checker study](replay37/README.md) for the current Report 37 comparison. The remaining sections document earlier controls.
This experimental overlay runs against the pinned browser bundle in the [Report 37 kit](https://raw.githubusercontent.com/Adapton/adapton-reports/da55f794ec356870736c22d7f6790f60d63dedf1/reports/037/experiments-037.tar.gz). The default editor remains unchanged. See [discussion #88](https://github.com/Adapton/adapton-reports/issues/88).

## Review the dependency boundary

* In `cross/matched.py`, trace `fast37`, `step37`, `D(0)` and `finishBody37`. The first-binding shortcut can submit just one input. Renames still carry the previous scope and accumulated answers through the suffix. The caller also has a path that finishes every enclosing let.
* `next/prepare.py` generates variants. `next/editpatch` tracks scoped reads and use counts, including a narrow unused-warning conversion. Audit shadowing and lost uses. `next/finishpatch` caches individual results but still visits enclosing frames. Both are component experiments.
* `next/pieces.js` partitions flat programs for the evaluator and scans statics. `next/workerpatch` checks reconstruction in the worker. Probe changes and modules remain open.
* `next/scale.py` builds sparse and 50-reader fixtures. Treat a diagnostic mismatch as a failure even when counts agree. `next/analyze.py` checks the known mismatch on the high-fanout paste and excludes that graph result. Inspect identity and order before changing the oracle.
* `next/root.ml` is a separate native dependency test. Only two positions can bind the queried name. One indexed write and one cached binary demand return a persistent answer. A separate oracle visits all positions. This omits Hazel typing, dynamic candidate discovery, warnings, and request serialization. The CSV records work counts only.

## Replay

From this directory with the linked archive downloaded, use a fresh destination. Linux, Python 3.12, Playwright 1.55.0 and Chromium 140.0.7339.16 were used. Keep ports 8386 through 8391 free. Record host and power state separately.

```sh
echo '0a8d9a8fd1e8028d3196aa8d6e290ba9ed4ede957a60421b06dddfd055b1dd2c  experiments-037.tar.gz' | sha256sum -c -
tar xzf experiments-037.tar.gz
(cd experiments-037 && python3 reproduce.py verify && python3 reproduce.py setup)
cp -r first breadth next experiments-037/
(cd experiments-037 && REPORT_PORTABLE=1 bash next/replay.sh)
```

The native check uses OCaml 5.4.1 and Dune 3.25.0. The patch recreates the measured library source from the public release.

```sh
git clone https://github.com/Adapton/adapton-ml.git native
git -C native checkout --detach ee1293858837656bde325ab257cb5fb946f8b072
git -C native apply ../native.patch
(cd native && dune build src/adapton.cmxa)
bash next/root.sh native | diff -u next/root.csv -
```

The replay uses the kit's portable copy of the matched driver. The two files in `cross/` preserve the exact host settings used for measurement. They differ only in power checks and interpreter and browser paths. Leave the portable copies in place for replay on other machines.

## Visible wrapper regression check

Run `python3 next/folds.py` after generating the scale drivers. The two `wrapper` cases in next/replay.sh use port 8394 and count callback invocations in a separate audit. Each sparse edit submitted one input and ran three graph steps. Each of the two diagnostic folds still visited 1,601 entries at 400 definitions and 6,401 at 1,600. Neither probe callback ran on this trace. The assertions in next/analyze.py document the present failure of bounded work. Replace them with upper bounds once the adapter returns persistent diagnostic summaries.

The [cached diagnostic root follow-up](demand/README.md) includes the replacement, the same-site DefStatics control and the dense list-copy counterexample.

See [single-demand experiments and ordinary context control](compact/README.md) for the follow-up checks and replay commands.
