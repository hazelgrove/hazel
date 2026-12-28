# One cached diagnostic root for Report 37

This experiment removes the two whole-map folds from the visible Standing wrapper. It keeps the underlying graph, probe handling, editor and ordinary DefStatics unchanged. It is a browser overlay for the pinned bundle. The cache is a JavaScript consumer of a persistent map, separate from the native DCG.

## How it works

`build.py` replaces the paired calls to `aS4` and `bbV` in `bZ$` with one request to `diagnosticRoot37`. The map uses the compiled CD layout with left child, ID, info, right child and height. Cached subtrees rely on immutable nodes and the original predicates depending only on the entry. A WeakMap associates each node with two filtered trees. A clean request hits the root. Changed paths reuse unchanged siblings. Setup visits the full map and pays for all summaries.

The original fold visits ascending keys and prepends matching primary IDs. The adapter emits that exact order. It can reuse a list only when the incoming tail is identical. The sparse tree skips empty subtrees. Dense lists can still require linear copying. A tree-aware consumer is needed before claiming bounded work for dense outputs.

## Reproduce

Use a fresh extraction of the pinned archive in the [review guide](../README.md). Copy first, breadth, next and demand from the review snapshot into the extracted experiments-037 directory. Keep its portable cross directory. Use Linux, Python 3.12, Playwright 1.55.0, Chromium 140.0.7339.16 and Node 22.24.0. From the extraction root run the following commands. Ports 8395–8397 must be free for live runs.

```sh
node demand/test.cjs
bash demand/prepare.sh
export REPORT_PORTABLE=1
bash demand/run.sh
python3 demand/check.py
bash demand/time.sh
python3 demand/time.py
```

Use the archive's `python3 reproduce.py setup` before live runs. To check the saved evidence instead, unpack `tar xzf demand/samples.tar.gz` into a fresh extraction and run only the two Python checks. The sample logs retain case, power, completion and mismatch records. The rows contain the complete recorded audits. Local measurements used AC power and the balanced profile. The kit pins the original compiler and browser bundle. The overlay changes no compiler flags.

## What the counters say

Each cell below gives paste then undo for the same fixed-name sparse edit. For DefStatics and original Standing the figures count entries **per fold**. Both error and warning scans execute. For the new root the figures count newly built nodes for both summaries together. These operations differ, so do not divide the figures to estimate a speedup.

| Definitions | Ordinary DefStatics | Original Standing | New summary nodes | List cells allocated |
| --- | --- | --- | --- | --- |
| 400 | 11 / 11 | 1,601 / 1,601 | 65 / 60 | 1 / 0 |
| 1,600 | 11 / 11 | 6,401 / 6,401 | 72 / 60 | 1 / 0 |

Original scan callbacks were zero in the new path. All three arms process the full info map at startup. The separate clean request built no nodes and copied no list cells. The independent oracle then runs the old folds outside the measured interval. Those visits appear in the audit object's errors and warnings fields, separate from the visible traffic counters. The diagnostic test checks identity of the two returned lists on a clean request and exact equality against the original folds on the very same map.

The Fresh comparison checks ordered diagnostics with payloads and elaboration after every action. Both rename traces and the final expression passed. The scoped variant retains the prior singleton warning normalization after the summary. The final expression still finishes 400 frames and rebuilds 1,494 of 1,601 summary nodes per edit. The 50-reader paste fails ordered comparison even though the serialized multisets agree. Its timing is excluded. The new root reproduces the original ordering on its own map. Never sort results to waive that failure.

The synthetic test also covers historical versions, clean requests, primary IDs, mixed warnings and errors. Removing the smallest ID from 1,024 errors changes 11 tree nodes but copies 1,023 list cells. These results qualify as component evidence only. The experiment does not remove predecessor propagation, change the evaluator pieces scan or demonstrate one root for all visible outputs.

## Short timing control

400 definitions, visible checker interval, hidden Fresh and whole-request control. Two orders, one timing session per arm in each order. Each session contains the initial paste, a type change and undo. Trial zero independently validated both answers with no inner timers. All figures are milliseconds.

| Arm | Order 1 initial / paste / undo | Order 2 initial / paste / undo | Median initial | Median repair |
| --- | --- | --- | ---: | ---: |
| Ordinary DefStatics | 32.3 / 5.6 / 7.2 | 30.8 / 5.3 / 5.4 | 31.55 | 5.50 |
| Standing | 42.2 / 2.8 / 2.7 | 36.6 / 2.5 / 2.0 | 39.40 | 2.60 |
| Standing with summaries | 35.6 / 2.5 / 1.5 | 33.9 / 2.5 / 2.7 | 34.75 | 2.50 |

The repair difference between Standing variants reversed by order. These samples demonstrate removal of two scans, but give weak evidence about elapsed savings. Startup still processes the whole map. The 1,600-definition run is a work audit only.
