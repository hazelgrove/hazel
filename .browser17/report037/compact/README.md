# Which work survives a single demand?

These are correctness and work-count experiments on the pinned browser bundle. Instrumentation, validation, fresh runs and terminal replay make the timings unsuitable for engine comparisons. No editor default changes.

For saved evidence, follow the parent README through archive extraction. From the overlay directory run

```sh
cp -r first breadth next demand compact ordered wire scope readers reverse indexed itemline position37 graph37 discover37 experiments-037/
cd experiments-037
tar xzf compact/samples.tar.gz
bash compact/check.sh
```

For a new run use a separate clean extraction with the same overlay and the parent's setup. Skip sample extraction and run `REPORT_PORTABLE=1 bash compact/replay.sh`. The drivers create new job directories and require free loopback ports. The generator order matters. These patches target specific compiled symbols. Recheck layout before changing the bundle.

## What the experiments isolate

* **Terminal edit**. Replay a bounded literal change on a fixed let spine with retained templates and incoming scope. Five edits at 400 and 1,600 definitions use three writes and rebuild 21 and 27 nodes respectively. A lost use tests fallback. Recreating the legacy result still expands every enclosing let. Validation compares the full map, ordered diagnostics and elaboration and checks the retained version.
* **Worker**. The wire experiment sends a 139,796 or 578,767 byte base once and 264–268 byte deltas for the five edits. An independent worker reconstructs the projection and validates against full expansion. This measures the codec and representation only. [Hazel #2606](https://github.com/hazelgrove/hazel/pull/2606) caches successful evaluations by document and key. [#2673](https://github.com/hazelgrove/hazel/pull/2673) compares annotated elaborations. A stable RHS alone cannot establish reuse of its enclosing let. Evaluator work and frame latency remain open.
* **Ordering**. The ordered experiment fixes the earlier 50-reader paste discrepancy for these flat errors by ordering definitions and then walking IDs in descending map order within a definition. The paste touches 52 owners and 152 IDs. Compare both fresh runs. CompositionGo takes a bounded prefix of errors, so a multiset alone cannot certify the output.
* **Scope**. A shadowing rename reaches two graph callbacks in the sparse case. Raw stored contexts disagree on 1,196 of 1,201 expressions at 400 and 4,796 of 4,801 at 1,600. A versioned predecessor search passes the sampled name queries and retained-version checks. Callers must use the new lookup for this to help.
* **Highlighting**. Both engines read 399 expression contexts at 400 in the measured UI path. A reverse index updates four IDs for a single reader or 151 for 50 double readers. Compare highlight membership against fresh results for both binders. Indexed submission stops after two definitions using known trace information. The rest is checked separately. Finishing still visits 400 or 1,600 definitions.

## Ordinary DefStatics control

The itemline driver captures the item chain at c_P. For each edit it clears the history cell temporarily and obtains an independent DefStatics calculation. It checks aligned item IDs and compares lookup of a, a0 and ax in d_ctx_in and separately in common expression Info.ctx entries. inputs records mismatch count, item count and physically shared item maps across the two runs. contexts records mismatch count and compared expression count. The inherited view check is disabled for ordinary runs.

In renameMany an outer a = 7 and inner a0 = 1 both have integer type. Deleting the zero shadows a for 50 definitions containing a + a. On the changed spellings all 401 item inputs agree for these queries. Stored contexts disagree at 1,095 of 1,299 expressions. The sparse mixed-type rename99 shows 1,193 of 1,201. Undo to the original spelling restores agreement. Ordered diagnostics and elaboration agree throughout. The check asserts the discrepancy to reproduce this snapshot. This does not establish a wrong displayed answer or an incorrect binding at every use.

For a shared item checker, test ordinary reuse and graph reuse against independent recomputation. Include failed lookups and binder identity. Measure discovery, body checks, joins and materialization separately. A current context for an arbitrary editor query needs its own test.

See the [two-item graph](../graph37/README.md) for the shared-checker follow-up.
