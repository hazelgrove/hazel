# What #3447 adds to rich

These are V8 blocks, one fresh Node v24.22.3 process per row. Dev is
1914ec3d7c, also the merge base. Head is 424a6081a5. Names takes just
the two BuiltinsADT files from head onto dev, including KeyEvent and
MouseEvent alongside Html, Attr and their constructors.

| Build | read | makeTerm | cold/statics | cold/syntax | tydi/completion |
|---|---:|---:|---:|---:|---:|
| dev |334038|741444|180005|94755|324|
| dev again |334038|741444|180005|94755|324|
| head |333953|739938|189159|96346|341|
| names |332516|738069|190295|93930|317|

I built bench/hazel_bench.bc.js with dune's release profile on the
hazel-js-upgrade switch and used the rich invocation in
bench/perf_report.py measure_blocks (including count_work.js, --expose-gc
and --stack-size=8192). No skipped cases. The head adds 5.09% statics,
1.68% syntax and 17 completion blocks here. The quoted completion
endpoints 425 and 442 differ by 101 each from mine. Names alone more
than accounts for the statics increase in size, but even read moves.

## Hold the program IDs fixed

The seed in bench/scaling/count_work.js fixes the random tail of Id.mk.
It leaves the counter in src/util/Id.re running. Before the warmup read
(first takeWork), its low word was 3945 on dev, 4681 with names, 4689
on head. In scratch copies of the release JS I exposed the minter's
lo ref just before the function that increments it, and advanced lo[1]
to 4689 once at the first takeWork. No IDs were reused. Exposing the ref
without advancing it reproduced the original counts.

All these runs now give 333953 read, 739938 makeTerm, 96346 syntax
and 341 completion. Even unmodified dev code with just that counter
advanced gives the reported increases for syntax and completion.

| With head's program IDs | cold/statics |
|---|---:|
| dev |178246|
| head |189159|
| head bypassing one Exp wrapper call |189115|
| names |189115|
| names without KeyEvent and MouseEvent aliases |189083|
| names without the 89 new constructor entries |185844|
| names without Html and Attr and their constructors |178340|

I selected the omissions at startup in BuiltinsADT. I omitted the product
aliases from types, filtered constructor entries by Ctx.result_head_name_of
before adding types, or omitted the two sums from parameterized_aliases.
With everything enabled the probe reproduced 189115. The rows measure
separate omissions and need not add, since tree shape depends on insertions.

I kept per-function V8 range totals from the same takePreciseCoverage
calls. Head introduces a forwarding function in Exp.re called 44 times
by strip_wrappers. In a scratch bundle I called split_layers(false, e)
directly there, keeping the same wrapper cases. This removes exactly 44
blocks with all the renderer, livelit and JSON changes still present.
So the declarations account for 10869 of 10913 extra statics blocks at
fixed IDs. The ID shift offsets 1759 of those 10913 in the raw comparison.

## Where statics spends the blocks

BuiltinsADT.constructor_entries and Builtins.builtins_ctx are built once.
Ctx.names_of memoizes the persistent maps by list identity. Ctx.lookup_ctrs
finds a name in terms. It does not scan the 89 extra constructors.

* At fixed IDs the compiled Map.find loop still has 686 calls. Its body
  and branches add 3054 blocks. TyVar.compare rises from 853 calls to
  1387. Even omitting all new constructors leaves those 1387 calls.
  For a separate diagnostic I mirrored the search in the generated
  Map.find, counting nodes visited per key (excluding these probes from
  the block measurements). The site's Choice has 244 finds on both sides,
  visiting 733 versus 1219 nodes. A has 20 visiting 62 versus 98.
  Full has 61 visiting 548 on both. The alias insertions reshaped the
  balanced type-variable tree. The extra work depends on the program's
  hot names and their paths. There is no flat tax per lookup per global.
* Statics.by_key does call FloatLitBits.of_key on a miss, once here.
  A signed-zero hit also needs the walk. FloatLitBits.ctx folds all
  entries, including constructor schemas, even though TermBase.holds_other_terms
  already remembers which types can contain expressions. There are 93
  extra visits. V8 attributes 1954 extra blocks to this walk and its
  callees, including 1869 for the 89 constructors. The other 8915
  are in map operations, comparisons and their call machinery.

## Skip repeated empty walks

I extended the existing fold in FloatLitBits.re. An ObjectTable, the
same weak identity table used by the type walker, records a nonempty
entry list only when the fold returns its input accumulator unchanged.
This works across expected types and expressions because even revisiting
an already seen type or environment records a sharing marker. Every
float changes the accumulator too. Any new list, including a changed
binding with the same ID, takes the original path. An unused key can be
collected. Native builds without weak object tables keep the old walk.

The harness warmup pays for the first visit. On dev with the original
IDs this takes rich statics from 180005 to 175642, saving 4363 blocks.
With IDs aligned, dev goes from 178246 to 173883 and names from 189115
to 182798 (6317 saved). The gap falls by 1954, to 8915. I left the
maps alone. Their paths vary with the workload and a second index would
have to preserve the same shadowing and both type name keys.

## Checks

The context must still contribute its literal after a walk that already
saw its type in the expected type. The nearby ctx_signed_zero test
(test/statics/Test_Statics_MemoKey.re on dev, line 69) constructs a new
list on each run. It cannot exercise reuse of the same list with a
different incoming sharing state. I reused its proof_of fixture for this
two-call check. This is an object-sharing condition across calls.
Generating more source programs would not control that identity.

On dev there is no reuse to invalidate. As a negative control I compared
only the bits lists instead of the accumulators. Statics.MemoKey case 11
then got an empty list instead of the bits of -0.0 on the second walk.
All 14 cases pass with the repair. The case is deterministic (default
seed 42), and JUnit recorded 0 seconds added. make fmt, make ci-check,
the quick suite (9889 passed, 20 skipped) and make ci-test-perf passed.

For the full comparison I used a scratch copy of bench/perf-compare.sh
against an archive of the merge base with fresh output paths, omitting
cleanup commands and running the two count processes side by side.
No block count rose. Besides rich, let100 and let500 each saved 3394
cold statics blocks and saved 3796 and 5396 edit statics blocks
respectively. Evaluator work and incremental counts were unchanged.
I did not run the slow suite. I repeated the three original rich runs
with Node 26.15.1. Every count matched Node 24. I could reproduce the
completion delta but could not establish why the quoted endpoints differ.
