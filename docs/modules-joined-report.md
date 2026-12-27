# Joining Hazel’s module branches

## The cold syntax regression

**The module row parsed a complete program twice.** After checking, the editor could not reuse the semantic parse in the syntax pass. In `MakeTerm.of_semantic_source` the unmasked case now uses `go(completed)`. Only an incomplete program with shard masks goes through `go_impl`. I restored dev’s bounded memo and piece count (64 small and eight large entries per table), retained `CanonicalCompletion.for_make_term` for spaces owed by holes and shared the source segment when equal. The lost regression checked both sharing and retention. At seed 42 it first failed on keeping 20 cells. All 100 MakeTerm tests passed after the fix. The nine large programs take 0.82 s, so eviction runs in full and both small-program checks run in quick.

**The first cut that needs the repair is #3451** (`cut/4-visible-modules`). Earlier snapshots already lacked this newer optimization. Merge `3f07f9ce1c` on the generalization branch had it in its second parent and lost it along with the test. The coordinator measured 3.62M versus 1.09M calls there. I measured this row independently.

| 500 lets, cold | Before sharing | After sharing | Dev |
|---|---:|---:|---:|
| Checker, ms / calls | 149.3 / 5,812,972 | 173.7 / 6,129,124 | 162.6 / 5,263,069 |
| Syntax, ms / calls | 76.9 / 4,238,784 | 33.5 / 1,087,674 | 22.2 / 1,090,573 |
| Combined, ms / calls | 230.9 / 10,051,756 | 210.5 / 7,216,798 | 184.8 / 6,353,642 |

I ran `--filter let500/cold` in turns for seven rounds on dev, lower, accepted and both sides of the cache fix with the newer row merged. Each time is a separate median. Checking now compares the rebuilt segment to the source to preserve physical sharing. V8’s comparison helpers account for most extra calls in this phase. Overall calls fell 28.2%. Checking still costs more than on dev. This result is separate from the older timing question below.

## The earlier 25–30% differences

The original comparison ran `703df124a2` and `cc6024fa16` together. Checking 100 and 500 nested arithmetic lets cold took 18.68 → 24.36 ms and 76.94 → 98.67 ms. Checking 500 again after changing +0 to +1 took 84.84 → 109.47 ms. Evaluating `bench/eval-bench.hz` after preparation took 442.00 → 569.38 ms plain and 449.98 → 565.52 ms incremental. The latter uses the incremental evaluator on a fresh input. It does not time an edit.

**No merge consistently added 25–30%.** Even identical bundles at `0ed6323634` and `8491775136` differed by 26% on the 500-let edit (130.6 versus 164.6 ms). I took turns on 18 release builds for seven rounds, reversing order, with fresh Node 24.22.3 processes. Each point is the median of seven medians of three after a warmup. After the slash are millions of JS function entries measured separately by V8 precise coverage inside the timed boundaries with ID seed 2771, optimization, Maglev and bytecode flushing disabled. The syntax column uses the filtered call counts and original full-process timings. From lower to accepted, 500 cold changed by +0.19% (5,825,683 → 5,836,514) and plain evaluation by −0.43% (24,599,048 → 24,492,354).

| Revision | Cold 100 | Cold 500 | Syntax 500 | Edit 500 | Plain eval | Incremental eval |
|---|---:|---:|---:|---:|---:|---:|
| old-dev `703df124a2` | 23.6 / 1.052 | 151.4 / 5.588 | 80.3 / 4.245 | 120.7 / 6.841 | 522.5 / 24.690 | 501.6 / 25.014 |
| dev `474a63f83f` | 22.0 / 0.995 | 108.6 / 5.270 | 16.7 / 1.091 | 129.6 / 7.182 | 529.4 / 24.408 | 518.8 / 24.427 |
| base `d255cecb6d` | 22.1 / 1.034 | 109.1 / 5.469 | 60.3 / 4.233 | 121.8 / 6.713 | 608.8 / 24.399 | 630.3 / 24.418 |
| signatures `965bcfe0be` | 23.2 / 1.052 | 117.9 / 5.564 | 70.0 / 4.233 | 125.9 / 6.808 | 569.4 / 24.526 | 606.5 / 24.545 |
| visible `7febb6f52b` | 23.0 / 1.079 | 112.0 / 5.701 | 67.3 / 4.235 | 156.4 / 6.942 | 712.5 / 24.546 | 719.0 / 24.565 |
| names `6e610fea09` | 22.1 / 1.084 | 124.5 / 5.730 | 64.6 / 4.235 | 143.9 / 6.972 | 593.1 / 24.585 | 623.7 / 24.604 |
| start `baf590bc6b` | 22.3 / 1.085 | 108.0 / 5.735 | 62.6 / 4.235 | 121.5 / 6.976 | 560.7 / 24.599 | 536.5 / 24.619 |
| short `88cb67ebc1` | 26.8 / 1.085 | 117.8 / 5.737 | 64.4 / 4.235 | 122.6 / 6.978 | 545.2 / 24.599 | 557.9 / 24.619 |
| readonly `1648ce52d3` | 37.5 / 1.085 | 141.1 / 5.737 | 78.7 / 4.235 | 162.3 / 6.978 | 614.6 / 24.599 | 615.5 / 24.619 |
| shorter `5f75d6019f` | 27.2 / 1.085 | 170.9 / 5.737 | 85.0 / 4.235 | 173.7 / 6.978 | 709.1 / 24.481 | 728.9 / 24.500 |
| lower `0ed6323634` | 30.1 / 1.103 | 130.9 / 5.826 | 68.6 / 4.233 | 130.6 / 7.048 | 632.5 / 24.599 | 657.2 / 24.618 |
| joined `cc6024fa16` | 33.3 / 1.104 | 123.7 / 5.830 | 61.4 / 4.233 | 123.3 / 7.053 | 580.3 / 24.492 | 577.5 / 24.512 |
| short-fix `5b180dcb28` | 26.6 / 1.104 | 115.5 / 5.830 | 58.3 / 4.233 | 137.3 / 7.053 | 562.9 / 24.492 | 531.3 / 24.512 |
| hidden-fix `edd8c3dfec` | 26.2 / 1.106 | 134.6 / 5.837 | 67.6 / 4.233 | 145.9 / 7.059 | 546.9 / 24.492 | 567.7 / 24.512 |
| control `8491775136` | 32.0 / 1.103 | 152.1 / 5.826 | 74.9 / 4.233 | 164.6 / 7.048 | 585.6 / 24.599 | 582.2 / 24.618 |
| readonly-fix `58a2016717` | 31.4 / 1.106 | 127.1 / 5.837 | 62.9 / 4.233 | 121.9 / 7.059 | 526.3 / 24.492 | 531.9 / 24.512 |
| accepted `8657238ad8` | 35.4 / 1.106 | 134.8 / 5.837 | 71.8 / 4.233 | 168.5 / 7.059 | 576.8 / 24.492 | 598.7 / 24.512 |
| newer `0d97b7c366` | 30.1 / 1.105 | 140.7 / 5.833 | 70.7 / 4.239 | 142.2 / 7.055 | 576.0 / 24.599 | 587.6 / 24.618 |

### Profiles and controls

* **Evaluation.** In CPU profiles GC rose from 8.4% at lower to 23.0% at accepted. Traces of plain evaluation after checking showed 35 ms of GC on dev, 43 at #3439, 48 at #3451, 44 at lower, 158 at the original join and 132 at accepted. With a 32 MiB semi-space even #3451 and lower took 158 and 169 ms. Allocation grew gradually from 1,977 MB on dev through 1,984, 2,017 and 2,017 to 2,026 MB at accepted. Each made six WeakMap writes.
* **Why time jumps.** V8 can start allocating short-lived evaluator records and map nodes in old space after the checker has warmed up shared allocation sites. On accepted with a fixed 64 MiB semi-space, disabling allocation-site pretenuring reduced GC from 167 to 42 ms for the same 30 scavenges and about 2,024 MB allocated. Heap after evaluation fell from 439 to 292 MB, with about 267 MB live after forced collection. Running only `--filter eval-bench` in fresh processes with 64 MiB semi-spaces narrowed the GC gap from 43.5 → 132.4 ms to 48.8 → 58.3 ms. I used the median of three repetitions in the combined process and five in isolation. I summed pauses inside the timed intervals with `--trace-gc-nvp` and read `process.memoryUsage()` at each end with `--expose-gc`. Isolating the map allocation in a temporary JS bundle helped once and failed to help on repeat. I left runtime flags alone. The control identifies a GC effect. It does not isolate one allocation site.
* **Checking.** The edit allocated 134 MB on old dev, 146 on dev, 155 at #3439, 162 at #3451, 169 at lower and 171 at accepted. Samples implicate the earlier generic term map and its call wrappers, then editor completion, grout, mold and lookup work. Before the edit dev retained 225 MB versus 299 at #3439, 314 at lower and 315 at accepted. Dev has newer parse cache limits. From lower to accepted the CPU share of deep segment completion went from 19.7% to 16.6% and the information map from 21.7% to 22.6%. WeakMap writes went from 2,001 to 2,003. I could not isolate a single change explaining the cold or edit wall times.
* **Repair `2431893c43`.** Reuse the expanded binder and recorded expression info. Skip alias work when a result has no name. With no modules, cold 500 fell from 5,836,514 to 5,810,491 calls and the edit from 7,059,107 to 7,033,148, below lower on both. Seven controlled repeats with a 64 MiB semi-space and pretenuring off gave 195.55 → 198.50 and 203.12 → 208.16 ms. There is no demonstrated wall time saving. Existing spelling and path laws cover the semantics. They cannot measure allocation.

## Verification on the joined code

* `7a404e4779` brings in the 47 commits at `0d97b7c366`. Formatting, `dune build @check`, `make ci-check` and `make ci-test-perf` passed. The last target covered 26 budgets and 41 scaling families. I used the runner with a fresh JUnit path per run and two shards at seed 42. Quick passed 11,880 and full passed 13,229. Each skipped nine and failed zero. The full shards took 3,434 and 3,229 seconds.
* Seeds 7, 42 and 101 passed all 1,089 design checks each in 659, 491 and 692 seconds. The 32 long laws drew 6,760 cases per seed. The full read-back suites passed 76 checks each at those seeds during the merge. I also checked the merged parser on the final full run. I did not test the UI by hand.
* The four quick cases took 0.249 s for abbreviation, 0.243 for ADTs and 0.124 and 0.082 for completions. I sampled widths, used section E of the slide and loaded the unchanged prefixes at once. The full sweeps and slide still run. The two new cache checks added 0.070 s. The widened separator law took 0.086 s. I also shortened two indentation examples, the frozen-module edit and the configuration setup and kept a recursive stepper example in full. In the final run 27 other cases exceeded 0.5 CPU seconds. None stayed above it across all four runs. I cannot claim a suite-wide ceiling.

### Final performance comparison

I ran the `bench/perf-compare.sh` harness against `git merge-base HEAD origin/dev` (`d255cecb6d`). I used an archive of the base and fresh output paths, with the two sides running side by side after compilation. Both used the head harness. The table gives every flagged timing in milliseconds (five rounds) and the significant editor counts.

| Program | Checker | Syntax | Primed editor calls |
|---|---:|---:|---:|
| 100 cold | 25.8 → 36.5 (+41.4%) | 14.6 → 4.26 (−70.8%) | |
| 100 edit | | 21.9 → 5.29 (−75.8%) | 2,245,471 → 1,831,828 |
| 500 cold | | 58.7 → 15.3 (−73.9%) | |
| 500 edit | 116.7 → 131.2 (+12.4%) | 78.7 → 24.7 (−68.6%) | 12,038,897 → 9,599,663 |
| Rich cold | | 5.12 → 1.23 (−76.1%) | |

Cold 100 total barely changed (40.1 → 40.9 ms). The 500 edit total fell from 194.0 to 155.9 ms. The plain and incremental evaluation medians were 566.9 → 623.4 and 603.8 → 613.2 ms, both with overlapping ranges. `eval-bench.hz` stayed at 2,106,827 steps. On 59 edited programs the median incremental time ratio stayed at 0.86, but the aggregate ratio rose from 0.99 to 1.21 in the single corpus round.

Across 78 programs the evaluator went from 3,525,730 to 3,532,467 steps. All six flags were reference slides. The base parser declined the short header at line 26 of polymorphism (357 → 7,749) and line 56 of modules (1,136 → 1,794). I also ran both old slides on both builds. Polymorphism written out took 7,762 → 7,749 and the earlier modules slide 3,792 → 2,953. The other flags were hidden-types 1,392 → 818, module-signatures 3,128 → 2,386, readonly 435 → 477 and module-calls 638 → 599. The base lacked those four slides.

## Conflicts

| Earlier join | Resolution |
|---|---|
| Short headers | Use the ordinary pattern reader for module binders. Keep type applications on paths, hidden declarations and parameter coverage in the editor. |
| Readonly and private | Carry modifiers through headers, substitution and equality. Project patterns without construction, use the binding’s known path and diagnose the escaping name. |
| Short tests | Charge for prefixes and parameters once. Retain full width sweeps as slow tests. |
| Lower row | Combine shared printers, precedence and projection parsing with modified items and call paths. Use the checked path and map of siblings for exports. Keep scaling tests and both capture tests. |
| Header repairs | Test nullary headers through AtOnce and both print readers. Preserve ordinary recursive alias names. |
| Hidden repairs | Reuse Segment’s keyword scan and share narrowing and scope exit. Keep callable roots, binder sites and empty calls. Test aliases and explicit and short spellings together. |
| Readonly repairs | Share the signature index, path expansion and prefix budget. Preserve private evidence, nested hidden members and both namespaces. Cover comparisons of whole modules and selected members. |

| Newer row `0d97b7c366` | Resolution |
|---|---|
| modules.md | Explain both pattern access and where a missing operator goes. Keep the type declaration closing rule. |
| MakeTerm.re | Read a definition once for normal and orphaned items. Start plain and retain the modifier’s IDs. |
| ExpToSegment.re | Use MPat.of_pat for the binder. Keep the common modified item forms. |
| Statics.re | Close the scope once. Quote the proposition without the inserted Boolean ascription and keep the runtime check. |
| MPat.re | Copy annotations through conversion, including parameters and ascriptions. |
| ReadBack.re | Strip display markers once and retain the modifier when comparing a module with a let. |
| Test_FastParse.re | Keep mixed parameter groups, capitalized labels and ascribed items. |
| Test_Menhir.re | Keep both the filter and the example between a dot and a comma. |
| Test_ReadBack.re, layout | Detect actual layout dependence and count the cases. |
| Test_ReadBack.re, regrouping | Require the typed text to survive splits and joins in either direction. |
| Test_ReadBack.re, cases | Keep modified items, proofs and missing equals. |
| Test_Evaluator_ModuleLaws.re | Share the shorter generated definitions. Retain width sampling and sibling casts. |
| Test_Stepper_TypeNames.re | Run four small nonrecursive draws quickly and 200 at fuel five in full. |

I also combined two deferred application checks in Kinding at the point that knows the slot kinds. A written hole and a failed projection can both give an unknown head. Keep that unknown instead of making a deferred function. Free variables and noncontractive loops retain their applications. The existing recheck of `[] : (rec x -> ().x)(_, ())` failed when I recognized only written holes. I removed the duplicate theorem comparison in Properties.

The missing-semicolon generator previously drew plain items. Drawing private, readonly and short items exposed `{private let x=1 private let y=2}` in a longer sequence at seed 42. The printer split off `private`, making y public. Completion now uses the existing form classifier in module position. MakeTerm groups an extra operand with the inner definition only if its sort fits. This preserves the gap in `{private let x=1 2; x}` too. The quick and full law failed before the fix and passed after it.

## Questions for the maintainer

* Should unused type arguments distinguish maker calls? I kept the ordinary call identity rule. Aliases for one type still agree.
* Should a signature that promises only `type T` preserve readonly patterns? I hid the patterns with the representation.
* Should equality admit modules with readonly sums? I allowed it when the payloads and all other public members support equality.

## Thirty cases in the design suites

Expand the prefix names from left to right, then append the program. The tests check the type and value or the diagnostic and its location.

```
S     type S = { type T; let v : T; let read : T -> Int } in
Make  S module Make@<a>(n : Int) : S = { type T = Int; let v = n; let read(x) = x } in
M     Make module M = Make@<Bool>(1) in
F     S let f@<a>(n : Int) : S = { type T = Int; let v = n; let read(x) = x } in
P     S module P = { module F(n : Int) : S = { type T = Int; let v = n; let read(x) = x } } in
```

| Prefix | Program | Answer and reason |
|---|---|---|
| M | `M.read(M.v)` | Int 1. The implementation knows its representation. |
| M | `M.read(1)` | Error on 1. The client needs M.T. |
| M | `let x : Make@<Bool>(1).T = M.v in M.read(x)` | Int 1. The bound result names that call. |
| F | `let k = 2 in let x : f@<Bool>(k).T = f@<Bool>(2).v in f@<Bool>(2).read(x)` | Int 2. The constant has a second name. |
| M | `let g = Make in g@<Bool>(1).read(M.v)` | Int 1. The maker has a second name. |
| M | `module N = Make@<Int>(1) in M.read(N.v)` | Error on N.v. Even an unused type argument distinguishes calls. |
| M | `module N = Make@<Bool>(2) in M.read(N.v)` | Error on N.v. The constant changed. |
| M | `module Box@<a>(x : a) : { type U = a; let y : U } = { type U = a; let y = x } in M.read(Box@<M.T>(M.v).y)` | Int 1. A visible alias preserves M.T. |
| P | `let y : P.F(3).T = P.F(3).v in P.F(3).read(y)` | Int 3. A selected maker also names a result. |

Here L abbreviates `{ type T = Int; let helper = 1; let x = helper }` and H abbreviates `{ type T; let x : T }`.

| Program | Answer and reason |
|---|---|
| `let f = fun (m : H) -> 1 in f(L)` | Int 1. The literal may use a helper before sealing. |
| `let f = fun (m : { module I : H }) -> 1 in f({ module I = L })` | Int 1. Checking a nested literal also leaves out the helper. |
| `let f = fun (m : H) -> 1 in module W = L in f(W)` | Error at W. Existing modules need an explicit signature to drop a member. |
| `let f(m : H) = 1 in f(L)` | Int 1. The short header checks the same argument. |
| `let f(m : { readonly type T = + C(Int); let x : T }) = case m.x \| C(n) => n end in f({ type T = + C(Int); let helper = 1; let x = C(helper) })` | Int 1. The literal supplies the representation. The signature permits matching. |

```
C  module Make(n : Int) = { readonly type T = + Count(Int); private let k = n; let make(x : Int) : T = Count(x + k) } in
D  C module M = Make(1) in
B  type S(a) = { readonly type T = + Box(a); let v : T } in module Wrap@<a>(x : a) : S(a) = { type T = + Box(a); let v = Box(x) } in
R  let read(m : { let v : Int }) = m.v in
```

| Prefix | Program | Answer and reason |
|---|---|---|
| C | `case Make(2).make(3) \| Count(x) => x end` | Int 5. The method closes over k. |
| D | `let read(Count(x) : Make(1).T) = x in read(M.make(3))` | Int 4. The path supplies the pattern type. |
| D | `let f = Make in let x : f(1).T = M.make(0) in case x \| Count(n) => n end` | Int 1. The alias preserves the sum. |
| D | `module N = Make(2) in let x : M.T = N.make(0) in 1` | Error. M.T and N.T have different owners. |
| D | `M.k` | Error. Private k is absent from the public signature. |
| D | `let x : M.T = Count(0) in 1` | Error. Only the module may construct a count. |
| B | `case Wrap@<Int>(4).v \| Box(x) => x end` | Int 4. The written signature publishes the pattern. |
| B | `let x : Wrap@<Int>(5).T = Wrap@<Int>(5).v in let Box(n) = x in n` | Int 5. The call path fixes the parameter and the owner. |
| R | `read({ private let x = 1; let v = x + 2 })` | Int 3. The public field can use x. |
| R | `read({ private let id@<a>(x : a) = x; let v = id@<Int>(6) })` | Int 6. A private helper can take explicit types. |
| | `module P(n : Int) = { private let f(x : Int) = n + x; let v = f(2) } in P(4).v` | Int 6. The local function retains n. |

| Small casts | Expected result and reason |
|---|---|
| `module M : { let f : Int -> Int } = { private let k = 2; let f(n : Int) = n + k } in M.f(3)` | Int 5. The exported closure captures k. |
| `module M : { type T; let v : T } = { readonly type T = + Count(Int); let v = Count(1) } in case M.v \| Count(n) => n end` | Error. Sealing hides the pattern as well. |
| `module M = { ?; private let h = 2; let x = h } in ((M : ?) : { let x : Int }).x` | Int 2. The known public field survives the two casts. |
| `module M : { module N : { let f : Int -> Int } } = { private let k = 3; module N = { let f(x : Int) = x + k } } in M.N.f(4)` | Int 7. The nested closure captures the outer private binding. |
| `module M : { readonly type T = + C(Int); let v : T } = { type T = + C(Int); private let n = 3; let v = C(n) } in let C(x) = M.v in x` | Int 3. The signature keeps the pattern and the payload. |
