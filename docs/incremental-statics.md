# Checking again after an edit

Start from [#3609](https://github.com/hazelgrove/hazel/pull/3609). Cache definitions inside Statics. First reuse results under shared contexts. For changed contexts, validate recorded lookups where that saves total work. Move checking to the worker separately.

I would turn down [#2469](https://github.com/hazelgrove/hazel/pull/2469) and the [#3633](https://github.com/hazelgrove/hazel/pull/3633) graph over it. DefStatics replaces the rest of a let by a hole, reconstructs unused warnings and decides again which members a signature checked before calling `sealed` (lines 1520, 601, 1899). It saves suffix summaries that #3609 rebuilds, at the price of maintaining those rules twice. Adapton tracks value lookups on a fixed item sequence and inherits stale editor contexts.

## What a key costs

I measured a partial port on 571fd233fa. Insert `2` after the digit in the first or last definition of `EditorWork.let_chain(500)` or `module M = {let x0 = 1; …; let x399 = 1} in M.x399`. Cells count statics after parsing, in V8 blocks / expression plus pattern checks, including repetitions and surrounding lets.

| Validation | let first | let last | M first | M last |
|---|---:|---:|---:|---:|
| Whole check | 2,211,754 / 3001 | 2,541,509 / 3001 | 2,435,927 / 1207 | 2,645,003 / 1207 |
| Shared context | 3,752,067 / 3001 | 1,889,229 / 508 | 3,472,219 / 1207 | 1,993,314 / 10 |
| Compare whole contexts | 55,556,251 / 3001 | 1,889,229 / 508 | 60,767,422 / 1207 | 1,993,314 / 10 |
| Compare reads | 4,017,399 / 511 | 1,889,237 / 508 | 2,973,901 / 10 | 1,993,734 / 10 |

Run `bash "$TMPDIR/reproduce"` with the temporary measurement files. The last two rows compare all entries or just the reads when scope lists differ physically. The prototype handles these simple bindings without signatures. Editing let500’s trailing zero takes 2,541,978 blocks / 3001 checks whole and 1,716,114 / 503 with either sharing or reads.

In `let x = 1 in let y = x + 1 in y`, change `1` to `12`. `Known` records the literal path even though the type stays Int. Check `x` and its reader. For first edits, validating reads cuts binding checks from 500 and 401 to two each, counting M itself. Moving contexts and combining results still costs more than starting over.

## Where to keep a result

Use #3609’s `DefinitionWalk.prepare` around `Statics.let_binding`, in both the `Let` rule and `binding_item` for modules. Start with an empty Info map. Save the binding, extended scope, elaboration and Infos before checking the rest. After rechecking, if the incoming scope is shared and every added entry agrees exactly, return the old extended scope. The next item skips validation of reads. Use the same mechanism for type declarations, statements and the final expression. Walk nested module literals and a member like `let a = 1 in let b = a in b` down to individual definitions. Keep each ordinary definition, mutually recursive tuple of functions or explicit fixpoint intact. In `let f = fun x -> let y = ? in y + x in f`, changing `y + x` to `y && x` can constrain the hole differently. Recheck all of `f`.

An id finds a candidate. Compare syntax including ids, signed zeros, written and desugared patterns, checking modes, implicit scope, expected type, signature names, guide, binder expectations and probes. Skip reuse during type-only checks and disputed trials. Trials write information that settling needs. Never cache a closure over an old scope.

#3609’s `DefinitionInputs` follows names in syntax and types. It misses questions such as which visible alias first names a hidden type. Hide the fields of Ctx. Inside Ctx, add a list entry per indexed read on descent and return, including misses, ordered constructor candidates, resolved sites and written names. Replay against both scopes and compare exact answers. Exclude queries solely on newly added bindings. On the two-reader paste below, that cut pattern checks from 1,603 to eight. Require scope identity for scans. Record scope keys before memo hits or replay the memo’s own reads. Opaque operations require identical input.

## What crosses a boundary

* In the Id example in [modules.md](modules.md), change `module B = A` to `module B : Id = A`. Now `let key : B.T = A.make(7)` fails. Changing `tickets(Red)` to `tickets(Blue)` likewise changes the result’s hidden owner. Compare exact exported types, sites and all `Known` parts, including paths and functor arguments. Keep path construction in `Path`. Use #3923’s `Typ.view(ctx, ty)` for shape. The view alone can lose annotations.
* Change `let x : Int` to `let x : Bool` in M’s signature. Recompute expectations from current exported labels and earlier siblings. Keep shadowing, disputes, missing members, path substitution and sealing in Statics and ModuleHelpers. Changing `+ C(Int)` to `+ C(Bool)` invalidates pattern and expression readers. Hazel has no `open` yet. A future `open M` must invalidate shadowed names and misses too. Changing `use Int in 1` to `use Float in 1` changes the mode.
* Replacing the final `y` by `0` makes `y` unused. Reuse the result of `let_finish` only if the binding was reused and the probes, lookups during this step and suffix co-context still agree. Compare ordered use ids, expected types, holes and synthetic export uses. Otherwise redo the pattern, warnings, casts and recursive elaboration. Rebuild the surrounding let with the new body. Retire deleted ids before installing moved ones and filling shard ids.
* Probe `x` in `let x = 1 in let f(n) = n + x in f(3)`. Refresh captures and enclosing targets even with unchanged text, including after autoprobing. Preserve `StaticsBase.in_program`, inserted terms and derived ids through `Info.program` into EvalInfo. Changing `+` to `-` preserves the type and changes the value. Keep the runtime binding and cleanliness checks in `finish/eval-names` separate.

## The law and delivery

After every edit, undo or redo, match an uncached whole check of the same term. Compare every Info and context, forced offers, ancestors, marks, ordered diagnostics, probe targets and elaboration. Fix source ids and use a single consistent renaming for genuinely fresh binders and ids.

In #3633’s 1,600 bindings, b0 reads a0, b1 starts over at a1 and a799 reads b0 and b798. Paste `.5` after `a0 = 12`. #3633 reports that ordinary DefStatics and DefStatics with Adapton matched fresh DefStatics on diagnostics and elaboration but kept stale contexts at 4,793 of 4,801 expression sites (`bash replay37/run.sh 1600 shared-two two` in its prepared workspace). The inspector can show a0 as Int where it is Float. I found zero in #3609 on the same six lookups per site. Replace context tails and ancestors throughout reused results with `Ctx.retail` and `Info.map_ctx`. Include `typ_ctx`, finished patterns and inferred labels. Recheck if repair fails or a lazy offer cannot be rebuilt.

1. Start with the whole check as reference. Combine Programs, ProgramEdits and the hidden clients of Test_ModuleNameLaws with Test_EditSequence histories, #3778’s EditorPrograms and #3729’s completion edits. Existing laws check typing, evaluation or syntax separately. Extend their generators for resealing and moving members. Omit each dependency in turn as in #3609 and require a failing example.
2. Enable shared scopes with #3729’s completed syntax and #3609’s stack-safe walk. A missing delimiter can change the parse even when outline rows agree. Pass the last completed walk from CodeWithStatics through CachedStatics. Keep one per editor outside history. Reset on replacement or slide switch. A deferred edit publishes nothing. Test retained memory and probe-only refresh. This minimum cuts the first edit in `Families.function_chain(500)` from 19,201,494 to 4,872,162 blocks.
3. Validate reads on changed scopes. Test the stale-context case and count blocks as well as bindings. A first check of let100 rises from 413,755 to 457,352 blocks, against 401,597 to 447,248 on #3609. Even on the last module edit a separate profile spent 1,182,591 blocks walking members. Stop at sharing if repair, assembly or retained memory outweigh saved checks.
4. Check worker answers against the local implementation in a second pull request. Use #3611’s current-answer interface, #3627’s selected replies and #3628’s slide queue and recovery. Rename `length` to `lemon` in `let m = (length=1, x=2) in m.le` and immediately press Tab. A late reply must never supply the old completion.

## What to carry over

Credit Andrew Blinn as co-author. Count source lines with `wc -l` and `sed -n` on `git show REV:FILE`. At 6103a927ac take #2469’s id-preserving literal edits (Test_DefStaticsParity 969–993) and selection tests (Test_StaticsAncestry 139–213) unchanged, 100 lines with new drivers. Adapt tests for ids moving between items, actual probe samples and work per key. Drop DefStatics (2,631 lines), ItemSpans (1,265) and their separate assembly and parsing machinery.

At 95bf9bf37a keep 171 lines of DefinitionWalk (94–184, 214–223, 359–381, 501–547) for moving and merging Infos, probes, continuations and pass lifetime. Rework the other 376 and replace DefinitionInputs (219) with recorded reads. Adapt Test_TypesByDefinition (759) for new module identities and compare generated ids across the whole map. These are source counts. The replacement size is unknown.
