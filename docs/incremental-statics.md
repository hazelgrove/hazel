# Checking again after an edit

Start from [#3609](https://github.com/hazelgrove/hazel/pull/3609). Keep results inside Statics, first for shared contexts, then across changed contexts by validating recorded lookups. Gate the second step on total work. Put the worker in a separate pull request.

I would turn down [#2469](https://github.com/hazelgrove/hazel/pull/2469) and the [#3633](https://github.com/hazelgrove/hazel/pull/3633) graph over it. DefStatics replaces the rest of a let by a hole, reconstructs unused warnings and decides again which members a signature checked before calling `sealed` (lines 1520, 601, 1899). It saves suffix summaries that #3609 rebuilds, at the price of maintaining those rules twice. Adapton tracks value lookups on a fixed item sequence and inherits stale editor contexts.

## What a key costs

I measured a partial port on 571fd233fa. Insert `2` after the digit in the first or last definition of `EditorWork.let_chain(500)` or `module M = {let x0 = 1; …; let x399 = 1} in M.x399`. Each cell gives V8 blocks / expression and pattern checks combined, including repeated checks and surrounding lets. These are statics calls on parsed edits.

| Validation | let first | let last | M first | M last |
|---|---:|---:|---:|---:|
| Whole check | 2,211,754 / 3001 | 2,541,509 / 3001 | 2,435,927 / 1207 | 2,645,003 / 1207 |
| Shared context | 3,752,067 / 3001 | 1,889,229 / 508 | 3,472,219 / 1207 | 1,993,314 / 10 |
| Compare whole contexts | 55,556,251 / 3001 | 1,889,229 / 508 | 60,767,422 / 1207 | 1,993,314 / 10 |
| Compare reads | 4,017,399 / 511 | 1,889,237 / 508 | 2,973,901 / 10 | 1,993,734 / 10 |

Run `bash "$TMPDIR/reproduce"` with the temporary measurement files. The last rows try different checks when the context lists differ physically. The prototype handles these simple bindings without signatures. It records indexed lookups and scope queries in both halves of checking. Editing the actual trailing zero in let500 takes 1,716,114 blocks / 503 checks with either sharing or reads.

In `let x = 1 in let y = x + 1 in y`, change `1` to `12`. Both are integers but `Known` stores the literal path. Check x and its reader. Reuse later definitions whose inputs still agree. On the first edits above this cuts binding checks from 500 and 401 to two each, counting M itself. Moving contexts and combining results still costs more than starting over.

## Where to keep a result

Use #3609’s `DefinitionWalk.prepare` around `Statics.let_binding`, called by Let and Module’s `binding_item`. Start with an empty local Info map. Save the binding, extended scope, elaboration and local Infos before descending into the rest. Use the same mechanism at declarations, statements and the final expression. Walk nested module literals and a member like `let a = 1 in let b = a in b` down to individual definitions. Never split an ordinary right hand side, mutual function tuple or explicit fixpoint. In `let f = fun x -> let y = ? in y + x in f`, changing the addition can constrain the hole. Recheck all of f.

An id finds a candidate. Compare syntax including ids, signed zeros, written and desugared patterns, checking modes, implicit scope, expected type, signature names, guide, binder expectations and probes. Save no type-only or disputed trial. Trials write information that settling needs. Keep data outside those trials and discard closures over old scopes.

#3609’s `DefinitionInputs` follows names in syntax and types. It misses questions such as which visible alias first names a hidden type. Make Ctx abstract. Inside it, append one question per indexed read, including misses, written names with ordered constructor candidates, resolved sites and names in the term. On changed input replay against both scopes and compare exact answers. Local bindings depend on the computation that made them. Guard scans by scope identity. Record scope keys before memo hits or replay the memo’s own reads. Opaque operations require identical input. Thus a new client cannot read raw entries silently.

## What crosses a boundary

* In the Id example in [modules.md](modules.md), change `module B = A` to `module B : Id = A`. Now `let key : B.T = A.make(7)` fails. Changing `tickets(Red)` to `tickets(Blue)` likewise changes the result’s hidden owner. Compare exact exported types, sites and all `Known` parts, including paths and functor arguments. Use #3923’s `Typ.view(ctx, ty)` for shape. Equal views alone lose identity.
* Change `let x : Int` to `let x : Bool` in M’s signature. Recompute expectations from current exported labels and earlier siblings. Keep shadowing, disputes, missing members, path substitution and sealing in Statics and ModuleHelpers. Changing `+ C(Int)` to `+ C(Bool)` invalidates pattern and expression readers. Hazel has no `open` yet. A future `open M` must invalidate shadowed names and misses too. Changing `use Float` changes the mode.
* Replace the final y above by 0. The binding now needs an unused warning. On return, reuse `let_finish` only if its own reads and the suffix co-context agree, including ordered use ids, expected types, holes and synthetic export uses. Otherwise redo the pattern, warnings, casts and recursive elaboration. Rebuild the surrounding let with the new body. Retire deleted ids before installing moved ones and filling shard ids.
* Probe x inside `fun n -> n + x`. Refresh captures and enclosing targets even with unchanged text. Preserve `StaticsBase.in_program`, inserted terms and derived ids through `Info.program` into EvalInfo. Changing the addition to subtraction can preserve the function’s type while changing every result. Keep finish/eval-names’ runtime binding and cleanliness checks separate.

## The law and delivery

After every edit, undo or redo, require agreement with an uncached whole check on the same term. Compare every Info and context, forced offers, ancestors, ordered diagnostics, probe targets and elaboration. Fix source ids and use a single consistent renaming for genuinely fresh binders and ids.

In #3633’s 1,600 bindings, b0 reads a0, b1 starts over at a1 and a799 reads b0 and b798. Paste `.5` after `a0 = 12`. Both incremental DefStatics engines agreed with fresh DefStatics on diagnostics and elaboration but retained stale contexts at 4,793 of 4,801 expression sites (reported by `bash bench/adapton-defstatics/run.sh` there). The inspector can show a0 as Int where it is Float. My replay found zero in #3609. Replace context tails and ancestors throughout reused results with `Ctx.retail` and `Info.map_ctx`. Rebuild lazy offers or miss.

1. Establish the whole-check row and law. Combine Programs, ProgramEdits and the hidden clients of Test_ModuleNameLaws with Test_EditSequence histories and #3729’s completion edits. Existing laws check typing, evaluation or syntax separately. Extend their generators for resealing and moving members. Disable each dependency in turn as in #3609.
2. Land the shared row using #3729’s completed syntax and #3609’s stack-safe walk. Keep one completed walk per editor outside history. Reset on replacement or slide switch. Test retained memory and probe-only refresh. This minimum cuts the first edit in `Families.function_chain(500)` from 19,201,494 to 4,872,162 blocks.
3. Add the reads row behind the law. Cold let100 rises from 413,755 to 457,352 blocks. Even on the last module edit a separate profile spent 1,182,591 blocks walking members. Stop at sharing if repair, assembly or retained memory outweigh saved checks.
4. Then move checking. Use #3611’s current-answer interface, #3627’s selected replies and #3628’s slide queue and recovery. Rename length to lemon in `m.le` and immediately press Tab. A late reply must never supply the old completion.

## What to carry over

Credit Andrew Blinn as co-author. Count source lines with `wc -l` and `sed -n` on `git show REV:FILE`. At 6103a927ac take #2469’s id-preserving literal edits (Test_DefStaticsParity 969–993) and selection tests (Test_StaticsAncestry 139–213) unchanged, 100 lines with new drivers. Adapt the moved-id, probe-sample and locality cases. Drop DefStatics (2,631 lines), ItemSpans (1,265) and their separate assembly and parsing machinery.

At 95bf9bf37a keep 171 lines of DefinitionWalk (94–184, 214–223, 359–381, 501–547) for moving and merging Infos, probes, continuations and pass lifetime. Rework the other 376 and replace DefinitionInputs (219) with recorded reads. Adapt Test_TypesByDefinition (759) for new module identities and compare generated ids across the whole map. These count the source being replaced. The size of the new code is unknown.
