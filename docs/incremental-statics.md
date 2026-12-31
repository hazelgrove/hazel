# Checking again after an edit

Start with [#3609](https://github.com/hazelgrove/hazel/pull/3609). Keep a definition’s result inside Statics. Test for a shared input context first, then validate the lookups the checker actually made. Keep the worker separate. Reject #2469’s separate rules for assembling modules and #3633’s graph over those rules. The former duplicates sealing. The latter tracks value reads on a fixed sequence and inherits stale editor contexts. Both can agree with a fresh check on diagnostics while showing the wrong type at the cursor.

## How much work disappears?

I tried a partial port on 571fd233fa. Each cell counts V8 blocks / expression plus pattern checks, including repetitions and the surrounding lets. Insert `2` after the first or last binding’s digit in `EditorWork.let_chain(500)` or `module M = {let x0 = 1; …; let x399 = 1} in M.x399`.

| Check | let first | let last | M first | M last |
|---|---:|---:|---:|---:|
| Whole | 2,204,744 / 3001 | 2,534,499 / 3001 | 2,425,868 / 1207 | 2,634,944 / 1207 |
| Shared context | 3,745,057 / 3001 | 1,889,707 / 508 | 3,462,160 / 1207 | 1,990,437 / 10 |
| Also compare whole contexts | 55,549,241 / 3001 | 1,889,707 / 508 | 60,757,363 / 1207 | 1,990,437 / 10 |
| Also accept equal reads | 4,009,364 / 511 | 1,889,708 / 508 | 2,929,907 / 10 | 1,990,438 / 10 |

Run `bash "$TMPDIR/rebuild" && bash "$TMPDIR/batch"` with the measurement files in the handoff. These are statics calls on parsed edits. The prototype records ordinary named lookups for these unsigned bindings only. The last two rows are independent alternatives to identity alone.

In `let x = 1 in let y = x + 1 in y`, make `1` into `12`. Both are integers but `Known` records the literal path. Check `x` and its reader. The next binding can hit if its own reads still agree. On the first key above this cuts binding checks from 500 and 401 to two apiece, counting the module itself. Repairing and merging results still costs more than starting over. Last edits win even with identity alone.

## Where to stop

Use #3609’s `DefinitionWalk.prepare` around `Statics.let_binding`, called from both `Let` and `Module.binding_item`. Compute with an empty local Info map. Finish with the actual co-context of the rest on return. Change the final `y` to `0` and the second definition still stands, but its pattern now needs an unused warning. Handle aliases and statements at the same boundary. Descend through module literals and item chains, including nested members. Stop at a function. In `let f = fun x -> let y = ? in y + x in f`, changing the addition can constrain the hole. Recheck all of `f`.

## What the editor must see

In `let a = 1 in let b = ? in b`, change `1` to `true`. Even when the hole’s type stays put, completion there must see `a : Bool`. In [#3633](https://github.com/hazelgrove/hazel/pull/3633) both DefStatics and its Adapton variant updated item inputs but kept stale expression contexts at 4,793 of 4,801 sites. On the same two-reader program, pasting `.5` after `a0 = 12`, I found zero in #3609 and 3,193 with Info repair disabled in the port. Keep #3609’s replacement of the old context tail and ancestor path throughout a reused result. Recheck when either replacement fails.

## Delivery

First establish equality with a fresh check locally. Then put #3611’s versioned page queries, #3627’s worker replies and #3628’s slide lifecycle in the worker change. In `m.le`, rename `length` to `lemon` and immediately press Tab. Only a current answer may supply the completion.
