# Pull request law runs on the final printing row

The release build at `a4cf3cc70f` ran with `HAZEL_TEST_LAWS=all` and 16 shards per seed. Each completed seed ran the same 214 distinct laws. The examples are QCheck’s final counterexamples, in the order of the letters. For S the number chooses the steps.

| Seed | Failures | Reduced programs |
|---|---|---|
| 988949 | E, S | `` let x = () in theorem _ = x in undefined ``<br>`` (let y = undefined in theorem _ = y in [], 781581) `` |
| 699308 | E, S, A | `` let x = () in theorem _ = () in x ``<br>`` (module y = () in theorem() = () in y, 949812) ``<br>`` "of_alfa_exp [a() ==>" ~ " case a \| L(x) => 1 \| R(y) => (" ~ ") end] end", pasted as 3,2,1, then character 54 retyped entered, the first read otherwise is `\|` `` |
| 984736 | E, S | `` module B = () in forall _ -> B ``<br>`` (let x = () in theorem() = x in (), 133952) `` |
| 858412 | T, S, B | `` fix (x=?, y, _) -> omit_labels((false, 1, y=y), `x`) ``<br>`` (module A = [] in theorem _ = () in A, 209577) ``<br>`` let x : ? = fix (p0, b=p1, ?=p2) -> (b=1, a=1, ?=1) in x `` |
| 395179 | E, S | `` module y = () in forall _ -> y ``<br>`` (module B = () in theorem _ = undefined in B, 213420) `` |
| 514475 | E, S | `` let x = () in forall ? -> x ``<br>`` (module x = () in forall _ -> x, 522062) `` |

## Laws

- **E** — Evaluator.Properties :: Evaluator and stepper are consistent: any expressions, more
- **S** — Evaluator.Properties :: Whichever offered step is taken, the result is the evaluator's: any expressions, more
- **A** — Typing Order: Any Order :: reads as the text read whole, more
- **B** — LabelSoundness :: A program gives the same whatever its label holes are filled with, more
- **C** — Statics.ElabTypes :: an elaboration has its type, more

## Prover

When a theorem has a pattern other than a variable, the stepper substitutes into the statement and body. The evaluator can leave an outer variable free. The same happens under `forall`. In `src/language/dynamics/transition/Transition.re`, both indeterminate cases omit the existing `let.wrap_closure` that preserves the environment for unevaluated children. The likely repair is one line per case. These changes belong to the prover line and remain deferred.

I checked `let x = () in theorem _ = x in ()` and `let x = () in forall _ -> x` directly. The evaluator leaves `x:Bool` in both. The stepper produces `():Bool`.

## Other findings

- **T** — At seed 858412 the evaluator ran out of steps. The fallback in E spent over 23 minutes in shard 14 before I stopped it. The example replaces the generated float with 1. The shard finished seven laws before E and had five left after E. The other 15 shards recorded 201 laws.
- **A** — Pasting the pieces in reverse order changes the first bar of a case inside a derivation. The discrepancy already exists before the last edit.
- **B** — Filling the pattern hole with `a` and the result hole with `c` moves the existing `a` from first to last. The result changes from `(a=1, b=1, ?=1)` to `(c=1, b=1, a=1)`. Both evaluations finish. The existing exception for a stuck cast does not cover this.
