# Pull request law runs on the final printing row

The release build at `a4cf3cc70f` ran with `HAZEL_TEST_LAWS=all` and 16 shards per seed. Each completed seed ran the same 214 distinct laws. The examples are QCheck’s final counterexamples, in the order of the letters. For S the number chooses the steps.

| Seed | Failures | Reduced programs |
|---|---|---|
| 988949 | E, S | `` let x = () in theorem _ = x in undefined ``<br>`` (let y = undefined in theorem _ = y in [], 781581) `` |
| 699308 | E, S, A | `` let x = () in theorem _ = () in x ``<br>`` (module y = () in theorem() = () in y, 949812) ``<br>`` "of_alfa_exp [a() ==>" ~ " case a \| L(x) => 1 \| R(y) => (" ~ ") end] end", pasted as 3,2,1, then character 54 retyped entered, the first read otherwise is `\|` `` |
| 984736 | E, S | `` module B = () in forall _ -> B ``<br>`` (let x = () in theorem() = x in (), 133952) `` |

## Laws

- **E** — Evaluator.Properties :: Evaluator and stepper are consistent: any expressions, more
- **S** — Evaluator.Properties :: Whichever offered step is taken, the result is the evaluator's: any expressions, more
- **A** — Typing Order: Any Order :: reads as the text read whole, more
- **B** — LabelSoundness :: A program gives the same whatever its label holes are filled with, more

## Prover

When a theorem has a pattern other than a variable, the stepper substitutes into the statement and body. The evaluator can leave an outer variable free. The same happens under `forall`. In `src/language/dynamics/transition/Transition.re`, both indeterminate cases omit the existing `let.wrap_closure` that preserves the environment for unevaluated children. The likely repair is one line per case. These changes belong to the prover line and remain deferred.
