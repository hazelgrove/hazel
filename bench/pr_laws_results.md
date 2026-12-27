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
| 824707 | E, S, C, D | `` module x = () in theorem() = () in x ``<br>`` (module x = [] in theorem _ = () in x, 535309) ``<br>`` type R = (x=Int, y=[R]) in type H(a) = + H(Int) + G(a, Bool) in type Id(x) = x in type Const(x, y) = x in type Drop(u, v) = ? in type Box(t) = (x=Drop(t, Box(t))) in type T0(a, b) = + N + C(((a -> a) -> T0(a, b))) + D((poly p, q -> b)) in type T1(a, b) = + N + C(((a -> a) -> T1((x=a, y=Bool).x, b))) + D(Id((poly p, q -> Id(b)))) in let u : T0(T0(Bool, Bool), (x=Int)) = D((let (x0, x0g) : (((Int, Bool) -> ?), ((Int, Int) -> ?)) = ((fun (n, x0n) -> if n < 1 then N else let x0r = x0g(n - 1, 0) in 1), (fun (n, x0n) -> if n < 1 then N else let x0r = x0(n - 1, x0n) in 1)) in (let r = x0(2, ?) in 1))) in let v : Const(T1(T1((x=Bool, y=Bool).x, Bool), (x=Const(Int, Int))), Int) = C((let ((x0 : ((Int, ?) -> Int)), x0g : ((Int, Int) -> ((T1((x=Bool, y=Bool).x, Bool) -> T1((x=Bool, y=Bool).x, Bool)) -> T1((x=T1((x=Bool, y=Bool).x, Bool), y=Bool).x, (x=Const(Int, Int)))))) = ((fun (n, x0n) -> if n < 1 then 6 else let x0r = x0g(n - 1, x0n) in 1), (fun (n, x0n) -> if n < 1 then (fun x1 -> D((typfun ?, q -> ?))) else let x0r = x0(n - 1, 3) in (fun x2 -> C((fun (x3 : ?) -> ?))))) in (let r = x0(2, ?) in x0))) in u 1   is of type Int   and statics says poly p, q -> (x=Int) ``<br>`` "of_jdmt matched_arrow a * a with ?  1 end", copy "with" (28) and paste it at 24 `` |
| 478248 | E, S, B | `` let x = () in theorem _ = () in x ``<br>`` (let x = () in forall _ -> x, 435424) ``<br>`` let x : ? = fix (?=p0, p1) -> (?=true, b=true) in x `` |
| 174511 | E, S, B, D, F, G | `` let x = [] in theorem ? = () in x ``<br>`` (module B = undefined in theorem _ = B in (), 697648) ``<br>`` let x : (a=?) = fix (?=p0) -> (a=1) in x ``<br>`` "of_jdmt matched_prod ? with ? end", copy "d ? with ? end" (19) and paste it at 21 ``<br>`` let (x=_) = case _ \| ^o^ => (module ? = _ in _) end in () ``<br>`` let (x=_) = case _ \| ^o^ => (module ? = _ in _) end in () `` |
| 834874 | E, S | `` module x = () in theorem [] = ? in x ``<br>`` (module y = () in theorem _ = y in (), 558584) `` |
| 843529 | E, S | `` module B = () in theorem() = () in B ``<br>`` (theorem y = () in theorem _ = y in (), 462499) `` |
| 414947 | E, S, B, H | `` let y = ? in theorem() = y in () ``<br>`` (let x = () in theorem _ = x in (), 750605) ``<br>`` let x : (a=?) = fix (?=p0) -> (a=true) in x : ? ``<br>`` module lib = { type Const(x, y) = x; type T = Int } in type P(a) = (+ E + F(a, P(a))) in type R = (+ M + N(R)) in ((let f1002(x1003:(lib.Const(Int, t0)))(x1004:Int):(Option(Option(Bool))) = Some((if true then None else None)) in f1002 @< [lib.T] > (5)), (case option_bind((Some(0):Option(Int)), Some @< Int >) \| None => 8 \| Some(x0) => x0 end), (2), ((a=9) ... (b="t"))) `` |
| 656558 | E, S, F, G, I | `` module B = () in forall _ -> B ``<br>`` (let y = ? in theorem _ = y in undefined, 540786) ``<br>`` hint (?=(), ^x) test _ end ``<br>`` hint (x, ?=()) test _ end ``<br>`` (type T = Int in let (a=x, b=y):(a=Option(String), b=(a=ALFAExp, ?=Bool)) = (a=None, b=(a=of_alfa_exp 4 + 9 end, ?=false)) in let x4:(T -> [ALFAExp]) = fun x4n -> if x4n < 1 then [y.a] else x4(x4n - 1) in x4(1), 221007) `` |
| 695900 | E, S, F, G | `` let x = undefined in theorem _ = () in x ``<br>`` (let x = undefined in theorem _ = () in x, 473533) ``<br>`` hint (`x`, ?= ^x) test _ end ``<br>`` hint (`x`, ?= ^x) test _ end `` |
| 534341 | E, S | `` let y = () in theorem _ = y in undefined ``<br>`` (let y = () in theorem _ = () in y, 706582) `` |
| 358334 | E, S, B, J | `` let x = undefined in forall _ -> x ``<br>`` (module A = [] in theorem ? = A in (), 342912) ``<br>`` let x : ? = fix (p0, ?=p1) -> (?=1, 1) in case x \| (p0, _=p1) => p0 \| _ => 0 end ``<br>`` x.a !!! ( hide Void in {} , _ = 1 , ? = false ) ? `` |
| 793659 | E, S | `` module x = [] in forall _ -> x ``<br>`` (let x = () in theorem ? = () in x, 343732) `` |

## Laws

- **E** — Evaluator.Properties :: Evaluator and stepper are consistent: any expressions, more
- **S** — Evaluator.Properties :: Whichever offered step is taken, the result is the evaluator's: any expressions, more
- **A** — Typing Order: Any Order :: reads as the text read whole, more
- **B** — LabelSoundness :: A program gives the same whatever its label holes are filled with, more
- **C** — Statics.ElabTypes :: an elaboration has its type, more
- **D** — Typing Order: Edits :: leave no stale molds or holes, more
- **F** — Evaluator.Properties :: Checking a term again changes no literal and no operator, in deeper programs
- **G** — Evaluator.Properties :: Checking a term again after each step changes no literal and no operator
- **H** — TypeSafety :: A program without errors and unknown types never gets stuck, more
- **I** — Evaluator.Properties :: Whichever offered step is taken, the result is the evaluator's: programs that run, more
- **J** — Round-Trip: Printed Programs :: a program reads back as itself, more

## Prover

When a theorem has a pattern other than a variable, the stepper substitutes into the statement and body. The evaluator can leave an outer variable free. The same happens under `forall`. In `src/language/dynamics/transition/Transition.re`, both indeterminate cases omit the existing `let.wrap_closure` that preserves the environment for unevaluated children. The likely repair is one line per case. These changes belong to the prover line and remain deferred.

I checked `let x = () in theorem _ = x in ()` and `let x = () in forall _ -> x` directly. The evaluator leaves `x:Bool` in both. The stepper produces `():Bool`.

## Other findings

- **T** — At seed 858412 the evaluator ran out of steps. The fallback in E spent over 23 minutes in shard 14 before I stopped it. The example replaces the generated float with 1. The shard finished seven laws before E and had five left after E. The other 15 shards recorded 201 laws.
- **A** — Pasting the pieces in reverse order changes the first bar of a case inside a derivation. The discrepancy already exists before the last edit.
- **B** — Filling the pattern hole with `a` and the result hole with `c` moves the existing `a` from first to last. The result changes from `(a=1, b=1, ?=1)` to `(c=1, b=1, a=1)`. Both evaluations finish. The existing exception for a stuck cast does not cover this.
- **C** — Statics records a polymorphic type for an elaborated integer. This generator has no shrinker, so the row initially shows the entire input.
- **D** — Copy and paste in a judgment leaves a stale mold or hole.
- **F and G** — The shared program entry check fails before either numeric comparison. The entry for a module binding describes a cast around the let, while evaluation finds the let itself at that ID. The cache depends on the correspondence checked by `ProgramEntries`.
