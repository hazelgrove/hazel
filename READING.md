# Reading: type arguments of constructors found by the solver

Read at 7337a23d68, against the merge base ff74b28322 with `try/hole-inference-2`
("before" below).

Each program was run on both builds. "Sure" means reproduced, with the cause found in the code.

I ran 285 programs of my own on both builds, and 2,200 generated ones. Types, errors, inspector texts and values come from a
throwaway driver that calls the same functions as `./hazel analyze` and `./hazel run`. Nothing is repaired.

**In one paragraph.** Where the types are written, or found from what is beside, the step is right, and it finds much more than before. The trouble is
a constructor without an argument, `None`, `Leaf`, `Nil`: it stays a `poly` inside lists, arguments and tuples, and nothing there
expects one. Then programs give a **wrong value without an error** (1, 4), or everyday ones are refused (2, 3, 5). I would settle 1 to 5
before the pull request; one decision (question 1) covers 2 to 5, and 1 needs evaluation as well.

## Faults

### 1. A constructor that stays polymorphic is matched wrongly: wrong values without an error

    let is_none = fun o -> case o | None => true | _ => false end in is_none(None)

- Now: no error, value `false`. Before: `true`.
- The same without a `_`: `let x : ? = None in case x | None => 0 | Some(y) => y end` has no error and is
  stuck at the `case`. Before: `0`.
- More of the same, all without an error (before → now):
  - `let f = fun xs -> case xs | [None] => 1 | _ => 0 end in f([None])`: 1 → 0
  - `let f = fun p -> case p | (None, n) => n | _ => 100 end in f((None, 1))`: 1 → 100
  - `case (None : ?) | None => 1 | _ => 2 end`: 1 → 2
  - `let f = fun o -> case o | None => 0 | Some(x) => x end in f(None) + f(Some(3))`: 3 → stuck
  - `fold_left([1,2,3], fun (acc, x) -> case acc | None => Some(x) | Some(y) => Some(x + y) end, None)`:
    `Some(6)` → stuck
  - `let x : ? = None in x == (None : Option(Int))`: true → stuck
  - `let x : ? = Some in case x(3) | Some(n) => n | _ => 9 end`: 3 → stuck
  - `type L(a) = + Nil + Cons(a, L(a))` and an unannotated `len`: `len(Nil)`: 0 → stuck

- **Should:** type-inference.md: "A bare polymorphic value can stay polymorphic", and a type argument is no part of what a
  program computes: `is_none(None@<Int>)` is `true`. No sentence of the design allows another value here, and the table of 40
  has no program that gives a bare constructor to a `case` through a `?`.
- **Place:** `None` reaches the `?` as `Constructor("None", poly a -> Option(a))`, without type arguments.
  `Ascriptions.is_nullary` (Ascriptions.re:125) says "takes an argument" for any `Poly`. So
  Unboxing.re:169 gives `DoesNotMatch` for the pattern `None`, and the cast of it stays for ever
  (Ascriptions.re:1376, `Some(Arrow(_) | Poly(_)) => None`). Both rules are old, but before this step such a
  value was rare; now each bare constructor at a `?` is one.
- **Sure:** yes. In a throwaway copy I let both places look under the `Poly`: a schema without an arrow is nullary, and
  its cast gives it the type of the cast. Then all the programs with a `case` on a nullary constructor give
  the values of before. `==` between two such values, and `x(3)` for `x = Some`, need the same in
  their own places.
- **Repair:** in evaluation, as in that copy: a constructor at its schema is a value of its sum, whatever the
  arguments. Not `@<?>` in statics: that is the fallback that was taken out, and it breaks
  `let f : ? = Some in f@<Int>(3)`. The law that is missing: a program without marks gives the same value with its
  type arguments left out and written, *for functions without annotations*. `gen_exp` now writes
  `(None : Option(?))` where it wrote `None` ("A bare None can itself be a polymorphic argument"), which
  took this very shape out of the generator.

### 2. `None`, `Leaf` or `Nil` given to a polymorphic function together with an option or a tree is refused

    let fold : ([a], b, (b, a) -> b) -> b = fun (xs, z, f) ->
      case xs | [] => z | x :: r => fold(r, f(z, x), f) end in
    fold([1, 5, 2], None, fun (acc : Option(Int), x : Int) -> Some(x))

- Now: at `fold`: "Type argument b would be both poly a -> Option(a) and Option(Int); apply it to type arguments, e.g.
  fold@<Int, poly a -> Option(a)>". Before: `Some(2) : Option(Int)`.
- Also: the same `fold` with an unannotated step function (before: `Some(5)`); `fold([1, 2], Leaf, insert)` for
  `insert : (Tree(Int), Int) -> Tree(Int)`; `let r : Tree(Bool) = get(Some(Node(Leaf, false, Leaf)), Leaf) in r` for
  `get : (Option(a), a) -> a`; and with an annotation that says everything,
  `let r : (Option(String), Bool) = id(id((None, false))) in r` (one `id` is accepted): "Expecting type (Option(String), Bool) but got inconsistent
  type ((poly a -> Option(a)), Bool)".
- **Should:** "The list needs an instance of the polymorphic value `None` to go with the monomorphic `Some(3)`" is
  as true for two arguments as for two elements. `fold(xs, [], f)` works. When the builtin `fold` gets its
  type in the next step, this becomes the first thing a student meets.
- **Place:** Statics.re, `instance` in `add`: at an open `?1` the `poly` meets, so `None` goes on as a `poly`, is *given* to
  `b`, and `give` in Solver.re then has a `Clash`. The suggestion in the message is another error.
- **Sure:** yes. `id` for `None` is the rule of step 1 ("the first `id` is found to give a `poly`").
- **Repair:** see the end of point 3; it is one cause.

### 3. `None` beside an option is refused in `::`, `@`, and anything nested

All of these had no error before, and the right value.

| Program | Now |
|---|---|
| `let xs : [Option(Int)] = [Some(1)] in None :: xs` | at `xs`: "Expecting type [poly a -> Option(a)] but got inconsistent type [Option(Int)]" |
| `None :: [Some(1)]` | at `1`: "Expecting type a but got inconsistent type Int" |
| `[Some(1)] @ [None]`, `[None] @ [Some(1)]` | "Expecting operands to have consistent types", at the whole |
| `[[None], [Some(1)], []]` | "Expecting elements to have consistent types" |
| `if true then [None] else [Some(1)]`, `[None] == [Some(1)]` | the same for branches, operands |
| `[Some(None), Some(Some(1))]`, `Some(None) == Some(Some(1))` | the same |
| `type R(e, a) = + Er(e) + Ok(a) in [Ok(None), Er("x"), Ok(Some(1))]` | the same |
| `[Some((None, 1)), Some((Some(2), 3))]` | the same |
| `let t = (None, 1) in if true then t else (Some(1), 2)` | the same (written in place, without `t`, it works) |
| `if true then fun (x : Int) -> None else fun (x : Int) -> Some(x)` | the same |
| `type Chain(a) = + Nil + Cons(a, Chain(a)) in Cons(None, Cons(Some(1), Nil))` (also a tree) | at `Cons`: "Type argument a would be both poly a -> Option(a) and Option(Int); apply it to type arguments, e.g. Cons@<poly a -> Option(a)>" |

- **Should:** "The list needs an instance of the polymorphic value `None` to go with the monomorphic `Some(3)`.
  This can also happen at a branch, at equality, or in matching fields of tuples." The document stops at tuples;
  `::` and `@` are lists too, and the written instances are accepted for every row.
- **Place:** Inference.re, `at_join`: it asks for an instance only where an element *itself* is a `poly`, or a field of a
  tuple literal is. A list, a constructor's argument, a function's result and a variable that hold the `poly`
  are not looked into. `::` does not come there at all: Statics.re (`Cons`) analyzes the tail against the
  head's type, `poly`, and calls only `relate`. `@` calls `Typ.meet_all`.
- **The message** in the first two rows points at the part that is right. In the last it recommends `Cons@<poly a -> Option(a)>`,
  which gives another error.
- **Sure:** yes. `id` in place of `None` is refused in the same way before this step, but nobody
  writes `[[id], [f]]`; everybody writes `None :: xs`.
- **Repair:** the cause is that `None` in a list, an argument or a tuple keeps its `poly`. A smaller rule than more joins:
  a bare constructor is polymorphic only where it is the whole of a definition (or a `poly` or a `?` is expected);
  inside another expression it is a use, as `Some(3)` is, with its arguments looked for. That also decides
  `(None, 1)` and `Some(None)`; what it means for "missing" there is a question for the maintainer (below).
  At the least: `::` and `@` go through `Inference.meet_all`.

### 4. Accepted without an error, and the value has a cast that failed: `None` beside something of unknown type

    let f = fun x -> if true then x else None in f(Some(1))

- Now: no error, type `poly a -> Option(a)`, value `Some(1) : (poly a -> Option(a))`. Before: `Some(1)`, `Option(?)`.
- Also: `fun x -> [None, x]`, `fun xs -> None :: xs`, `fun g -> if false then None else g(1)`.
- In a program that is not finished the hole is told the same: `[None, ?]` and `if c then None else ?` expect a
  `poly a -> Option(a)` in the hole.
- **Should:** row 39 of the table, `[None, ?, Some(3)]`, says how: `?` beside an option is an `Option`. The meet of
  the `poly` and `?` is the `poly`, and no value of an option type goes through a cast to that.
- **Place:** Inference.re, `at_join`: neighbors that are `?` are left out, and `Some(ana) when !Typ.is_unknown(ana)`.
- **Sure:** yes. **Repair:** beside a `?` a bare constructor is a use whose arguments are `?` ("A given `?` gives `?`").

### 5. `==` with `None` is refused where no type is known

    let f = fun x -> x == None in (f(None), f(Some(1)))

- Now: "Values of type poly a -> Option(a) cannot be compared: functions have no equality". Before: `(true, false)`.
- Also: `None == None`; `(None, None) == (None, None)`; `(None, None) == (Some(1), None)`, where only the second
  column does not say its type.
- **Should:** `None` is no function, and the message says that it is one. `x == None` is an ordinary test.
- **Place:** Statics.re, the polymorphic `==`, after `Inference.meet_all`. **Sure:** yes.
- **Repair:** as in 4: at `==` a bare constructor is a use, at `?` where the other side is `?`.

### 6. A constructor of a type that is not in scope by its own name, beside one at `?`, is refused

    module M = { type T(a) = + Pack(a) + E; let e = E; let mk = fun x -> Pack(x) } in [M.e, M.mk(true)]

- Now: at `M.e`: "Type argument a is not determined by this use". Before: `[E, Pack(true)]`. The same for a local type
  whose values leave it. With the type in scope (`[E, mk(1)]`, or `[None, f(1)]` for `f = fun x -> Some(x)`) it is accepted
  as `T(?)`, so the answer depends on where the type is declared.
- **Should:** "A given `?` gives `?`", and "This includes a written `Option(?)`".
- **Sure:** that it happens, yes; the place in the code I have not established.

### 7. An `else if` chain with `None` takes one walk for each step, and more than 100 steps are refused

    if c1 then None else if c2 then None else ... else Some(1)

- Now: 13 steps 69 ms (before 4), 60 steps 1.3 s (before 21 ms), 120 steps 3.4 s, and then "Type argument a was not looked for, as
  this use depends on too many others" at each `None`. All give `Option(?)` in no time before.
- **Should:** type-inference.md, Cost: "walked once more, and again where a use only shows when another is known". Here each
  `if` learns that it is a join only after the one inside it has an instance.
- **Place:** Inference.re, `solve`: `when !phys_equal(known.joined, t.joined)` starts a new walk for the joins of that walk only.
- **Sure:** yes (one run each; the growth is what counts). 120 steps are rare by hand; 10 to 20 are not, at each key press.
- **Repair:** the reading in question 1 finds all the uses in the first walk and needs no `joined`.

## Questions the design leaves open

1. **Where is a bare `None` polymorphic?** The maintainer decided that it is. The document's examples are the whole program and
   `let f : ? = Some`. As built it also is in a list, a tuple, an argument, a field and the result of a function, and
   points 2 to 5 follow from that. The other reading, polymorphic only as the whole
   of a definition, removes them, but then `[None, None]` has to be an error or a `[Option(?)]`.
2. **Row 9 (`case None | ...` is a mismatch) reaches ordinary programs:** `let n = None in case n | None => 0 | Some(x) => x end`;
   `let r = (name="a", age=None) in case r.age | ...`; `let f = fun (x : Int) -> None in case f(3) | ...`;
   `case (None, Some(1)) | (None, Some(y)) => y | _ => 0 end`. All gave a value before. The message, "Expecting type
   poly a -> Option(a) but got inconsistent type Option(?)", is at the *patterns*, which are right, once for each.
   A scrutinee that is a `poly` could be a use.
3. **A type argument that one helper does not use:** `let fail = fun m -> Error(m) in ... else fail("neg")` was accepted and is
   now "a is not determined". That is the design ("a use must determine every parameter"), and with `Result` each
   unannotated helper that returns only `Ok` or only `Error` now needs an annotation.

## Faults of the steps below (1 and 2), which this step makes reachable

1. **Nested types double the work at each level.** `[None, Some([None, Some(... 1)])]`: 10 levels 98 ms, 12 levels 272, 13
   levels 517, 15 levels 1.6 s, and 30 levels end with node out of memory (before this step: 10 ms at 13, 35 ms at 30).
   The merge base has the same curve with the program's own functions, `so : a -> Option(a)` and
   `no : Int -> Option(a)`: 534 ms at 13. Place: Solver.re, `replace_opens`, called by `filled`: it goes through the arguments of a
   type's *name* (`Typ.map_names`) and through its body, which has the same arguments, at each level. A profile
   at depth 15 has a third of all the time there, the largest part. Without `None` in it (`[Some([Some(...)])]`), with
   an annotation, or as `Some(Some(...))`, the cost is linear. Repair: keep what was filled in for each part, or
   fill in the names from the filled body.
2. **A parameter that is in no part of the type is not taken from an argument's name.** `type Q(u) = + Q(Int)`,
   `add : (Q(u), Q(u)) -> Q(u)`, `a : Q(Int)`: `add(a, a)` says "u is not determined", before this step too. The step's new
   rule (`named` in Solver.re) reads the name in a list or a branch, but not for an argument (`Fits`). So now `add(a, Q(2))`
   has two errors, while `[a, Q(2)]` has none.
3. **The message names the function around, not the constructor.** `map([1], Left)` for the program's own
   `map : ([a], a -> b) -> [b]`: "Type argument b is not determined by this use; apply it to type arguments, e.g. map@<Int, Int>",
   at `map`. What is missing is the `b` of `Left`, and `map@<Int, Int>` is wrong. Before this step it gave `[Left(1)]`.

## Small things

- `type Perfect(a) = + Zero(a) + Succ(Perfect((a, a))) in Succ(Zero(1))`: "a is not determined" at `Succ`. Before: "Expecting type
  (?, ?) but got inconsistent type Int" at `1`, which is what is wrong.
- `[id, fun x -> x]` now has two errors, the one at the list and "a is not determined" at `id`; either would do.
- CursorInspector.re: `exp_view` passes `~unsaid=None` twice, as only patterns still use it. The parameter can move to `pat_view`.
- pat_typ (ConstructorStaticsHelpers.re) has its own instantiation of a schema (`Typ.part_of_unknown(Argument(owner, i), ...)` for each binder)
  beside `Inference.instantiate`. For expressions there is one rule now: `expected_instance` reads the arguments an expected type names, and all
  the others are the solver's; `apply_instance` writes both into the elaboration. Both readers of a name share
  `args_of_owner`. So I found no second copy for expressions.
- Catch-alls on variant types without a reason beside them, all added here: ConstructorStaticsHelpers.re 325, 343, 371;
  Inference.re 484, 489, 506, 537, 548, 550; Solver.re 283, 554, 556, 570; Statics.re 690.
- The generators: `gen_constructors` puts two values beside each other in a list, a branch or an `==`. It draws no `::`, no `@`,
  no variable bound to a bare constructor, no function without an annotation and no `None` as an argument. Those
  are the shapes of points 1 to 5.

## What I tried that was right

- **Accepted programs with their types known.** 2,200 generated programs (options, eithers, trees, lists, tuples, `let`, `case`, `==`, three polymorphic
  functions; no function without an annotation), left out and written. The 1,498 that are accepted now have the
  value of the written program, all of them, and its type, but for a bare constructor's `poly`. About 700 others have an error now and had
  none before: 335 a missing argument, 335 a mismatch, 30 a clash. I read about 40 of these; each was one of points 2 to 5 or question 2.
- **Joins:** `[None, Some(1)]` in each order, in tuples, in labeled rows, under an alias, `[L(1), R(true)]`, `if` with a `let` in each branch, three branches,
  `L(1) == R(true)`, a bound `n = None` used at two types.
- **Annotations:** the expected sum selects the declaration with two types of one constructor name; swapped and partial aliases (`F(a, b) = E(b, a)`).
- **Recursion:** trees, chains, `Rose(a, [Rose(a)])`, `Perfect(a)` with `Perfect((a, a))`, `T(a, Option(T(a)))`, labeled payloads in another order.
- **Functions:** `ap(Some, 3)`, `comp(Some, Some)(3)`, `map(_, Some)([1, 2])`, `Pair(_, true)(1)`, `3 |> Some`, under `poly` and `typfun`,
  `bind` for results, `f@<Int>(3)` for `f : ? = Some`.
- **Labels:** `p == Some(1)` for a payload `(v=Int)`, stuck before, is `true`.
- **Modules:** a member that is a bare constructor used at two types, a signature that gives it its type, a second name, a function that returns a
  module. A bare `empty` in a module of stacks now works for each element type.
- **Real errors now found:** `[Some(1), Some(true)]`, `P(1, true)` for `P(a, a)`.
- **Inspector:** `Some` in `Some(3)` reads `Int -> Option(Int)`, a bare `None` its declaration, a missing argument its message; in a pattern the type
  found for the scrutinee.
- **Editing:** 2,678 edits of a number or a truth value, one after the other with the cache kept: the value is always that of a run from scratch. No type or error
  changed when a program was read again with new ids.
- **Cost:** 1,000 `Some(i)` 246 to 599 ms, 1,000 of `None` and `Some` in turn 217 to 694, the same with an annotation 212 to 119, 1,000 `id(i)` 515 to 306
  (means of four runs in one process). It grows with the length. `Some(Some(...))`, 1 to 12 deep: at most 17 ms.
- **The laws can fail:** I switched off one rule at a time in a copy (the argument from a name, labels from a join, the name kept at a join, fields of
  tuples, the order of the facts, the named payload, the family's name in `rec`). Each time a test of `Inference` or `Statics.Naming` failed.
- The quick suite and `make ci-test-perf` pass at 7337a23d68.

## What I did not try

- The editor itself in a browser. I read the code of completion (it asks `exp_typ`, the same rule) and did not run it; nor the stepper, or
  probes on an instance.
- Edits that add or take away parts of a program, and an unfinished program key by key.
- `bench/perf-compare.sh`; the times above are from my driver.
- Modules with constructors by path (`M.Pack(3)`): refused before and now, as they are no members.
- The six laws of page.md one by one, and other random seeds of the repository's laws.
