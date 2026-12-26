# Reading: type arguments of constructors found by the solver

Read at 7337a23d68, against the merge base ff74b28322 with `try/hole-inference-2`
("before" below). *This file is written as the reading goes on; the last section says what is still missing.*

Each program was run on both builds. "Sure" means reproduced, with the cause found in the code.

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

- **Should:** type-inference.md: "`None` can stay polymorphic"; "A program is accepted" must mean that its value is the
  one the written program has, and `is_none(None@<Int>)` is `true`. The doc's rows 3, 7 and 40 all keep
  `None` a value of its sum.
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

### 2. `None` beside an option is refused in `::`, `@`, and anything nested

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
