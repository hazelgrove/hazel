# Reading of hidden types and of calls in types

Read: step 1, `60c2d8de07...d35a9fddbf`, and step 2, `d35a9fddbf...baf590bc6b`. Line numbers are those of `baf590bc6b`.
Every program below was run with `analyze` and `run` on `baf590bc6b`, those marked "both" on `d35a9fddbf` too. Nothing was repaired.
"Sure" means: reproduced, and the place in the code read. `S` stands for

```
type S = { type T; let x : T; let f : T -> Int } in
```

# Step 1: hidden types

## Faults

### 1.1 A hidden type whose module is bound again in the same module becomes `?` (both; sure)

```
module P = {
  module I : S = { type T = Int; let x = 0; let f(n) = n };
  let z = I.x;
  module I : S = { type T = Bool; let x = true; let f(b) = if b then 1 else 0 }
} in P.I.f(P.z)
```

- **Now:** no error; it runs to `if 0:T then 1:Int else 0:Int` and is stuck. `P.z` has type `?`: `(P.z + 1, !P.z)` is accepted as well. The same with the value in a list, with the function (`let g = I.f`, then `P.g(P.I.x)`), and when the signature of `P` leaves the first module out and says `let z : ?`.
- **Should be:** the error of a type that leaves its scope, at `I.x`. Plan of piece 7: "Type M.T is hidden, and M is not in scope outside"; "**Not taken:** `?` for a type without a name".
- **Where:** `ModuleHelpers.exported_type` (`ModuleHelpers.re:179`) calls `Typ.leave_scope` without `~on_hidden`, so a path with no name outside goes out as it is. `weak_head_normalize` then finds its root unbound and gives `Unknown(Internal)` (`Typ.re:4237`).
- **Repair:** give `exported_type` the `on_hidden` that `leaving` in `Statics.re` has, and mark the item. That is the eighth caller the plan names ("`ModuleHelpers.exported_type`; those report the error"). Also make an unbound root at `Typ.re:4237` a bug that is seen, not a `?`.
- **Law:** "Every use of a module without holes has a known type" would find it. Its generator never binds a member twice; let it.

### 1.2 A shown type that mentions a hidden one is refused in a module that is written out (both; sure)

```
module M : { type T; type U = [T]; let u : U } = { type T = Int; type U = [T]; let u = [4] } in 1
```

- **Now:** `Type member U is defined as [T] but its signature declares [T']`. The same with `type U = [Int]`, `(T, T)`, `+ Ok(T) + Err`, and by an ascription. Through a name it is accepted: `module N = { …the same… } in module M : { … } = N`.
- **Should be:** accepted. `docs/modules.md`: "An item may mention the types and modules before it" and "Inside `A`, `next` can add one because `T` is `Int`"; plan: "The body is checked with its own definition". So a type such as `type R = + Ok(T) + Err` beside a hidden `T` cannot be written today.
- **Where:** `Statics.re:4477`, `differs_from(expected_with(redefined))`. The value items (4258) and the seal (4794) pass `~by`, the own definitions; the type items do not.
- **Repair:** pass the same `~by` there. The three calls differ only in where they look the definition up; one function for all three would have prevented this.
- **Law:** the generators draw signatures with only one type. Add a second, shown one that mentions the first.

### 1.3 `==` looks inside a hidden type through its module (both; sure)

```
type S1 = { type T; let x : T } in
module A : S1 = { type T = Int -> Int; let x = fun n -> n } in A == A
```

- **Now:** no error, and the value is the comparison itself, stuck. With `T = [Int]`: `true`. Also `(A, 1) == (A, 1)`, and `m == m` for a parameter `m`.
- **Should be:** the error that `A.x == A.x` gives. `docs/modules.md`: "comparing two values of type `A.T` with `==` are errors", and for modules: "It is an error if a member has a function in it".
- **Where:** `Typ.fun_in` (from `Typ.re:5595`): the case `TypeMember(_) => None`. A member read through its signature is a `TypeMember`, not a path, so `on_hidden` is not called.
- **Repair:** report a `TypeMember` that is left there as hidden, with the name of the signature's member.

### 1.4 The program's own result is refused after `;`, a filter or `use` (both; sure)

```
test true end; module A : S = { type T = Int; let x = 0; let f(n) = n } in A.x
```

- **Now:** `Type A.T is hidden, and A is not in scope outside; …`. The same after `1;`, `hide 1 in` and `use Float in`. Without the first line there is no error.
- **Should be:** no error. Plan, program 32, and: "The program's own result (32) must stay free of it, or every program that ends in a hidden value has an error."
- **Where:** `~result` is passed on by `Parens`, `Projector`, `Let`, `TyAlias` and `ModuleExp`, not by `Seq` (`Statics.re:2929`), `Filter` (2894, 2918), `Use` (4043) and `Theorem` (3684; not tried).
- **Repair:** pass it there. `ModuleNames.result_of` already lists exactly the forms whose value is that of their last part. The two lists should be one.

### 1.5 Work that grows with the square of the members (both; sure of the growth, likely of the cause)

`module M : { type T; let x0 : T; … } = { type T = Int; let x0 = 0; … }`, and the same with `type T = Int` in the signature. `analyze`, seconds, start of the program included (about 1.4):

| Members | T hidden | T shown |
|---|---|---|
| 160 | 1.9 | 2.0 |
| 320 | 3.2 | 2.7 |
| 640 | 13.1 | 5.0 |

One run each, so only the last row says something by itself; step 1 alone gives 13.0 and 6.2 there.
- **Where:** `expected_with(~by=…)` at `Statics.re:4258` reads the whole signature again for every item. Without a hidden type it returns `expected_as_declared` (4166), computed once.
- **Repair:** compute it again only after an item that defines a type.

## Questions the design leaves open

1. **The result of a program that is a `case` or an `if`.** `case 1 | _ => module A : S1 = … in A.x end` is refused. Program 32 speaks of "the whole program ends in". For one arm that is the same case; with two arms there are two types.
2. **`==` in a function on any type.** `let same : poly a -> a -> a -> Bool = … x == y in same@<A.T>(A.start)(A.start)` gives `true`. It is the way around the error of question 5 of the plan.

## Small things

- **`T'` in messages.** `{ type T; let start:T'; … }` and `[T']`: the reader wrote no `T'`. Seen in 1.2 and in `{ type T = Int; let start = 0; type T = Bool; … }` against `Counter`.
- **`A~5f1.T` in a message**, where one `A` hides another: `Expecting type A.T but got inconsistent type A~5f1.T`. Say "another A", or give the line.
- **Two errors for one mistake:** `hd([A, O]).read(A.start)` says that `T` has no name, and also `Expecting type T but got inconsistent type A.T` at the argument. The second follows from the first.
- **Whether a signature hides is asked in three ways:** `hides_types` (`Statics.re:4157`), a match on `SigType(_, None)` in `at_written_signature`, and, from step 2, `hides_member`. See 2.1 for what comes of it.
- **Catch-alls on types we control, with no reason beside them:** `Mod.re:300, 333`, `Sig.re:333`, `Typ.re:1521, 5207`, `ModuleNames.re:44, 86, 255`, `Statics.re:4252, 4712-4727`, `Ascriptions.re:38, 699`, `Segment.re:366`, `Insert.re:151-170`, `CursorInspector.re:1954`.
- **`later:` in `Test_HiddenTypesDesign.re`** says what programs give "once a function's result can have a type of its parameter". The plan of piece 8 decided against that.

## Tried, and right

- **Nested:** a hidden `T` used by a module inside, read as `M.I.x`, through `module N = M.I`, and with a wrong member; two hidden types with one definition stay apart; a hidden type defined by another module's.
- **Order:** `T` defined after its use in the body; `T` defined twice (refused, see `T'`).
- **Other types:** in a list, a sum, a recursive type, a type alias, `poly`; a hidden recursive tree; a hidden `T(a)`, also bare (refused with the right message); a hidden function, tuple, labeled tuple or signature is not taken apart outside.
- **Names:** `let (b, n) = (A, 1)`, with an annotation in the tuple (new type), an outer `A` hidden by a second one.
- **Made:** modules in `[Counter]`, in both branches of an `if`, by an annotated function; `hd([A, O]).read` is refused; `f(W)` with one member more.
- **Leaving a scope:** by `let x : ?`, out of a function, a curried function, `typfun`, with a function as the value.
- **Unfinished:** `{ ? }` as the module, `type T = ?` in the body, `?` in the signature.
- **Editing:** 11 programs, each evaluated, edited with the ids kept, evaluated again from the cache, and edited back or on: 33 evaluations. Errors and value were always those of a fresh parse, and the later runs did reuse. The edits change which module `B` or `P.I` is, a value and the definition inside the hiding module, a call's argument, a constant, an ordering and a type argument.
- **Older than step 1:** 80 modules named after one another overflow the command line tool's stack also on `60c2d8de07`, with types shown; with node's `--stack-size=8192` they pass.
