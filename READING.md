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

# Step 2: calls in types

`Ord(a)`, `SetOf(a)`, `make_set`, `IntOrd` and `Down` are those of `docs/implicit-modules.md`. `make` is `fun (n : Int) -> ({ type T = Int; let start = n; … } : Counter)`.

## Faults

### 2.1 A signature that hides a type of an inner module no longer makes a new type (step 2 only; sure)

```
module P = { module I : S = { type T = Int; let x = 1; let f(n) = n } } in
let q : { module I : S } = P in P.I.f(q.I.x)
```

- **Now:** accepted, 1. The same for `module Q : { … } = P`, for `(P : { module I : S })`, for two such seals of one `P` (`U.I.f(V.I.x)`), and in a call: with `g : { module I : S } -> S`, `g(P)` and `g((P : { module I : S }))` give one type.
- **Should be:** `Expecting type P.I.T but got inconsistent type q.I.T`, as on `d35a9fddbf` and as with `let q : S = P` still today. `docs/implicit-modules.md`: "a signature that hides no type leaves the module what it was; one that hides a type makes a new one". Cyrus, 24 December: "one module given a signature twice gives two types".
- **Where:** `ModuleHelpers.hides_member` (`ModuleHelpers.re:6`) looks at the signature's own items only. It decides for `path_of` (31), `as_expression` (109) and `ModuleNames.paths_of_vars` (`ModuleNames.re:148`).
- **Repair:** go into members that are modules too, with an end for recursive types, as `sig_inside` has.
- **Law:** "Changing a private representation preserves outside errors" does not see it, as the generators seal only at the top. Draw the signature around a module that contains the sealed one.

### 2.2 A type function is refused when a value has its name (step 2 only; sure)

```
type s(a) = { type T = a } in let s = 1 in let x : s(Int).T = 1 in x
```

- **Now:** `Constructor application must be in sum`. Also with the `let` first, and where `s` is a function's parameter. On `d35a9fddbf`, and today without a value `s`, there is no error.
- **Should be:** 1. `docs/modules.md`: "A type and a value of one name do not hide each other. A path starts at the later of the two that has members", and the value 1 has none.
- **Where:** `Typ.value_root` (`Typ.re:2212`) asks only whether some value has the name. `may_be_value_call` (2220) and, for a path that starts at a name, `is_value_call` follow it.
- **Repair:** let the rule that `M.T` uses (`Ctx.newest_tvar_or_var` and what has members) decide the head of a call as well.

### 2.3 Comparing two chains of calls doubles with each binding (step 2 only; sure)

With `g : S -> S -> S` and a module `M`:

```
let a0 = M in let a1 = g(a0)(a0) in let a2 = g(a1)(a1) in …
let b0 = M in let b1 = g(b0)(b0) in let b2 = g(b1)(b1) in …
a24.f(b24.x)
```

| Bindings in each chain | 2 | 20 | 21 | 22 | 23 | 24 |
|---|---|---|---|---|---|---|
| `analyze`, seconds | 1.5 | 2.6 | 4.2 | 5.8 | 11.8 | 18.5 |

- With one chain (`a22.f(a22.x)`) it stays at 1.4: the path of `a24` has 2^24 leaves, but is shared in memory.
- **Where:** `Typ.same_path` (`Typ.re:5227`) goes through both as trees.
- **Repair:** `phys_equal` first, and remember the pairs already compared, as `equal_up_to_aliases` has to for recursive types.
- **Test:** a program of this shape in the budgets of work.

### 2.4 A maker bound again in its module: an error became a silent `?` (step 2 only; sure)

`module P = { let mk = fun (n : Int) -> ({ type T = Int; let x = n } : S1); let z = mk(1).x; let mk = 3 } in (P.z + 1, !P.z)` has no error. On `d35a9fddbf` it said that the module has no name. The cause and the repair are those of 1.1; calls add a second way there.

### 2.5 A path that is not allowed gets a message about sums (step 2; sure)

| Written | Message |
|---|---|
| `make(1 + 1).T` | `Constructor application must be in sum`; and that `T`'s module has no name |
| `make(-1).T` | `Constructor application must be in sum`; and `want make((? - 1)).T` |
| `wrap((A : Counter)).T` | `Constructor application must be in sum` |
| `let x : make(1) = …` | `Constructor application must be in sum` |

- **Should be:** what `docs/modules.md` says: "For a computation such as `f(1 + 1)`, write `let m = f(1 + 1) in ...` and use `m.T`." For the third: a signature that hides makes a new module; name it first. For the fourth: a module is no type; its types are `make(1).T`.
- **Where:** `Statics.re:6795` marks every case that `as_expression` returns `None` for with `TypWantTypeFoundAp`.
- **Repair:** a mark of its own, from the part of the path that has no name.

## Questions the design leaves open

1. **Which arguments are constants.** "Only names, constants and calls of these are compared". `make(-1)` twice, `mk()` twice and `mk(1, 2)` twice are two types each; `mk(1)(2)` twice is one. A reader will take `-1` and `()` for constants. The tuple is the usual way to write two arguments in Hazel, and its parts are compared nowhere else either. I would allow all three; the cost is a tuple and a sign in paths and both parsers.
2. **For Cyrus's first point of review** (does hole inference find both arguments?): `singleton(s)(3)` is refused, `singleton@<?, ?>(s)(3)` and `singleton@<Int, s.T>(s)(3)` give `[3]`. The advice in the error is `singleton@<Int, Int>`, which is not what fits here. On this branch a call does not put in type arguments at all, so this is to be asked again with #2955.

## Small things

- **`f(W)`, where `W` shows its `T` and `f` wants `Counter`:** step 2 rightly took away "to leave out its other members", as there are none, but now nothing says what helps: `(W : Counter)`, which works.
- **`let x : 3 = 3`:** `Parse failure`, and `Expecting type 3 but got inconsistent type Int`. The literal was read, so the first is untrue. One message, that a literal is no type, is enough.
- **`make().T`**, a path being typed: `Type variable make is not bound` (it is), `Unexpected label T`, `Broken expression`. The same in step 1.
- **The type of a call is worked out in two places:** by the checker, and by `Typ.value_path_type` (`Typ.re`, from 4383), which its comment says. Nothing keeps them in step. A law: for each path the checker accepts, `value_path_type` is the type in its `Info`.
- **Catch-alls on types we control, with no reason beside them:** `ModuleHelpers.re:10, 117, 424`, `ModuleNames.re:150`, `Typ.re:2222, 2315, 4400-4413, 5181, 5235`, `Statics.re:4301, 4303, 6778`. A new form of path would be "no path" without a word.

## Tried, and right

- **One type:** a second name for the function, the module it is in, the argument or a constant; `1 |> make`; curried calls; `let n : ? = 1`; `case 1 | x`; a function given as an argument; a path into the result (`mk(1).I.T`); a maker behind a signature; `Float` and `String` constants; `(Num : Ord(Int))` and `module N : Ord(Int) = Num`.
- **Two types, with both names in the message:** `make(1)` and `make(2)`, `"a"` and `"b"`, `true` and `false`, `IntOrd` and `Down`, `make(?)` twice, `@<?>` and `@<Int>`, `make(if … )`, `make` bound again, `n` bound again as a parameter or in a `case`.
- **Type arguments:** `M@<Age>.T` is `M@<Int>.T` and not `M@<Bool>.T`, also when `Age` has left its scope or its module.
- **Leaving a scope:** `make(n).start` for a constant `n` becomes `make(1).T`; for a parameter it is refused; a local maker is named in the error; recursion with a call inside.
- **Visible types** through a call; `M.F(Int).T` for a type function that is a member; a call in a signature; `==` on `make(1).start` (refused, by name); a wrong argument (one error); `f(1).T` where `f` gives an `Int`; `make.T`.
- **`>.`** is still the comparison after `f@<Float>(3.)`.
- **Long chains** of calls on plain numbers, 21 bindings, cost nothing.

# What I did not do

- I found no law that could not fail. I read the new laws and did not switch a repair off to see each one fail; the reports say the writers did.
- I ran no test suite, `make ci-check` or performance comparison: no source changed, and both reports have those numbers.
- Editing was tried on terms with their ids kept, not key by key and not in a browser. The inspector, completion and the stepper were read, not run. The slides were not checked again.
- Programs with `Theorem`, livelits and probes were not tried. Implicit type parameters only as far as this branch puts them in, which is at definitions and not at calls.
- 160 small programs, the 33 evaluations with edits, and the programs of growing size. The times are single runs of the command line tool.
