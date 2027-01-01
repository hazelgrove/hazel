# Reading of #4097 (arguments of a module function)

**Verdict:** #4097 fixes label-inference comparison, literal-tuple paths, pattern-bound scoping, and shared-tuple naming on the tested cases, but introduces two faults in `TypeDecl.re` (repeated labels and premature label inference on projected tuples) and drops hole/cast tracking for `?`-typed variables in `Compare.tuple_argument`, alongside five pre-existing faults in the touched areas—most severely a hole-free recursive-`let` escape where a value of one hidden type is used as another's, an ascribed literal tuple refused against itself, and label holes collapsing whole tuple arguments to `•`.

---

## Faults

### 1. `TypeDecl.re` resolves a repeated label in a literal tuple to its first entry (new in #4097)

**Program:**
```hazel
type S = { type T; let v : T } in
type Arg = { let n : Int } in
module A = { let n = 1 } in
module B2 = { let n = 1 } in
fun (f : Arg -> S) ->
  let _ : f((a=A, a=B2).a).T = f(A).v in 0
```
And with the same expression on both sides:
```hazel
type S = { type T; let v : T } in
type Arg = { let n : Int } in
module A = { let n = 1 } in
module B2 = { let n = 1 } in
fun (f : Arg -> S) ->
  let _ : f((a=A, a=B2).a).T = f((a=A, a=B2).a).v in 0
```

**What Hazel says (`a84897f51c`):**
- On the first program, `analyze` reports 3 errors (`Duplicate label`, `Duplicate label`, `Label a not found; the tuple has no labels`) and **no mismatch** between `f((a=A, a=B2).a).T` and `f(A).v`.
- On the second program, `analyze` reports 7 errors including `Expecting type f(A).T but got inconsistent type it~...T`, showing that the type annotation was silently rewritten to `f(A).T`.

**What it should say and why:**
By Rule 2 and the expression checker's tuple rule (`Statics.re:3134`, `TupleEntry.take_repeated_labels`), repeated labels are stripped from a tuple's type, so `(a=A, a=B2)` has no label `a` and `(a=A, a=B2).a` does not stand for `A` (in expression position, `let _ : f(A).T = f((a=A, a=B2).a).v in 0` reports `Expecting type f(A).T but got inconsistent type it~...T`). `TypeDecl.close_in` (`TypeDecl.re:414`) calls `Typ.project_type_at(es, name)` directly on raw `es` without `Typ.without_repeated_labels`, so `Typ.lookup_entry` returns the first `a` (`A`). The first program should also report `Expecting type f((a=A, a=B2).a).T but got inconsistent type f(A).T`, and the second should not claim the expected type is `f(A).T`.

**Base (`786a4fba76`):** Does **not** have it. The base reports all 4 errors on the first program, including `Expecting type f((a=A, a=B2).a).T but got inconsistent type f(A).T`, and reports `Expecting type f((a=A, a=B2).a).T` on the second.

---

### 2. `TypeDecl.re` runs label inference and reordering on a tuple projected from a literal tuple (new in #4097)

**Program:**
```hazel
type S = { type T; let v : T } in
fun (f : (x=Int, y=Int) -> S, p : Int, q : Int) ->
  let _ : f((a=(p, q), b=p).a).T = f(x=p, y=q).v in 0
```
And with swapped labels:
```hazel
type S = { type T; let v : T } in
fun (f : (x=Int, y=Int) -> S, p : Int, q : Int) ->
  let _ : f((a=(y=q, x=p), b=p).a).T = f(x=p, y=q).v in 0
```
And with the same expression on both sides:
```hazel
type S = { type T; let v : T } in
fun (f : (x=Int, y=Int) -> S, p : Int, q : Int) ->
  let _ : f((a=(p, q), b=p).a).T = f((a=(p, q), b=p).a).v in 0
```

**What Hazel says (`a84897f51c`):**
- On the first program, `analyze` reports only `Expecting type (x=Int, y=Int) but got inconsistent type (Int, Int)` at `.a` and **no mismatch** at `f(x=p, y=q).v`.
- On the second program, `analyze` reports only `Expecting type (x=Int, y=Int) but got inconsistent type (y=Int, x=Int)` at `.a` and **no mismatch** at `f(x=p, y=q).v`.
- On the third program, `analyze` reports `Expecting type f((x=p, y=q)).T but got inconsistent type it~...T`, showing that `f((a=(p, q), b=p).a).T` was rewritten to `f((x=p, y=q)).T`.

**What it should say and why:**
By Rule 1 ("compared as they are after label inference") and Rule 2, a dot projection `(a=(p, q), b=p).a` synthesizes its receiver, so no label inference or reordering occurs on `(p, q)` or `(y=q, x=p)`. Because `TypeDecl.close_in` (`TypeDecl.re:408-420`) reduces `Path(Select(Prod(es), ...))` bottom-up before the enclosing `Path(Call)` (`TypeDecl.re:421-434`) calls `argument(ctx, input, x)`, `argument` sees a bare `Prod` and infers/reorders labels as if the tuple literal had been written directly in the call. The first two programs should also report the mismatch between `f((a=..., b=p).a).T` and `f(x=p, y=q).T`, and the third should not report the expected type as `f((x=p, y=q)).T`.

**Base (`786a4fba76`):** Does **not** have it. The base reports both the argument mismatch and `Expecting type f((a=(p, q), b=p).a).T but got inconsistent type f(x=p, y=q).T` (and similarly for the swapped case).

---

### 3. `Compare.tuple_argument` drops `used := true` and `!s.casts` when comparing a tuple against a `?`-typed variable (new in #4097)

**Program:**
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : ? -> S, p : ?) ->
  let r = if true then f(p) else f(a=p.a, b=p.b) in
  let _ : r.T = f(1).x in 0
```
And with the empty tuple:
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : ? -> S, p : ?) ->
  let r = if true then f(p) else f(()) in
  let _ : r.T = f(1).x in 0
```

**What Hazel says (`a84897f51c`):**
On both programs, `analyze` reports `Expecting type r.T but got inconsistent type f(1).T`.

**What it should say and why:**
When `p : ?`, `f(p)` and `f(a=p.a, b=p.b)` (or `f(())`) agree only because `p`'s type is unknown (`p` could be `(a=1, b=2, c=3)`, `{ let a = 1; let b = 2 }`, or `1`). In `Compare.re:95-150`, removing `missing` from `argument_slots` left `| Some(Prod(_) | Unknown(_)) =>` in `tuple_argument` with neither `used := true` nor a `!s.casts` guard. Consequently, `Compare.paths` returns `Yes(lazy(false))` (claiming no hole was used) instead of `Yes(lazy(true))`, so `Path.join` commits `r` to `f(p)` instead of `•`, and `~casts=true` comparisons still equate a `?`-typed variable with a tuple literal. (For the concrete `f(1).x` line above, no filling makes `r.T = f(1).T` valid, so rejecting `f(1).x` does not refuse a valid program; the defect is that `Compare.tuple_argument` falsely reports `by_a_hole = false` and ignores `s.casts` whenever `q.typ` is `Unknown(_)`.)

**Base (`786a4fba76`):** Does **not** have it. The base set `used := true` and guarded `Unknown(_)` with `!s.casts`, so `Path.join` gave `r` the open path `•` and both programs had no static errors.

---

### 4. Selection from an ascribed literal tuple disagrees between type and expression, refusing a valid hole-free program (also in base)

**Program:**
```hazel
type S = { type T; let v : T } in
type Arg = { let n : Int } in
module A = { let n = 1 } in
module B2 = { let n = 1 } in
fun (f : Arg -> S) ->
  let _ : f(((a=A, b=B2) : (a=Arg, b=Arg)).a).T =
    f(((a=A, b=B2) : (a=Arg, b=Arg)).a).v in 0
```

**What Hazel says (`a84897f51c`):**
```
error: Expecting type f(((a=A, b=B2):(a=Arg, b=Arg)).a).T but got inconsistent type f((A:Arg)).T
```

**What it should say and why:**
No static errors. By Rule 2, Hazel looks inside known tuples and preserves module identities through views that hide no types. In expression position, `Path.ascribed` pushes `(a=Arg, b=Arg)` onto the entries of `(a=A, b=B2)`, so `.a` resolves to `(A : Arg)`. In type position, `TypeDecl.close_in` (`TypeDecl.re:412`) only unwraps `Parens` and `Projector` via `Typ.strip_wrappers`, not `Path(Narrow(Prod(es), ...))`, so the selection stays unreduced and disagrees with the expression checker on the identical argument.

**Base (`786a4fba76`):** **Yes**, the base reports the exact same error.

---

### 5. A label hole in a tuple argument collapses the entire tuple to `•`, equating arguments with different values, labels, or arities (also in base)

**Programs:**
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : (a=Int, b=Int) -> S) ->
  let _ : f(?=1, b=2).T = f(a=999, b=888).x in 0
```
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : ? -> S) ->
  let _ : f(?=1, b=2).T = f(999).x in 0
```
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : ? -> S) ->
  let _ : f(?=1, b=2).T = f(a=1, c=2).x in 0
```
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : (a=Int, b=Int) -> S) ->
  let p = (?=1, b=2) in
  let _ : f(p).T = f(a=999, b=888).x in 0
```

**What Hazel says (`a84897f51c`):**
`No static errors found.` on all four programs. (Running `let f : (a=Int, b=Int) -> S = fun p -> if p.a == 1 then { type T = Int; let x = 1; let read = fun n -> n + 1 } else { type T = Bool; let x = true; let read = fun b -> if b then 10 else 20 } in f(?=1, b=2).read(f(a=999, b=888).x)` passes `true` as the argument to `f(?=1, b=2).read`, waiting only because `((?=1, b=2) : (a=Int, b=Int)).a` waits on the label hole.)

**What it should say and why:**
Each program should report an `Expecting type ... but got inconsistent type ...` mismatch at `.x`. By Rule 1 ("entries in order, with their labels. A label that is a hole agrees with any"), only the hole label itself agrees with any label; arity (`2` vs `1`), other labels (`b` vs `c`), and entry values (`1` vs `999`, `2` vs `888`) must still match. `Compare.tuple_argument` already checks labels per entry with `TupleEntry.may_line_up`, but `Definition.tuple_argument` (`Definition.re:973-975`) turns any tuple containing `TupleEntry.label_unknown` into `at_root(Unfinished(Internal), lazy(None))` (`•`), so `Compare.run` (`Compare.re:701`) accepts it against every argument without inspecting its entries.

**Base (`786a4fba76`):** **Yes**, the base accepts all four programs with no static errors.

---

### 6. Selecting from a literal tuple with a hole label breaks the hole law in expressions and accepts the wrong module in types (also in base)

**Program A (hole added to a valid program without label inference):**
```hazel
type S = { type T; let v : T } in
type Arg = { let n : Int } in
module A = { let n = 1 } in
module B2 = { let n = 1 } in
fun (f : Arg -> S) ->
  let _ : f(A).T = f((?=A, b=B2).a).v in 0
```
**Program B (wrong module accepted in type position):**
```hazel
type S = { type T; let v : T } in
type Arg = { let n : Int } in
module A = { let n = 1 } in
module B2 = { let n = 1 } in
fun (f : Arg -> S) ->
  let _ : f((?=A, b=B2).a).T = f(B2).v in 0
```

**What Hazel says (`a84897f51c`):**
- Program A: `error: Expecting type f(A).T but got inconsistent type it~...T` (same with `(?, b=B2).a`).
- Program B: `No static errors found.`

**What it should say and why:**
- Program A should have **no static errors**: replacing `a` with `?` in the valid program `let _ : f(A).T = f((a=A, b=B2).a).v in 0` involves no label inference, so by the hole law (Rule 1 / `docs/modules.md`) it must add no error. In `Statics.re:3617-3622`, `Typ.project_type_at` returns `Some((None, Unknown))` for the open entry, and `~unplaced=Path.member(info_e1.known)` returns `Known.nothing` on a tuple's `Entries` instead of `Known.hole` (or `Known.at(A)`), dropping the call's path.
- Program B should report `Expecting type f((?=A, b=B2).a).T but got inconsistent type f(B2).T`: filling `?` with `a` selects `A`, never `B2` (any other filling leaves `a` missing). It is accepted only because `Definition.tuple_argument` turns `(?=A, b=B2)` into `•`.

**Base (`786a4fba76`):** **Yes**, the base gives the exact same results on both programs.

---

### 7. Hidden type escaping an unannotated recursive `let` through an `if` branch is not reported; `hazel run` uses a `Bool` as an `Int` with no holes in the program (also in base)

**Program:**
```hazel
type S = { type T; let x : T; let read : T -> Int } in
let f = fun (b : Bool) ->
  if false then f(b)
  else (
    module M : S =
      if b then { type T = Int; let x = 1; let read = fun v -> v + 1 }
      else { type T = Bool; let x = true; let read = fun c -> if c then 10 else 20 }
    in (r=M.read, x=M.x)
  )
in f(true).r(f(false).x)
```
(The same occurs for mutual recursion `let (f, g) = (fun (b : Bool) -> if false then g(b) else (...), fun (b : Bool) -> f(b)) in f(true).r(g(false).x)` and for `let f = fun (n : Int) -> if n == 0 then (module M : S = ... in M.x) else f(n - 1) in f(0)`.)

**What Hazel says (`a84897f51c`):**
- `analyze`: `No static errors found.`
- `run`: `true:T + 1` (a value of `f(false)`'s hidden `M.T = Bool` is passed into `f(true)`'s `M.read`, which adds `1` to it!).

**What it should say and why:**
By the hidden-type scoping rule (`docs/modules.md`, Hidden types), `M` is local to `fun (b : Bool) -> ...` and its hidden type `M.T` escapes in `(r=M.read, x=M.x)`, so `analyze` must report `Type M.T is hidden and M goes out of scope here. Return it in a module together with M` (as Hazel does on the identical program without `if false then f(b) else`).
In `let_binding` (`Statics.re:1811, 1886`), the probe runs with `~only_type=true`, so `Path.result` (`Path.re:1546`) replaces the escaping `M.T` with `Some_hidden` (`[·].T`) and records no marks (`loses_a_type` is `false`); `outside_pattern` passes `[·].T` into `def_ty` and `def_ctx`; on the final pass, `if false then f(b) else ...` joins `M.T` with `[·].T` to `[·].T`, which `Path.names` ignores, suppressing the escape error and allowing `f(true).r` (`[·].T -> Int`) to accept `f(false).x` (`[·].T`).

**Base (`786a4fba76`):** **Yes**, the base also reports `No static errors found.` and evaluates to `true:T + 1`.

---

### 8. `Compare.tuple_argument` equates `f(u)` with `f(a=u)` for `u : ?` and equates `f(())` with `f(p)` even when `f : Int -> S` (also in base)

**Program A:**
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : ? -> S, u : ?) ->
  let _ : f(u).T = f(a=u).x in 0
```
**Program B:**
```hazel
type S = { type T; let x : T; let read : T -> Int } in
fun (f : Int -> S, p : ?) ->
  let _ : f(()).T = f(p).x in 0
```

**What Hazel says (`a84897f51c`):**
- Program A: `No static errors found.`
- Program B: Reports only `Expecting type Int but got inconsistent type ()` at `()` and **no mismatch** between `f(()).T` and `f(p).T` (likewise for `f(a=p.a, b=p.b).T = f(p).x`).

**What it should say and why:**
- Program A should report a mismatch at `f(a=u).x`: no non-hole type for `u` satisfies `f(u).T = f(a=u).T`—no finite type satisfies `T = (a=T)`, and the recursive type `type R = (a=R)` is not a singleton type (`f(r).T = f(a=r).x` is rejected). It is accepted because `projection` builds `u.a` with type `?`, and `unique` treats `u : ?` and `u.a : ?` as equal singleton types.
- Program B should also report a mismatch between `f(()).T` and `f(p).T` (just as `f(1).T = f(p).x` does): `argument_slots` (`Compare.re:87-109`) filters `types` for `Prod` only, discarding `Int` and returning `Some([])`, so `tuple_argument` equates `()` with `p : ?` despite `f`'s concrete non-tuple parameter type `Int`.

**Base (`786a4fba76`):** **Yes**, the base gives the exact same results on both programs.

---

## What was tried and found right

236 programs were tested with `cli.bc.js` (`analyze`, and `run` on executable/escape cases) on both `a84897f51c` and base `786a4fba76`.

- **(a) `Compare.re` (`tuple_argument`, `argument_slots`, `projection`, removed `sole_field`):**
  - Parameter-order comparison after label inference works for labeled, positional, explicit-nonlabel (`_=`), nested, and named tuples: `f(p)` vs `f(a=p.a, b=p.b)` and swapped labels succeed at known `P = (a=Int, b=Int)` and fail at `?` or `(?, ?)`, including nested tuples `(x=(a=Int, b=Int), y=Int)`.
  - Unit types and finite products of them (`()`, `((), ())`, `(a=Int, ())`, `(a=Int, ((), ()))`, `(a=())`, `(_=())`) match variables of the same type; non-unit positional entries (`(a=Int, Int)`, `(_=Int)`) are rejected.
  - Recursive types (`type R = (a=R, b=())`, `type R = (a=R)`, `type R = ((), R)`) unfold one layer (`f(r)` = `f(a=r.a, b=())`, `f(r)` = `f(a=r.a)`) and reject `f(r)` vs `f(r.a)`, `f(r)` vs `f(a=r)`, `f(r1)` vs `f(r2)`, and `f(r)` vs `f((), r)`.
  - Partial products `(?, ?)` and `(Int, ?)` accept `f(p)` vs `f(a=p.a, b=p.b)` at `(?, ?)` and reject it at `(Int, ?)`; reject `f(a=1, b=2)` vs `f(1, 2)` and `f(p)` vs `f(1, 2)` at `(?, ?)`; accept `f(p)` vs `f(u, v)` for `u : ?, v : ?`.
  - Type functions in parameter position (`type Pair(x, y) = (a=x, b=y)`, `type Wrap(x) = (a=x)`, `(abs x -> (a=x, b=Int))(Int)`) unfold properly for both label inference and path comparison.
  - **Was `sole_field` needed for any right program without a hole? No.** All 15+ hole-free one-entry tuple cases tested (`f(p)` vs `f(p.a)` in both type and expression positions, curried, polymorphic `f@<P>`, abstract `typfun t -> fun (f : (a=t) -> S, p : (a=t))`, nested `(a=(b=Int))` at one and two levels, inside pair/labeled-pair parameters, signature members, `let x = p.a`, `let (a=x) = p`, `let g = f`, `P = (a=())`, `P = (a=(_=Int))`) succeed without `sole_field`, because sole-labeled-field lifting inserts `(a=...)` before comparison; and `f : ? -> S` with `f(p)` vs `f(p.a)` is now properly rejected by Rule 1.

- **(b) `TypeDecl.re` (selection from a literal tuple):**
  - Valid selections in type paths work for nested tuples `(x=(a=A, b=B2), y=B2).x.a`, parenthesized tuples `((a=A, b=B2)).a`, single-entry tuples `(a=A).a`, mixed positional/explicit-nonlabel tuples `(B2, b=A).b` and `(_=B2, a=A).a`, sole-labeled-field lifting of a projected field `f((a=p, b=p).a).T = f(p).v`, and tuples with a hole in an unselected entry `(a=A, ?=B2).a` and `(?, a=A).a`.
  - Scoping and shadowing are right across `let` shadowing, type aliases `type U = f((a=A, b=B2).a).T` before shadowing `A`, signatures shadowing outer `A` (both before and after the item), and signature members sharing a label name (`let a : Int`).
  - Modules inside tuples (`(a={ module M = A }, b=B2).a.M`) and tuples inside modules (`{ let p = (a=A, b=B2) }.p.a`) work in expressions. Tuple extension (`...`) is consistently treated as computed (not a path) in both expressions and types.

- **(c) `Path.re` (`seen` table):**
  - By inspection, `seen` is created fresh per `Path(Call(f, x))` inside `of_path(around, ...)`, so `around`, `f`, `own`, and `ctx` are fixed for the table's lifetime; it cannot leak across scopes, functions, or candidates. Each cached entry for a `Prod` object `x` is keyed by `inputs` (the list of `(part, expected_ty)` pairs for every candidate scope in `around.namers`, compared by `phys_equal`), which completely determines `takes_argument` at leaves.
  - Tested with shared tuples `p = (a=M, b=M)` and deep DAGs `p2 = (a=p1, b=p1)` passed at flipped parameter types `((a=S1, b=S2), (a=S2, b=S1))` (with `M : ?`, `A : S1 = M`, `B : S2 = M`), across two functions `f`/`g`, across nested inner/outer signatures, with type aliases, polymorphic `f@<S1, S2>`, missing candidates, and hole candidates: every case named each occurrence according to its expected type.

- **(d) `Statics.re` / `Path.result` with `~inner`:**
  - Direct calls to functions returned from local module scopes (`(module X : S = ... in fun (f : X.T -> Int) -> f(X.x))(fun v -> 1)`, identity `A.T -> A.T`, tuples `(A.T, Int)` and `(A.T, B.T)`, lists `[A.T]`, `fix f -> fun v -> 1`, `let (x, y) = p`, and recursive `let` returning `Int`) now succeed and run cleanly where the base falsely rejected them.
  - Forging or swapping hidden types inside those direct calls (`B.x` for `A.T`, `[B.x]` for `[A.T]`, returning `b : B.T` for `A.T`, sealing `let (m : S, v : m.T) = p`) is still caught.
  - Real escapes and dependent parameters are still caught across `fun (m : S) -> m.x` / `(m, m.x)` / `[m.x]` / `fun (v : m.T) -> ...`, `fun ((m : S), (v : m.T))` (plain, list, arrow, nested tuple, shadowed `m`, mixed with outer `A.T`), `fun (f : Int -> S) -> f(1).x` and `fun (f : Int -> S, v : f(1).T)`, `fix (m : S, v : m.T)`, `let (m : S, v : m.T) = (MA, MA.x)`, `let (m, v : m.T) = (MA, MB.x)`, non-`if` recursive `let` (`let a = fun (x : f(a).T) -> 0`, `let _ = f in M.x`), `case` branches, and lists/tuples of hidden values/functions.
