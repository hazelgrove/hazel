# Type holes in 60 small programs and 40 replacement checks

**[61](programs/61.hz) becomes [12](programs/12.hz) by one deletion.**
The original program uses one definition at both `Int` and `String`.
Treating their bare generalization as an error breaks the fifth law.
The [fallback](rules.md) leaves different demands without a suggestion
or error at a whole definition. A written `?` inside a type stays shared.

**#3804 matches 18 of the original 57 decided rows** on types, elaboration, error
locations and evaluation. **11** match all columns, including the display
requirements. All 57 give the expected result at runtime, counting a
returned function as a function. The three open questions are unscored.

## How to read the table

Each number links to the complete program. The middle columns use the
[December 31 rules](rules.md). The last column records a test on
#3804 (`d92d6d5a5c`) using the CLI parser, diagnostic formatter and evaluator,
with `Statics.mk`'s types and elaboration printed too. **✓** agrees
apart from UI, **×** gives the differences. Unless specified, there is
no error. The Run column applies to both versions for every decided row.
For 54–55 the target assumes hidden types. This branch's
[older modules](modules.md) treat `type T;` as unfinished. The
fallback parser read both signatures and the member selections.

* “Refused” means an error at the named use with **no** inserted
  application. Its result may still run via dynamic application.
  The design inserts a gradual instance. A fresh variable and a
  defaulted `?` also differ statically, even if they run alike.
* The branch has neither the proposed gray display nor the chooser.
  Its [inspector](../src/web/app/inspector/CursorInspector.re#L1206)
  renders [a diagnostic and example](../src/haz3lcore/TyDi/ErrorPrint.re#L234).
  Rows 04, 18, 27, 29, 30, 32 and 51 match except for presentation.
* `t` is a written annotation hole, `e` the type of an expression hole,
  `u` the `?` in `@<?>`. For applications the name denotes the missing
  arguments, e.g. `id = Int` means `id@<Int>`. For 46–50, `x` and `y`
  denote parameter types. `[]` names the empty list's element.
  Patterns use the scrutinee's arguments. Read multiple entries in source
  order. Only unknowns in the program are listed, excluding internal
  recovery holes and rigid binders.
* `!` means conflict, elaborated at `?`. An open `b` is a fresh variable,
  with runtime default `?`. An unsolved `?` stays gradual. A dash means
  none. Choices are in menu order, separated by `/`. Gray gives the
  inferred entries at visible holes, including the inspector's “here”
  equations. `fn` means evaluation returns the function without entering
  its body. A residual expression is the result of running with holes.
* [Rule key](rules.md) — **B** boundary, **P** provenance and parts,
  **C** consistency and ordinary marking, **S** solution, **F** conflict,
  **O** open, **G** generalization. A question mark in the rule column
  refers to the options below.

## One use, two demands

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [01](programs/01.hz) `case None \| Some(x) => (x + 1, x ++ "a") \| None => (0, "") end` | `None !` | `None` | `Int / String` | — | `(0, "")` | PF | × `None@<Int>`, error on `x` at `++` |
| [02](programs/02.hz) `case None \| Some(x) => (x ++ "a", x + 1) \| None => ("", 0) end` | `None !` | `None` | `Int / String` | — | `("", 0)` | PF | × `None@<String>`, error on `x` at `+` |
| [03](programs/03.hz) `case None@<?> \| Some(x) => (x + 1, x ++ "a") \| None => (0, "") end` | `u !` | `u` | `Int / String` | — | `(0, "")` | PF | × `None@<?>`, no error |

## Whole definition or written type argument

In 04 the constructor is already polymorphic. In 05 the let gives
each use an instance of one missing definition. The demands differ,
so there is no gray type. In 06 there is exactly one written type
argument for both uses. Changing the order changes none of these answers.

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [04](programs/04.hz) `fun () -> let n = None in ((n : Option(Int)), (n : Option(Bool)))` | `n : ∀a.Option(a), n₁ = Int, n₂ = Bool` | — | — | `Int, Bool` | `fn` | BG | ✓ `n@<Int>`, `n@<Bool>` |
| [05](programs/05.hz) `fun () -> let n = ? in ((n : Option(Int)), (n : Option(Bool)))` | `e = ?` | — | — | — | `fn` | BG | ✓ `n : ?`, no error |
| [06](programs/06.hz) `fun () -> let n = None@<?> in ((n : Option(Int)), (n : Option(Bool)))` | `u !` | `u` | `Bool / Int` | — | `fn` | BF | × `n : Option(?)`, no error |

## Annotations and expression holes

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [07](programs/07.hz) `let f : ? = 2 in f(1)` | `t = Int` | `f in f(1)` | — | `Int` | `2(1)` | BS | × `f : ?`, no error |
| [08](programs/08.hz) `fun () -> let f : ? = 2 in f(1)` | `t !` | `t` | `Int / Int -> ?` | — | `fn` | BF | × `f : ?`, no error |
| [09](programs/09.hz) `let x : ? = 2 in x + 1` | `t = Int` | — | — | `Int` | `3` | S | × `x : ?` |
| [10](programs/10.hz) `let x : Int = 2 in x + 1` | — | — | — | — | `3` | C | ✓ `x : Int` |
| [11](programs/11.hz) `let x : ? = ? in (x + 1, x ++ "a")` | `t = ?, e = ?` | — | — | — | `(? + 1, ? ++ "a")` | BO | ✓ both `?` |
| [12](programs/12.hz) `fun () -> let x = ? in (x + 1, x ++ "a")` | `e = ?` | — | — | — | `fn` | BG | ✓ `x : ?`, no error |
| [13](programs/13.hz) `fun (x : ?) -> (x + 1, x ++ "a", if x then 1 else 0, x + 2)` | `t !` | `t` | `Bool / Int / String` | — | `fn` | F | × `x : ?`, no error |
| [14](programs/14.hz) `fun (x : ?) -> (if x then 1 else 0, x ++ "a", x + 2, x + 1)` | `t !` | `t` | `Bool / Int / String` | — | `fn` | F | × `x : ?`, no error |
| [15](programs/15.hz) `fun (f : ?) -> f(1)` | `t = Int -> ?` | — | — | `Int -> ?` | `fn` | PS | × `f : ?` |
| [16](programs/16.hz) `fun (f : ?) -> f(1) + 2` | `t = Int -> Int` | — | — | `Int -> Int` | `fn` | PS | × `f : ?` |
| [17](programs/17.hz) `fun (f : ?) -> (f(1) + 2, f(true) + 3)` | `t !` | `t` | `Bool -> Int / Int -> Int` | — | `fn` | PF | × `f : ?`, no error |

## Omitted, written and accepted arguments

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [18](programs/18.hz) `let id : a -> a = fun x -> x in id(1)` | `id = Int` | — | — | `Int` | `1` | S | ✓ `id@<Int>` |
| [19](programs/19.hz) `let id : a -> a = fun x -> x in id@<?>(1)` | `u = Int` | — | — | `Int` | `1` | S | × `id@<?>` |
| [20](programs/20.hz) `let id : a -> a = fun x -> x in id@<Int>(1)` | — | — | — | — | `1` | C | ✓ `id@<Int>` |
| [21](programs/21.hz) `let id : a -> a = fun x -> x in id(?) + 1` | `id = Int, e = Int` | — | — | `both Int` | `? + 1` | PS | × `id@<?>`, argument `?` |
| [22](programs/22.hz) `let id : a -> a = fun x -> x in id(?)` | `id = ?, e = ?` | — | — | — | `?` | O | ✓ `id@<?>`, argument `?` |
| [23](programs/23.hz) `let pair : (a,a) -> a = fun (x,_) -> x in pair(1,true)` | `pair !` | `pair` | `Bool / Int` | — | `1` | F | × refused at `pair`, Int and Bool |
| [24](programs/24.hz) `let pair : (a,a) -> a = fun (x,_) -> x in pair@<?>(1,true)` | `u !` | `u` | `Bool / Int` | — | `1` | F | × `pair@<?>`, no error |
| [25](programs/25.hz) `let pick : (a,a,a) -> a = fun (x,_,_) -> x in pick(1,true,"s")` | `pick !` | `pick` | `Bool / Int / String` | — | `1` | F | × refused at `pick`, Int and Bool only |
| [26](programs/26.hz) `let pick : (a,a,a) -> a = fun (x,_,_) -> x in pick("s",1,true)` | `pick !` | `pick` | `Bool / Int / String` | — | `"s"` | F | × refused at `pick`, String and Int only |

## Constructors and lists

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [27](programs/27.hz) `Some(3)` | `Some = Int` | — | — | `Int` | `Some(3)` | S | ✓ `Some@<Int>` |
| [28](programs/28.hz) `Some@<?>(3)` | `u = Int` | — | — | `Int` | `Some(3)` | S | × `Some@<?>` |
| [29](programs/29.hz) `[None,Some(3)]` | `None = Int, Some = Int` | — | — | `both Int` | `[None, Some(3)]` | CS | ✓ both `@<Int>` |
| [30](programs/30.hz) `case None \| Some(x) => x + 1 \| None => 0 end` | `None = Int` | — | — | `Int` | `0` | PS | ✓ `None@<Int>` |
| [31](programs/31.hz) `case None@<?> \| Some(x) => x + 1 \| None => 0 end` | `u = Int` | — | — | `Int` | `0` | PS | × `None@<?>` |
| [32](programs/32.hz) `[L(1),R(true)]` | `L = R = (Int,Bool)` | — | — | `both (Int,Bool)` | `[L(1), R(true)]` | CS | ✓ both `@<Int,Bool>` |
| [33](programs/33.hz) `[None,None]` | `None₁ = None₂ = b` | — | — | — | `[None, None]` | O | × both default to `?` |
| [34](programs/34.hz) `let len : [a] -> Int = fun xs -> length(xs) in len([None,None])` | `len = Option(b), None₁ = None₂ = b` | — | — | `Option(b)` | `2` | SO | × `len@<Option(?)>`, both `None@<?>` |
| [35](programs/35.hz) `[]` | `[] = b` | — | — | — | `[]` | O | × `[?]` |
| [36](programs/36.hz) `1 :: []` | `[] = Int` | — | — | `Int` | `[1]` | CS | × `[] : [?]`, whole `[Int]` |
| [37](programs/37.hz) `let xs : [?] = [true] in xs` | `t = Bool` | — | — | `Bool` | `[true]` | S | × `xs : [?]` |
| [38](programs/38.hz) `let id : a -> a = fun x -> x in id([]) : [Int]` | `id = [Int], [] = Int` | — | — | `[Int], Int` | `[]` | CS | × `id@<[Int]>`, `[]` synthesizes `[?]` |
| [39](programs/39.hz) `[1,true]` | — | `list` | — | — | `[1, true]` | C | ✓ error on list |

## Crossing a let or a function boundary

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [40](programs/40.hz) `fun (w : Int) -> let border = ? in w - border` | `e = Int` | — | — | `Int` | `fn` | BGS | × `border : ?` |
| [41](programs/41.hz) `let border = ? in 10 - border` | `e = ?` | — | — | — | `10 - ?` | BGO | ✓ `border : ?` |
| [42](programs/42.hz) `fun () -> let x = ? in fun (y : Int) -> y + x` | `e = Int` | — | — | `Int` | `fn` | BGS | × `x : ?` |
| [43](programs/43.hz) `fun () -> let g = fun () -> ? in g() + 1` | `e = ?` | — | — | — | `fn` | BO | ✓ `g : () -> ?` |
| [44](programs/44.hz) `let f = fun (x : ?) -> x + 1 in f(2)` | `t = Int` | — | — | `Int` | `3` | BS | × `f : ? -> Int` |
| [45](programs/45.hz) `let f = fun (x : ?) -> x + 1 in if true then 0 else f(true)` | `t = Int` | `true in f(true)` | — | `Int` | `0` | BS | × `f : ? -> Int`, no error |

## Links, cycles and the context of an expression hole

In 48 the equation alone has no finite solution. In 49 the other argument
also supplies `Int`, a legal preview even though it leaves the callback
wrong. In 50 the hole could later use `x`. The two calls cannot decide
the type of `x`, and `etc` keeps it from being generalized.

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [46](programs/46.hz) `fun (x : ?, y : ?) -> (x == y, y + 1)` | `x = Int, y = Int` | — | — | `both Int` | `fn` | PS | × both `?` |
| [47](programs/47.hz) `fun (x : ?, y : ?) -> (x :: y, x + 1)` | `x = Int, y = [Int]` | — | — | `Int, [Int]` | `fn` | PS | × both `?` |
| [48](programs/48.hz) `fun (x : ?) -> x :: x` | `t ! (t ≈ [t])` | `t` | — | — | `fn` | PF | × `x : ?`, no error |
| [49](programs/49.hz) `let twice : (a -> a,a) -> a = fun (f,x) -> f(f(x)) in twice(fun x -> [x],1)` | `twice ! (a ≈ [a], a ≈ Int)` | `twice` | `Int` | — | `[[1]]` | PF | × refused at `twice`, contains itself |
| [50](programs/50.hz) `let f = fun x -> ? in (f(1),f(true))` | `x = ? (etc), e = ?` | — | — | — | `(?, ?)` | GO | ✓ `f : ? -> ?` |

## Members, abstract types and scope

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [51](programs/51.hz) `module M = {let id : a -> a = fun x -> x} in M.id(1)` | `M.id = Int` | — | — | `Int` | `1` | S | ✓ `M.id@<Int>` |
| [52](programs/52.hz) `module M = {let x : ? = 2} in M.x + 1` | `t = Int` | — | — | `Int` | `3` | BS | × `M.x : ?` |
| [53](programs/53.hz) `module M = {let x = ?} in (M.x + 1,M.x ++ "a")` | `e = ?` | — | — | — | `(? + 1, ? ++ "a")` | BGO | ✓ `M.x : ?` |
| [54](programs/54.hz) `module X : {type T; let v : T} = {type T = Int; let v = 1} in let id : a -> a = fun x -> x in id(X.v)` | `id = X.T` | — | — | `X.T` | `1` | CS | × `id@<?>` even though `X.v : X.T` |
| [55](programs/55.hz) `module X : {type T; let v : T} = {type T = Int; let v = 1} in if true then 0 else X.v + 1` | — | `X.v` | — | — | `0` | C | × no error |
| [56](programs/56.hz) `let poke : ((a -> Int) -> Int) -> Int = fun _ -> 1 in poke(fun k -> (let g : b -> Int = fun y -> k(y) in 1))` | `poke ! (b escapes)` | `poke` | — | — | `1` | CF | × refused at `poke`, out of scope |

## Decisions still to make

Read 57 against 58. Their arguments denote the same transparent type.
In 58 the `a` inside the definition is bound by `f`, while `b` is fresh
at the call. Only 57 asks whether to use the phantom argument.

| Program | Unknowns | Error | Choices | Gray | Run | Rule | #3804 |
|---|---|---|---|---|---|---|---|
| [57](programs/57.hz) `type Q(u) = Int in let f : Q(a) -> [a] = fun _ -> [] in f(1 : Q(Bool))` | `open Q` | `open` | `open` | `open` | `open` | **Q?** | **open** · `f@<Bool>`, `[] : [?]`, no error, runs to `[]` |
| [58](programs/58.hz) `type Q(u) = Int in let f : Q(a) -> [a] = fun _ -> [] in f(1 : Int)` | `f = b, [] = a` | — | — | `a` | `[]` | CSO | × `f@<?>`, `[]` synthesizes `[?]` |
| [59](programs/59.hz) `let p = (a=1,b=2) in let id : a -> a = fun x -> x in id([(10,3),p])` | `open L` | `open` | `open` | `open` | `open` | **L?** | **open** · `id@<[(a=Int,b=Int)]>`, no error, runs to `[(a=10,b=3),(a=1,b=2)]` |
| [60](programs/60.hz) `let id = fun x -> x in (id(1),id(true))` | `open G` | `open` | `open` | `open` | `open` | **G?** | **open** · `id : ? -> ?`, no error, runs to `(1,true)` |

### Why the phantom argument matters

The existing [omission test](../test/Test_Inference.re#L346) failed
on seed 3733, case 311. It inferred `[Int]` where the generated
specialization gave `[Bool]`. A small check using 57's definitions makes
the difference visible. End the program with
`let r = f(1 : Q(Int)) in true :: r`. The CLI marked `::` both with
the argument omitted and with `f@<Int>`. It accepted `f@<Bool>`.
This tests agreement with a separately chosen specialization.
Writing back the inferred `Int` preserved the mark, as the first law
requires. This observation leaves Q open.

### Options and recommendations

* **Q (57, with 58 as control)** — A phantom argument could supply `Bool` when structure says nothing or leave `f`'s argument open as in 58, and I recommend the latter so equal transparent types give equal evidence.
* **L (59)** — Labels could require an expected type, come from any neighboring tuple, or come from neighbors with a fixed type such as `p`, and I recommend the last option when all such neighbors agree so reordering rows preserves the result.
* **G (60)** — Generalization could ship with inference or immediately afterward in #3733, and I recommend the latter to test the switch from gradual `? -> ?` to polymorphic `a -> a` and the effect on computed definitions separately.

## Replacing a definition

In [61](programs/61.hz), `typfun a -> (let loop : () -> a = fun () -> loop() in loop())`
has type `∀a.a`. Both uses in the outer function typecheck. That function
is never called. The contradiction concerns typing, independently of
termination. #3804 inserted `x@<Int>` and `x@<String>`. Deleting the
right-hand side gives 12 exactly. A bare generalization can represent a
real definition, so its shape alone cannot justify an error.

### Where the proposed argument works

For complete first-order demands under fixed bindings, order schemes by
instantiation. If the old scheme is $s$, each demand $d_i$ is an instance
of $s$. Therefore $s$ is a common generalization. By leastness the least
general generalization $g$ is an instance of $s$ and each $d_i$ is an
instance of $g$. This proves coverage. It gives no guarantee that $g$
has a constructor at its root.

Compare transparent types by their expansions, retaining paths to hidden
types. In the proposal, keep matching constructors and use **one** fresh
variable per distinct column of disagreements across uses. Thus
`Option(Int)` and `Option(Bool)` give `Option(a)`, the two identity arrows
give `a -> a`, and `(Int,Int)` with `(Bool,Bool)` gives `(a,a)`. Swapping
the second components to give `(Int,Bool)` with `(Bool,Int)` gives
`(a,b)`. These are the generalizations the proposal would show.
Under the fallback, every one of these differing pairs stays open.

## What would have to change in #3804

At `d92d6d5a5c`, [Solver.re](../src/language/statics/Solver.re#L15)
already has comparisons (`Fits`, `Alike`), links between unknowns, paths to
parts, scope export and an occurs check. Keep them. Record the origins of
the compared terms too. In `give` (840–889) a failed cell stores one
`Clash` and stops. In `tell` (894–939) a supplied `?` blocks refinement
and `Error(_) => ()` silently drops incompatible uses. Replace the single
binding or failure with the recursive sets of potential types from §4.3. Merge
evidence through links, including uses of results, preserving alternatives,
their sites and cycle and scope failures. Decide uniqueness and derive the
ordered menu only after collecting the whole group.

[Inference.re](../src/language/statics/Inference.re#L178) records
comparisons only for open slots. Give written and expression holes stable
origins alongside `unknown_id`, including `etc` from the context.
Make `definition`, `scope` and their Statics callers respect **B**.
Keep separate instances for a whole missing definition and compare their
demands at its let. Preserve links to variables from the environment.
Recheck a function as a unit when a later use changes. Retain checkpoints
for speculative walks. In `next` (241–334) avoid committing an early
answer, reducing failures to `SaidTwice` or defaulting before generalizing.
Carry the final decisions through `instantiate` and `apply` and into
annotation checking. A conflict still needs an instance at `?`.
Expose the same decisions through `Info` for error sites, gray text and
previews so the inspector cannot infer something different.
