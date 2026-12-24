# Implicit module arguments: notes for a design

**Nothing here is built.** Decided by Cyrus: the type a module is about is a parameter of its signature, `Ord(Int)`; the search may also find a module with more members, and then inserts it narrowed. The order of places and the use of a type's name (sections 3 and 4) are proposals.

The editor inserts the argument, and it then stands in the program. So the search is a ranked suggestion and no rule of the language: a program never changes its meaning because a module was added somewhere.

The programs use the definitions of `test/statics/Test_ModuleCallsDesign.re`: `sort : poly a -> Ord(a) -> [a] -> [a]`, `list_ord : poly a -> Ord(a) -> Ord([a])`, `make_set : poly a -> Ord(a) -> SetOf(a)`, the modules `IntOrd` and `Down` of type `Ord(Int)`, and

```
module Num = { let zero = 0; let compare = fun (x : Int, y : Int) -> x - y; let plus = fun (x : Int, y : Int) -> x + y } in
```

## 1. What a narrowed module is

`sort@<Int>(Num)` stays an error. `sort@<Int>((Num : Ord(Int)))` gives `[1, 2, 3]`.

| Two sets, `s` of the first and `t` of the second: `t.list(s.add(1, s.empty))` | Answer |
|---|---|
| `make_set@<Int>((Num : Ord(Int)))`, twice | `[1]` |
| `make_set@<Int>(IntOrd)` and `make_set@<Int>((IntOrd : Ord(Int)))` | `[1]` |
| `make_set@<Int>(N)` after `module N : Ord(Int) = Num`, and `make_set@<Int>((Num : Ord(Int)))` | `[1]` |
| `make_set@<Int>(IntOrd)` and `make_set@<Int>((Num : Ord(Int)))` | error: two modules |

**The rule:** a signature that hides no type leaves the module what it was; one that hides a type makes a new one. Two arguments of a call are the same when they are the same module, narrowed to the same signature. This is safe because both calls then receive the same value.

- `module UserId : Id = Plain` and `module OrderId : Id = Plain` stay two types: `Id` hides `T`.
- Today's rule for second names (`docs/modules.md` on `cut/6-second-name`) is that any annotation stops them. Only a call in a type can tell the difference, so the change belongs with calls in types. OCaml 5.5 accepts the first two rows and refuses the third.
- A narrowing that hides has no name of its own. With `shift : Counter -> Counter`, `shift((I : Counter))` twice gives two types; `module J : Counter = I` and `shift(J)` twice gives one. So the editor should not insert a narrowing that hides, but offer to name the module first.

## 2. Which module is preferred

Exact before narrowed; two that are equally good are a question.

| Candidates for `Ord(Int)` | Inserted |
|---|---|
| `Num` | `(Num : Ord(Int))` |
| `IntOrd`, `Num` | `IntOrd` |
| `Down`, `Num` | `Down`: sorts downwards, although `Num` is the usual order |
| `IntOrd`, `Down` | question |
| `Num`, and `Score`, which has `best` and a downward `compare` | question |
| `IntOrd` and `module Same = IntOrd` | no question, they are one module |

For `Ord([Int])`: `list_ord@<Int>(IntOrd)`; with only `Num`, `list_ord@<Int>((Num : Ord(Int)))`; with `IntOrd` and `Down`, a question about `Ord(Int)`; with `list_ord` and a module `ByLength : Ord([Int])`, a question. Each step asks for a smaller type, so the search ends.

Scala 3.3.6 does the opposite in the third row: of a `Down` of type `Ord[Int]` and an `IntNum` of a subtype it takes `IntNum`.

### Every module, or only marked ones

| Situation | Every module counts | Only marked ones count |
|---|---|---|
| A student writes one `IntOrd` | found | not found until it is marked |
| `IntOrd` and `Down` in scope | a question at every `sort`, also inside `Ord([Int])` | `IntOrd`, if only that is marked |
| `Score` alone, a game's module whose `compare` puts high scores first | `(Score : Ord(Int))`, sorts downwards | nothing found |
| A reader | sees the argument in the program | the same, and sees at the module that it is meant for this |

**Proposal:** a marked module is inserted; an unmarked one is offered in a list and never inserted by itself.

## 3. The order of places

One shared program has no files and no imports, so a mark is not enough. The places, in order: (1) what the function was given; (2) the module one is in, then those around it, from the inside out; (3) the home of the type; (4) the home of the signature. An inner search, as for `Ord(Int)` within `Ord([Int])`, starts again at (1).

```
module Screen = { type T = (x=Int, y=Int); let origin : T = (x=9, y=0); let compare = fun (p : T, q : T) -> q.x - p.x } in
module Geo = { module Point = { type T = (x=Int, y=Int); let origin : T = (x=0, y=0); let make : Int -> T = fun n -> (x=n, y=n); let compare = fun (p : T, q : T) -> p.x - q.x } } in
let l = [Geo.Point.make(2), Geo.Point.make(1)] in
sort@<(x=Int, y=Int)>((Geo.Point : Ord((x=Int, y=Int))))(l)
```

| Asked for | Found | Where |
|---|---|---|
| the program above; `l` is called `[Geo.Point.T]` | `(Geo.Point : Ord((x=Int, y=Int)))` | home of the type |
| the same for `[Screen.origin]` | `(Screen : Ord((x=Int, y=Int)))` | home of the type |
| the same for a type without a name | question: `Geo.Point` or `Screen` | nowhere |
| a list of such lists | `list_ord` of the first row's | home of the signature, then of the type |
| the first row, with `Mine : Ord((x=Int, y=Int))` in one's own module | `Mine` | own module |
| `Ord(Int)`, with `Num` in one's own module and `IntOrd` beside `Ord` | `(Num : Ord(Int))` | own module |
| `Ord(Int)`, with `Down` in the own module and `Num` around it | `Down` | own module |

**To decide:** the sixth row. If exact came before place, it would be `IntOrd`. Proposal: place first, and exact before narrowed within one place, because where a module stands says more about what its author meant than whether it has more members.

`Int` has no home among modules, so its orderings are found at home of the signature or in one's own module.

## 4. How far a type's name survives

Types equal by structure have no home. On `cut/6-second-name` a type keeps the names it was written by (`IdTagged.called`); they never count in a comparison. Each program below stands after `Screen` and `Geo` of section 3, `Geo.Point` having also `let all : [T] = [origin]; let bare = (x=1, y=1)`. It was compared with `true`, so that the message shows the name.

| | Program | Called |
|---|---|---|
| `let` without annotation | `let p = Geo.Point.origin in let q = p in q` | `Geo.Point.T` |
| a function's result | `Geo.Point.make(1)`; also `let f = Geo.Point.make in f(1)` | `Geo.Point.T` |
| a function of one's own | `let f = fun (p : Geo.Point.T) -> p in f((x=1, y=1))` | `Geo.Point.T` |
| a list, and out of it | `[Geo.Point.origin]`; `case Geo.Point.all \| p :: _ => p \| _ => Geo.Point.origin end` | `[Geo.Point.T]`; `Geo.Point.T` |
| a projection, a pattern | `let t = (p=Geo.Point.origin, n=1) in t.p`; `let (p, _) = (Geo.Point.origin, 1) in p` | `Geo.Point.T` |
| an alias | `type P = Geo.Point.T in let p : P = (x=1, y=1) in p`; with `P` hidden by a later one | `P`; `Geo.Point.T` |
| an annotation that says another name | `let p : Screen.T = Geo.Point.origin in p` | `Screen.T` |
| **gone:** a literal | `(x=1, y=1)`; `let p = Geo.Point.origin in (x=p.x, y=p.y)` | none |
| **gone:** a member without annotation | `Geo.Point.bare` | none |
| **where two types meet, the last one's** | `if true then Geo.Point.origin else (x=1, y=1)` | none |
| | `if true then (x=1, y=1) else Geo.Point.origin` | `Geo.Point.T` |
| | `[Geo.Point.origin, Screen.origin]` | `[Screen.T]` |

A signature is an alias too and keeps its name: `Order.max@<Int>(1)` says it wants `Order.Ord(Int)`, also where a like signature `Cmp(a)` stands outside. So the home of the signature can be found the same way.

**What follows:** the name is good enough to rank a suggestion. Where two types meet, the names of both should be kept, or a literal in last place hides the home, and of two homes the last wins without a question. Where there is no name, the search asks.

## 5. What must stay possible

- The choice stands in the program, and only the editor searches.
- Type arguments are found first, from the whole chain `sort(…)([3, 1, 2])`, so the search always knows the full type.
- `(IntOrd)` belongs to implicits and `@<Int>` to type arguments. Neither inserts the other.
- Calls are compared with their type arguments written in, so one that the editor filled in equals one written by hand.
- A signature's parameter has room for a mark that says the argument is to be searched for.
