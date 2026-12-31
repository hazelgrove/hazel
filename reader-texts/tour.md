# Modules: signatures, abstract types and functors

One can now hide a type behind the signature of a module, and write functors whose results have types of their own.

Look at the last line. `Bill.total` gives `7` for the tea. The list `[("tea", 9)]` is marked, because outside of `Table` nobody knows that a table is a list.

```hazel live compare
type Key(k) = { let same : (k, k) -> Bool } in
type Sum(v) = { let zero : v; let plus : (v, v) -> v } in
module Table@<k, v>(K : Key(k))(V : Sum(v)) : {
  type T;
  let empty : T;
  let add : (T, k, v) -> T;
  let total : (T, k) -> v
} = {
  type T = [(k, v)];
  let empty = [];
  let add(t, key, value) = (key, value) :: t;
  let total(t, key) =
    case t
    | [] => V.zero
    | (k1, v1) :: rest =>
      if K.same(k1, key) then V.plus(v1, total(rest, key)) else total(rest, key)
    end
} in
module Name = { let same(a : String, b : String) = a == b } in
module Price = { let zero = 0; let plus(a : Int, b : Int) = a + b } in
module Bill = Table@<String, Int>(Name)(Price) in
let bill = Bill.add(Bill.add(Bill.empty, "tea", 3), "tea", 4) in
(Bill.total(bill, "tea"), Bill.total([("tea", 9)], "tea"))
```

On dev a signature cannot declare an abstract type, and a module takes one group of parameters. This program has 18 errors there.

## What one notices.

**An alias keeps the type, and a signature ascription makes a new one.** `B` is `A`, so `B.read` takes `A.start`. `C` is `A` ascribed once more, so the last `A.start` is marked.

```hazel live compare
type Counter = { type T; let start : T; let read : T -> Int } in
module A : Counter = { type T = Int; let start = 0; let read(n) = n } in
module B = A in
module C : Counter = A in
(B.read(A.start), C.read(A.start))
```

**A functor application can stand in a type.** The list `s` is sorted by `Up`. The last `s` is marked, because a list sorted by `Up` is not one sorted by `Down`. Functors are applicative, so `Sorted@<Int>(Up).T` is one type wherever it is written.

```hazel live compare
type Order(k) = { let less : (k, k) -> Bool } in
module Sorted@<k>(O : Order(k)) : {
  type T; let empty : T; let add : (T, k) -> T; let first : T -> [k]
} = {
  type T = [k];
  let empty = [];
  let add(t, x) =
    case t
    | [] => [x]
    | y :: rest => if O.less(y, x) then y :: add(rest, x) else x :: t
    end;
  let first(t) = case t | [] => [] | x :: _ => [x] end
} in
module Up = { let less(a : Int, b : Int) = a < b } in
module Down = { let less(a : Int, b : Int) = b < a } in
let s : Sorted@<Int>(Up).T =
  Sorted@<Int>(Up).add(Sorted@<Int>(Up).empty, 5) in
(Sorted@<Int>(Up).first(s), Sorted@<Int>(Down).first(s))
```

**Nothing is hidden unless one writes it.** The second `A` is marked, because `get` sees less than `A` shows. The message says to write what the first call does.

```hazel live compare
type Named = { type T; let x : T; let read : T -> Int } in
let get = fun (m : Named) -> m.read(m.x) in
module A = { type T = Int; let x = 1; let read(n : Int) = n } in
(get(A : Named), get(A))
```

**A hole adds no error.** `B` has the annotation `?`, and `A.read` still takes `B.start`.

```hazel live compare
type Counter = { type T; let start : T; let read : T -> Int } in
module A : Counter = { type T = Int; let start = 0; let read(n) = n } in
module B : ? = A in
A.read(B.start)
```

**Worse than on dev: some old programs need a change.** One dot goes into a module, two dots into a type. So `Person.age` is marked, and the message says what to write.

```hazel live compare
type Person = (name=String, age=Int) in
let years : Person..age = 41 in
let older : Person.age = 42 in
(years, older)
```

- A module is no longer a labeled tuple. `let m = { let x = 1 } in (m : (x=Int))` is an error.
- A name in a `let` is the whole value. `let a = (a=1) in a` gives `(a=1)`, on dev `1`.

**A module inside a tuple keeps its types, if its entry has a label.** `p.right` is one module, so `p.right.read` takes `p.right.start`. It does not take `p.left.start`, which is marked. An entry without a label has no path, so there one writes `let (l, r) = p in` first. The type `p.left.T` cannot be written yet: one writes `let l = p.left in`, and `l.T`.

```hazel live compare
type Counter = { type T; let start : T; let read : T -> Int } in
let both = fun (p : (left=Counter, right=Counter)) ->
  (p.right.read(p.right.start), p.right.read(p.left.start)) in
module A : Counter = { type T = Int; let start = 7; let read(n) = n } in
both((left=A, right=A))
```

## The change, at a high level.

On dev a module is a labeled tuple. Here it is a value of its own kind, and its signature is its type. Five rules:

1. **The checker knows which module a name stands for.** This is a singleton type: `B` has the signature of `A`, and is known to be `A`. What is known of a module is one object, however many names it has.
2. **Two abstract types are equal if their paths are.** A path is a name followed by members, labels of tuples and functor applications. An alias counts as its module.
3. **A type is read at its head only.** To compare two types, the checker finds the outermost constructor of each, and then asks the same of the parts. A question that comes back counts as answered. If a definition grows at each step, the checker stops after 1,000 heads. It also stops where two definitions call themselves in too many orders of five or more parameters. The error then says that the types may be equal.
4. **A hole never adds an error.** A type whose path has a hole is `?`.
5. **A scope that ends takes the name and not the module.** The type is then shown by another name of the module. If there is none, the module goes on without a name. A function whose result type needs its parameter is an error.

## The properties and the tests.

**How we know.** The judge is mostly a second program that has to mean the same: the same types written in another way, or the same client with another hidden type. For running programs it is a small model that looks names up in a list. A mistake that both programs share is not seen, nor is a form that is never drawn.

- **A hole adds no error.** One to three parts of a program without errors become `?`.
- **Equal types can stand for each other.** They do so in annotations, arguments, definitions, lists and cases, and inside every other type.
- **An abstract type is equal to no other type.** This holds however the two are written.
- **A client without `?`, and without `==` on a type variable, cannot tell what a hidden type is.**
- **A program has the same type wherever its scopes end.** The two types are compared as they read at the end of a module.
- **A module has the members that the model says, at each step of its evaluation.**

| Property | Drawn | Compared | Excused | Thrown away |
|---|--:|--:|--:|--:|
| A hole adds no error | 600 | 457 | 0 | 143 |
| Equal types can stand for each other | 1,100 | 1,100 | 0 | 0 |
| An abstract type is equal to no other | 400 | 400 | 0 | 0 |
| A client cannot tell the hidden type | 72 | 72 | 0 | 0 |
| One type wherever scopes end | 300 | 300 | 0 | 0 |
| Members as the model says | 100 | 100 | 0 | 0 |

The hole law throws a program away if it has an error without the holes.

**What was found last.** The last two failing cases of these properties, and what the whole suite found after them, are repaired. Each is a test now.

- `module B = (M : {})` named types by the members of `M`, though its own type has none. A wrong program was accepted that way.
- At the end of a module, a type that belongs to an inner module was not named by its member if it stood in a tuple.
- A module that names a type by a misspelled name could overflow the stack, where dev shows two errors.
- A color or a playing card in the result of a program could raise an exception when the result was drawn.
- The work of naming the types in a result doubled with each level of nesting. It took 341,633 steps at 12 levels and takes 656.

**What stays open.** After a `let` in a tuple, a type can still be shown with the name of a module that has ended, as `M~.T`. No verdict changes.

**Planted mistakes.** Each was put into the code alone. The laws ran at their slow counts, those of equality and of names on a quarter of their cases.

| Mistake | Noticed by | Not noticed by |
|---|---|---|
| A signature ascription makes no new type | an abstract type is equal to no other | |
| The argument of a functor is not compared | an abstract type is equal to no other | |
| `if c then A else B` counts as `A` | single written programs | every property |
| A signature with one member more counts as equal | equal types stand for each other | |
| Signatures of which one has a hole do not fit | a hole adds no error | |
| A function's result may name its parameter | equal types stand for each other | |
| A member does not wait for a hole after it | a law on filling holes in running modules | |

The quick tests notice all seven. Two more mistakes changed no program that we tried, and no test noticed them.

**Not tested:** the laws of equality draw no holes, and no functor applied to a module that is written out. The programs of this page ran on the command line, not in a browser.

An AI reader that wrote none of the code read all of `src` and the laws above. The eight faults that it found first are repaired. The repairs of the last night are not part of that reading. Another AI read those that it did not write itself.

## Please decide or check.

- **A hidden type behind a `?`** (#3921). With the first `A` above, `A.read((5 : ?))` gives `5`. We recommend to leave it: statics hides the type, the evaluator does not.
- **The cost.** Statics of a new program with 500 lines takes 18% more work than on dev, and 5% more after an edit. A small program with a module takes 2.2 times as much. Evaluation takes 13% fewer steps. We recommend to accept it. The counts are in the first folded section.

## The code

Everything below is folded, and nothing in it asks to be read.

### The counts <!-- collapsed -->

| What is counted | dev | here |
|---|--:|--:|
| Statics of 500 `let` lines, from nothing | 1.92 M | 2.27 M |
| The same after an edit | 10.5 M | 11.0 M |
| Statics of a small program with a module, a `typfun` and a sum | 0.16 M | 0.36 M |
| Statics of `On`, typed into an empty editor | 0.15 M | 1.23 M |
| Statics of 32 entries of one tuple type that all name each other | 11.7 M | 42.3 M |
| Statics of 256 modules with one name | 24.5 M | 16.3 M |
| Evaluation of the example programs, in steps | 3.51 M | 3.07 M |

The first six rows count basic blocks of the compiled code. They are no times. Of eight families of growing programs, counted on both sides, none grows clearly faster than on dev. For modules inside modules the work of statics grows with the square of the depth.

### The rules for types and modules <!-- collapsed -->

`Compare` decides equality at heads, `Definition` finds heads, `Question` numbers what was asked, `Known` holds what is known of a module, and `Sig`, `Part` and `Typ` hold signatures and paths. 58 files.

<!-- changetour:exclude file="src/language/term/Any.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/ClosedSig.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/ClosedSig.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Cls.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Cls.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Compare.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Compare.rei" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Definition.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Definition.rei" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Environment.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Environment.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Equality.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Equality.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Exp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Exp.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Grammar.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Grammar.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Hyp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/IdTagged.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/IdTagged.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Known.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Known.rei" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/MPat.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/MPat.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Mod.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Mod.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Naming.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Naming.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Part.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Part.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Pat.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Pat.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Printed.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Question.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Question.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Rul.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Rul.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Secondary.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Secondary.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Sig.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Sig.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/SugaredLet.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/SugaredLet.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TPat.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TPat.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TermBase.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TermBase.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TupleEntry.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TyVar.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TyVar.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Typ.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/Typ.rei" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TypDeferral.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TypHash.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TypWalk.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/TypWalk.rei" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/WrittenNames.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/term/WrittenNames.rei" reason="read in full by the reader; nothing to decide in it" -->

### Statics <!-- collapsed -->

`Path` gives each expression its path, joins branches and ends scopes, and `ModuleHelpers` checks a module against its signature. 44 files.

<!-- changetour:exclude file="src/language/statics/CoCtx.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ConstructorMap.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ConstructorMap.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ConstructorStaticsHelpers.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ConstructorStaticsHelpers.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Coverage.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Coverage.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/CoverageTyp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Ctx.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Ctx.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/CustomStatics.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/FloatLitBits.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/FunctionSugar.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/FunctionSugar.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ImplicitQuantification.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ImplicitQuantification.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Info.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Info.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Kinding.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Kinding.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/LabeledTupleHelpers.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/LabeledTupleHelpers.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/LabeledTupleStaticsHelpers.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Mark.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Mark.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/MatchedTyp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Message.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Message.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/MisfitAscription.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ModuleHelpers.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ModuleHelpers.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ModuleNames.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/ModuleNames.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Path.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Path.rei" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Statics.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/StaticsBase.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/StaticsBase.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/TypExpectation.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/TypExpectation.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/TypeDecl.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/TypeDecl.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Warning.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/statics/Warning.rei" reason="read in full by the reader; nothing to decide in it" -->

### Running modules <!-- collapsed -->

A module steps item by item, and `Ascriptions` casts it to a signature and waits where a hole could still decide. 21 files.

<!-- changetour:exclude file="src/language/builtins/Builtins.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/builtins/Builtins.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/builtins/BuiltinsTupleOperations.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/builtins/BuiltinsUtil.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/DHExp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/DHExp.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/EvalInfo.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/Evaluator.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/IncrEval.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/Substitution.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/Substitution.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/ValueChecker.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/evaluation/StreamCollector.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/stepper/EvalCtx.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/stepper/EvalCtx.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/stepper/EvaluatorStep.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/transition/Ascriptions.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/transition/Ascriptions.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/transition/PatternMatch.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/transition/Transition.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/dynamics/transition/Transition.rei" reason="read in full by the reader; nothing to decide in it" -->

### Proofs and derivations <!-- collapsed -->

Paths and module values are read in proofs as in programs. 9 files.

<!-- changetour:exclude file="src/language/derivation/DrvTerm.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/derivation/DrvTerm.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/derivation/DrvTermBase.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/proof/MatchExp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/proof/ProofCtx.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/proof/ProofHacks.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/proof/ProofRule.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/proof/SemanticCtx.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/derivation/DrvCursorInspector.re" reason="read in full by the reader; nothing to decide in it" -->

### Reading, printing and editing <!-- collapsed -->

The parsers read `..`, signatures and paths, and the printer gives each type a name that reads back as that type. 66 files.

<!-- changetour:exclude file="src/haz3lcore/AutoProbePerform.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/CompositionGo.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/CompositionView.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/CompositionView.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/GeneralTreeUtils.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/GeneralTreeUtils.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/HighLevelNodeMap.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/prompt_factory/CompositionPrompt.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/CompositionCore/prompt_factory/HazelSyntaxNotes.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/FastParse.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/FastParse.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/ProbePerform.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/ProbeTargets.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/ProbeTargets.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/TyDi/ErrorPrint.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/TyDi/ErrorPrint.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/TyDi/TyDi.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/TyDi/TyDiCtx.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/TyDi/TyDiForms.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/derived/BuiltinsPrinter.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/derived/CachedStatics.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/derived/CanonicalCompletion.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/derived/ErrorSites.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/derived/Indentation.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/derived/MultiProbe.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/derived/MultiProbe.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/lang/Form.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/lang/MakeTerm.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/lang/MakeTerm.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/lang/Precedence.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/lang/Precedence.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/Abbreviate.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/ExpToSegment.re" reason="read in full by the reader before the last repairs; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/ExpToSegment.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/PadIds.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/PrettySegment.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/SpaceNormalize.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/TypToSegment.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/TypToSegment.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/pretty/TypeReadings.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/ProbeText.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/ProbeText.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/ProjectorInfo.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/ProjectorInfo.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/implementations/ProbeProj.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/implementations/TableCore.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/implementations/TableRenderer.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/projectors/implementations/TableTransforms.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/tiles/Segment.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/tiles/Segment.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/tiles/Tile.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/zipper/Reassociate.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/zipper/Zipper.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/zipper/action/Indicated.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/zipper/action/Introduce.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/zipper/action/Select.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/haz3lcore/zipper/action/Triggers.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/grammar/FormId.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/grammar/FormId.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/language/grammar/Token.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/menhirParser/AST.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/menhirParser/AST.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/menhirParser/Conversion.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/menhirParser/Lexer.mll" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/menhirParser/Parser.mly" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/util/Calc.re" reason="read in full by the reader; nothing to decide in it" -->

### The page and the command line <!-- collapsed -->

The cursor inspector, the sidebars, the explanations and `hazel analyze` show paths and signatures. 48 files.

<!-- changetour:exclude file="src/CLI/Cli.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/CLI/Diagnostic.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/CLI/Print.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/CLI/Print.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/CLI/Run.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/CLI/Run.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/docslides/Slides.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/code/CodeViewable.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/code/CodeWithStatics.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/code/CodeWithStatics.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/code/ContextMenu.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/decoration/Arms.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/decoration/VarHighlight.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/result/EvalResult.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/stepper/InductionStep.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/stepper/MissingStep.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/editors/stepper/StepperBase.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/ExplainThis.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/ExplainThisForm.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/ExplainThisForm.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/DotExp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/DotExp.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/DotTyp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/DotTyp.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/LabelTerm.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/LabelTerm.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/ModTypeDecl.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/ModuleKeywordExp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/ModulePathTyp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/ModulePathTyp.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/SigLetDecl.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/SigModuleDecl.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/SigTyp.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/SigTypeAbstractDecl.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/SigTypeAbstractDecl.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/explainthis/data/SigTypeDecl.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/inspector/CursorInspector.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/inspector/CursorInspector.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/probesystem/ProbeSidebar.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/sidebar/DebugSidebar.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/sidebar/ProblemSidebar.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/app/sidebar/ProblemSidebar.rei" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/debug/DebugConsole.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/exercises/SyntaxTest.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/util/ShortcutConfiguration.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/view/ContextInspector.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/view/Redefinitions.re" reason="read in full by the reader; nothing to decide in it" -->
<!-- changetour:exclude file="src/web/www/style/sidebar.css" reason="read in full by the reader; nothing to decide in it" -->

### Documentation, examples and scripts <!-- collapsed -->

`docs/modules.md` has the rules, the slides have the examples, and one script put the second dot into Hazel's own examples. 11 files.

<!-- changetour:exclude file="docs/deriver.md" reason="nothing to decide in it" -->
<!-- changetour:exclude file="docs/modules.md" reason="nothing to decide in it" -->
<!-- changetour:exclude file="docs/parameterized-types.md" reason="nothing to decide in it" -->
<!-- changetour:exclude file="hazel-programs/docs/reference/hidden-types.hz" reason="nothing to decide in it" -->
<!-- changetour:exclude file="hazel-programs/docs/reference/module-calls.hz" reason="nothing to decide in it" -->
<!-- changetour:exclude file="hazel-programs/docs/reference/module-signatures.hz" reason="nothing to decide in it" -->
<!-- changetour:exclude file="hazel-programs/docs/reference/modules.hz" reason="nothing to decide in it" -->
<!-- changetour:exclude file="hazel-programs/docs/reference/polymorphism.hz" reason="nothing to decide in it" -->
<!-- changetour:exclude file="hazel-programs/docs/reference/tuples.hz" reason="nothing to decide in it" -->
<!-- changetour:exclude file="scripts/migrate_type_projections.py" reason="nothing to decide in it" -->
<!-- changetour:exclude file="scripts/test_migrate_type_projections.py" reason="nothing to decide in it" -->

### Tests and growth checks <!-- collapsed -->

The laws above, the rows of single programs, and the families of the growth check. 181 files.

<!-- changetour:exclude file="bench/sameResults.re" reason="nothing to decide in it" -->
<!-- changetour:exclude file="bench/scaling/families.re" reason="nothing to decide in it" -->
<!-- changetour:exclude file="bench/scaling/scaling.re" reason="nothing to decide in it" -->
<!-- changetour:exclude file="test/EditingPrelude.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/ProgramEdits.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/ProgramEdits.rei" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/ProgramEntries.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Programs.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Programs.rei" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/QCheck_Util.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/QuickAndSlow.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/README.md" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/ReadBack.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Reading.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Abbreviate.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_AgentTools.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Arms.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Autoprobe.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Builtins_Float.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Calc.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_CanonicalCompletion.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_CodeColors.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ContextInspector.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Coverage.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_CoverageLaws.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_CtxIndex.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_CursorInspector.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_DeepTypes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Derivation.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_DerivationCase.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_DynamicTypInfer.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_EditSequence.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Editing.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Elaboration.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Equality.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ErrorPrint.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_EvalResult.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ExhaustiveLanguage.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Exp.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ExpToSegment.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ExplainThis.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_FastParse.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Form.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_FormId.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_FormatReading.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Grammar.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_HazelDOM.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ImplicitQuantificationDisplay.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ImplicitQuantificationLaws.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ImpliedHole.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Introduce.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_LabelMarks.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_LongSegments.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_MakeTerm.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_MapTerm.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Menhir.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_MenhirFuzz.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Mod.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ModuleDisplay.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ModulePrinting.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_MultiProbe.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_NestedTypes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Parentheses.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ParserAgreement.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ParserPieces.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Part.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_PrettyPrint.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_PrintReadsBack.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Printed.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ProblemCollection.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Programs.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ProofCtx.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ReadBack.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_RoundtripFuzz.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ShardCrashRepro.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_ShownReadsBack.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Sig.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_SlideErrors.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Substitution.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_SyntaxTest.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TableCore.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TableTransforms.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TextRoundtrip.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Token.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TyDi.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TyVar.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_Typ.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TypForms.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TypHash.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TypToSegment.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TypWalk.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TypeProj.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TypingJudge.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_TypingOrder.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_UnusedWarnings.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/Test_VarHighlight.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/TyVar_Util.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/UnfinishedPrints.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/cli/test_modules_diagnostics.py" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/cli/test_type_depth.py" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/dune" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Final.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/FinalOps.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/FinalPattern.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Ascriptions.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_DHExp.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_BuiltinsTupleOperations.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Casts.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Fixpoint.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_ImplicitQuantification.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_IncrTypes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Incremental.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Labeled_Tuple.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_ListTypes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Livelit.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_ModuleLaws.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Modules.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Prelude.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Probes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_ProgramEntries.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_Properties.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Evaluator_TypAp.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_LabelSoundness.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_PerfBudgets.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_StepSubstitution.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_Stepper.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_StepperBase.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_TheoremExercise.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_TypeSafety.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/evaluator/Test_TypesInTerms.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/goldens/corpus-layout.txt" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/haz3ltest.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/run_node.sh" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/RecursiveTypeEquality.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Ctx.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_HiddenTypesDesign.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Info.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Mark.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_ModuleCallsDesign.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_ModuleDesign.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_ModuleEquality.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_ModuleHoles.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_ModuleNameLaws.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_AliasConstructors.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_AlphaRenaming.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_DeferredTypAp.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_ElabTypes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_EntrySpellings.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_FamilyMeet.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Fixpoint.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_FunctionSugar.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_ImplicitQuantification.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Kinds.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Let.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Marks.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_MemoKey.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_ModuleNames.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Modules.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Naming.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_ParameterizedTypes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Polymorphism.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Prelude.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Proof.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Properties.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_RecursiveLabels.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Settling.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Sums.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Tuples.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_TypReference.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_TypeBinders.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_TypeEquality.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_TypeFunctions.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_TypeLoops.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_TypeNames.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_TypeSites.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Types.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/Test_Statics_Void.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/statics/TypeScopes.re" reason="tests; the laws are stated above" -->
<!-- changetour:exclude file="test/test_run_node.js" reason="tests; the laws are stated above" -->
