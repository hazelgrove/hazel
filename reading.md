# Reading of #3705 (head 0db98d02c7, against origin/dev 7b96b20cb7)

Three faults of the four grounds:

1. A functor that takes its parameters one after the other is refused when it includes the first one (B, D).
2. A module in a labeled tuple is another module each time it is named (D, B). The code does what the page of rules says, so the fault is the page's.
3. Checking takes twice as long for each module inside a module (C by the letter). It is felt from about 20 levels on, so no ordinary program meets it.

I found no wrong program that is accepted (A), and no crash that dev does not have.

## Faults of the four grounds

### 1. (B, and D) A functor that takes its parameters one after the other is refused when it includes the first one

Smallest program (real command line, `analyze`, on this head):

```
type S = { type T; let x : T } in
let mk = fun (m : S) -> fun (n : Int) -> { module X = m; let y = m.x } in 1
```

What comes out: one error at the inner function, "Type m.T is hidden and m goes out of scope here. Share the type through a type parameter, as in poly a -> …".

What should: no error. The type of `y` is `X.T` of the module that comes out, as it is in each of these, which are all accepted:

```
let mk = fun (m : S) -> { module X = m; let y = m.x } in 1                    one parameter
let mk = fun (n : Int) -> fun (m : S) -> { module X = m; let y = m.x } in 1   the other order
let mk = fun (m : S, n : Int) -> { module X = m; let y = m.x } in 1           a pair
let mk : S -> Int -> { module X : S; let y : X.T } = fun m -> fun n -> { module X = m; let y = m.x } in 1
```

The last one writes down the type that the refused program should have been given.

As somebody would write it in a library (refused in the same way, at `module Table`; accepted with `Table(K : Ord, V : Mon)`):

```
type Ord = { type T; let lt : (T, T) -> Bool } in
type Mon = { type T; let zero : T; let plus : (T, T) -> T } in
module Table(K : Ord)(V : Mon) = {
  module Key = K; module Val = V;
  type M = [(K.T, V.T)];
  let empty : M = [];
  let add : (K.T, V.T, M) -> M = fun (k, v, m) -> (k, v) :: m
} in
1
```

Why (which rule): §6, two ends. What a type asks of a name that ends "is asked of the result … or else of the first member `K` that is `n` and shows it", and "of the signatures around the type, the nearest that has a member for it decides". The signature around the type of `y` has the member `X`, which is `m`; and by the rule for paths a function hands on what is known of its result. The page does not say outright that a member below an arrow counts; one sentence there would settle it. Nothing goes wrong with it when the program runs: `X` is `m` at every call.

It is also a break of the laws: the order of two parameters that have nothing to do with each other, and pairing them or not, changes what is accepted.

The place: `src/language/statics/Path.re`, `naming`. `places` (through `Known.places`) finds members only below `Members`, not below `Result`, and `in_type` hands the place on only into the items of a signature, parentheses and projectors; every other form gets `None`. So below the arrow no member has a place and the type is `lost`. (Read from the code; I changed nothing to test it.)

Also refused, I believe for the same cause:
- `typfun` in place of the second `fun`: `fun (m : S) -> typfun a -> { module X = m; let y = m.x }`.
- A functor in a module that a functor gives: `module Outer(M : S) = { module Inner(N : S) = { module M = M; module N = N; let y : M.T = M.x } }`.
- A `let` between the two: `fun (m : S) -> let g = fun (n : Int) -> { … } in g`.
- A tuple around the module: `fun (m : S) -> ({ module X = m; let y = m.x }, 1)`, also with a label. Outside of a function the same tuple is accepted.
- A list around it, and an `if` under the second `fun`.
- A module hidden inside the function: `fun (k : Int) -> module L : S = { type T = Int; let x = k } in fun (n : Int) -> { module X = L; let y = L.x }`. Here the message says "Return it in a module together with L", which is what the program does.

What I ran: all of these on this head, with my batch runner; the first program, the pair and `Table` with the real command line too.

A way around for the user: write the result's signature (`module Table(K : Ord)(V : Mon) : { … } = …`), or take the parameters as a pair.

### 2. (D, and B) A module in a labeled tuple is another module each time it is named

The code does here what the page of rules says. So this is a fault of the page, if you agree that it is one.

Smallest program:

```
type S = { type T; let x : T; let f : T -> Int } in
let g = fun (p : (a=S, b=S)) -> p.a.f(p.a.x) in 1
```

What comes out: "Expecting type it~9c2.T but got inconsistent type it~972.T", at `p.a.x`. The two names are of nothing in the program, and nothing tells the user what to do.

What should: no error. `p.a` is the same module both times, as `p` cannot change. It runs and gives the right value.

The law that breaks: naming a thing with `let`, or putting the definition in its place, changes what is accepted. These three are accepted:

```
let g = fun (p : (a=S, b=S)) -> let m = p.a in m.f(m.x) in 1                    the same, named
let g = fun (a=m : S, b=n : S) -> m.f(m.x) in 1                                 taken apart by the pattern
let g = fun (p : { module A : S; module B : S }) -> p.A.f(p.A.x) in 1           a module in place of the tuple
```

As somebody would write it, a record with a module in it (each refused in the same way; `A : S` is a module that hides its type):

```
let g(k : (m=S, n=Int)) = k.m.f(k.m.x) + k.n in g(m=A, n=0)                     an argument
type Env = (m=S, n=Int) in let e : Env = (m=A, n=0) in e.m.f(e.m.x)             a record with its type written
let l : [(m=S, n=Int)] = [(m=A, n=0)] in case l | [] => 0 | e :: _ => e.m.f(e.m.x) end
let g = fun (n : Int) -> (m=(A : S), n=n) in let e = g(0) in e.m.f(e.m.x)       what a function gives
let p = (a=(A : S), b=B) in p.a.f(p.a.x)
```

Accepted are `let p = (a=A, b=B) in p.a.f(p.a.x)`, and the last program with `let q = (A : S)` before it and `a=q`: so there too a name changes what is accepted.

Why (which rule): §5 gives a member of a module a path, `(Σ@P).m : σ[P/ζ]/(P.m)`, and nothing to an entry of a tuple at `P`. So an entry whose type is a signature that was written has no path, and by "A thing without a path" (§6) each `p.a` is a `let z = p.a in z` of its own. But the reason that §5 gives for "What counts is what is known of a thing" is "else naming a path with `let` would change what is accepted", and here it does. The page would be right with a rule for entries beside the one for members, or if a name that is bound gave its entries names, as a pattern does. I have not worked out either.

The place: `src/language/statics/Statics.re`, the case of `Dot` on a module, under the comment "RULE (the page, §6). `e.x` for an e without a path is `let z = e in z.x`": each `p.a` before a dot comes there without a path, and gets a new `it`. The path would have to come from `Path.member` on what is known of `p`, which knows nothing of an entry whose type is written. (By reading; I did not try a change.)

What I ran: all these programs on this head. On dev no signature can hide a type, so there is nothing to compare.

### 3. (C, by the letter; not of ordinary shape) Checking takes twice as long for each module inside a module

Smallest program: a block in a block, 25 deep. No signature and no type is needed, so dev reads it too.

```
{ let a = { let a = { let a = … 1 … } } }
```

What comes out (real command line, `analyze`, the same stack for both, seconds in all, about 0.8 of them for the start):

| levels | 17 | 19 | 20 | 21 | 25 | 40 |
|---|---|---|---|---|---|---|
| this head | 1.0–1.5 | 2.6–2.9 | 2.4–3.2 | 7.8 | stopped after 25 | stopped after 25 |
| dev | 0.8–0.9 | 0.8 | 0.8 | 0.8 | 0.9 | 0.9 |

The row puts together four spellings that behave alike: the block alone, `let m = { … }`, `module M = { module A = … }`, and the last one with `M.A.A….x` at the end. What should come out: no error, in about dev's time.

How ordinary it is: up to 14 levels I saw no difference that counts, and 60 definitions in the innermost block cost nothing more (1 to 9 levels: 1.0 to 1.2 s on both). Functions, tuples, types with `module A : { … }` in them, and a chain of names (`module M2 = { module A = M1 }`, 30 long) are not slow. So no course or library program meets it; I report it because dev has no such hang and reads the program.

The same is reached with fewer levels when each module holds the one before twice, `module M2 = { module A = M1; module B = M1 }`: 14 levels 2.4 s, 16 levels 7.0 s, 18 levels stopped after 12 s; dev 1.2 to 1.3 s each time.

The place: `src/language/term/TypWalk.re`, `free_vars_by`, `free`. The parts of a `Path(Hidden({typ, known}))` are its type and every path in `known`, which are all modules below it, and each of those has all the ones below it again. `free` keeps its result for `Closed`, `Call` and others, and not for `Hidden`. I tried it in a copy outside the repository: with `Hidden` added to the case that keeps its result (`Path(Call(_) | Hidden(_))`), 20, 25 and 40 levels take 1.0 to 1.5 s. The program with the module held twice stays slow with that change (5.5 s at 16), so it has another cause as well, which I did not look for. I ran no tests on that change.

## For issues, one line each

- Computed arguments, and members of tuple entries, are shown in messages as `it~e21.T`, a name that the user never wrote.
- The error of an `if`/`case` whose branches do not fit together is in one case printed only as "(static error)" by the command line.
- A type in a parameterised module is shown in one place as `(abs a -> ([a], [a]))(a)` instead of `Q(a)` (seen through my runner, not in the editor).
- `{ module A = M1; module B = M1 }` on top of itself 16 times takes 7 s, and has a second cause beside the one of fault 3.
- RULES.md does not say whether a signature "around the type" counts through an arrow (fault 1).

## What I did

I read the change against dev 7b96b20cb7 in the order you gave, and tried what I suspected with the command line of this head and of dev. For batches I used a copy of the head outside the repository, with a command that checks, runs, steps, prints and types many programs. In the repository I changed nothing but this file.

- **About 350 small programs** on signatures, hiding, functors, second names, recursion, parameters, branches, lists and holes: checked and run. Those of the first five groups were also stepped up to 60 steps: the results are those of evaluation.
- **2,435 variants of them** (a type or module named, an alias taken away, a definition put in its place, lets regrouped, a part made a hole). Four refusals looked wrong at first, and all four follow from the page. Not among the variants was a module in a labeled tuple, so fault 2 came out only later, by hand.
- **Printing and reading back**: whole programs, and the type shown for each part. The programs read back with the same number of errors. Types that did not read back name a module that has ended, or were put in badly by my runner.
- **About 1,600 damaged programs** (a token deleted, or the end cut off): no crash. One hangs, on dev too, and without any module.
- **The editor**: I typed 134 programs token by token. After each token I asked for the completion, and rendered the context, and the problem line and the explanation of the caret's term and of each error; for all 352 finished programs I rendered them for every term. Nothing raised an exception. After `in`, `;`, `=`, `(` and the like, I looked by hand through the kinds of errors for the first 64: each is about something that is really missing there. I did not judge whether each completion offered is a good one.
- **Sizes**: chains of `let`, modules, aliases and types overflow in the same range on both (100 to 200 long, with the stack I gave them), and nested `if`s are fine.

What I did not try: the page in a browser (mouse, jump by a click, highlighting), the exercises, the agent's tools, the performance tests and the test suite.

## Not read

- The tests (53,000 lines), but for places I looked up.
- `src/web/app/explainthis/data/*`, `src/web/www/style/sidebar.css`, and the small changes (under 20 lines each) in `src/web/view/ShortcutConfiguration`, `editors/code/ContextMenu`, `src/util/Calc.re`, `src/CLI/Diagnostic.re`.
- `src/language/dynamics/Unboxing.re`; most of the `.rei` files, whose `.re` I read.
- `src/web/exercises/SyntaxTest.re`: the first 260 lines of its diff only.
- In part, quickly: `src/haz3lcore/FastParse.re`, `CanonicalCompletion`, `ProbePerform`, `ProbeTargets`, `AutoProbePerform`, `MultiProbe`; `TypHash.re` (the change, not the rest).
- `CompositionCore/*`, `projectors/*`, `TableCore`, `ExplainThis.re`, `proof/*`, `SyntaxTest` and `docs/parameterized-types.md` I read as a diff, and tried nothing in them.
