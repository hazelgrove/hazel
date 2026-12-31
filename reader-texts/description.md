🤖 One can now hide a type behind the signature of a module, and write functors whose results have types of their own.

```hazel
module Counter : { type T; let start : T; let next : T -> T; let read : T -> Int } =
  { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in
Counter.read(Counter.next(Counter.start))
```

It gives `1`. With `Counter.start + 1` as the last line, `Counter.start` is marked: "Expecting type Int but got inconsistent type Counter.T".

**What one can do**

- Declare a type in a signature as transparent (`type T = Int`), abstract (`type T`) or unknown (`type T = ?`).
- Write `M.T` for the type of any variable that holds a module, also of a parameter. After `module N = M`, the types `N.T` and `M.T` are one. A signature ascription, `module N : S = M`, makes a new abstract type.
- Write functors, also with several parameters: `module Table@<k, v>(K : Key(k))(V : Sum(v)) = …`.
- Use a functor application in a type: `Table@<String, Int>(Name)(Price).T`. Functors are applicative, so this is the same type wherever it is written.
- Use the constructors of a module from outside, `Shape.Circle(1)`, also in patterns.
- Take a type out of a type with two dots: `Person..age`.

A hole adds no error: with `module B : ? = A`, `A.read(B.start)` is accepted.

**What changes for old programs**

- `Person.age` in a type is now an error, and the message says to write `Person..age`.
- A module is no longer a labeled tuple. `(m : (x=Int))` is an error for a module `m`.
- `let a = (a=1) in a` gives `(a=1)`. It gave `1`.
- `==` on an abstract type is an error.

**What it does not do**

- `p.left.T` cannot be written for a module `p.left` in a tuple, though a message can show it. `p.left.read(p.left.start)` is fine. One writes `let l = p.left in` first, and `l.T`. An entry without a label has no path.
- A functor cannot say in its result type `O.T` for a type `T` of its parameter `O`, unless the result has `O` as a member. One passes the type as a parameter instead. Dependent functor types are #3838.
- `f(A)` does not hide the types of `A` by itself. One writes `f(A : S)`. The short form `f(A : _)` is #3837.
- The types of one module cannot name later ones (#1128, built in #3728).
- There is no `include` (#2260), no `open` (#2261) and there are no private types (#2259).
- A call without an argument cannot stand in a type: `make().T` (#3841). One names the result first.
- A `?` can uncover a hidden type while the program runs: `(Counter.start : ?) : Int` gives `0` (#3921). So can `==` on a type variable (#3785).
- Two different definitions that grow at each step are compared for 1,000 steps. Then an error says that they may be equal. Nothing is planned, as deciding this in general is at least as hard as the equality of deterministic pushdown automata. The same error comes where two type functions of five or more parameters call themselves in several other orders of these.
- Types that are nested more than about 220 deep overflow the stack, on dev at about 260. So does a chain of 400 type definitions in one signature with a parameter, which dev accepts.

**How it is tested.** Random programs are judged by a second program that has to mean the same. The laws say that a hole adds no error, that equal types can stand for each other, that an abstract type is equal to no other, and that a client cannot tell what a hidden type is. All of them hold in the quick and in the slow tests.

**What it costs.** Counted in executed blocks of code, statics does 18% more work than on dev for a new program of 500 lines, and 5% more after an edit. A small program with a module takes 2.2 times as much. Evaluating the example programs takes 13% fewer steps.

The rules are in `docs/modules.md`.

**Example programs:** the slides Modules, Module Signatures, Hidden Types and Calls in Type Paths.

Builds on Alexander Bandukwala's Modules II (#2493, #2794), whose branches are unchanged. Takes in #3451, #3714, #3716, #3717 and the printer's list (#3805).

Fixes #3695, fixes #3546, fixes #3557, fixes #3558, fixes #3601, fixes #2049, fixes #2243, fixes #2257, fixes #2258.

🤖 Generated with [Claude Code](https://claude.com/claude-code)
