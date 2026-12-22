# Implicit type application

A design for #1271, with a prototype on this branch. It builds on #2955
(implicit quantification), which builds on #2254 (parameterized types).

**In short.** A call to a `poly` function that writes no `@<…>` gets its type
arguments from that call's own arguments. What the call does not determine is
`?`. The search never leaves the call, so an edit elsewhere cannot change an
instantiation except by changing the type of something the call mentions.

## 1. The problem

With #2955 a user can write a polymorphic function without knowing the word
`poly`. They cannot yet call it without knowing `@<…>`:

```
let id : a -> a = fun x -> x in
(id(1), id("s"))
```
```
let map : (a -> b, [a]) -> [b] = fun (f, xs) ->
  case xs | [] => [] | h :: t => f(h) :: map(f, t) end in
map(string_of_int, [1, 2, 3])
```
```
let pair : (a, a) -> [a] = fun (x, y) -> [x, y] in
pair(1, true)
```

Before this branch, every call here is an error: "Expecting type `? -> ?` but
got inconsistent type `poly a -> a -> a`". That includes the recursive call
inside `map`. The message names a quantifier the user never wrote. The first
two programs should just work, and the third should get an error about *its*
mistake.

## 2. What the user sees

**Calls work.** `id(1)` is an `Int` and `id("s")` a `String`. The `map` call is
a `[String]`, and the recursive call inside `map` needs nothing either: there
the type arguments are `map`'s own `a` and `b`. `1 |> id` and
`map(string_of_int, _)` work the same way.

**Mistakes land where they are.** In `map(fun x -> x ++ "!", [1, 2, 3])` the
list says `a` is `Int`, so the error is on the `x` inside the function.

**The choice is visible on request.** With the cursor on the callee, the
inspector says `: (a -> b, [a]) -> [b] with a = Int, b = String`. In results
and the stepper the inserted `@<Int, String>` follows #2955's "Implicit
quantifiers" setting: hidden when off, dimmed when on.

**Nothing blocks.**

| Program | Inspector at the callee | Result |
|---|---|---|
| `id(?)` | `a = ?` (not determined by this call) | `?` |
| `pair(1, true)` | error: "This call uses type variable `a` at inconsistent types: `Int`, `Bool`" | `[1, true]` |

A conflict is marked on the callee. Neither argument is blamed, since neither
is more wrong than the other. Only the variable in conflict becomes `?`; the
call's other variables keep what was found for them.

Written type arguments always win: `id@<Int>(1)` is left alone.

## 3. The rule

**Where.** An instantiation is inserted at the callee of a call, when the
callee's type is a `poly` with a function under it. Each leading `poly` gets one
`@<…>`. A `poly` that is merely mentioned is left alone, so `let f = id in …`
keeps `f` polymorphic.

The full design has one more place: a `poly` checked against a type that is
known and not itself a `poly`, like `id` in `map(id, [1])`. Never against `?`,
which asks for nothing.

**Gathering.** Hazel's statics already analyzes each argument against its
parameter type. Here it does so with the call's type variables read as `?`, and
then matches the argument's type against the parameter type. Matching `[Int]`
against `[a]` says "`a` is used at `Int`".

Function literals and empty holes have little type of their own, so they go
last, checked against what the other arguments found. That is what puts the
error on `x` above, and it tells the hole in `pair(?, 1)` to expect an `Int`.

**Solving.** A type variable's argument is the `meet` of its uses, the
operation Hazel already uses for the branches of a `case`. No uses, or uses that
do not meet, gives `?`. There are no unification variables that outlive the
call, and so no solver state.

**What is local, what is global.** Everything above is local to one call. Two
things cross its border: the types of the variables it mentions come in, and
its result type goes out. This is what keeps inference predictable:

- A later use never changes an earlier call, and no error moves to a definition
  because of how it was used.
- A hole says nothing. Filling it can settle a variable or expose a conflict in
  that call, and nowhere else directly.
- The inspector's answer can be checked by looking at the call alone.

The alternative is the whole-program engine of #2688, which also infers types
for unannotated definitions. Its review found the costs of being global: uses
leaking back into definitions, some conflicts staying silent, and a 150-deep
polymorphic chain going from 31 ms to 9.2 s. Its author has since proposed
extracting implicit instantiation as a small PR on #2955, which is this. The
rest of #2688 can come later as a separate layer (question 5). The two do not
compete: a call is solved the same way whether its variables' types were
written or inferred.

## 4. Elaboration and gradual typing

`id(1)` elaborates to exactly the term `id@<Int>(1)` elaborates to, which a test
checks. The evaluator, casts and stepper needed no change. The inserted nodes
have ids derived from the callee's, so they are stable between edits, as
#2955's are.

The danger is an unknown type silently becoming a wrong one. Two rules prevent
it:

- **A type argument only ever comes from a type that some argument has.** `?`
  contributes nothing and is never defaulted.
- **An inserted type argument claims no more than a written one.** Take
  `let u : ? = true in pair(1, u)`. Here `a` is `Int` because of the `1`, and `u`
  is cast to `Int` just as in `pair@<Int>(1, u)`. The result shows the failed
  cast: `[1, true:Int]`. In `pair(u, u)` nothing is known, so nothing is claimed.

A variable in conflict becomes `?` instead of the first type seen. Picking the
first would add a failed cast to an argument that may well be the right one.

## 5. Cost

Statics on this branch is one memoized pass over the whole program. The rule
adds no pass: **each argument is analyzed once**. This matters because calls
nest. Analyzing twice per call, once to learn and once to check, would be
exponential in nesting depth.

Statics time, with and without the written type arguments (median of 7 runs of
an unoptimized build on one laptop):

| Program | written | inferred |
|---|---|---|
| 200 × `id(1)` | 11 ms | 16 ms |
| 200 × `map(fun …, [1, 2])` | 31 ms | 33 ms |
| `id(id(…))`, 100 deep | 3 ms | 3 ms |
| function literals in arguments, 20 deep | 2 ms | 2 ms |

Locality is also what incremental statics needs. A call's instantiation depends
only on what its analysis already depends on: the context, the expected type and
the term. Per-definition statics therefore needs no new dependency tracking.
Incremental evaluation compares elaborated terms, so it sees a changed
instantiation; tests check that it agrees with fresh evaluation after edits.

## 6. Questions for the maintainer

**1. Two values can look identical but carry different type instantiations. When
should the display show that?** `None@<Int>` and `None@<Bool>` both display as
`None`. Usually this is harmless: `Some(1) == Some@<Int>(1)` is `true`. But when
both are passed through `?`, comparing them gets stuck, and the user sees a
stuck `None == None`.
*Recommendation:* hide by default and always tell in the inspector. Show the
instantiation, dimmed, whatever the setting, in one case: when hiding it makes
two different things displayed together look the same, such as the sides of a
stuck comparison. The inspector already does this for types: two variables with
the same name are told apart when shown together.
*It changes:* the result view and stepper (PR 5), not the typing. Showing always
would clutter every result. Never showing leaves the stuck case unexplained.

**2. Should the expected type help, and when?** `let x : Float = id(1)` is an
error today, because `1` alone is an `Int`; so is `pair(1, 1.5)`.
*Recommendation:* yes, in this order: arguments with a type of their own, then
the expected type, then literals (numbers join functions and holes here). Both
examples then work, and `id("s")` where a `Float` is expected still blames the
call and not the string.
*It changes:* which programs are accepted, and where some errors land. Letting
the expected type go first would move errors from calls into arguments.

**3. Is an undetermined variable worth a warning?**
*Recommendation:* no, only the inspector's note. `?` is ordinary in Hazel, and
`[]` does not warn either.
*It changes:* only messages.

**4. Should constructors follow the same rule?** #2254 instantiates them at `?`,
so `Some(1)` is an `Option(?)` and teaches a surrounding call nothing.
*Recommendation:* yes, as its own PR. It gives `Some(1)` the type `Option(Int)`,
which was also asked for on #2254.
*It changes:* the types of existing programs. With `f : Option(Bool) -> Int`,
`let o = Some(1) in f(o)` passes today because of the `?`, and would be an error.

**5. What should inference for unannotated definitions do (#833, #2688)?** It
could suggest, fill in, or generalize.
*Recommendation:* suggest first, in the inspector, without feeding elaboration.
A wrong suggestion then costs nothing.
*It changes:* whether global inference can alter what a program does. This
design works with any answer.

**6. May a type variable stand for a `poly` type?** `id(id)(1)` does this in the
prototype.
*Recommendation:* yes. The written `id@<poly a -> a -> a>(id)` is already
allowed, and an argument's type is never guessed to be a `poly`.
*It changes:* forbidding it would add an error case and simplify nothing.

**7. Should the inspector's answer be editable?**
*Recommendation:* later, as an action that writes the `@<…>` into the program.
*It changes:* nothing here. The written form already wins.

## 7. An order of small PRs

1. Calls, solved from their arguments: this prototype.
2. The expected type and number literals (question 2).
3. A `poly` checked against a known type: `map(id, [1])`.
4. Constructors (question 4), and `poly` types for builtins such as `map`, which
   are typed with `?` today.
5. Display of values that look alike (question 1).
6. An action that writes the inferred `@<…>` (question 7).
7. Separately, on #2688's engine: suggestions for unannotated definitions.

Each is useful alone. 2, 4, 5 and 6 wait for the question they name.

## What the prototype does not do

It is PR 1 and nothing more. In particular:

- `map(id, [1])` is still an error; write `map(id@<Int>, [1])`.
- The expected type is not used, so `let x : Float = id(1)` is an error, and
  `pair(1, 1.5)` is a conflict.
- Constructors are still instantiated at `?`, and builtins are still typed with
  `?`, so neither teaches a call anything.
- Nothing is inferred for unannotated definitions.
- Function literals are taken left to right. A variable that only a later one
  determines is `?` while an earlier one is checked.
- When arguments or parameters are labeled, the whole argument is analyzed at
  once, so function literals and holes in it do not go last.
- A use under a binder, as in a parameter of type `poly c -> c -> a`, does not
  help determine `a`. A mismatch there is still an error.
- Curried `poly`s are all instantiated at the first call. In `const(3)(true)`
  the second one is `?`, although `true` would determine it.
- Values that look alike get no automatic display.

The solver is `src/language/statics/Instantiation.re`; `Statics.re` calls it at
`Ap` and `DeferredAp`. The programs above are tests in
`Test_Statics_Instantiation.re`, `Test_Evaluator_Instantiation.re` and
`Test_ImplicitQuantificationDisplay.re`.
