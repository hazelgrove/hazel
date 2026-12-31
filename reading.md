# Reading of #3705 (head 0db98d02c7, against origin/dev 7b96b20cb7)

(In progress. Faults are written down as they are found.)

One fault of the four grounds so far: a functor with two parameter lists.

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

## For issues, one line each

- Computed arguments, and members of tuple entries, are shown in messages as `it~e21.T`, a name the user never wrote.
- The error of an `if`/`case` whose branches do not fit together is in one case printed only as "(static error)" by the command line.

## Not read

(to be filled in)
