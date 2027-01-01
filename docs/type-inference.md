# Type arguments and holes

In `let id : a -> a = fun x -> x in id(1)`, the call means
`id@<Int>(1)`. The checker puts an ordinary type application in the
elaboration. Its argument has an implicit id, like the implicit `poly` and
`typfun` of `id`. Evaluation, probes and the stepper use that application.
The setting “Implicit quantifiers” controls how it prints.

Writing `id@<?>(1)` gives the same answer. The written hole supplies the
place to report a conflict. A fully written `id@<Bool>(1)` has an ordinary
type error at the argument.

## Where the evidence comes from

1. The function in the application needs an arrow. The type of `id` is
   `poly a -> a -> a`. Give that occurrence of `id` a fresh argument `u`
   and use the type `u -> u`.
2. The ordinary rule for checking the argument compares `Int` with `u`.
   The ordinary rule at the result can compare `u` with an expected type.
   Record both comparisons with their sites.
3. Close the equations for the definition. Links share all demands.
   A call `f(1)` where `f` has a type hole demands an arrow with a domain
   and codomain. Repeated projections of the same part have the same
   identity. In `f(1) + 2` the argument gives `Int` to the domain and
   addition gives `Int` to the codomain.
4. Check the program with the answers in place. The ordinary rules choose
   the casts, labels, module views and error locations on this pass.
   The earlier provisional marks do not survive.

A solution can reveal a second application. In `id(id)(1)`, the first
instance returns a polymorphic function. Its use at the next call
needs an instance at `Int`. Discovery ends when a check adds no new
slot at an application, hole or label request. A recursive universal
type unfolds only once at its binder in one application.

For a result that is itself a fresh argument, another call can already
ask what the input forces. The same solver answers this question using
only the closed input. The original result variable still collects all
other demands. If they disprove a head used for an application, discard
the pass and wait for the full solve at that site from then on. A written
argument whose binder is still unknown waits too. Its hole stays open
if the binder never appears.

Comparisons use the checked type view. An inferred type must be expressible
where the checker inserts it. Expanding an alias can let it leave a local
scope. An abstract member of a module remains abstract. Passing `X.v` of
type `X.T` to `id` gives `id@<X.T>`, even if the module implements `T`
with an integer. A type parameter bound inside a callback cannot be used
as an argument outside that binder.

If only one branch has a list element of a local abstract type, the
other branch can supply an empty list. Its element has a hidden solution
at the join. The argument stays gradual and the ordinary branch cast
checks the value. Using an element as an integer still needs evidence
that its type is `Int`.

Returning the module alongside the list can supply a spelling inside
the branch. For example, suppose one branch defines `X` and returns
`(X, X, [X.x])`, where `X.x` has type `X.T`. If the other defines
`Y` and returns `(Y, Y, [])`, the element type there is `Y.T`. Returning
`(Y, Z, [])` with distinct modules gives a conflict at `[]`, with
choices `Y.T` and `Z.T`.

## Which checks share answers

Outside a function, each definition closes before the next. In
`let f : ? = 2 in f(1)` the hole gets `Int`, and the use of an integer
as a function is an error.

Inside a function, local definitions stay open through its body. In
`fun () -> let f : ? = 2 in f(1)` the hole gets a conflict between
`Int` and `Int -> ?`. A nested anonymous function also contributes
evidence. A nested named function closes its own holes before its
callers are checked. A use of a variable captured from outside can
constrain its enclosing function. A member of a module written inside
the body follows the same rule as a local definition there.

In `fun x -> let f = fun () -> x in f() + 1`, the call cannot give
`x` its type through the result of `f`. In
`fun x -> let f = fun y -> [x,y] in (f(true), x+1)`, the addition
gives `x` the type `Int`. Inside `f` the list then gives `y` the same
type. Checking the call marks `true`.

The solver first closes each named function with the information
available at its definition. It records which functions capture an
open variable. After the enclosing solve it uses the same comparisons
from outer to inner to fill in their lexical contexts. Only in this
case does it collect again with those contexts, so that clients can
see a more precise result. One extra collection covers the whole nest,
regardless of how many functions are nested.

An unannotated parameter with no expectation is a hole. Both
`fun x -> x + 1` and `fun (x : ?) -> x + 1` take an integer.
For a deliberately dynamic boundary write `fun (x : Any) -> x + 1`.
The checker keeps `Any` on the parameter and checks its use at runtime.

A bare polymorphic definition keeps its quantifiers. In
`let n = None in ((n : Option(Int)), (n : Option(Bool)))` each use
gets a fresh argument. Writing `None@<?>` in a local binding shares one
argument. The special case of an expression hole as the entire definition
of an unannotated variable gives each use an instance. This includes
the name in `n@<Bool>` and `n.a`, where implicit type application is
suppressed. The hole gets the common shape of its uses, sharing
repeated differences. For the two uses above that shape is `Option(a)`. If the uses demand `Int` and `String`
the common shape would be a bare variable. Report the conflict there.

## Tuple labels at a join

A tuple written without labels can get them from another element of
the list or another branch of an `if` or `case`. For example, after
`let p = (a=1,b=2)`, both `[p,(10,3)]` and `[(10,3),p]` give the
written tuple the labels `a` and `b`. With `let q = (10,3)`, the list
`[p,q]` still has an error. A tuple with some labels of its own also
keeps the labels it has. A cast checks an existing value and never
adds labels. In `((1,2) : ?) : ((a=Int),Int)` even evaluating past
the error cannot produce `a=1`. A written label hole stays open.
For example, `fix (?=x,y) -> (1,2)` gives `(?=1,2)`.

The checker first tries the ordinary join. If it fails, the other
elements must agree and the proposed labels must make the whole join
work. The checker compares corresponding entries, then checks each
written tuple again with the labels in place. Only the labels are
carried to the next pass. A late edit can change the join.

## Reading an answer

Use `Inference.answers(map, id)` on the statics map of the program being
shown. Slots run from zero across consecutive groups of arguments. The
place also distinguishes written holes, missing parameter types, expression
holes and empty-list elements. Sources pair a type with the syntax id
where it was demanded. Only a conflict has choices. A cycle or scope
failure can leave none. Use `Lazy.force(answer.sources)` for the evidence
and `Lazy.force(answer.choices)` to show alternatives. Checking a program
does not enumerate combinations of independent conflicts.

* An answer may be partial. In `[None, None]` both elements agree on the
  same fresh, open argument. Nothing forces that argument to have any
  particular shape. In `1 :: []` the element of the empty list is `Int`.
* A conflict marks the origin, even for a mismatch between arguments and
  an expected result. The elaboration uses a gradual type at the conflict.
  An expression hole always remains an empty expression.
* `Solver.hidden(answer)` identifies a solution without a name here.
  Its type and sources are available for inspection. Use
  `Solver.argument(answer)` at the insertion site.
* The map preserves sharing of open parts. `Solver.runtime` erases them for
  execution. An open part is no reason to report an error.

The comparison queue in `Compare` visits corresponding type parts.
`Solver` joins references, resolves demands and checks scope.
When two demands name the same open fields, the solver links those
fields once. Each demand still supplies its own evidence. For example,
in `(?,Int)`, `(?,Int)` and `(Bool,?)`, both uses supply the Int.
A cycle gives the same error from either end. To explain it, follow
the paths from the requested hole, stopping before revisiting a part.
If `x=[y]` and `y=[x]`, demands for Int on x and String on y leave
Int and [String] at x, String and [Int] at y.

All calls through one unknown function share one arrow and its two parts.
Pattern constructors likewise refer to the same argument of the scrutinee.
`Inference` owns the collection for one run and adds answers to the final
info map. Only complete checks may be reused across edits. A late change
in a function can affect an early hole in the same function.
