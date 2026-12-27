# The types on a binder: one rule for `let`, `fix`, `fun` and `case`

Early notes. The table, the counts and the laws are being filled in.

## The rule

In a binder `(p : T1) : T2`, the names of p get their types, and their places,
from T1 alone. T2 is the type of the whole, and between the two goes a cast.

    p <= T1 -| G        T1 ~ T
    ----------------------------        v matches (p : T1)  iff  (v : T1) matches p
    (p : T1) <= T -| G

    fix (p : T) -> e   steps to   e, with x := (let p = fix (p : T) -> e in x)
                                  for each name x of p

The hypothesis was right, but for one point (see "What the hypothesis left out").

## The cause

Statics had the rule already: the names of a `fix` are typed as those of a `let`.
The evaluator did not. Its `fix` unpacked the names with ALL types taken off the
binder (`Pat.without_types`), not only that of the whole. So elaboration had to
put the inner types back, merged into the type of the whole
(`StaticsBase.names_typ`, #3625). The merge arranged the pattern a second time.

The rule that a label unknown to the type goes to the `?` is not the cause. It
only makes it visible: two types then place one label differently. A `let` lives
with that rule, as it arranges the pattern once.

## What the hypothesis left out

"T2 says only what the whole is" would lose T1 for whoever calls a `fix` from
outside: `(fix ((f : Int -> Int) : ?) -> fun n -> "x")(0)` would be `"x"`, and
no longer `"x" : Int`, against #3625. So the value of a `fix` goes through p once,
outside of the recursion, as in `let p = fix (p : T) -> e in p`.
