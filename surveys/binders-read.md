# Reading all 120 changes to ascribed binders

## One fault to fix before landing

**Draw 215, direct fix.** A positional caller sees the inner order
even when the body never uses the names. For example,

    case (fix ((y=f,x=g):(x=?,y=?)):? -> (y=1,x=true))
    | (p,q) => p end

gives true with the outside casts and 1 without. The rule assigns the
order x,y to the binding of names only. The whole has type `?`, so the
outside observer must see y,x and get 1. This is an unmarked fault of
`casts_around_fix` that the before/after comparison **misses** because
both versions give the same wrong answer. The trial also preserves nine
stuck cases on repeated labels in already marked programs. See the
[outside comparison](#what-the-outside-casts-do).

**Of the 120 changed results, I found none that contradict the rule.**
The 32 changes in A are a loss of behaviour, including 14 unmarked
successes, but follow from using the plain pattern placement. I would
accept those, keep the function check of #3625 and stop the outside step
from reordering or regrouping tuples. I would keep the existing refinement
of the body. The separate experiment in cede22b816 loses diagnostics.

[Groups](#causes-and-decisions) · [120 reductions](#each-reduction) ·
[Unmarked programs](#every-unmarked-change)

## What I compared

I used the [trial](ascribed-binders.md) at c80e22d309 and replaced just
`src` with 7b26396a03 for “before”. I called
`Test_Statics_Binders.case` (test/statics/Test_Statics_Binders.re:162)
1,000 times on one `Stdlib.Random.State.make([|42|])`, numbered from 1.
This reproduces the survey's totals and examples. With B = binder, R = calling,
U = unused, C = calls, the four programs per draw were

    L   let B = R in C
    F   let B = (fix B -> R) in C
    D   case (fix B -> R) | (f,g,…) => C end    or (fix B -> R)(1)
    P   let B = U in C

P is the plain let. The D pattern is positional. Its f can be the function
called g in B. I used the existing `see` (line 113), including its sorted
distinct messages and printed result, and inspected the elaborations and
residuals of the differences separately. “Wait” means a residual containing
a let. In particular a stuck case can still contain a let in a closure.
I counted a tuple containing even one failed cast as a failure. No printed
root type, error set or P result changed. This comparison does not test
mark multiplicity or the precise expression carrying a mark.

| Change | L | F | D |
|---|---:|---:|---:|
| Value to wait | 7 | 0 | 19 |
| Failed cast to wait | 9 | 0 | 16 |
| Wait to value | 5 | 5 | 5 |
| Wait to failed cast | 7 | 7 | 7 |
| Value to failed cast | 0 | 0 | 26 |
| Different failed casts | 0 | 0 | 6 |
| Different values | 0 | 0 | 1 |
| Total | 28 | 12 | 80 |

## Causes and decisions

These are small runnable witnesses. Each P uses the same binder and constant
functions in place of the recursive ones. All nine groups have a row for
each individual reduction below.

### A. A second placement made a match succeed (16 L, 16 D). Loss

    let ((x=f,g):?):(?,x=?) = (fun n -> f(n),fun n -> 1) in 1

Before 1, after wait, P wait. The call is never made.

In all 16 L elaborations the old `names_typ` moved the pattern entries a
second time to suit an outer type, here from (x=f,g) to (g,x=f).
With only the inner placement the partly named tuple cannot be permuted by
name at run time, so both the initial L match and a D recursive lookup
should wait, just like P.

### B. An incompatible intermediate match was skipped (19 D). Right

    case (fix ((f,g):(?,x=?)):(x=?,z=?) ->
      (fun n -> if n < 1 then 1 else f(0),fun n -> 1))
    | (p,q) => p(1) end

Before 1, after wait, P wait even with body 1. All 19 have marks.

L and P already wait here, but the old recursive lookup stripped the
ascriptions and could get through. The new lookup must pass the intermediate
tuple test too, so the wait follows from the rule.

### C. An open entry was closed by a name's type (9 each of L, F, D). Right

    let (f,x=(g:Int -> ?)):(?,?) = (fun n -> f(n),x=fun n -> 1) in 1

Before wait, after 1, P 1.

The old merge could turn the open slot occupied by x into an unlabelled
arrow slot, so even the result of the fix could stick under a tuple cast.
The new whole leaves that slot open and casts g after matching, which is
what P does. Draws 120, 249, 315 and 405 then expose failed casts.

### D. A repeated label became a singleton (3 each of L, F, D). Right for recovery

    let ((f,g):(y=?,y=?)):(Int -> Bool,?) =
      (fun n -> 1,fun n -> g(n)) in f(0)

Before wait, after 1:Bool, P 1:Bool.

In 660, 771 and 912 the elaborated inner type has one labelled field with
the repeated entries grouped under it, and the old merge imposed that shape
on the whole. Keeping the outer arity lets matching proceed and expose the
same bad return as in P. All are marked.

### E. A conflicting return type was overwritten (23 D). Right

    (fix (((f : ? -> Int) : ? -> Bool) : ?) ->
      fun n -> if n < 1 then 1 else f(0))(1)

Before 1, after 1:Bool:Int, P 1:Bool:Int.

The old merge chose one answer at a conflict, here Int, whereas the value
must pass Bool before Int to reach f. The recursive call suffices to expose
the failure, and in these 23 the outside casts also expose it at argument 0.
One (757) is unmarked.

### F. Only the recursive name sees the conflict (3 D). Right

    case (fix ((x=f,((g:Int -> Int):Int -> ?)):(Int -> Bool,?)):(Int -> ?,?) ->
      (x=fun n -> 1,fun n -> if n < 1 then 1 else g(0)))
    | (p,q) => p(1) end

Before 1, after 1:Bool:Int, P calling g gives 1:Bool:Int.

Here the unlabelled function comes first in the whole, and g gets Bool
and then Int through an intervening open return. The differing labels
prevent the outside pass, so the rule predicts success at 0 and failure
on re-entry at 1. These are 128, 852 and 895.

### G. An inner order escaped (1 D). Right

    case (fix ((y=f,x=g):(x=?,y=?)):(?,?) -> (y=1,x=true))
    | (p,q) => (p,q) end

Before (true,1), after (1,true), P returning (f,g) gives (1,true).

The inner type orders x before y while the whole leaves the order open.
A positional observer of the whole should see the body's order, and the
new result does.

### H. Another component already failed (3 D). Right

    case (fix ((f : ? -> Int), ((g : ? -> Int) : ? -> Bool)) : ? ->
      (fun n -> true, fun n -> if n < 1 then 1 else g(0)))
    | (p,q) => (p(1),q(1)) end

Before (true:Int,1), after (true:Int,1:Bool:Int), P (true:Int,1:Bool:Int).

These are E with a separate failure in the tuple, so counting merely
success or failure misses them. The intermediate return check on g is
required independently of the failure on f. See 413, 417 and 710.

### I. A cast moved with the wrong slot (3 D). Right

    case (fix ((x=(f:? -> Int),y=g):?):(y=?,x=?) ->
      (fun n -> if n < 1 then true else f(0),fun n -> true))
    | (p,q) => (p(1),q(1)) end

Before (true:Int,true:Int), after (true:Int,true), P (true:Int,true).

Merging a name's type into a reordered whole applied checks even to a
different position. The new result keeps the check on recursive f and
does not impose it on the other function. In 228 the extra failure goes,
in 241 one chain shortens, and in 944 the components also change order.

The relevant decisions are in the old StaticsBase.names_typ and
Pat.without_types, the new Transition rule for FixF, and the unchanged
PatternMatch.match_pattern and Ascriptions.transition. Both runtime tuple
operations can reorder by a complete set of names. A partial permutation
that could fit with more information can wait.

## Each reduction

The temporary driver called the existing generator and observer in persistent
test processes. The nearest existing printer, Test_Statics_Binders.shown (test/statics/Test_Statics_Binders.re:259),
only displays a draw and the arbitrary has no shrinker. I reduced its printed
cases together with the corresponding definitions and calls, trying smaller
arity, fewer annotations, open types, fewer labels, constant branches, smaller
literals and argument 0. I kept the observation form, presence of static
errors, result categories, equality of the new answer with P or otherwise,
and for D the three versions' distinctions at 0. These are local minima
under those reductions, with some further hand reductions above. A smaller
example need not retain every incidental mark or the same permutation.

In each row the first pair of answers and P are for the original draw.
The last three are for the printed reduction. Use the same substitution
of constant functions for P. An exclamation mark indicates static errors
in the original. An arrow in a result column separates before from after.

<details>
<summary>A · 32 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 33L | `(true, true) → waits` | `waits` | `let (((y=f, g) : ?) : (?, y=?)) = ((fun n -> true), (fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))` | `(true, true) → waits` | `waits` |
| 33D | `(true, true) → waits` | `waits` | `case (fix (((y=f, g) : ?) : (?, y=?)) -> ((fun n -> true), (fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(true, true) → waits` | `waits` |
| 65L! | `(true, true:Int, 1) → waits` | `waits` | `let (((x=f, g, h) : ?) : ((Int -> Int), ?, ?)) = (x=(fun n -> 1), (fun n -> true), (fun n -> if n < 1 then 1 else h(n - 1))) in (f(1), g(1), h(1))` | `(1, true:Int, 1) → waits` | `waits` |
| 65D! | `(1, true:Int, true) → waits` | `waits` | `case (fix (((x=f, g, h) : ?) : ((Int -> Int), ?, ?)) -> (x=(fun n -> 1), (fun n -> true), (fun n -> if n < 1 then 1 else h(n - 1)))) \| (f, g, h) => (f(1), g(1), h(1)) end` | `(true:Int, 1, 1) → waits` | `waits` |
| 72L | `(true, true) → waits` | `waits` | `let (((f, y=g) : ?) : (?, x=?)) = ((fun n -> 1), y=(fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1, 1) → waits` | `waits` |
| 72D | `(true, true) → waits` | `waits` | `case (fix (((f, y=g) : ?) : (?, x=?)) -> ((fun n -> 1), y=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 81L! | `(1, 1:Bool) → waits` | `waits` | `let (((x=f, g) : ?) : ((Int -> Bool), ?)) = (x=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1, 1:Bool) → waits` | `waits` |
| 81D! | `(1:Bool, 1) → waits` | `waits` | `case (fix (((x=f, g) : ?) : ((Int -> Bool), ?)) -> (x=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool, 1) → waits` | `waits` |
| 147L! | `(1:Bool, 1) → waits` | `waits` | `let ((((f : (Int -> Bool)), x=g) : ?) : (x=?, ?)) = ((fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> 1)) in (f(1), g(1))` | `(1:Bool, 1:Bool) → waits` | `waits` |
| 147D! | `(1, 1:Bool) → waits` | `waits` | `case (fix ((((f : (Int -> Bool)), x=g) : ?) : (x=?, ?)) -> ((fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> 1))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool, 1:Bool) → waits` | `waits` |
| 212L! | `(true:Int, true) → waits` | `waits` | `let (((y=f, g) : ?) : (?, y=(Int -> Int))) = (y=(fun n -> true), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(true:Int, 1) → waits` | `waits` |
| 212D! | `(true, true:Int) → waits` | `waits` | `case (fix (((y=f, g) : ?) : (?, y=(Int -> Int))) -> (y=(fun n -> true), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, true:Int) → waits` | `waits` |
| 237L! | `(true:Int, true:Int:Bool) → waits` | `waits` | `let (((y=f, g) : ?) : (?, y=(Int -> Int))) = ((fun n -> true), (fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))` | `(true:Int, true) → waits` | `waits` |
| 237D! | `(true:Int:Bool, true:Int) → waits` | `waits` | `case (fix (((y=f, g) : ?) : (?, y=(Int -> Int))) -> ((fun n -> true), (fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(true, true:Int) → waits` | `waits` |
| 410L | `(true, true, true) → waits` | `waits` | `let (((f, x=g) : ?) : (?, z=?)) = ((fun n -> 1), x=(fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1, 1) → waits` | `waits` |
| 410D | `(true, true, true) → waits` | `waits` | `case (fix (((f, x=g) : ?) : (?, z=?)) -> ((fun n -> 1), x=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 476L! | `(true, 1:Bool) → waits` | `waits` | `let (((z=f, g) : ?) : ((? -> Bool), z=?)) = ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1:Bool:Int, 1:Bool) → waits` | `waits` |
| 476D! | `(1:Bool, true) → waits` | `waits` | `case (fix (((z=f, g) : ?) : ((? -> Bool), z=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool, 1:Bool:Int) → waits` | `waits` |
| 516L | `(true, true, true) → waits` | `waits` | `let (((z=f, g) : ?) : (?, z=?)) = ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1, 1) → waits` | `waits` |
| 516D | `(true, true, true) → waits` | `waits` | `case (fix (((z=f, g) : ?) : (?, z=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 693L | `(1, true, true) → waits` | `waits` | `let (((f, z=g) : ?) : (z=?, ?)) = ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1, 1) → waits` | `waits` |
| 693D | `(true, 1, true) → waits` | `waits` | `case (fix (((f, z=g) : ?) : (z=?, ?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 766L | `(1, true) → waits` | `waits` | `let (((x=f, g) : ?) : (?, x=?)) = ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1, 1) → waits` | `waits` |
| 766D | `(true, 1) → waits` | `waits` | `case (fix (((x=f, g) : ?) : (?, x=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 786L! | `(true:Int:Bool, 1, true:Int) → waits` | `waits` | `let (((f, g, y=h) : ?) : (y=?, (Int -> Int), ?)) = ((fun n -> true), (fun n -> 1), y=(fun n -> if n < 1 then 1 else h(n - 1))) in (f(1), g(1), h(1))` | `(true:Int, 1, 1) → waits` | `waits` |
| 786D! | `(true:Int:Bool, true:Int, 1) → waits` | `waits` | `case (fix (((f, g, y=(h : (Int -> Int))) : ?) : (y=?, (Int -> Int), ?)) -> ((fun n -> true), (fun n -> 1), y=(fun n -> if n < 1 then true else h(n - 1)))) \| (f, g, h) => (f(1), g(1), h(1)) end` | `(true:Int, true:Int, 1) → waits` | `waits` |
| 867L | `(true, true) → waits` | `waits` | `let (((f, x=g) : ?) : (?, (? -> Bool))) = ((fun n -> true), x=(fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(true, 1) → waits` | `waits` |
| 867D | `(true, true) → waits` | `waits` | `case (fix (((f, x=g) : ?) : (?, (? -> Bool))) -> ((fun n -> true), x=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, true) → waits` | `waits` |
| 993L! | `(1, 1:Bool:Int) → waits` | `waits` | `let ((((y=f, g) : ?) : ((Int -> Bool), ?)) : ((Int -> Int), y=?)) = ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `(1:Bool:Int, 1:Bool) → waits` | `waits` |
| 993D! | `(1, 1) → waits` | `waits` | `case (fix ((((y=f, (g : (? -> Int))) : ?) : ((Int -> Bool), ?)) : ((Int -> Int), y=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 999L! | `(true, true:Int) → waits` | `waits` | `let (((f, x=(g : (Int -> Int))) : ?) : (x=?, ?)) = ((fun n -> 1), x=(fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))` | `(1, true:Int) → waits` | `waits` |
| 999D! | `(true:Int:Bool, true) → waits` | `waits` | `case (fix (((f, x=(g : (Int -> Int))) : ?) : (x=?, ?)) -> ((fun n -> 1), x=(fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(true:Int, 1) → waits` | `waits` |

</details>

<details>
<summary>B · 19 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 39D! | `(1, true:Int, 1) → waits` | `waits` | `case (fix ((((f, g) : (x=?, ?)) : ((? -> Int), ?)) : ?) -> (x=(fun n -> 1), (fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, true:Int) → waits` | `waits` |
| 49D! | `(1:Bool, 1, 1) → waits` | `waits` | `case (fix ((((f, g, h) : (y=(Int -> Bool), ?, x=?)) : (z=?, ?, ?)) : ?) -> (x=(fun n -> 1), y=(fun n -> 1), z=(fun n -> if n < 1 then 1 else h(n - 1)))) \| (f, g, h) => (f(1), g(1), h(1)) end` | `(1:Bool, 1, 1) → waits` | `waits` |
| 67D! | `(1, 1:Bool, 1) → waits` | `waits` | `case (fix ((((f, g, h) : (z=?, ?, ?)) : ((? -> Int), (Int -> Bool), ?)) : (z=?, ?, ?)) -> ((fun n -> 1), (fun n -> 1), (fun n -> if n < 1 then 1 else h(n - 1)))) \| (f, g, h) => (f(1), g(1), h(1)) end` | `(1, 1, 1:Bool) → waits` | `waits` |
| 109D! | `(1, true, 1) → waits` | `waits` | `case (fix ((((f, (g : (Int -> Int))) : (?, (Int -> Bool))) : (?, x=?)) : ?) -> (x=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 110D! | `(true, 1:Bool, true) → waits` | `waits` | `case (fix ((((f, g) : (?, x=?)) : (x=?, ?)) : ((? -> Bool), x=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool, 1) → waits` | `waits` |
| 443D! | `(true, true, true) → waits` | `waits` | `case (fix ((((f, g) : (x=?, y=?)) : (?, (Int -> Bool))) : ?) -> (x=(fun n -> 1), y=(fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, true) → waits` | `waits` |
| 529D! | `(1, 1) → waits` | `waits` | `case (fix ((((z=(f : (Int -> Int)), z=g) : ?) : (?, z=?)) : (z=?, z=?)) -> (z=(fun n -> 1), z=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 624D! | `(true, 1, true) → waits` | `waits` | `case (fix (((f, g) : (?, x=?)) : (x=?, z=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 673D! | `(1, 1:Bool) → waits` | `waits` | `case (fix ((((f, g) : (x=?, ?)) : ((? -> Int), ?)) : (?, (Int -> Bool))) -> ((fun n -> 1), x=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool:Int, 1:Bool) → waits` | `waits` |
| 718D! | `(1, 1) → waits` | `waits` | `case (fix ((((f, g) : ((? -> Int), (Int -> ?))) : (x=?, ?)) : ?) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 727D! | `(true:Int, 1, true) → waits` | `waits` | `case (fix ((((f, g) : (?, x=?)) : (?, (? -> Bool))) : (?, x=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool, 1) → waits` | `waits` |
| 790D! | `(1, true) → waits` | `waits` | `case (fix ((((f, g) : ((? -> Int), (Int -> Bool))) : (x=?, ?)) : ?) -> ((fun n -> 1), (fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, true) → waits` | `waits` |
| 828D! | `(true, true:Int) → waits` | `waits` | `case (fix ((((f, g) : (x=?, y=(Int -> Int))) : (?, (? -> Bool))) : ?) -> (y=(fun n -> true), x=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(true:Int, true:Int) → waits` | `waits` |
| 908D! | `(1, true) → waits` | `waits` | `case (fix ((((f, g) : (x=?, z=?)) : ((? -> Int), ?)) : (z=?, x=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 920D! | `(true:Int, 1:Bool) → waits` | `waits` | `case (fix ((((f, g) : (z=?, x=?)) : ((? -> Int), ?)) : ?) -> (x=(fun n -> 1), z=(fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool:Int, 1) → waits` | `waits` |
| 930D! | `(1, true, 1) → waits` | `waits` | `case (fix ((((f, g) : (x=?, ?)) : ((Int -> ?), ?)) : ?) -> (x=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 961D! | `(1, 1) → waits` | `waits` | `case (fix ((((f, g) : (y=?, x=?)) : (z=?, ?)) : ?) -> (x=(fun n -> 1), y=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 966D! | `(1, 1) → waits` | `waits` | `case (fix ((((f, g) : (?, z=?)) : (z=?, ?)) : (?, z=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |
| 983D! | `(1, 1) → waits` | `waits` | `case (fix ((((f, g) : (?, (Int -> Int))) : ((? -> Int), ?)) : (x=?, ?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → waits` | `waits` |

</details>

<details>
<summary>C · 27 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 120L! | `waits → (1, 1:Bool, 1)` | `(1, 1:Bool, 1)` | `let ((f, (g : (Int -> Bool))) : ?) = ((fun n -> 1), y=(fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (1, 1:Bool)` | `(1, 1:Bool)` |
| 120F! | `waits → (1, 1:Bool, 1)` | `(1, 1:Bool, 1)` | `let ((f, y=(g : (Int -> Bool))) : (?, ?)) = (fix ((f, y=(g : (Int -> Bool))) : (?, ?)) -> ((fun n -> 1), y=(fun n -> if n < 1 then 1 else g(n - 1)))) in (f(1), g(1))` | `waits → (1, 1:Bool)` | `(1, 1:Bool)` |
| 120D! | `waits → (1, 1:Bool, 1)` | `(1, 1:Bool, 1)` | `case (fix ((f, y=(g : (Int -> Bool))) : (?, ?)) -> ((fun n -> 1), y=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `waits → (1, 1:Bool)` | `(1, 1:Bool)` |
| 143L | `waits → (1, true, true)` | `(1, true, true)` | `let (((f : (Int -> ?)), g) : ?) = (y=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (1, 1)` | `(1, 1)` |
| 143F | `waits → (1, true, true)` | `(1, true, true)` | `let ((y=(f : (Int -> ?)), g) : (?, ?)) = (fix ((y=(f : (Int -> ?)), g) : (?, ?)) -> (y=(fun n -> 1), (fun n -> 1))) in (f(1), g(1))` | `waits → (1, 1)` | `(1, 1)` |
| 143D | `waits → (1, true, true)` | `(1, true, true)` | `case (fix ((y=(f : (Int -> ?)), g) : (?, ?)) -> (y=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1, 1)` | `(1, 1)` |
| 249L! | `waits → (true, 1:Bool, true:Int)` | `(true, 1:Bool, true:Int)` | `let ((f, (g : (Int -> Int))) : ?) = ((fun n -> 1), x=(fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))` | `waits → (1, true:Int)` | `(1, true:Int)` |
| 249F! | `waits → (true, 1:Bool, true:Int)` | `(true, 1:Bool, true:Int)` | `let ((f, x=(g : (Int -> Int))) : (?, ?)) = (fix ((f, x=(g : (Int -> Int))) : (?, ?)) -> ((fun n -> 1), x=(fun n -> if n < 1 then true else g(n - 1)))) in (f(1), g(1))` | `waits → (1, true:Int)` | `(1, true:Int)` |
| 249D! | `waits → (true:Int, true, 1:Bool)` | `(true, 1:Bool, true:Int)` | `case (fix ((f, x=(g : (Int -> ?))) : (?, (Int -> Bool))) -> ((fun n -> 1), x=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1, 1:Bool)` | `(1:Bool, 1)` |
| 284L | `waits → (1, true)` | `(1, true)` | `let ((f, (g : (? -> Bool))) : ?) = ((fun n -> 1), y=(fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))` | `waits → (1, true)` | `(1, true)` |
| 284F | `waits → (1, true)` | `(1, true)` | `let ((f, y=(g : (? -> Bool))) : (?, ?)) = (fix ((f, y=(g : (? -> Bool))) : (?, ?)) -> ((fun n -> 1), y=(fun n -> true))) in (f(1), g(1))` | `waits → (1, true)` | `(1, true)` |
| 284D | `waits → (1, true)` | `(1, true)` | `case (fix ((f, y=(g : (? -> Bool))) : (?, ?)) -> ((fun n -> 1), y=(fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1, true)` | `(1, true)` |
| 315L! | `waits → (1:Bool:Int, true, true)` | `(1:Bool:Int, true, true)` | `let ((f, x=(g : (? -> Bool)), z=h) : (?, ?, (Int -> Bool))) = ((fun n -> 1), x=(fun n -> 1), z=(fun n -> if n < 1 then 1 else h(n - 1))) in (f(1), g(1), h(1))` | `waits → (1:Bool, 1:Bool, 1)` | `(1:Bool, 1:Bool, 1)` |
| 315F! | `waits → (1:Bool:Int, true, true)` | `(1:Bool:Int, true, true)` | `let ((f, x=(g : (? -> Bool)), z=h) : (?, ?, (Int -> Bool))) = (fix ((f, x=(g : (? -> Bool)), z=h) : (?, ?, (Int -> Bool))) -> ((fun n -> 1), x=(fun n -> 1), z=(fun n -> 1))) in (f(1), g(1), h(1))` | `waits → (1:Bool, 1:Bool, 1)` | `(1:Bool, 1:Bool, 1)` |
| 315D! | `waits → (true, true, 1:Bool)` | `(1:Bool:Int, true, true)` | `case (fix ((f, x=(g : (? -> Bool)), z=h) : (?, ?, (Int -> Bool))) -> ((fun n -> 1), x=(fun n -> 1), z=(fun n -> if n < 1 then 1 else h(n - 1)))) \| (f, g, h) => (f(0), g(0), h(0)) end` | `waits → (1, 1, 1:Bool)` | `(1:Bool, 1:Bool, 1)` |
| 405L | `waits → (true, true:Int, 1)` | `(true, true:Int, 1)` | `let (((f : (? -> Bool)), g) : ?) = (x=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 405F | `waits → (true, true:Int, 1)` | `(true, true:Int, 1)` | `let ((x=(f : (? -> Bool)), g) : (?, ?)) = (fix ((x=(f : (? -> Bool)), g) : (?, ?)) -> (x=(fun n -> 1), (fun n -> 1))) in (f(1), g(1))` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 405D | `waits → (true, true:Int:Bool, 1)` | `(true, true:Int, 1)` | `case (fix ((x=(f : (? -> Bool)), ((g : (Int -> ?)) : (Int -> Int))) : (?, ?)) -> (x=(fun n -> 1), (fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `waits → (1, true:Int:Bool)` | `(1:Bool, true:Int)` |
| 817L | `waits → (true, true, true)` | `(true, true, true)` | `let ((f, (g : (Int -> ?))) : ?) = ((fun n -> 1), x=(fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (1, 1)` | `(1, 1)` |
| 817F | `waits → (true, true, true)` | `(true, true, true)` | `let ((f, x=(g : (Int -> ?))) : (?, ?)) = (fix ((f, x=(g : (Int -> ?))) : (?, ?)) -> ((fun n -> 1), x=(fun n -> 1))) in (f(1), g(1))` | `waits → (1, 1)` | `(1, 1)` |
| 817D | `waits → (true, true, true)` | `(true, true, true)` | `case (fix ((f, x=(g : (Int -> ?))) : (?, ?)) -> ((fun n -> 1), x=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1, 1)` | `(1, 1)` |
| 907L | `waits → (1, 1, true)` | `(1, 1, true)` | `let (((f : (? -> Int)), g) : ?) = (y=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (1, 1)` | `(1, 1)` |
| 907F | `waits → (1, 1, true)` | `(1, 1, true)` | `let (((f : (? -> Int)), x=g) : (?, ?)) = (fix (((f : (? -> Int)), x=g) : (?, ?)) -> (y=(fun n -> 1), x=(fun n -> 1))) in (f(1), g(1))` | `waits → (1, 1)` | `(1, 1)` |
| 907D | `waits → (1, 1, true)` | `(1, 1, true)` | `case (fix (((f : (? -> Int)), x=g) : (?, ?)) -> (y=(fun n -> 1), x=(fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1, 1)` | `(1, 1)` |
| 972L | `waits → (true, 1, true)` | `(true, 1, true)` | `let ((f, (g : (? -> Bool))) : ?) = ((fun n -> 1), x=(fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))` | `waits → (1, true)` | `(1, true)` |
| 972F | `waits → (true, 1, true)` | `(true, 1, true)` | `let ((f, x=(g : (? -> Bool))) : (?, ?)) = (fix ((f, x=(g : (? -> Bool))) : (?, ?)) -> ((fun n -> 1), x=(fun n -> true))) in (f(1), g(1))` | `waits → (1, true)` | `(1, true)` |
| 972D | `waits → (true, 1, true)` | `(true, 1, true)` | `case (fix ((f, x=(g : (? -> Bool))) : (?, ?)) -> ((fun n -> 1), x=(fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1, true)` | `(1, true)` |

</details>

<details>
<summary>D · 9 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 660L! | `waits → (1:Bool, true)` | `(1:Bool, true)` | `let (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) = ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 660F! | `waits → (1:Bool, true)` | `(1:Bool, true)` | `let (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) = (fix (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) -> ((fun n -> 1), (fun n -> 1))) in (f(1), g(1))` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 660D! | `waits → (1:Bool, true)` | `(1:Bool, true)` | `case (fix (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 771L! | `waits → (1:Bool, true, true)` | `(1:Bool, true, true)` | `let (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) = ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 771F! | `waits → (1:Bool, true, true)` | `(1:Bool, true, true)` | `let (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) = (fix (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) -> ((fun n -> 1), (fun n -> 1))) in (f(1), g(1))` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 771D! | `waits → (1:Bool, true, true)` | `(1:Bool, true, true)` | `case (fix (((f, g) : (y=?, y=?)) : ((Int -> Bool), ?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(0), g(0)) end` | `waits → (1:Bool, 1)` | `(1:Bool, 1)` |
| 912L! | `waits → (true:Int, true, 1)` | `(true:Int, true, 1)` | `let ((((f : (Int -> Int)), g) : (x=?, x=?)) : (?, ?)) = ((fun n -> true), (fun n -> if n < 1 then 1 else g(n - 1))) in (f(1), g(1))` | `waits → (true:Int, 1)` | `(true:Int, 1)` |
| 912F! | `waits → (true:Int, true, 1)` | `(true:Int, true, 1)` | `let ((((f : (Int -> Int)), g) : (x=?, x=?)) : (?, ?)) = (fix ((((f : (Int -> Int)), g) : (x=?, x=?)) : (?, ?)) -> ((fun n -> true), (fun n -> 1))) in (f(1), g(1))` | `waits → (true:Int, 1)` | `(true:Int, 1)` |
| 912D! | `waits → (true:Int, true, 1)` | `(true:Int, true, 1)` | `case (fix ((((f : (Int -> Int)), g) : (x=?, x=?)) : (?, ?)) -> ((fun n -> if n < 1 then true else f(n - 1)), (fun n -> 1))) \| (f, g) => (f(1), g(1)) end` | `waits → (true:Int, 1)` | `(true:Int, 1)` |

</details>

<details>
<summary>E · 23 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 17D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 26D! | `(true, true, 1) → (true:Int:Bool, true, 1)` | `(true:Int:Bool, true, 1)` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 55D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 188D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (? -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 232D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 300D! | `(1, true) → (1:Bool:Int, true)` | `(1:Bool:Int, true)` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 312D! | `(1, 1) → (1:Bool:Int, 1)` | `(1:Bool:Int, 1)` | `(fix (((f : (Int -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 412D! | `(1, 1) → (1:Bool:Int, 1)` | `(1:Bool:Int, 1)` | `(fix (((f : (Int -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 423D! | `1 → 1:Bool:Int` | `1:Bool:Int` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 494D! | `1 → 1:Bool:Int` | `1:Bool:Int` | `(fix (((f : (Int -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 510D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 602D! | `1 → 1:Bool:Int` | `1:Bool:Int` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 628D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 642D! | `(true, 1, true) → (true, 1:Bool:Int, true)` | `(true, 1:Bool:Int, true)` | `case (fix (((x=f, (g : (Int -> Int)), x=h) : (?, (Int -> Bool), ?)) : ?) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)), (fun n -> 1))) \| (f, g, h) => (f(1), g(1), h(1)) end` | `(1, 1, 1) → (1, 1:Bool:Int, 1)` | `(1, 1:Bool:Int, 1)` |
| 653D! | `1 → 1:Bool:Int` | `1:Bool:Int` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 706D! | `1 → 1:Bool:Int` | `1:Bool:Int` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 757D | `true → true:Int:Bool` | `true:Int:Bool` | `(fix ((((f : (Int -> Bool)) : ?) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 776D! | `(1, true) → (1:Bool:Int, true)` | `(1:Bool:Int, true)` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 832D! | `1 → 1:Bool:Int` | `1:Bool:Int` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 869D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 925D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (Int -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |
| 949D! | `1 → 1:Bool:Int` | `1:Bool:Int` | `(fix (((f : (? -> Int)) : (Int -> Bool)) : ?) -> (fun n -> if n < 1 then 1 else f(n - 1)))(1)` | `1 → 1:Bool:Int` | `1:Bool:Int` |
| 981D! | `true → true:Int:Bool` | `true:Int:Bool` | `(fix (((f : (? -> Bool)) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)` | `true → true:Int:Bool` | `true:Int:Bool` |

</details>

<details>
<summary>F · 3 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 128D! | `(1, 1, true) → (1:Bool:Int, 1, true)` | `(1:Bool:Int, 1, true)` | `case (fix ((((f : (Int -> Int)) : (Int -> Bool)), x=g) : (?, ?)) -> ((fun n -> if n < 1 then 1 else f(n - 1)), x=(fun n -> 1))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → (1:Bool:Int, 1)` | `(1:Bool:Int, 1)` |
| 852D | `(1, 1) → (1:Bool:Int, 1)` | `(1, 1:Bool:Int)` | `case (fix (((z=f, ((g : (Int -> Int)) : (Int -> ?))) : ((Int -> Bool), ?)) : ((Int -> ?), ?)) -> (z=(fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → (1:Bool:Int, 1)` | `(1, 1:Bool:Int)` |
| 895D | `(1, 1) → (1, 1:Bool:Int)` | `(1:Bool:Int, 1)` | `case (fix (((y=((f : (? -> Int)) : ?), g) : (?, y=(Int -> Bool))) : ((? -> Int), ?)) -> (y=(fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> 1))) \| (f, g) => (f(1), g(1)) end` | `(1, 1) → (1, 1:Bool:Int)` | `(1:Bool:Int, 1)` |

</details>

<details>
<summary>G · 1 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 524D | `(true, 1) → (1, true)` | `(1, true)` | `case (fix (((f, x=g) : (x=?, y=?)) : (?, ?)) -> (y=(fun n -> 1), x=(fun n -> true))) \| (f, g) => (f(0), g(0)) end` | `(true, 1) → (1, true)` | `(1, true)` |

</details>

<details>
<summary>H · 3 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 413D! | `(1:Bool, 1, true:Int) → (1:Bool, 1:Bool:Int, true:Int)` | `(1:Bool, 1:Bool:Int, true:Int)` | `case (fix (((f : (Int -> Bool)), ((g : (? -> Int)) : (Int -> Bool)), h) : (?, ?, (? -> Int))) -> ((fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then 1 else g(n - 1)), (fun n -> true))) \| (f, g, h) => (f(1), g(1), h(1)) end` | `(1:Bool, 1, true:Int) → (1:Bool, 1:Bool:Int, true:Int)` | `(1:Bool, 1:Bool:Int, true:Int)` |
| 417D! | `(1:Bool, 1) → (1:Bool, 1:Bool:Int)` | `(1:Bool:Int, 1:Bool:Int)` | `case (fix (((f, (g : (? -> Int))) : (x=(Int -> Int), y=(Int -> Bool))) : (x=(Int -> Bool), y=?)) -> ((fun n -> 1), (fun n -> if n < 1 then 1 else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool, 1) → (1:Bool, 1:Bool:Int)` | `(1:Bool:Int, 1:Bool:Int)` |
| 710D! | `(1, true, true:Int) → (1, true:Int:Bool, true:Int)` | `(1, true:Int:Bool, true:Int)` | `case (fix ((y=((f : (Int -> Bool)) : (Int -> Int)), (g : (Int -> Int))) : ?) -> (y=(fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(true, true:Int) → (true:Int:Bool, true:Int)` | `(true:Int:Bool, true:Int)` |

</details>

<details>
<summary>I · 3 programs</summary>

| Draw | Original | P | Reduction | Reduced | P |
|---|---|---|---|---|---|
| 228D! | `(1:Bool:Int, 1:Bool:Int) → (1:Bool, 1)` | `(1:Bool, 1)` | `case (fix (((x=(f : (Int -> Bool)), y=g) : ?) : (y=?, x=?)) -> ((fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> 1))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool, 1:Bool) → (1:Bool, 1)` | `(1:Bool, 1)` |
| 241D! | `(true:Int:Bool, 1:Bool:Int) → (true:Int:Bool, 1:Bool)` | `(true:Int, 1:Bool)` | `case (fix (((z=(f : (Int -> Int)), y=g) : ?) : (y=(Int -> Bool), z=?)) -> ((fun n -> 1), (fun n -> true))) \| (f, g) => (f(0), g(0)) end` | `(1:Bool, true:Int) → (1:Bool, true)` | `(true:Int, 1:Bool)` |
| 944D! | `(true, 1:Bool) → (1:Bool:Int, true:Int:Bool)` | `(1:Bool, true:Int:Bool)` | `case (fix ((((f, g) : (x=(Int -> Int), z=?)) : (?, x=?)) : ?) -> (z=(fun n -> 1), x=(fun n -> if n < 1 then true else g(n - 1)))) \| (f, g) => (f(1), g(1)) end` | `(1:Bool:Int, 1) → (1, 1:Bool)` | `(true:Int, 1)` |

</details>

## Every unmarked change

There are 17 losses of a successful value and one change to a different
successful value. Here are the actual programs, including both forms when
both changed. “Unmarked” means zero static error marks, with holes allowed.
I also list the 18 unmarked programs that used to wait. A failed runtime
cast does not imply that the checker reported an error.

### 33

The body gets y on the second entry. The inner pattern needs it first.

L went from `(true, true)` to `waits`. P gives `waits`.

```
let (((y=(f : (? -> Bool)), ((g : ?) : (Int -> ?))) : ?) : ((Int -> Bool), y=(Int -> Bool))) = ((fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))
```

D went from `(true, true)` to `waits`. P gives `waits`.

```
case (fix (((y=(f : (? -> Bool)), ((g : ?) : (Int -> ?))) : ?) : ((Int -> Bool), y=(Int -> Bool))) -> ((fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)))) | (f, g) => (f(1), g(1)) end
```

### 72

The type moves y to the front and supplies x. The inner pattern needs y second.

L went from `(true, true)` to `waits`. P gives `waits`.

```
let (((f, y=g) : ?) : (y=(Int -> Bool), x=(Int -> Bool))) = ((fun n -> if n < 1 then true else f(n - 1)), y=(fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))
```

D went from `(true, true)` to `waits`. P gives `waits`.

```
case (fix (((f, y=g) : ?) : (y=(Int -> Bool), x=(Int -> Bool))) -> ((fun n -> if n < 1 then true else f(n - 1)), y=(fun n -> if n < 1 then true else g(n - 1)))) | (f, g) => (f(1), g(1)) end
```

### 410

The outer type puts z last. The pattern still starts with z.

L went from `(true, true, true)` to `waits`. P gives `waits`.

```
let (((z=f, (g : ?), x=h) : ?) : (?, (Int -> ?), z=(Int -> ?))) = (z=(fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)), x=(fun n -> if n < 1 then true else h(n - 1))) in (f(1), g(1), h(1))
```

D went from `(true, true, true)` to `waits`. P gives `waits`.

```
case (fix (((z=f, (g : ?), x=h) : ?) : (?, (Int -> ?), z=(Int -> ?))) -> (z=(fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)), x=(fun n -> if n < 1 then true else h(n - 1)))) | (f, g, h) => (f(1), g(1), h(1)) end
```

### 516

The middle x agrees. The outside moves z from first to last.

L went from `(true, true, true)` to `waits`. P gives `waits`.

```
let (((z=f, x=((g : (Int -> Bool)) : ?), h) : ?) : (?, x=(Int -> Bool), z=?)) = (z=(fun n -> if n < 1 then true else f(n - 1)), x=(fun n -> if n < 1 then true else g(n - 1)), (fun n -> if n < 1 then true else h(n - 1))) in (f(1), g(1), h(1))
```

D went from `(true, true, true)` to `waits`. P gives `waits`.

```
case (fix (((z=f, x=((g : (Int -> Bool)) : ?), h) : ?) : (?, x=(Int -> Bool), z=?)) -> (z=(fun n -> if n < 1 then true else f(n - 1)), x=(fun n -> if n < 1 then true else g(n - 1)), (fun n -> if n < 1 then true else h(n - 1)))) | (f, g, h) => (f(1), g(1), h(1)) end
```

### 524

The order x,y belongs to the inner type. The positional caller now sees y,x as written, even at argument 0.

D went from `(true, 1)` to `(1, true)`. P gives `(1, true)`.

```
case (fix ((((y=f, x=((g : (Int -> Bool)) : (Int -> Bool))) : (x=(? -> Bool), y=?)) : ?) : (?, ?)) -> (y=(fun n -> if n < 1 then 1 else f(n - 1)), x=(fun n -> if n < 1 then true else g(n - 1)))) | (f, g) => (f(1), g(1)) end
```

### 693

The inner open slots place z second, the whole places it first. The old L and D already disagree on which result comes first.

L went from `(1, true, true)` to `waits`. P gives `waits`.

```
let ((((f : ?), (g : (Int -> Bool)), z=(h : (Int -> Bool))) : (?, ?, (? -> Bool))) : (z=?, (Int -> ?), (Int -> ?))) = ((fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)), z=(fun n -> if n < 1 then true else h(n - 1))) in (f(1), g(1), h(1))
```

D went from `(true, 1, true)` to `waits`. P gives `waits`.

```
case (fix ((((f : ?), (g : (Int -> Bool)), z=(h : (Int -> Bool))) : (?, ?, (? -> Bool))) : (z=?, (Int -> ?), (Int -> ?))) -> ((fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)), z=(fun n -> if n < 1 then true else h(n - 1)))) | (f, g, h) => (f(1), g(1), h(1)) end
```

### 757

The two Bool annotations agree. Between them and the definition an Int return is required across a hole. At 0 the outside cast alone also fails.

D went from `true` to `true:Int:Bool`. P gives `true:Int:Bool`.

```
(fix (((((f : (Int -> Bool)) : (Int -> Bool)) : ?) : (Int -> Int)) : ?) -> (fun n -> if n < 1 then true else f(n - 1)))(1)
```

### 766

The inner pair leaves x first and the outer types put it second. Again the old positional and named results differ.

L went from `(1, true)` to `waits`. P gives `waits`.

```
let ((((x=((f : (? -> Int)) : ?), g) : (?, ?)) : ((Int -> Bool), x=(? -> Int))) : ((Int -> Bool), x=?)) = (x=(fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))
```

D went from `(true, 1)` to `waits`. P gives `waits`.

```
case (fix ((((x=((f : (? -> Int)) : ?), g) : (?, ?)) : ((Int -> Bool), x=(? -> Int))) : ((Int -> Bool), x=?)) -> (x=(fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)))) | (f, g) => (f(1), g(1)) end
```

### 852

In the elaboration g comes first and z=f second. The first component must return Bool on its way to g, which ultimately requires Int. P calls g second.

D went from `(1, 1)` to `(1:Bool:Int, 1)`. P gives `(1, 1:Bool:Int)`.

```
case (fix ((((z=((f : ?) : (Int -> Int)), ((g : (Int -> Int)) : (Int -> ?))) : ((Int -> Bool), ?)) : ((Int -> ?), z=(Int -> Int))) : ((? -> Int), ?)) -> (z=(fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then 1 else g(n - 1)))) | (f, g) => (f(1), g(1)) end
```

### 867

The outer type puts x first, while the inner pattern still wants it second.

L went from `(true, true)` to `waits`. P gives `waits`.

```
let (((((f : ?) : (Int -> ?)), x=g) : ?) : (x=(? -> Bool), (? -> Bool))) = ((fun n -> if n < 1 then true else f(n - 1)), x=(fun n -> if n < 1 then true else g(n - 1))) in (f(1), g(1))
```

D went from `(true, true)` to `waits`. P gives `waits`.

```
case (fix (((((f : ?) : (Int -> ?)), x=g) : ?) : (x=(? -> Bool), (? -> Bool))) -> ((fun n -> if n < 1 then true else f(n - 1)), x=(fun n -> if n < 1 then true else g(n - 1)))) | (f, g) => (f(1), g(1)) end
```

### 895

The elaboration has g first and y=f second. The second component must return Bool on its way to f, then Int across the hole. P calls f first.

D went from `(1, 1)` to `(1, 1:Bool:Int)`. P gives `(1:Bool:Int, 1)`.

```
case (fix (((y=((f : (? -> Int)) : ?), ((g : (? -> Int)) : (Int -> Int))) : ((Int -> Int), y=(Int -> Bool))) : ((? -> Int), ?)) -> (y=(fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then 1 else g(n - 1)))) | (f, g) => (f(1), g(1)) end
```

### Previously waiting

These six draws each changed in all three forms. Here R and B expand
exactly as above with calls in f, g, h order at 1. Each cell gives the new
result of one program. P agrees with L. In 405 the recursive g is checked
at Int and the branch around the call adds Bool in D. All three expose a
failed cast. The other 15 finish successfully.

**143**

    B = ((((y=((f : (Int -> ?)) : ?), g, h) : ?) : (?, (Int -> ?), (Int -> Bool))) : ?)
    R = (y=(fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)), (fun n -> if n < 1 then true else h(n - 1)))

| L | F | D |
|---|---|---|
| `(1, true, true)` | `(1, true, true)` | `(1, true, true)` |

**284**

    B = ((((f : ?), y=((g : ?) : (? -> Bool))) : ((? -> Int), ?)) : ?)
    R = ((fun n -> if n < 1 then 1 else f(n - 1)), y=(fun n -> if n < 1 then true else g(n - 1)))

| L | F | D |
|---|---|---|
| `(1, true)` | `(1, true)` | `(1, true)` |

**405**

    B = ((x=((f : (? -> Bool)) : ?), ((g : (Int -> ?)) : (Int -> Int)), ((h : ?) : ?)) : (?, (Int -> ?), (Int -> ?)))
    R = (x=(fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)), (fun n -> if n < 1 then 1 else h(n - 1)))

| L | F | D |
|---|---|---|
| `(true, true:Int, 1)` | `(true, true:Int, 1)` | `(true, true:Int:Bool, 1)` |

**817**

    B = ((z=(f : ?), ((g : (Int -> Bool)) : (? -> Bool)), x=(h : (Int -> ?))) : (?, ?, (Int -> ?)))
    R = (z=(fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then true else g(n - 1)), x=(fun n -> if n < 1 then true else h(n - 1)))

| L | F | D |
|---|---|---|
| `(true, true, true)` | `(true, true, true)` | `(true, true, true)` |

**907**

    B = ((y=((f : (? -> Int)) : (Int -> Int)), g, x=h) : (?, (Int -> Int), ?))
    R = (y=(fun n -> if n < 1 then 1 else f(n - 1)), (fun n -> if n < 1 then 1 else g(n - 1)), x=(fun n -> if n < 1 then true else h(n - 1)))

| L | F | D |
|---|---|---|
| `(1, 1, true)` | `(1, 1, true)` | `(1, 1, true)` |

**972**

    B = ((((z=((f : (Int -> Bool)) : (Int -> Bool)), ((g : ?) : (Int -> Int)), x=((h : ?) : (? -> Bool))) : (?, (Int -> ?), ?)) : ?) : ?)
    R = (z=(fun n -> if n < 1 then true else f(n - 1)), (fun n -> if n < 1 then 1 else g(n - 1)), x=(fun n -> if n < 1 then true else h(n - 1)))

| L | F | D |
|---|---|---|
| `(true, 1, true)` | `(true, 1, true)` | `(true, 1, true)` |

## What the outside casts do

I replaced only the `~casts` callback at Statics.FixF by an empty list and
replayed all four programs for every draw. The 120 changes all persist,
down to the printed result. No L, F, P, root type or error set differs from
the trial. There are **105** D differences from before, the original 80
plus 25 others that the outside step had concealed.

| D against before | Trial | Without outside casts |
|---|---:|---:|
| Same | 920 | 895 |
| To wait | 35 | 35 |
| From wait | 12 | 21 |
| Success to failed cast | 26 | 26 |
| Different failed casts | 6 | 21 |
| Different successful values | 1 | 2 |

I also changed the arguments of the outside calls from 1 to 0 for those
105 D draws. This keeps the checker and recursive definition but never
looks up a recursive name.

* A and B all get past the match at 0. C and D already differ at 0.
  The 35 new waits are in recursive lets inside the calls. The 12 old
  waits leave a case around a tuple, before the calls.
* E and H have a contribution from the outside casts in all 26 at 0.
  The example in E with argument 0 gives 1 before, 1:Bool:Int after and
  1 without the outside casts. At 1 the name goes through the checks
  anyway. F succeeds at 0 in all three versions.
* G and I still differ from before at 0, identically with or without
  the outside step. The step cannot be relied on to enforce all
  annotations when the labels differ.

### The 25 additional D differences

**15 changed cast results.** There is a real reason for a check at the
boundary. In `(fix ((f : Int -> Int) : ?) -> fun n -> "x")(0)` the
outside step preserves `"x":Int` as required by #3625 and the plain let.
Without it I get `"x"`. In the sample at 1 these 15 already have at least
one failed cast either way. The extra pass can add a check or avoid
showing a second failed cast. At 0 it distinguishes 14 of these 15
(580 is unchanged).

**9 stuck cases with repeated labels.** For example

    case (fix ((x=f,x=g):(x=?,x=?)):? ->
      (x=fun n -> if n < 1 then 1 else f(0),x=fun n -> 1))
    | (p,q) => p(1) end

Before and trial wait, without the step 1, P calling f gives 1. The
outside cast groups the two slots into one labelled field, and the
positional observer cannot take it apart. All nine have marks and all
nine get past the case without the step. I count this as poor error
recovery preserved by the trial.

**1 unmarked permutation, a fault.** Draw 215 is

    case (fix (((y=f,z=((g:Int -> ?):?)):(z=Int -> Int,y=Int -> ?)):?) ->
      (y=fun n -> if n < 1 then true else f(n - 1),
       z=fun n -> if n < 1 then 1 else g(n - 1)))
    | (f,g) => (f(1),g(1)) end

Before and trial (1,true), without the step and P (true,1). Reduce to

    case (fix ((y=f,x=g):(x=?,y=?)):? -> (y=1,x=true))
    | (p,q) => p end

Before and trial true, without the step 1, P returning f gives 1.
Changing the outer `?` to `(?,?)` gives the situation in G. The
`have_same_labels` guard compares known products, so a wholly unknown
type passes it. Casting back to `?` cannot undo the permutation.
The rule for the whole favours 1 in both cases.

I would retain the function check and require a reason to believe a
tuple cast preserves order and arity before publishing its result.
The missing property is that changing only an unused binder's inner
order must preserve a positional observation of the whole when all
components pass their checks. The existing generator draws 215, but
`unused_fix_is_its_body` observes the result through the **same** binder
again, which undoes the swap. The two constants above falsify that
property with the step and pass without it. I did not implement a new
casting policy or add a failing law to the suite.

| D draw | Before and trial | Without | P |
|---|---|---|---|
| 40D | `(1:Bool:Int, 1, true:Int:Bool)` | `(1:Bool, 1, true:Int)` | `(1:Bool, 1, true:Int)` |
| 108D | `(1, true:Int, 1)` | `(1, true:Int:Bool, 1)` | `(1, true:Int, 1)` |
| 112D! | `waits` | `(true, 1)` | `(true, 1)` |
| 189D! | `(true:Int:Bool, true:Int:Bool)` | `(true:Int:Bool, true)` | `(true:Int, true)` |
| 192D! | `waits` | `(1, 1, true:Int)` | `(1, 1, true:Int)` |
| 215D | `(1, true)` | `(true, 1)` | `(true, 1)` |
| 278D! | `1:Bool` | `1:Bool:Int` | `1:Bool` |
| 331D! | `(1:Bool, true, true:Int)` | `(1:Bool, true, true:Int:Bool)` | `(1:Bool, true, true:Int)` |
| 368D | `(true:Int, true)` | `(true:Int:Bool, true)` | `(true:Int, true)` |
| 370D! | `waits` | `(true, true:Int:Bool)` | `(true, true:Int)` |
| 425D | `1:Bool` | `1:Bool:Int` | `1:Bool` |
| 445D | `1:Bool` | `1:Bool:Int` | `1:Bool` |
| 459D | `(1, true:Int, true)` | `(1, true:Int:Bool, true)` | `(true, 1, true:Int)` |
| 519D | `(true:Int, true:Int, 1)` | `(true:Int:Bool, true:Int:Bool, 1)` | `(true:Int, true:Int, 1)` |
| 550D! | `waits` | `(true:Int, 1)` | `(true:Int, 1)` |
| 562D | `(true:Int, 1)` | `(true:Int:Bool, 1)` | `(true:Int, 1)` |
| 580D! | `(1, 1:Bool, 1:Bool:Int)` | `(1, 1:Bool, 1:Bool)` | `(1, 1, 1:Bool)` |
| 594D | `1:Bool` | `1:Bool:Int` | `1:Bool` |
| 604D | `1:Bool` | `1:Bool:Int` | `1:Bool` |
| 617D! | `waits` | `(true, true)` | `(true, true)` |
| 645D! | `(true:Int, true:Int)` | `(true:Int:Bool, true:Int)` | `(true:Int, true:Int)` |
| 675D! | `waits` | `(true:Int, true)` | `(true:Int, true)` |
| 783D! | `waits` | `(1, true)` | `(1, true)` |
| 849D! | `waits` | `(true, true)` | `(true, true)` |
| 884D! | `waits` | `(1, 1)` | `(1, 1)` |
