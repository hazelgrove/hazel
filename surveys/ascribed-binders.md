# The types on a binder: one rule for `let`, `fix`, `fun` and `case`

Branch `finish/ascribed-binders`, on #3687 (7b26396a03). "Before" is that
commit, "after" is the trial.

## The rule

1. In a binder `(p : T1) : T2`, the names of p get their types, and their places,
   from T1 alone.
2. T2 is the type of the whole, and a value goes through T2 and then T1 on its
   way to the names.

As typing, matching and evaluation:

    p <= T1 -| G        T1 ~ T
    ----------------------------        v matches (p : T1)  iff  (v : T1) matches p
    (p : T1) <= T -| G

    fix (p : T) -> e   steps to   e, with x := (let p = fix (p : T) -> e in x)
                                  for each name x of p

`fun`, `case` and the plain `let` had this rule already. A recursive
`let p = e in b` is `let p = fix p -> e in b`, so it needs no rule of its own.

## Is the hypothesis right?

Yes for the names, and nothing has to be merged. One point has to be added.

**The cause.** The checker had the rule: it types the names of a `fix` as those of
a `let`. The evaluator did not. Its `fix` took ALL types off the binder before it
unpacked the names (`Pat.without_types`). So elaboration had to put the inner
types back, merged into the type of the whole (`StaticsBase.names_typ`, #3625).
That merge arranged the pattern a second time, against another type, and a name
got the place of another.

**Not the cause.** That a label unknown to the type goes to the `?` only makes the
fault visible: two types then place one label differently. A `let` lives with that
rule, as each type arranges only what stands directly inside it.

**What has to be added.** "T2 says only what the whole is" would lose T1 for
whoever calls a `fix` from outside. `(fix ((f : Int -> Int) : ?) -> fun n -> "x")(0)`
would give `"x"`, and no longer `"x" : Int`, against #3625. So the value of a
`fix` that a person writes goes through its binder's types once, outside of the
recursion, and back to T2. This is left out where the types label a tuple
differently: it could not come back.

**The papers.** Hazel's docs and comments name POPL 2019, PLDI 2021 (livelits) and
OOPSLA 2023 (Peanut). I could not read them or the POPL 2024 paper on marking:
the network refused the files. So the rule is checked against the code and the
laws, not against a paper. The co-authors may know at once whether it is theirs.

## What changes

The first four are worse, or can be seen as worse. Types and errors are the same
before and after in every row.

| Program | Before | After |
|---|---|---|
| `let ((g, a=(f : Int -> Int)) : ?) : (a=?, ?) = (a=fun n -> f(n), fun s -> if s == "" then "" else g("")) in g("x")` | `""` | waits, as the plain `let` does before and after |
| `let (((f, y=g) : ?) : (y=Int -> Bool, x=Int -> Bool)) = (…, y=…) in (f(1), g(1))` | `(true, true)` | waits, as the plain `let` does |
| `(fix (((f : Int -> Bool) : Int -> Int) : ?) -> fun n -> if n < 1 then true else f(n - 1))(1)` | `true` | `true` fails at `Int`, as with the plain `let`; the binder has an error |
| `case (fix (((y=f, x=(g : Int -> Bool)) : (x=? -> Bool, y=?)) : ?) : (?, ?) -> (y=…1…, x=…true…)) \| (p, q) => (p(1), q(1)) end` | `(true, 1)` | `(1, true)`: the order of the definition, no longer that of a type inside the binder |
| `let ((f : ?, y=((g : ?) : ? -> Bool)) : (? -> Int, ?)) : ? = (…, y=…) in (f(1), g(1))` | waits | `(1, true)` |
| `label_placed_twice`: `(fix ((a, b, x=c) : (Int -> Bool, ?, Int)) : (?, Int -> Bool, Int) -> …) : (?, ?, x=?)` | the elaboration has another type than the program | the same type |
| #3625: `(fix ((f : Int -> Int) : ?) -> fun n -> "x")(0)` | `"x"` fails at `Int` | same |
| #3625: `let (f : Int -> Int) : ? = fun n -> if n == 0 then "x" else f(n - 1) in f(1)` | `"x"` fails at `Int` | same |
| #3625: `let ((f : Int -> Int) : ?) : Int -> String = fun n -> if n == 5 then f(0) else 1 in f(5)` | `1 : String : Int`, two errors | same |
| #3625: `let ((f : Int -> Int), g) : (?, ?) = (fun n -> if n == 0 then "bad" else f(0), fun x -> x) in f(1)` | `"bad"` fails at `Int` | same |
| `(fun ((x : Int) : ?) -> x)("s")`; `case (1, 2) \| ((x : Int, y) : (?, ?)) => x + y end` | `"s"` fails at `Int`; `3` | same |

All of #3625's tests pass unchanged but two. These two are the first row, as a
`let` and as a `fix`. They expected `""`, and now expect that it waits.

**1,000 random binders** (one to three names; one to three types on the whole, up to
two on each name), before against after, each as three programs. Types and errors
never differ. Results:

| | same | value, now waits | waited, now a value | value, now fails | other |
|---|---|---|---|---|---|
| recursive `let` | 972 | 16 | 12 | 0 | 0 |
| `fix` under a `let` | 988 | 0 | 12 | 0 | 0 |
| `fix` called directly | 920 | 35 | 12 | 26 | 7 |

Of the 16, 7 have no error. Of the 26, 3 have none, and I read two of the 26 and
the one changed value: there the binder's own types disagree behind a `?`. I did
not read the rest of the last row one by one.

## Cost of a recursive call

Steps and nodes for 200 calls. One type on a binder, or none, costs what it did.

| Binder | Before | After | More per call |
|---|---|---|---|
| `f : Int -> Int` | 18,532 / 2,630 | 18,532 / 2,630 | 0 / 0 |
| `f : ?` | 20,925 / 3,019 | 20,925 / 3,019 | 0 / 0 |
| `(f : Int -> Int) : ?` (#3625's check box) | 21,127 / 4,629 | 25,727 / 6,232 | 23 / 8 |
| `(f : Int -> Int) : ? -> ?` | 21,127 / 4,630 | 25,727 / 6,233 | 23 / 8 |
| `((f : ? -> Int) : ?) : Int -> ?` | 18,532 / 2,633 | 25,727 / 6,233 | 36 / 18 |
| `fix ((f : Int -> Int) : ?)` | 21,116 / 4,625 | 25,726 / 6,432 | 23 / 9 |
| `let g : Int -> Int = fix (f : ? -> ?)` | 20,722 / 3,031 | 25,342 / 4,438 | 23 / 7 |
| `(e : Int -> Bool, o : Int -> Bool)` | 27,361 / 4,244 | 27,361 / 4,243 | 0 / 0 |
| `((e : Int -> Bool), o) : (?, ?)` | 29,471 / 7,246 | 29,471 / 7,846 | 0 / 3 |
| `((e : Int -> Bool), (o : Int -> Bool)) : (?, ?)` | 30,571 / 8,452 | 30,571 / 9,653 | 0 / 6 |
| `((x=(e : Int -> Bool), y=o) : (x=?, y=?)) : (y=?, x=?)` | 29,471 / 7,253 | 29,471 / 8,851 | 0 / 8 |

The merge was the cheaper one: it joined two casts into one, once. Now a call does
the cast from the whole to the name, as the rule says. Types on the inside that
say what the whole says already are dropped, so they cost nothing.

The performance report, against dev, has no count that changed by more than 0.1%:
its programs have no such binders.

I tried a shortcut for a single name (bind it to `d : T1` directly, 5 steps and 13
nodes less per call). It is wrong: the variable lookup takes such a cast as
finished, and `(fix (f : ?) -> fun n -> if n < 1 then 1 else f(n - 1))(1)` got
stuck. Laws 1 to 3 below and the full suite did not see it; law 4 does.

## Laws

`test/statics/Test_Statics_Binders.re`: 1,000 binders at each of the seeds 1, 7, 42,
73 and 99. The binders have labels that the types know or not, repeated ones, and `?`.

1. `elaboration_keeps_types`: the elaboration has the type of the program, whatever
   types are on the binder.
2. `unused_fix_is_its_body`: a `fix` whose body does not use its names is its body
   (same type, errors, result).
3. `idle_recursion_is_a_let`: a recursive `let` whose names are never looked at is
   the plain `let`.
4. `unrolls`: a recursive `let` is the `let` of its definition with the names bound
   once more.

After: all four hold at all five seeds. Before: all four fail at all five seeds.
`Test_Statics_ElabTypes`' law on recursive binders lost its exception too, and its
generator the two restrictions that came with it.

Limits. Law 2 compares only the type where a label is repeated, which is an error
(some 150 of 1,000 binders). A result that waits is compared as "waits".

## The code

Deleted: `names_typ`, `Pat.without_types`, and the checker's exception. Added:
`without_idle_types` (the cheap case stays cheap) and `casts_around_fix` with two
helpers (T1 seen from outside). The source is about as long as before, so the gain is
one rule and not fewer lines. The four laws add about one second to the quick suite.

## Questions for the designer

1. **The partly labelled tuple behind a `?` now waits.** I recommend to accept it: the
   plain `let` always did. If it should match, it should for every binder.
2. **Should a `fix` called from outside go through T1?** I recommend yes, for #3625.
   Without it `casts_around_fix` and its helpers go (some 90 lines), and
   `(fix ((f : Int -> Int) : ?) -> fun n -> "x")(0)` is `"x"`.
3. **Types inside others cost 23 steps more per call.** I recommend to accept it. It is
   only so where a binder has two different types. A cheaper way needs the lookup to
   know that a cast around a fixpoint is not finished.
4. **`fix (p : T2) -> e` checks e against T2 refined by what p writes**
   (`refined_by_binder`, some 200 lines). By the rule T2 alone would do. I recommend
   to try it next, on its own: it changes errors. Not tried here.
5. **An older fault, not of binders:** `let v : (poly p -> (x=Int)) = 1 in v`. The value
   put into a tuple of one is recorded with the type of the whole. It is pinned as a
   known fault (`lifted_value_under_poly`). I recommend a repair of its own.
