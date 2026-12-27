# The reading of the tests: #3649 (every form of the syntax is drawn)

Head `c3cd5b5c6b8c`, base `perf/read-from-scratch`. "Base" below means that branch;
`dev` itself was not run. "Tried" means run here, "read" means from the code only.
The reading was cut short: **none of the pull request's repairs was taken out**.

## For the maintainer, worst first

**1. An excuse hides whole programs that are fine.** The read-back test stops
checking a program when a signature holds a certain kind of leftover piece, meant
for a missing `;`. It does not ask whether a `;` is missing:

```
x : {type T; let a = 1}
```

This has every `;`, is excused, and would pass. Of 62 excused random draws, 54 pass
the whole test, and any other mistake in them goes unseen. **Too wide.**

**2. The read-back test fails on programs the CI seed does not draw.** Printing an
unfinished program can change what it means. Smallest ones (head and base):

```
x : w {type
(?) Void
```
```
y : {let (_ = _) let
```

**3. One such fault is new with this pull request** (`?` can now be a module name):

```
{module ? "a" "b"
```

It prints as `{ module ?  ("a"  "b")`. Base reads its print back correctly.

**4. In the quick run, "casts sit at the right entry" is tried on 2 random
programs** (before: 3 larger ones). At seeds 1, 7, 42 at most one of them had a
module and none a signature. Two of the repaired faults are of this kind.

**5. "All forms are drawn" is true at seed 42 only.** At seeds 1, 2, 3 and 7 the
coverage test fails; 1 to 6 operators such as `*.` are not drawn.

**6. No quick random test noticed the editor's parser reading `**.` as `*.`**
(planted). Full runs and hand-written examples did.

**7. Three planted mistakes that nothing noticed** (table below). I did not find a
program on which they behave differently, so they may be harmless changes.

The mistakes the pull request is about, a dropped type in `module M : T`, were
noticed by random tests in each place I planted them.

## Planted mistakes (tried, seeds 1, 7, 42)

"Quick" and "full" are the random tests. Planted one at a time.

| Mistake | Quick random tests | Full random tests | Hand-written examples |
|---|---|---|---|
| Menhir grammar drops the type in `module M : T` | print/read-back (all seeds), parsers agree (7, 42) | both (all seeds) | yes |
| Menhir conversion drops it | **only the new signature law** (all seeds) | only that law | yes |
| `MakeTerm` drops it | parsers agree (7, 42; not 1) | parsers agree, typed read-back, segment fixpoint (all seeds) | yes |
| printer drops the type of a `type` member | print/read-back (all seeds) | also segment fixpoints | yes |
| `MakeTerm` reads `**.` as `*.` | **none** | typed read-back (all), parsers agree and print/read-back (1, 7) | yes |
| printer drops the parentheses around a module name's type (`paren_typ_assoc_at` in `parenthesize_mpat`) | **none** | **none** | none |
| printer drops `paren_item_typ` for a signature's `type` member | **none** | **none** | none |
| `ModuleHelpers.signature_label` drops a signature module's type | **none** | none at seed 7; at 1 and 42 three printing groups were cut off | none |

For the last three the quick suite passed (10,464 tests). The full run of the
entry law was not made for the two printer ones. Which property should see them,
and with what change, is **not worked out**.

Not run: the printer dropping the colon (my patch did not build, the fixed one was
not rerun); the Menhir conversion turning `*.` into `**.`; and all repairs of the
pull request (two were started and cut off).

## Stricter tests on this branch (tests only, one commit)

* `ReadBack`: a program is excused only if the print also **adds** a `;`, and then
  the print must hold still. **It passes at seeds 7 and 42 and fails at seed 1**
  (full, 200 cases) on a real change of meaning (fault F3 below). CI runs seed 42.
  Whoever repairs that fault, or excuses it by name, turns it green.
* `Statics.Modules`: the drawn type is now inside a list, so there is always an
  error, and the test demands it. Passes at 1, 7, 42 (before: the marks were empty
  on both sides in 4 of 8 quick cases).

Neither was run against planted mistakes: I have not shown that either catches
more. They add no cases; each pair of tests took about 1 s (module) and 11-25 s
(read-back, quick and full together).

## Faults, with where they come from

* **F1** (item 2), also `(x zz@<Int>` / `==. x` on two lines, and
  `x : {type ? = (?) let`. Head and base fail alike. In the unfinished-form
  printing that predates this pull request; the line of code was not traced.
* **F2** (item 3). Passes on base. `{module x "a" "b"` fails on both, so the fault is
  old; this pull request's `ExplicitHole` in the `MPat` sort (`Form.re`) is the
  likely way `?` now reaches it (read, not confirmed by taking it out).
* **F3**, head only tried (base not):
  ```
  (type A(?, ^w^, ?) =
  { module ^w^;
  let ^o^;
  let _ !!!; type o^o =
  Void; let ?; let ?; let `x`; let _;
  let $_$ }
  in () @ `x`).
  (test
  ?
  end ++ (x=_))
  ```
  The print reads `let _ !!!; type o^o = Void` as `let (_ !!!; type o^o = ? Void)`.
* **F4**: the full `Format reading` test fails at seed 1 with nothing planted:
  `"1 ; let a = : ,\nT\nT ) "` at width 6 gains a blank line. Base not tried.

## 1. The approach

**The promise** (read): "a mistake in any form of the syntax is noticed by a random
test, and the faults this turned up are repaired."

**What would make a reader believe it**, and what is there:

| Needed | There | Gap |
|---|---|---|
| every form is drawn | `Grammar`: the Menhir and Printed quick samples together | it counts constructors over the *union* of four samples, so a form may reach one law only; only at seed 42 (below) |
| every form, in every position, is judged by something independent | two parsers agree (30 quick); print and read back (60) | the signature law asks the Menhir conversion about itself |
| the conversion keeps what it is given | new: a signature keeps its members' types | signatures only; nothing of the same kind for modules, patterns, expressions |
| unfinished programs print so that they read back | `ReadBack: typed invalid input` | 6 quick cases; half of all cases are only asked not to crash in one print; it fails on small programs (below) |
| casts sit at the right entry | `An entry is of the program's expression` | 2 quick programs, hardly any with a module |
| the seven repairs stay repaired | examples by hand (read) | whether a random test would find any of them again was not tried |
| a mismatch is not lost in a module | new: module and let report the same | compares two paths of Statics with each other; if both lose it, it passes |

## 2. The inputs (tried: counted in the laws, seeds 1, 7, 42)

* **"All 145 forms are drawn" holds at seed 42 only.** With the replayed seed set to
  1, 2, 3 or 7, `Grammar` fails: 1, 3, 6 and 5 forms are not drawn, all but
  `Filter(..)` operators (`IntOp(Times)`, `FloatOp(Plus)`, ...). CI runs 42, so the
  test is stable there. The 9 forms at `[@weight 0]` are never drawn (`ProofObject`,
  `ProofOfType`, `TypTuple`, the grout forms).
  The replay itself is faithful: its 60 `roundtrip` draws are the law's (tried).
* **The new signature form, `module M : T`**, per quick run: parsers-agree 0-2 of 30,
  print-and-read-back 1-2 of 60. Full: 1-5 of 100, 28-31 of 1,000.
* **Module/let mismatch:** the marks are empty on both sides for 4 of 8 quick cases
  and 38-44 of 100 full ones (the law then compares nothing with nothing). The
  program is fixed, only the expected type is drawn.
* **ProgramEntries, random programs, quick:** 2 programs of size 1 (before: 3 of
  size 2). At the three seeds 0 or 1 of them had a module, none a signature.
  Full: 356-360 of 500 with a module, 82-98 with a signature.
* **Remembering comparisons, quick:** 50 cases (before 200); 3-4 of them have a
  module item, 2-5 a signature module. The new "members" law: 50 quick, 25-29 and
  6-18.
* **The signature conversion law, quick:** 20 types, 18-19 different, 14-16 of 26
  head forms. 3-5 of the 20 are changed by conversion, which the law allows for.
* **Read-back of typed invalid input** (2,000 draws of the quick generator and 400 of
  the full one a seed): 47-52 % are asked only not to fail in the one-line print
  (they are unfinished), and those are then compared over several lines, where
  line breaks excuse 3-9 %. Another 0.3-1.5 % are compared by nothing. A signature
  with two or more items, where the new exception applies, is in 3-5 %.

Not measured: Delete against Backspace and selections (this pull request changes no
editing action).

## 3. The exceptions

### E1. New: `missing_signature_separator` (test/Test_ReadBack.re). **Too wide.**

Text: "The term does not say which separators are missing. Printing a semicolon can
change the sort of a piece in the next item's hole." When a signature item after the
first is one of five kinds of hole, the law asks only that the print can be read.

* **How many** (tried): 12-20 of 2,000 quick-generator draws, 0-6 of 400 full.
* **What else it excuses** (tried): of the 52 excused draws of the three quick
  samples, **46 pass the whole law**; of the 10 full ones, 8. The whole program goes
  unchecked, so any other fault in it passes too.
* **It does not ask whether a `;` is missing** (tried): `x : {type T; let a = 1}` and
  `x : {module M : {type T; let a = 1}}` have every `;`, are excused, and pass the
  whole law. A definition written in a signature is an ordinary mistake of a user.
* **The behaviour excused:** for a program with a missing `;` that changes meaning
  when printed: tolerable (rare, unfinished code). Example excused and really
  failing: `y : {let (_ = _) let`.
* **Narrow it:** tried in part, see "Stricter tests" above. A real repair needs the
  term (or the completion record) to say which `;` were missing.

### E2. Layout changed the completion (from #2903). Narrowed here, justified.

The named tests now fail on it (`on_layout` defaults to `fail`). In the random law it
excuses 26-31 of about 970 unfinished quick draws and 8-17 of about 200 full ones.

### E3. Unfinished and stray-keyword programs: only "no crash" (from before).

Unchanged. Half of the draws. No second print of an unfinished program is checked.
Verdict: too wide, but not this pull request's.

### E4. The quick counts and sizes that ask for less than before (read, counted above)

normal form 300 to 200, shadowing 300 to 140, remembering 200 to 50,
random programs for entries 3 of size 2 to 2 of size 1. The full runs keep their
numbers. The entries one is the weakest: two programs can hardly show anything.
Verdicts: entries **not justified** (move to more, smaller programs); the others
tolerable for time (which I did not measure).

### E5. A module in a printed unfinished program (the repair is incomplete)

Found while counting, without any planted mistake (tried, head and base):

```
{module ? "a" "b"
```

At the head the read-back check fails: it prints `{ module ?  ("a"  "b")`, which puts
the two strings in one. Base passes it. `{module x "a" "b"` fails the same way on
both, so the fault is old and this pull request extends it to `?` (and `1 "b"`), now
that `?` can be a module's name. Rare, unfinished code: tolerable.

### E6. The law fails on small programs that the runs in CI do not draw

With the law's own two checks on each of these (tried, head and base), all fail at
both unless said:

```
(x zz@<Int>
==. x
```
```
x : w {type
(?) Void
```
```
y : {let (_ = _) let
```
```
x : {type ? = (?) let
```

Draws of this kind: 2-3 of 2,000 (quick generator) and 0-2 of 400 (full), not excused
by E1. So the law is red for some seeds and sizes, without this pull request.

## What I did not try

* Taking out any repair, and so whether random tests notice their return.
* A smallest law or generator change for the unnoticed mistakes and for item 4.
* `dev` itself; the whole quick suite, `ci-check` and the budgets with my commit
  (the test format check passes, and the two changed groups were run).
* Delete against Backspace, selections, probes: this pull request changes no editing.
* Time added to or taken from the quick suite.
