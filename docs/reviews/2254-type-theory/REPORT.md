# Type theory of #2254: interim report

Checked at 8a8f15c8e7. This is unfinished work, pushed so that it can be read.
Nothing in `src/` or `test/` is changed. `repair-idle-arguments.diff` is a
proposal, not applied.

## Counterexamples, the most serious first

1. **The type checker overflows the stack on a valid program** (`programs/m1.hz`;
   also `c1`, `c2`, `m4`). `Typ.re:4053` (`met_before`), `4120` (`sides`).

       type F(a) = [poly p -> [poly q -> F(p)]] in
       let x : F(Int) = [] in
       let y : [poly p -> F(Int)] = x in
       1

   Code: stack overflow; the like pair `c1` did not end in 45 s with a very large
   stack. Reference: consistent (`c1`, run). For `m1` by hand: `a` is never used,
   so both are `X = [poly _ -> X]`. Cause: a side that is not itself a call is
   compared as written, with its idle arguments, and those name a new `poly`
   variable at each step. No pair comes up again, and nothing counts as growing.
   Repair: `repair-idle-arguments.diff` puts `?` for idle arguments in both sides.
   With it the four programs check, and 2,829 existing tests pass (selections
   `Typ`, `Statics.*`, `Evaluator.*`). A limit on the length of `assumed` would
   be a further safeguard; not tried.

2. **A valid program is refused** (`programs/r1.hz`). `Typ.re:3520`, `4078`.
   `F(b) = [poly p -> (b, F(p))]` and `G(b)`, which is F with one call written
   out: F(Int) and G(Int) count as different. They are equal by construction, and
   the pairs repeat up to the name of the bound variable. The code takes each new
   name for a changed argument and stops at its limit. Repair: compare pairs up to
   renaming the variables bound on the way. Not tried; the name given to an
   assumed pair must then not leave the scope of those variables.

3. **The limit on work does not bound the time** (`programs/slow.hz`).
   `Typ.re:3519`. One meet takes 3.8 s and the work counter reaches 245,149,
   against a limit of 20,000. (That counter also counts reductions.) The command
   line takes 5 s, a trivial program 2 s. The cause is not settled.

4. **`is_more_precise` is not transitive.** `Typ.re:4739`. With
   `G(a) = + N + C((G(?), ?))` and `H(a) = + N + C((H(?), a))`, code says
   G(?) <= H(?) is false; reference says true, as both are `X = + N + C((X, ?))`.
   Typ.rei says that such cases can be missed. No wrong `true` was seen.

5. **`normalize` loses a projection from a parameter** (`programs/norm3.hz`).
   `Typ.re:2523`. With `F(a) = + N + C([a.y])`, `F((x=.., y=[Int]))` normalizes to
   `+ N + C([?])`; reduced by its head it has `[[Int]]`. The callee is normalized
   first, where `a.y` is `?`. Statics marks `a.y` in the definition, so only
   programs with an error are concerned. Repair: apply before normalizing the callee.

6. **`(rec R -> ?)(_)` is accepted at kind `?` but is a type function**
   (`programs/k1.hz`). `Typ.re:2242`. It is not consistent with Int, while `?(_)`
   and `(rec R -> ?)(Bool)` are. Repair: look through a `rec` whose body is a hole.

## Properties

| Property | Verdict | How known |
|---|---|---|
| Equal or consistent only if the unrollings are | holds where tested | no wrong yes, enumerated and random |
| Consistent whenever the unrollings are, regular recursion | holds where tested | 50,832 pairs equal by construction, none missed |
| The same, passing on a `poly` variable | does not hold | 2 |
| A parameter said not to matter does not | holds where tested | reference, both ways; `a.x` counts as whole, as documented |
| Answers independent of names, order, aliases, writing | consistency: no difference seen | each question asked again in other words |
| The meet terminates | does not hold | 1; bounded but slow in 3 |
| The meet is symmetric, idempotent, greatest | holds where tested | `is_meet` in Model.re |
| `is_more_precise` is a partial order | not transitive | 4 |
| Assumptions used only at the same pair | no wrong use seen; too strict | 1, 2 |
| Kind check terminates, one kind | holds but for 6 | about 970,000 random types in the last run |
| Wrong arity or kind does not reach the meet | holds where tested | same run; loops set apart |

The full enumeration (2,304 pairs of definitions, 78,624 comparisons) has no
disagreement. Random runs are cut off by time. Growing recursion is only checked
to a bounded depth.

## Proofs in outline

- **An idle argument never shows.** Let two uses of F agree on the parameters that
  matter. By induction on n their unrollings agree to depth n: outside recursive
  calls the body has only parameters that matter; in a call, an argument at a
  place that matters has only such parameters, so the calls agree there again,
  and to depth n - 1. Conversely, by induction on the round in which a parameter
  comes to matter, a finite path leads to where it is used. This leaves out
  projections (`a.x` counts as whole) and loops.
- **A yes is right.** The pairs assumed on the way are closed under one step of
  unrolling, and only contractive types unroll, so each step passes a type former:
  they are a bisimulation up to `?`. For the shortcut through two definitions I
  read the argument in the comment at `by_definitions` and tested it; I have no
  proof of my own.
- **Termination fails** (1). The argument "finitely many pairs" needs finitely many
  texts of the sides. Idle arguments and new `poly` names give infinitely many.
- **Kinds.** `judge` goes down the type, each object once. Parameters have kind
  Type, so reducing a judged type creates no new kind of redex and ends. That a
  `rec` body seen with its own name at `?` gives the kind is right as a name can
  only take the kind of the body's head, or be the head, which is a loop.

## Files

- `TypReference.re`: the short reference (120 lines). Could go in `test/`; with
  its small enumeration (8,100 questions) it took 1 s and agreed with the code.
  A larger run of this short version gave no output and is not counted.
- `Model.re`, `Bridge.re`, `Run.re`, `dune.example`: the full reference and the
  harness behind the numbers. They need `Typ.usage` exported from Typ.rei.
  `Run.re` calls the short reference `Small`.
