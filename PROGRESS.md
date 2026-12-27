# #3676, round 1: where it stands (2026-12-27, UNFINISHED)

This file is for the hand-over only and goes before the merge.

**Two things are open, see "Open faults": the new law `normal_form_is_final`
fails, and some types of 20 to 30 entries still take too long. The quick suite
is red at this commit.** `1a07aa2b0d`, one commit before, has neither the new laws
nor their failures.

## The rule for sharing

An entry of a recursive type is worked out once for each type, under the type's
own name and parameters, where an entry it refers to stays a reference; so what is
found depends on no path that leads to it.

- Finding a head follows only the references that the head needs. Coming back to an
  entry on the way is the error.
- An entry that leads back to itself below a constructor is a recursive type. Its
  normal form is the projection `T.a`, unfolded one step at a time. This is another
  form of the result than the pull request had (`rec U -> ...` for each path).

It is in `src/language/term/Typ.re`, "ENTRIES OF RECURSIVE TYPES".

## Counts

Blocks run by statics (`bench/scaling`), old = `290c58fb20`. "Stopped" is the
check's own stop on growth.

| family | old | new |
|---|---|---|
| doubled entries, closed, n = 4 / 64 | 440,495 / 191,288,278 (n^2.69) | 489,719 / 65,684,536 (n^2.09) |
| of a hole, n = 4 / 8 | 1,199,587 / 28,213,187 (stopped) | 494,776 / 1,242,107; n = 64: 66,129,321 (n^2.09) |
| of a variable, n = 4 / 8 | 1,322,263 / 30,982,471 (stopped) | 487,079 / 1,225,672; n = 64: 65,786,983 (n^2.09) |
| all entries refer to all, n = 2 / 4 | 370,630 / 6,279,994 (stopped) | 286,747 / 1,204,086; n = 16: 106,885,463 (n^3.69) |
| a mistake at each level, n = 4 / 8 | 786,199 / 11,241,566 (stopped) | 603,121 / 2,364,558; n = 32: 73,342,181 (n^2.77) |

"All to all" has a text n^2 long, so n^3.69 is within quadratic in the text; it is
held at 4. "A mistake at each level" is held at 3: statics judges the type at each
level, and its chain of heads goes through all the levels.

`test/Test_TypWalk.re` has six such programs. The new code passes all six. The old
code fails five by the count; the closed chain passed there too.

## Items

- **F1, F2**: done for the families above (`027cc17866`), but see open fault 2.
- **F5**: done (`a243ea1f9a`): judged again once, at the outermost recursive type.
- **Scaling families**: done (`1a07aa2b0d`).
- **F3**: in this commit, unfinished. `entry_has_error_iff_head_needs_itself` is a
  short definition over random chains and circles (up to 8 entries quick, 40 slow)
  and wants each mark on its own circle. Its quick half passes at seed 42; its slow
  half did not finish. The marks law draws circles of 1 to 6 entries and passes in
  full at seed 42. Neither has been run against the old checker yet.
- **F4, F6**: the reviewer's commits are in. The new `| _ =>` arms are not audited.
- **F7**: not started. `docs/parameterized-types.md` and `TypWalk.rei` still name
  `Typ.pick_entries`, which is gone.

## Open faults

1. `normal_form_is_final` (new: a normal form equals its type and is its own normal
   form) fails, quick and slow, at seed 42. Not looked into: the code or the law
   can be wrong.
2. The slow circles law (up to 40 entries) got stuck. Of 48 random programs of the
   same shapes (10, 20 and 30 entries, through `hazel analyze`), at least 11 were
   stopped at 12 s, with and without a parameter; the ones seen had 20 or 30
   entries. Cause not known, nor whether the old code does the same.

## What was run

- At the F5 edits, before the new laws: quick suites Statics.Kinds, Statics.Marks,
  TypeEquality, Typ, TypeLoops, Statics.*, Evaluator.* pass.
- At `027cc17866`, before F5: slow laws of kinds (cases 0-7) at seeds 7, 42, 2026, 5.
- At this commit: `dune build @check` and formatting pass.

## Left

1. The two open faults; then F3 against the old checker, with seeds.
2. F7, the audit for F4, a last look at `Kinding.rei`.
3. `origin/pbt/errors-stay` has moved (`ef4e5a07de`); not merged.
4. Not run yet: the whole quick suite, `make ci-check`, `make ci-test-perf`,
   `bench/perf-compare.sh` (counts), and the laws of kinds, marks and preservation
   in full at seeds 7, 42 and 2026 on the final code.
5. Trash the old copy in `$TMPDIR/base`; remove this file.
