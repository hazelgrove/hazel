# Seven conflicting pull requests: what is still needed

Evidence only. Nothing is merged or repaired.

States tested: base = c7ced46152 (origin/finish/2900-on-line), cut6 = origin/cut/6-second-name (5786aec84c),
sort = origin/labels/1-sort (540148f05c), f3287 = origin/finish/3287 (704f3d3906), dev = 28de881456.

| PR | What was run, and what it gives there | Still needed | Rest, and where to make it |
|----|----------------------------------------|--------------|----------------------------|
| #3164 | Reversed labeled tuples in a value, pattern and function argument, 125 to 2000 fields. dev: 188 s (value), 131 s (function), over 300 s (pattern, stopped) at 2000. base, sort, f3287: 5 to 8 s at 2000; 8000 fields 16 to 17 s on sort and f3287. | nothing | none |
| #2770 | Its tests ported to base: 38 fail. Faults below. | a part | base; about 250 to 350 source lines (estimate) plus tests |
| #3112 | Its tests on base: 40 fail. `let x = 1e-3 in x` runs as `1e - 3`, "1e isn't a valid token". | all | base; 277 source lines in 11 files, 5 conflict |
| #3216 | Its tests on cut6: 18 fail, the others pass, among them typing a case among members. | a part | cut6; see below |
| #3122 | Toggle on a `module` header places one probe on the `{...}` value, not one per member. | all | cut6; 4 source lines, one conflict, about 95 test lines |
| #3084 | The issue's program substitutes to `let N' = { type U = Bool } in`. | all | cut6; 17 source lines in 2 files, apply without conflict (not built) |
| #3184 | Go to definition on M.x, M.T and 11 more cases has no site; highlighting does not link M.x to its binding. | all | cut6; about 220 source lines, all 7 files conflict |

Sentence to close #3164 with: Reordering now goes through `TupleEntry.arrange`, and a 2000-field reversed
labeled tuple that takes dev over two minutes runs in about 6 seconds on origin/labels/1-sort and
origin/finish/3287.

## #2770, fault by fault (base)

| # | Fault | On base |
|---|-------|---------|
| 1 | Folded constructor in a sum type becomes BadEntry (3 or 4 static errors) | needed |
| 2 | Folded subterm read as a hole: tuple and dot labels, negated literal pattern, derivation sorts, module pattern, Mod and Sig sorts | needed. Exp, Pat, Typ now keep folds as `Projector` terms, so this is a rewrite, not a port |
| 3 | `\/` has an Exp form row and no parser arm; TyDi offers it; ExplainThis examples use it | needed |
| 4 | Derivation `f()` and `L()` read as holes; `of_jdmt f() end` runs as `of_jdmt f end` | needed |
| 5 | Unknown operators lose their spelling | not needed: spelling is kept (the test differs only in a space, `1 !Int` for `1!Int`) |
| 6 | Module patterns print as `?` | not needed: `module 1`, `module M :: N` print as written; its round-trip tests pass |
| 7 | Alt/Ctrl+Arrow rests inside indentation | needed |
| 8 | MultiHole in `1⊔"a"` cannot be indicated from the left | needed |
| 9 | HazelJson rejects `Float(-2.5)` | needed |
| 10 | Segment remold drift past a projector | not needed: the code uses `ProjectorCore.shapes`; its test passes |
| 11 | `Piece.is_term`, `Piece.is_complete` catch-alls | unchanged on base; no behaviour, optional |
| 12 | Menhir: module pattern holes, invalid text, labeled-singleton shrinkers | not needed: module binders have their own `mpat` type; ported tests pass |

## #3216 on cut6: what is left

Typing `case a |` among members works (the PR's tests of first and second rules pass). Still wrong:
1. A letter typed before a member that follows an open form (`case 1 | _ => 3`, `fun x`, `(1`, `if true`)
   turns `let c = 3` into an unfinished `let ... in`: 16 tests.
2. A `let` at the start of a case's scrutinee, typed among members (`case let a = 1 in a | b => 2 end`), is read
   as a member `let =`: 2 static errors, where the same text parsed whole has none.
3. Deleting and retyping the `l` of `let d` in `(a); let d = 2; let e = 3` leaves `2` and `3` molded as
   patterns. The value and the errors are right.
The matching commits of the PR are a3152c3436, 2cba1a1e43, 6599d30f8b (1), ba10b585ed (2), ca078aed94 (3):
175 source lines added and 125 removed, all of which touch `Insert.re`. Which of them each fault really
needs was not tried.

## Files

- `3164/`: generator, runner, timings, the repeated-label program.
- `2770/`: programs, the ported tests (`tests-on-base.patch`), failure list, form sweep. To build the patch,
  move `src/haz3lcore/lang/MakeTerm.rei` aside: the form sweep uses MakeTerm's internals.
- `3112/`: tests, failure list, CLI output.
- `new-modules/`: tests of the four PRs on cut6 (with a `toggle_probe` export in `ProbePerform.rei`), failure
  list, probe output.

## Limits

- Ported tests differ from the PRs' own where interfaces changed. One Token unit test of #3112 was left out;
  in #2770 the module-pattern Menhir tests and the form sweep's hole test were rewritten.
- The quick suite was run on the ported trees. Slow tests (round-trip fuzz and the like) were not.
- Nothing was checked in the browser editor. No PR source change was applied or built.
