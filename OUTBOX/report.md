2843 0b1aae16396591b33c646e770de1b9a978e1f614 bug: with_source_gaps mismatches on dropped inner triggers before written parens/tuples, same-kind surviving subterm triggers, and empty inner triggers

### 1. Claim and code argument
Commit `0b1aae16396591b33c646e770de1b9a978e1f614` ("Measure dropped inner triggers and match closing-order pin precedence (#4018)") updates `FastParse.weave` (in `~literal_triggers=true` mode, called via `FastParse.with_source_gaps` from `Cli.source_positions`) and tests after merge `1e49f28585` switched `FastParse.weave` to closing-order pin precedence (`List.rev(refractors^)`). Under closing-order precedence, when two refractor triggers wrap the exact same target (e.g. `^^statics(^^probe(1))`), the outer pin survives and the inner one is dropped, so `Printer.invocations` emits only the outer invocation.

The commit claims that replacing `shares_target` with `dropped_inner_trigger` + `matches_head_refractor` and moving the `Secondary(_)` and `Tile(Parens)` unwrapping arms before `weave_trigger` correctly measures dropped inner triggers in `with_source_gaps` so file positions (line/column diagnostics and test excerpts) remain accurate.

By code inspection, the closing-order pin precedence itself (`List.rev(refractors^)` + `Triggers.apply_refractors` + `ZipperBase.add_manual`) is sound: for nested triggers on the same operand, `consume_trigger` records inner before outer on `refractors^`, so `List.rev(refractors^)` applies inner first and outer second, replacing inner. However, `with_source_gaps` (`FastParse.weave ~literal_triggers=true`) has three concrete bugs:

1. **Bug A (dropped inner trigger before a surviving subterm trigger of the same kind):**
   - Smallest input: `^^probe(^^probe(^^probe(x) + 1))` (also `^^probe(x+2)*y; ^^probe(^^probe(^^probe(1) + 2))`).
   - What comes out (`cli.bc.js analyze -` at `0b1aae1639`): `x` is reported at `1:17` instead of `1:25` (and in `^^probe(x+2)*y; ^^probe(^^probe(^^probe(1) + 2))`, even the earlier `x` and `y` shift to `1:10` and `1:16` instead of `1:9` and `1:14`).
   - What should come out: `x` at `1:25` (and `1:9`, `1:14` for the earlier pair).
   - Why: The middle `^^probe` is dropped (outer `^^probe` wins on `+`), while the innermost `^^probe` survives on `x`. Thus `expanded` is `^^probe(^^probe(x) + 1)`. Inside the outer `(`, `at_start` is `true`, `toks[idx^]` is the dropped middle `"^^probe"`, and `closes_together[idx^ + 1]` is `true`, but `seg` starts with the surviving innermost `Tile("^^probe")` of `^^probe(x)`. `matches_head_refractor(seg)` only checks `same_refractor("^^probe", "^^probe")`, which returns `true`, so `dropped_inner_trigger` returns `false`. `weave_piece` then pairs the dropped middle `^^probe(` with the surviving innermost `^^probe(x)` tile, enters `[Tile("x")]` with the innermost `"^^probe"` still unconsumed, and raises `Mismatch`. `with_source_gaps` catches `Mismatch` and falls back to `expanded` for the entire file. This also fails with renderer options (`^^probe(^^probe_table(^^probe(x) + 1))`), `^^statics` (`^^statics(^^statics(^^statics(x) + 1))`), applications (`^^probe(^^probe(^^probe(f)(x)))`), and grouped subterms (`^^probe(^^probe(^^probe(x + 2) * 3))`).

2. **Bug B (written parentheses / tuples inside a dropped inner trigger stripped by the reordered `Tile(Parens)` arm):**
   - Smallest input: `^^probe(^^probe((x)))` (also `^^statics(^^probe((x, y)))`, `let a : ^^probe(^^statics((Int, Int))) = x in a`, `let ^^probe(^^statics((a, b))) = x in a + b`, `^^probe(x+2)*y; ^^statics(^^probe((1, 2)))`).
   - What comes out (`cli.bc.js analyze -` at `0b1aae1639`): for `^^probe(^^probe((x))) + y`, `x` is reported at `1:10` and `y` at `1:16` (should be `1:18` and `1:25`); for `^^statics(^^probe((x, y))); z`, `x`, `y`, `z` are at `1:12`, `1:15`, `1:20` (should be `1:20`, `1:23`, `1:29`); for `^^probe(x+2)*y; ^^statics(^^probe((1, 2)))`, the earlier `x` and `y` shift to `1:10` and `1:16` (should be `1:9` and `1:14`).
   - What should come out: exact source columns (`1:18`/`1:25`, `1:20`/`1:23`/`1:29`, `1:9`/`1:14`).
   - Why: `0b1aae1639` moved `[Tile({ form: Form.Compound(Parens), children: [child], _ }), ...rest] when literal_triggers && is_trigger_next() => loop(acc, child @ rest)` **before** `weave_trigger`. When a dropped inner trigger wraps a written parenthesized expression or tuple (both are `Form.Compound(Parens)`), inside the outer trigger's child segment `seg` starts with that written `Tile(Parens)` while the next source token is the dropped inner trigger (`is_trigger_next() == true`). `loop` mistakenly assumes those parentheses are editor-added grouping parens and unwraps them before `dropped_inner_trigger` runs. Then `consume_trigger` enters the inner trigger and hits the written `"("` in `toks` with no `Parens` tile remaining in `seg`, raising `Mismatch` and falling back to unmeasured `expanded` for the entire file.

3. **Bug C (nested empty refractor trigger):**
   - Smallest input: `^^statics(^^probe()); x`.
   - What comes out (`cli.bc.js analyze -` at `0b1aae1639`): `x` is reported at `1:15` (and logs `SLOW PARSE`).
   - What should come out: `x` at `1:23`.
   - Why: `Triggers.expand_projector` turns `^^probe()` into a convex `Grout` hole, so `expanded` is `^^statics(¿)`. Inside `with_source_gaps`, `dropped_inner_trigger` fires for `^^probe()` and calls `consume_trigger([Grout(Convex)])`, whose `weave_seg(~inside_trigger=true, ...)` immediately returns `([], [Grout(Convex)])` because `peek(0) == Some(")")`. The `Grout` remains unconsumed in `rest`, and `weave_piece` then calls `expect_hole()` against the outer `")"`, raising `Mismatch`.

### 2. Inputs tried (33 CLI `analyze -` cases on `0b1aae1639` and `origin/dev` `f1ca050570`)
| # | Case | Input | Result on `0b1aae1639` | Result on `origin/dev` |
|---|---|---|---|---|
| 1 | nested same probe | `^^probe(^^probe(x)) + y` | OK | FAIL (`x` 1:9 exp 1:17; `y` 1:14 exp 1:23) |
| 2 | triple probe + binop (Bug A) | `^^probe(^^probe(^^probe(x) + 1)); y` | FAIL (`x` 1:17 exp 1:25; `y` 1:26 exp 1:35) | FAIL (`x` 1:17 exp 1:25; `y` 1:26 exp 1:35) |
| 3 | outer probe, middle `probe_table`, inner probe+1 (Bug A) | `^^probe(^^probe_table(^^probe(x) + 1)); y` | FAIL (`x` 1:17 exp 1:31; `y` 1:26 exp 1:41) | FAIL (`x` 1:17 exp 1:31; `y` 1:26 exp 1:41) |
| 4 | triple statics + binop (Bug A) | `^^statics(^^statics(^^statics(x) + 1)); y` | FAIL (`x` 1:21 exp 1:31; `y` 1:30 exp 1:41) | FAIL (`x` 1:21 exp 1:31; `y` 1:30 exp 1:41) |
| 5 | triple probe on app (Bug A) | `^^probe(^^probe(^^probe(f)(x))); y` | FAIL (`f` 1:17 exp 1:25; `x` 1:20 exp 1:28; `y` 1:25 exp 1:34) | FAIL (`f` 1:17 exp 1:25; `x` 1:20 exp 1:28; `y` 1:25 exp 1:34) |
| 6 | triple probe with grouping parens (Bug A) | `^^probe(^^probe(^^probe(x + 2) * 3)); y` | FAIL (`x` 1:18 exp 1:25; `y` 1:32 exp 1:39) | FAIL (`x` 1:9 exp 1:25; `y` 1:21 exp 1:39) |
| 7 | nested statics/probe on parens (Bug B) | `^^statics(^^probe((x + 2))); y` | FAIL (`x` 1:12 exp 1:20; `y` 1:21 exp 1:30) | FAIL (`x` 1:12 exp 1:20; `y` 1:21 exp 1:30) |
| 8 | nested statics/probe on tuple (Bug B) | `^^statics(^^probe((x, y))); z` | FAIL (`x` 1:12 exp 1:20; `y` 1:15 exp 1:23; `z` 1:20 exp 1:29) | FAIL (`x` 1:12 exp 1:20; `y` 1:15 exp 1:23; `z` 1:20 exp 1:29) |
| 9 | nested same probe on parens (Bug B) | `^^probe(^^probe((x))) + y` | FAIL (`x` 1:10 exp 1:18; `y` 1:16 exp 1:25) | FAIL (`x` 1:10 exp 1:18; `y` 1:16 exp 1:25) |
| 10 | earlier caret shifted by nested probe on tuple (Bug B) | `^^probe(x+2)*y; ^^statics(^^probe((1, 2)))` | FAIL (`x` 1:10 exp 1:9; `y` 1:16 exp 1:14) | FAIL (`y` 1:13 exp 1:14) |
| 11 | earlier caret shifted by triple probe (Bug A) | `^^probe(x+2)*y; ^^probe(^^probe(^^probe(1) + 2))` | FAIL (`x` 1:10 exp 1:9; `y` 1:16 exp 1:14) | FAIL (`y` 1:13 exp 1:14) |
| 12 | `probe(statics(x))` | `^^probe(^^statics(x)) + y` | OK | FAIL (`x` 1:9 exp 1:19; `y` 1:14 exp 1:25) |
| 13 | `statics(probe(x))` | `^^statics(^^probe(x)) + y` | OK | FAIL (`x` 1:11 exp 1:19; `y` 1:16 exp 1:25) |
| 14 | option outer `probe_table(probe(x))` | `^^probe_table(^^probe(x)) + y` | OK | FAIL (`x` 1:15 exp 1:23; `y` 1:20 exp 1:29) |
| 15 | option inner `probe(probe_table(x))` | `^^probe(^^probe_table(x)) + y` | OK | FAIL (`x` 1:9 exp 1:23; `y` 1:14 exp 1:29) |
| 16 | valid + unknown option | `^^probe_table(^^probe_unused(x)) + y` | OK | FAIL (`x` 1:15 exp 1:30; `y` 1:20 exp 1:36) |
| 17 | unknown + valid option | `^^probe_unused(^^probe_table(x)) + y` | OK | FAIL (`x` 1:9 exp 1:30; `y` 1:14 exp 1:36) |
| 18 | spaces and comments | `^^probe( #c1# ^^statics( #c2# x #c3# ) #c4# ) + y` | OK | FAIL (`x` 1:21 exp 1:31; `y` 1:38 exp 1:49) |
| 19 | inside tuple | `(^^probe(^^statics(x)), ^^statics(^^probe(y)), z)` | OK | FAIL (`x` 1:10 exp 1:20; `y` 1:24 exp 1:43; `z` 1:28 exp 1:48) |
| 20 | inside type | `let a : ^^probe(^^statics(Int)) = x in a` | OK | FAIL (`x` 1:24 exp 1:35) |
| 21 | tuple type inside nested probes (Bug B) | `let a : ^^probe(^^statics((Int, Int))) = x in a` | FAIL (`x` 1:31 exp 1:42) | FAIL (`x` 1:31 exp 1:42) |
| 22 | inside pattern | `let ^^probe(^^statics(a)) = x in a + y` | OK | FAIL (`x` 1:18 exp 1:29; `y` 1:27 exp 1:38) |
| 23 | inside tuple pattern | `let (^^probe(^^statics(a)), b) = x in a + b` | OK | FAIL (`x` 1:23 exp 1:34) |
| 24 | tuple pattern inside nested probes (Bug B) | `let ^^probe(^^statics((a, b))) = x in a + b` | FAIL (`x` 1:23 exp 1:34) | FAIL (`x` 1:23 exp 1:34) |
| 25 | `fold(probe(x))` | `^^fold(^^probe(x)) + y` | OK | OK |
| 26 | `probe(fold(x))` | `^^probe(^^fold(x)) + y` | OK | OK |
| 27 | `statics(probe(fold(x)))` | `^^statics(^^probe(^^fold(x))) + y` | OK | FAIL (`x` 1:18 exp 1:26; `y` 1:24 exp 1:33) |
| 28 | nested empty trigger (Bug C) | `^^statics(^^probe()); x` | FAIL (`x` 1:15 exp 1:23, SLOW PARSE) | FAIL (`x` 1:15 exp 1:23, SLOW PARSE) |
| 29 | sum prefix inside type | `let a : ^^probe(^^statics(+Int)) = x in a` | OK | FAIL (`x` 1:25 exp 1:36) |
| 30 | multiline nested probes | `^^probe(\n  ^^statics(\n    x\n  )\n) +\n  y` | OK | FAIL (`x` 3:13 exp 3:5) |
| 31 | right-nested probe in binop | `^^probe(1 + ^^statics(x)) + y` | OK | OK |
| 32 | ascription inside nested probes | `^^statics(^^probe(x) : Int) + y` | OK | OK |
| 33 | parens inside probe inside statics (Bug B) | `^^statics(^^probe( (x) )) + y` | FAIL (`x` 1:13 exp 1:21; `y` 1:20 exp 1:29) | FAIL (`x` 1:13 exp 1:21; `y` 1:20 exp 1:29) |

### 3. Duplicated rules and test changes
- **Rule in multiple places:** Which nested refractor triggers are dropped by closing-order precedence is now encoded in three separate places: (1) `FastParse.weave ~collect_refractors=true` (`List.rev(refractors^)`) + `Triggers.apply_refractors`/`ZipperBase.add_manual`, (2) `FastParse.weave ~literal_triggers=true` (`closes_together`, `dropped_inner_trigger`, `matches_head_refractor`), which attempts to reconstruct dropped triggers from raw token text and gets Bugs A/B/C wrong, and (3) `test/Test_ParserAgreement.re`, where both the existing `shares_root` (line 199) and the newly added `skip_shared` (line 273) duplicate the syntactic `after_group(1, rest) == Some(")")` heuristic.
- **Test expectation changes:** `test/Test_Editing.re` (line 9140) and `test/Test_RefractorSerialization.re` (lines 413, 419) flipped expected surviving pins from inner-wins to outer-wins to match `origin/dev`'s closing-order rule (introduced in `6ab9cb899b`). `test/Test_ParserAgreement.re` (`probe_coverage`) was updated in kind. These changes are not test weakening; they align with `origin/dev`'s closing-order semantics, though the suite had no test covering Bugs A, B, or C.

### 4. Test groups run on `0b1aae1639`
- `dune build @test/test_cli_lines`: PASS
- `Editing` (`-q`): PASS (1169 tests)
- `Editing.RefractorTriggers` (`-q`): PASS (21 tests)
- `RoundTrip.Probes` (`-q`): PASS (11 tests)
- `RoundTrip.ProbeGrouping` (`-q`): PASS (40 tests)
- `Parser:` (`-q`): PASS (464 tests)
- `FastParse` (`-q`): PASS (115 tests)
- `Typing` (`-q`): PASS (394 tests)

---

3379 376078e8467b1c1ad72a63aa37954995cf92b592 clean

### 1. Claim and code argument
Commit `376078e8467b1c1ad72a63aa37954995cf92b592` ("Handle Probe(ToggleFocused(_)) in CodeEditable scroll classification") adds `ToggleFocused(_)` to the `Never` arm of `CodeEditable.Update.update`'s `~scroll` classification alongside `ToggleManual | ToggleAuto | ToggleStatics | Pin(_) | RemoveAll`.

Before merge `45a568a732`, `CodeEditable.re` (at `dc283659d1`) used a catch-all `| Probe(_) => Never` after `| Probe(StepInto(_)) => Always`. Merging `origin/dev` brought in PR #4184, which replaced that catch-all with an exhaustive list of `origin/dev`'s `Action.probe` constructors and missed PR #3379's `ToggleFocused(_)`.

By code inspection, `Updated.Never` is correct:
- In `src/haz3lcore/ProbePerform.re` (lines 802–818), `ToggleFocused(id)` checks `Refractors.kind_at(id, z.refractors) == Some(Probe)`. When absent (stale palette action), it returns `z` unchanged. When present, it calls `FocusEffect.schedule_editor()` (which uses `focus_no_scroll` with `preventScroll: true`) and `remove_samples([id], z)` (`rm_manual([id], z) |> add_suppression([id])`), which only updates `z.refractors` and never moves the caret or selection.
- Using `Always` or `Jump` would erroneously scroll the viewport back to the caret when the user dismisses a focused probe scrolled away from the caret. Among `Action.probe` constructors, only `StepInto(_)` moves the caret (and maps to `Jump`).

### 2. Inputs tried on `376078e846`
Exercised directly through `Web.CodeEditable.Update.update` in a temporary test harness in `$TMPDIR/wt-3379`:
1. `Perform(Probe(ToggleFocused(probe_id)))` on `"¦^^probe(1) + 2"` (live manual probe): `scroll = Never`, manual probe removed (`0` remaining), caret unchanged — OK.
2. `Perform(Probe(ToggleFocused(Id.mk())))` on `"¦1 + 2"` (stale/unknown probe ID): `scroll = Never`, zipper unchanged — OK.
3. `Perform(Probe(ToggleManual))` on `"¦1"`: `scroll = Never` — OK (consistent with `ToggleFocused`).
4. `Perform(Probe(StepInto(...)))` on `"¦1"`: `scroll = Jump` — OK.
(`ToggleFocused` does not exist on `origin/dev`.)

### 3. Duplicated rules and test changes
- No rule is duplicated: `CodeEditable.Update.update` is the single scroll-classification site for `Action.t`, and `ToggleFocused(_)` is already classified consistently in `reads_term_info` (`false`, line 107).
- No tests were modified or weakened. (Minor observation, not a defect: `test/Test_CaretReveal.re`'s `action_scroll` tests `Probe(StepInto(_))` but does not assert `ToggleFocused(_)` -> `Never`.)

### 4. Test groups run on `376078e846`
- `dune build @check`: PASS
- `CaretReveal` (`-q`): PASS (20 tests)
- `CodeScroll` (`-q`): PASS (17 tests)
- `ProbeKeys` (`-q`): PASS (9 tests)

---

4050 7ec4d414e803e69b55a676d997183e33139f6d29 clean

### 1. Claim and code argument
Commit `7ec4d414e803e69b55a676d997183e33139f6d29` ("F15: Take the coverage of an annotated list tail from the pass that elaborated it", at PR head `516db690874709d89026d7494397fa65ccb7992c`) changes `list_pass`'s `Unrefined` constructor to `Unrefined(Map.t)` carrying the statics map `made_by` from the elaboration pass. When `constraint_of_elab` re-walks an elaborated list element or tail at the unrefined `known` type (`~list_pass=Unrefined(m)`), reaching `Asc(p, ann)` looks up `Pat.rep_id(p)` in `made_by` and reuses `info` when `phys_equal(info.elab_term, p)`, instead of recursively re-analyzing `p`.

By code inspection, both the soundness and linearity claims hold:
- **Soundness:** In `Asc(p, ann)`, `go` always analyzes `p` with hardcoded `~under_ascription=true`, `~is_of_value=false`, `~from_call=false`, `~cast_variables=false`, and `~ana=ann_ty` (in `constraint_of_elab`, `not_a_name` is always `false`). Because `p` is checked at the written annotation `ann_ty` rather than the enclosing `ana` from siblings, its coverage constraint is independent of whether siblings refined the enclosing list's element type. If `p` itself refined internally (e.g. under `: [?]`), `made_by` already ran `constraint_of_elab` inside `p` to compute `info.constraint_` at `ann_ty`.
- **Guard safety:** Checking `phys_equal(info.elab_term, p)` rejects synthetic `guard_pattern` wrappers (derived `elab_ascription` IDs are absent from `made_by`, and an inner `Asc` wrapped by a guard has `info.elab_term` equal to the outer guard rather than itself), so `Unrefined` steps through any guard ascriptions and stops at the unguarded inner `p_elab`.
- **Mismatch preservation:** Even when `checked` hits `Some(info)`, `Asc` still checks `misfit = !Typ.is_consistent(ctx, ana, ann_ty)` and calls `add(~rule_ty=ann_ty, ~mark_mismatch=!marked_in_type, ~constraint_=p.constraint_, m)` against `ana = known`, so any mismatch against `known` still marks `ill_fitting` and wraps `constraint_` in `Hole(...)`.
- **`PreviewTail` isolation:** `PreviewTail` sets `nested_pass = Unrefined(Map.empty)`, so `checked` cannot fire during tail previews.
- **No silent divergence:** An instrumented differential run in `$TMPDIR/wt-4050` that compared every `checked = Some(info)` hit against full uncached recomputation (`~list_pass=Unrefined(Map.empty)`) found zero constraint differences across `Coverage`, `Pattern Coverage Laws` (QCheck seeds 42, 1, 7, 99), `Module holes`, `Statics.Lists`, and all 37 CLI programs below.
- **Linearity:** Verified on all 4 chains in `Test_Statics_Lists` plus 4 extra shapes (alternating `[Int]`/`[?]` without inner `Pat.parens`, `1 :: (rest : [?])`, double `Pat.asc` alternating, and alternating `[(a=Int)]`/`[?]`); all stayed within `2 * long < 5 * short`.

### 2. Inputs tried (37 annotated-list-tail programs)
Run via `cli.bc.js analyze -W -` on `516db69087` (#4050 head) and `origin/dev` (`f1ca050570`) (all 30 core cases produced identical results on both; 7 extra nested/shadowing cases were also verified with the uncached differential assertion):
1. `fun (xs : [?]) -> case xs | [] => 0 | _ :: (tl : [Int]) => 1 end` — CLEAN (exhaustive).
2. `fun (xs : [?]) -> case xs | [] => 0 | 1 :: (tl : [Int]) => 1 end` — `Match is not exhaustive` (plus unused `tl`).
3. `fun (xs : [?]) -> case xs | [] => 0 | true :: (tl : [Bool]) => 1 | false :: (tl : [Bool]) => 2 end` — CLEAN (exhaustive).
4. `fun (xs : [?]) -> case xs | [] => 0 | [_] => 1 | _ :: (_ :: (_ : [?]) : [Int]) => 2 end` — CLEAN (exhaustive).
5. `fun (xs : [?]) -> case xs | [] => 0 | [_] => 1 | _ :: (true :: (_ : [?]) : [Bool]) => 2 end` — `Match is not exhaustive`.
6. `fun (xs : [?]) -> case xs | [] => 0 | [_] => 1 | _ :: (true :: (_ : [?]) : [Bool]) => 2 | _ :: (false :: (_ : [?]) : [Bool]) => 3 end` — CLEAN (exhaustive).
7. `fun (xs : [?]) -> case xs | [] => 0 | [_] => 1 | [_, _] => 2 | true :: (true :: (true :: (_ : [?]) : [Bool]) : [?]) => 3 | _ => 4 end` — CLEAN.
8. `fun (xs : [?]) -> case xs | [] => 0 | 1 :: (tl : [Int]) => 1 | [1, 2] => 2 | _ => 3 end` — `Redundant` on `[1, 2]`.
9. `fun (xs : [?]) -> case xs | [] => 0 | true :: (false :: tl : [Bool]) => 1 | [true, false] => 2 | _ => 3 end` — `Redundant` on `[true, false]`.
10. `fun (xs : [?]) -> case xs | [] => 0 | (a=true) :: ([false] : [?]) => 1 | [(a=true), false] => 2 | _ => 3 end` — CLEAN.
11. `fun (xs : [?]) -> case xs | [] => 0 | (a=true) :: (tl : [(a=Bool)]) => 1 | (a=false) :: (tl : [(a=Bool)]) => 2 end` — CLEAN (exhaustive).
12. `fun (xs : [?]) -> case xs | [] => 0 | true :: (tl : [(a=Bool)]) => 1 | false :: (tl : [(a=Bool)]) => 2 end` — `Unexpected label a` + `Match is not exhaustive`.
13. `fun (xs : [?]) -> case xs | [] => 0 | (a=true) :: (tl : [Bool]) => 1 | (a=false) :: (tl : [Bool]) => 2 end` — `Expecting type (a=Bool) but got inconsistent type Bool` + `Match is not exhaustive`.
14. `fun (xs : [?]) -> case xs | [] => 0 | (a=true) :: (true :: (tl : [(a=Bool)]) : [?]) => 1 | [(a=true), (a=true)] => 2 | _ => 3 end` — CLEAN.
15. `fun (xs : [?]) -> case xs | [] => 0 | (a=true) :: ([false] : [(a=Bool)]) => 1 | [(a=true), (a=false)] => 2 | _ => 3 end` — CLEAN on `[?]` (`Redundant` when `xs : [(a=Bool)]`).
16. `fun (xs : [?]) -> case xs | [] => 0 | 1 :: (tl : [String]) => 1 | _ => 2 end` — `Expecting type Int but got inconsistent type String`.
17. `fun (xs : [?]) -> case xs | [] => 0 | 1 :: ((tl : [String]) : [?]) => 1 | [1] => 2 | _ => 3 end` — `Redundant` on `[1]`.
18. `fun (xs : [Int]) -> case xs | [] => 0 | _ :: (tl : [String]) => 1 end` — `Expecting type Int but got inconsistent type String`.
19. `fun (xs : [Int]) -> case xs | [] => 0 | _ :: ((tl : [String]) : [?]) => 1 end` — CLEAN.
20. `type T = +A + B in fun (xs : [?]) -> case xs | [] => 0 | A :: (A :: _ : [T]) => 1 | A :: (B :: _ : [T]) => 2 | [A] => 3 | B :: _ => 4 end` — CLEAN (exhaustive).
21. `type T = +A + B in fun (xs : [?]) -> case xs | [] => 0 | A :: (A :: _ : [?]) => 1 | A :: (B :: _ : [?]) => 2 | [A] => 3 | B :: _ => 4 end` — CLEAN (exhaustive).
22. `type T = +A(Bool) + B in fun (xs : [?]) -> case xs | [] => 0 | B :: (A(true) :: _ : [T]) => 1 | B :: (B :: _ : [T]) => 2 | [B] => 3 | A(_) :: _ => 4 end` — `Match is not exhaustive`.
23. `fun (xs : [?]) -> case xs | [] => 0 | x :: (x : [Int]) => 1 | _ => 2 end` — `Duplicate variable`.
24. `fun (xs : [?]) -> case xs | [] => 0 | 1 :: (x :: (x : [Int]) : [?]) => 1 | [1, 2] => 2 | _ => 3 end` — `Duplicate variable` (`[1, 2]` not marked redundant).
25. `fun (xs : [[?]]) -> case xs | [] => 0 | [true] :: ([false] :: _ : [[Bool]]) => 1 | _ => 2 end` — CLEAN.
26. `fun (xs : [?]) -> case xs | [] => 0 | true :: (((false :: _) : [Bool])) => 1 | [true, false] => 2 | _ => 3 end` — `Redundant` on `[true, false]`.
27. `fun (xs : [?]) -> case xs | [] => 0 | 1 :: ([true] : [?]) => 1 | [1, true] => 2 | _ => 3 end` — `Redundant` on `[1, true]`.
28. `fun (xs : [?]) -> case xs | [] => 0 | 1 :: ((true :: [2]) : [?]) => 1 | [1, true, 2] => 2 | _ => 3 end` — `Expecting type Bool but got inconsistent type Int` + `Redundant`.
29. `fun (xs : [?]) -> case xs | [] => 0 | (a=1) :: ([(a=2), 3] : [?]) => 1 | [(a=1), (a=2), (a=3)] => 2 | _ => 3 end` — CLEAN.
30. `fun (xs : [Bool]) -> case xs | [] => 0 | true :: (_ : [?]) => 1 | false :: (_ : [?]) => 2 | [true] => 3 end` — `Redundant` on `[true]`.
31–37 (extra differential cases): module shadowing (`let m = { type t = Bool } in fun (xs : [?]) -> case xs | [(m : { type t = Int }, 1), (_, (2 : m.t))] => 1 | _ => 2 end` and `true : m.t`), nested `1 :: ((true :: (false :: [] : [Bool])) : [?])`, `(a=1) :: (([2] : [(a=Int)]) : [?])`, `1 :: (([true] : [Int]) : [?])`, `1 :: ((1 :: ([true] : [Int])) : [?])`, `_ :: (true :: (false :: (_ : [?]) : [Bool]) : [?])` — all matched uncached `Unrefined(Map.empty)` identically.

### 3. Duplicated rules and test changes
- No rule is duplicated: `Asc` reuses `made_by`'s recorded `Info.pat` rather than duplicating coverage logic.
- `test/statics/Test_Statics_Lists.re` was strengthened (adding alternating `[Int]`/`[?]` and nested `Cons(_, alternating)` linearity checks); no test was weakened or had an expected value loosened.

### 4. Test groups run on `516db69087`
- `dune build @check`: PASS
- `Statics.Lists` (`-q`): PASS (20 tests)
- `Coverage` (`-q`): PASS (261 tests)
- `Pattern Coverage Laws` (`-q`): PASS (15 tests; also verified with QCheck seeds 1, 7, 99 under differential instrumentation)
- `Module holes` (`-q`): PASS (118 tests)
- `Statics.Let` (`-q`): PASS (143 tests)
- `Evaluator.List` (`-q`): PASS (217 tests)

---

4064 b9e90a90e5ddd8280059ef5ad6899c1a59a5ce76 clean

### 1. Claim and code argument
Commit `b9e90a90e5ddd8280059ef5ad6899c1a59a5ce76` ("Restore Unicode.Width.is_wide_cluster for dev's Token and Settle callers (#3961)") restores `Unicode.Width.is_wide_cluster` in `src/util/Unicode.re` and `src/util/Unicode.rei`.

An earlier commit on PR #4064 (`6dbb3d9f80`) had removed `is_wide_cluster` after `GraphemeView.re` switched to `classify_cluster`. Meanwhile, `origin/dev` (#3961) added three callers of `Unicode.Width.is_wide_cluster` in `Token.re` (lines 204, 331) and `Settle.re` (line 442). Merge `fe3fbc312d` merged `origin/dev` without textual conflict, leaving those callers referencing an unbound value.

By code inspection, the restoration is exact and sound:
- `is_wide_cluster` is identical to `origin/dev`: it delegates directly to `classify_cluster` (`Two => true | One => false`).
- PR #4064's only change to `classify_cluster` relative to `origin/dev` replaces `has_vs16(cluster, next_offset(cluster, 0))` with `has_codepoint(emoji_presentation_selector, cluster, next_offset(cluster, 0))`, which is equivalent on all strings.
- All three callers (`Token.delimiter_of_cluster`, `Token.dedent` / whitespace stripping, and `Settle.insert_segment`) rely on `is_wide_cluster` to keep wide emoji clusters such as `#️⃣` (`U+0023 U+FE0F U+20E3`) intact while splitting ASCII delimiters/spaces followed by combining marks such as `#\u0301` or ` \u0301`.

### 2. Inputs tried on `b9e90a90e5`
Tested `Util.Unicode.Width.is_wide_cluster` and `Language.Token.delimiter_of_cluster` directly in a temporary test in `$TMPDIR/wt-4064`:
1. `""` -> `is_wide_cluster = false`, `delimiter_of_cluster = None`
2. `"a"` -> `false`, `None`
3. `"#"` -> `false`, `Some('#')`
4. `"#\u0301"` (`#` + combining acute) -> `false`, `Some('#')`
5. `"#\uFE0F\u20E3"` (`#️⃣` keycap) -> `true`, `None`
6. `" \u0301"` (space + combining acute) -> `false`, `None`
7. `" \uFE0F"` (space + VS16) -> `true`, `None`
8. `"❤"` (`U+2764`) -> `false`, `None`
9. `"❤\uFE0F"` (`U+2764 U+FE0F`) -> `true`, `None`
10. `"❤\u200D🔥"` (narrow base + ZWJ + fire) -> `false`, `None` (same as `origin/dev`)
11. `"😀"` -> `true`, `None`
12. `"👨‍👩‍👧"` (ZWJ family emoji) -> `true`, `None`
13. `"中"` (CJK) -> `true`, `None`
14. `"🇺🇸"` (regional indicator flag) -> `true`, `None`

### 3. Duplicated rules and test changes
- No rule is duplicated: `is_wide_cluster` delegates directly to `classify_cluster`, the single source of cluster-width classification.
- No tests were modified or weakened.

### 4. Test groups run on `b9e90a90e5`
- `dune build @check`: PASS
- `Unicode` (`-q`): PASS (53 tests)
- `Editing.CharSelection` (`-q`): PASS (78 tests)
- `Editing.Basic` (`-q`): PASS (32 tests)

---

4129 c9feb35981fd65d14042cf8d17eaac94f431db3f nit: Export.Unsupported_format alert-and-return-quiet handler now lives in both Page.re and CrashHandling.re

### 1. Claim and code argument
Commit `c9feb35981fd65d14042cf8d17eaac94f431db3f` ("Catch Export.Unsupported_format in Page.Update.update under FinishImportAll", at PR head `9e3eed6715d3bb266343e1368b4a55dd3cd3b279`) catches `Export.Unsupported_format(message)` in the same `try/switch` arm as `Settings.Store.Unsupported_format(message)` under `FinishImportAll(Some(data))` in `src/web/app/Page.re` (lines 405–409), alerting `message` and returning `return_quiet(model)`, and extends `Test_SaveLeft.rejected_import_keeps_history` to cover a missing `"version"` field.

By code inspection, the behavioral claim is true:
- In `Export.import_all` (`src/web/Export.re:86-113`), `parse_all(data)` runs first (`all_of_yojson` checks `"version"` == `Haz3lcore.PersistentZipper.version` and raises `Export.Unsupported_format` before any store write) and `Settings.Store.import(all.settings)` runs second (raising `Settings.Store.Unsupported_format` before any store write). No other store raises `Unsupported_format`.
- Catching both exceptions in `Page.Update.update` returns `return_quiet(model)` (`is_edit = false`, `historic = false`, `recalculate = false`) without calling `WorkerClient.cancel()`, so `History.Update.update` (`History.re:116`, guarded by `when updated.is_edit`) preserves `undo_stack` and `redo_stack`, in-flight worker requests remain intact, and `Logged.re`'s `NextLog` replay does not abort on an uncaught exception.
- `Store.save(model)` at `Page.re:395` runs before `Export.import_all`, which only flushes current open state to `localStorage` and causes no data loss on rejection.
- Malformed JSON (e.g. `"("`) still raises `Yojson.Json_error` and missing required fields with a matching `"version"` still raise `Of_yojson_error`, propagating to `CrashHandling` as before (matching `Test_UndoDuringRun`).
- Log-only import (`Logged.re:58`, `Globals(Log(FinishImport(Some(data))))`) still calls `Export.import_just_log(data)` before `History.Model.reset()` and `WorkerClient.cancel()`, and `CrashHandling.re:145` still catches `Export.Unsupported_format` there.

### 2. Inputs tried on `9e3eed6715`
Exercised through `History.Update.update` (`Test_SaveLeft.run`) and `CrashHandling.Update.update` in a temporary test harness in `$TMPDIR/wt-4129`:
1. Missing `"version"` field (`old_version`) via `FinishImportAll`: alerts, returns quietly, `undo_stack` and `redo_stack` preserved (`phys_equal`), in-flight `WorkerClient.latest_request` preserved — OK.
2. Wrong integer `"version": 1` via `FinishImportAll`: alerts, returns quietly, undo/redo preserved — OK.
3. Wrong integer `"version": 999` via `FinishImportAll`: alerts, returns quietly, undo/redo preserved — OK.
4. Wrong type `"version": "<string>"` via `FinishImportAll`: alerts, returns quietly, undo/redo preserved — OK.
5. Non-object valid JSON `"[]"`, `"123"`, `"null"` via `FinishImportAll`: all three alert, return quietly, undo/redo preserved — OK.
6. Valid `"version"` with malformed `settings: "("` via `FinishImportAll`: alerts, returns quietly, undo/redo preserved — OK.
7. Valid `"version"` with missing required JSON fields (`{"version": <current>}`) via `FinishImportAll`: raises `Of_yojson_error` (not swallowed as `Unsupported_format`) — OK.
8. Invalid JSON `"("` via `FinishImportAll`: raises `Yojson.Json_error` (not swallowed; reaches `CrashHandling` error screen) — OK.
9. Missing `"version"` field via `Globals(Log(FinishImport(Some(old_version))))` through `CrashHandling.Update.update`: alerts and returns quietly with `CrashHandling.current_exception^ == None` — OK.
(PR #4129's `Export.Unsupported_format` envelope versioning does not exist on `origin/dev`.)

### 3. Duplicated rules and test changes
- **Nit — rule in two places:** The `Export.Unsupported_format(message)` alert-and-return-quiet handler now exists in both `src/web/app/Page.re:405-409` (for `FinishImportAll`) and `src/web/app/CrashHandling.re:145-147` (for `Logged.re:58`'s `Log(FinishImport)`). Catching `Export.Unsupported_format` locally in `Logged.re` at `FinishImport` would let each import boundary handle its own rejection consistently (and keep `Logged.Update.update` self-contained without `CrashHandling`) instead of duplicating the handler in `CrashHandling.re`.
- **Tests:** `test/Test_SaveLeft.re` (`rejected_import_keeps_history`) was strengthened (looping over both `bad_settings` and `old_version`); no test was weakened or loosened.

### 4. Test groups run on `9e3eed6715`
- `dune build @check`: PASS
- `SaveLeft` (`-q`): PASS (34 tests, including extended cases above)
- `ExportAll` (`-q`): PASS (12 tests)
- `SettingsPanel` (`-q`): PASS (3 tests)
- `Undo` (`-q`): PASS (32 tests)
- `History` (`-q`): PASS (7 tests)
- `LivePage` (`-q`): PASS (4 tests)
