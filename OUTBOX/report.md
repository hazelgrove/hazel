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
