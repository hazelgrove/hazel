# HTML stack on 27 December 2026

I used the GitHub heads as fetched, with dev at `3274423d60` for #3447
and #3447 itself for #3452. The second row measures only the projector
increment. Both used seed 42, cap 240, the hazel-js-upgrade switch, four
build cores and two quick shards on batcat. The cap dropped nothing.

| PR | Head | Merge base | Source lines | Edits | Tried | Noticed | Hung | Unnoticed | Unreached | Left out | Build CPU s | Run CPU s | Wall min |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| #3447 | 8688c20505 | 4a9a4c9630 | 808 | 21 | 18 | 15 | 0 | 3 | 3 | 0 | 266.26 | 166.86 | 2.56 |
| #3452 | 30e7dead3a | 8688c20505 | 259 | 11 | 7 | 2 | 0 | 5 | 4 | 0 | 259.60 | 180.72 | 2.51 |

These are the tool's raw counts. Unreached counts edits with no recorded
quick case. It includes values built at module startup. The times cover
the tool through its last edit, excluding the additional coverage and
focused checks below. All probes were temporary in the review clones.
They add zero seconds to CI.

## How I checked the lines

Only 32 edits came out of 1,067 changed source lines. I went back to the
same two builds and replaced the mutation pass with counters in the clone's
PPX. I reused the tool's merge-base hunks, token filter and per-case recorder,
tracking startup separately. I counted function entries, match arms and
guards, branches, calls and sequencing. For shared alternatives in Triggers,
CompositionView, Code and ContextMenu I counted the individual patterns too.
Both reruns matched the original quick controls case for case, including
skips (8,525 and 8,578 case records). I inspected the unhit spans against the
source. Ranges below include continuation lines of the same expression.
Declarations, closing delimiters and table entries have no independent
runtime outcome. A hit on a shared body cannot prove every possible input
or subpattern was tested. This covers the tool's Reason and OCaml scope,
not CSS or browser layout.

I found 34 changed lines in unhit spans on #3447 and 28 on #3452,
plus the unchosen alternative on the otherwise visited line 320 of
ContextMenu.re. The inventory below groups lines with the same cause.
Mutation IDs are local to a file.

The 13 examples in the expandable sections use existing test helpers.
All passed on the corresponding PR head. I checked that each assertion
group failed against a surviving edit, a startup edit or a temporary
fault on a path with no edit. These extra checks do not enter the table.

## #3447 · HTML values and the livelit bridge

**Two of three survivors merit tests.** All three ran through HazelDOM.
The existing dispatch tests discard the reason for failure, and the shape
printer discards the actual node's namespace. The existing namespace tests
check the decision before the node is made.

| HazelDOM.re | What survived | Checked in Test_HazelDOM |
|---|---|---|
| 141–143 | A handler returning a hole gets the step-limit message. | Call `msg_of(eval("fun x -> ?"), int_exp(0))` and require an error containing `not a value`. ID 5 failed this assertion. |
| 163 | Removing the payload error log changes stderr only. | Low value. Keep testing that no message is dispatched. |
| 551–552 | A custom HTML element is constructed as SVG. | Render `Node("x-widget", [], [])` and `Node("svg", [], [])`. On `Vdom.Node.to_raw` check `Js.Opt.test(Js.Unsafe.get(raw, "namespace"))` is false then true. ID 19 failed on the widget. |

### Lines the quick cases missed

Five more tests are useful. The first four use Test_HazelDOM. Use raw
`Test_Statics_Prelude.parse_exp` where indicated so evaluation cannot erase
the form being checked.

| File and lines | Checked test | Fault it caught in the clone |
|---|---|---|
| HazelJson.re 76 | Decode parsed `Int(-(3))` with `HazelJson.JsonADT.exp_to_yojson` and expect the integer −3. | Omitting wrapper removal on the operand rejected it. |
| HazelDOM.re 23–24, 54, 557–558 | Map `draw` over parsed `Text(1)`, `f(1)`, `Text`, `Br(1)`. Each must give the same marked `hazel-dom-error` hole as the render table. | Accepting bad arity drew a line break for bare Text. |
| HazelDOM.re 219–221 | Call `relative_pos` with `currentTarget=null`, `offsetX=2.6`, `offsetY=7.1`. Compare with the Hazel pair (3, 7). | Reading Y twice gave (7, 7). I exposed the helper in the clone's interface because the event simulator rejects a null target. |
| HazelDOM.re 386–391 | Draw parsed `Div([?, Id("ok")], [Text("x")])` and expect `div[id=ok]('x')`. | Emitting a bogus attribute instead of dropping just the hole changed the shape. ID 12 itself only deletes the log at 387, which I would ignore. |
| LivelitProj.re 230 and Livelit.re 416, 418–419, 421–427 | In Test_LivelitProj use `info_of_first_projector` and `view_of` on `^^livelit(^js("1 + 1", ""))`. Click its button and require exactly one printed rewrite, `^js("1 + 1", "2")`. | Appending a zero to the computed result wrote “20”. The existing JS test edits the input directly. |

I would leave the remaining cold paths alone.

* HazelDOM.re 36, 376, 530, 540, 555 follow successful exact-length
  unboxing (Unboxing.re 138–143). A list of another length cannot get there.
  Line 151 catches an unexpected OCaml exception. Ordinary handler failures
  return a non-value or run into the step limit. I found no user input
  needing a separate exception test.
* Livelit.re 115 and 208 encode slider and emotion actions on the OCaml
  callback path. Their new HTML views construct the action in Hazel
  instead. The existing slider and emotion tests exercise that path.
* The other two unreached edits are startup constants in HazelDOM.re.
  At 62, adding one step to 100,000 is too fine a boundary to freeze.
  At 264 the existing HazelDOM case 25 **did fail** when I explicitly
  enabled ID 8 before startup. It noticed the missing autofocus attribute.
* The rest of the startup or declaration lines are the HazelDOM types and
  tables (2–16, 236–346, 395–474, 596), HtmlValue and action types in
  Livelit.re (9–10, 41–50, 63, 108, 200, 349), BuiltinsADT.re
  (220–397, 1006–1007, 1025–1028, 1037–1038) and LivelitCtx.re
  (20–22, 33, 58). The existing constructor-name, typing, rendering and
  event tables already exercise the resulting data. DHExp.re 21–68 had
  no missed executable span. I found no further gap from these lines.

<details>
<summary>Checked Reason tests for #3447</summary>

Insert each list just above the module's `let tests` and prepend
`review_tests @` to the list of cases. For the pointer test I added
`let relative_pos: Js_of_ocaml.Js.Unsafe.any => DHExp.t;` to HazelDOM.rei
in the clone.

**Test_HazelDOM.re**

```reason
let review_tests = [
  test_case("handler failure", `Quick, () => {
    let eval = Test_Evaluator_Prelude.parse_and_evaluate;
    switch (HazelDOM.msg_of(eval("fun x -> ?"), int_exp(0))) {
    | Error(s) => check(bool, "non-value", true, String.is_substring(s, ~substring="not a value"))
    | Ok(_) => fail("handler returned a hole")
    };
  }),
  test_case("custom element namespace", `Quick, () => {
    let eval = Test_Evaluator_Prelude.parse_and_evaluate;
    let svg = src => {
      let raw = HazelDOM.render(ignore_msgs, eval(src)) |> Virtual_dom.Vdom.Node.to_raw;
      Js.Opt.test(Js.Unsafe.get(raw, "namespace"));
    };
    check(bool, "SVG", true, svg({|Node("svg", [], [])|}));
    check(bool, "HTML", false, svg({|Node("x-widget", [], [])|}));
  }),
  test_case("negative JSON", `Quick, () => {
    let parse = Test_Statics_Prelude.parse_exp;
    switch (HazelJson.JsonADT.exp_to_yojson(parse("Int(-(3))"))) {
    | Ok(`Int(-3)) => ()
    | _ => fail("wrapped negative")
    };
  }),
  test_case("malformed HTML", `Quick, () => {
    let parse = Test_Statics_Prelude.parse_exp;
    List.iter(["Text(1)", "f(1)", "Text", "Br(1)"], ~f=src =>
      check(string, src, "span[class=hazel-dom-error,title=Expected a value of type HTML]('?')", draw(parse(src))));
  }),
  test_case("omit the bad attribute", `Quick, () => {
    let parse = Test_Statics_Prelude.parse_exp;
    check(string, "keep siblings", "div[id=ok]('x')", draw(parse({|Div([?, Id("ok")], [Text("x")])|})));
  }),
  test_case("pointer offsets", `Quick, () => {
    let evt = Js.Unsafe.obj([|
      ("currentTarget", Js.Unsafe.inject(Js.null)),
      ("offsetX", Js.Unsafe.inject(2.6)), ("offsetY", Js.Unsafe.inject(7.1))|]);
    check(Test_Evaluator_Prelude.dhexp_typ, "offsets", IdTagged.FreshGrammar.Exp.tuple([int_exp(3), int_exp(7)]),
      HazelDOM.relative_pos(Js.Unsafe.inject(evt)));
  }),
];
```

**Test_LivelitProj.re**

```reason
let review_tests = [
  test_case("js button writes the result", `Quick, () => {
    let (p, info) = info_of_first_projector({|^^livelit(^js("1 + 1", ""))|});
    let sent = ref([]);
    let view = view_of(~on_syntax=s => sent := [Printer.of_segment(s), ...sent^], info, p);
    Virtual_dom_test_helpers.Node_helpers.(User_actions.click_on(select_first_exn(view, ~selector="button")));
    check(list(string), "compute", [{|^js("1 + 1", "2")|}], sent^);
  }),
];
```

</details>

## #3452 · HTML projector

**Three of five survivors merit tests.** In particular the counter still
parses and draws the right number after the edit at 176. Inspect the
actual text sent to the editor. I would start with that and the public menu
test. The line pass found one more editor gap and two useful checks on
values assembled at startup.

| File and lines | What survived and which suite ran | Checked test |
|---|---|---|
| HTMLProj.re 154–155 | SlideErrors tolerated 40 to 41 columns and Block(11) to Block(12). Both affect the default size. | Low value. No requirement fixes these exact dimensions. Check the renderer's response to a supplied size below. |
| HTMLProj.re 176 | HTMLProj tolerated `inline=false`. The rewrite split the handler after `case h`. | In Test_HTMLProj set `after = only("click", click(counter))`. Require no newline in `after`. ID 4 failed. |
| HTMLProj.re 202 | HTMLProj checked the explanation but missed the lost error flag. | Get `(args,_,_)` from `view_args("Text(1)")` and require `HTMLProj.M.view(args).error`. ID 6 failed. |
| ContextMenu.re 317, 320, 335 | Autoprobe.Pause visited the Slider path. Always returning None removed the selected livelit's shortcut. | In Test_Autoprobe calculate `cell_of("Br¦")` with `is_edited=true`, toggle the menu as in `menu_on_new_term`, and require `menu_text` to include “Add HTML Alt+L” or “Add HTML ⌥L”. ID 0 left just “Add HTML”. |

### Lines the quick cases missed

* **Code.re 214–227, especially 225.** No case drew a projector through
  this branch. Load `^^html(Text("hi"))` with `PersistentZipper.parse_text`
  and call `CachedSyntax.init`. Set that projector ID's shape to
  `ProjectorCore.Shape.inline(7)`. Use `Web.Code.view` as in
  Test_CodeColors.re 13 and check the first text node is seven spaces.
  Skipping the HTML reservation produced an empty string. This tests
  the shared rendering rule once for all the regrouped kinds.
* **ContextMenu.re 308–309, 311–319, the unchosen arm at 320, and 335.**
  These kinds share one shortcut rule. The public menu test above covers
  the new kind and its label. I also temporarily exposed `Projectors` in
  the clone and checked `shortcut_of` for HTML with HTML chosen (Some)
  and Slider chosen (None). No separate test per old kind is needed.
* **HTMLProj.re 147.** The syntax-only setting is read at startup.
  Use `MakeTerm.for_projection(segment("x"))` to get expression `e`.
  Supply `{...e, term: parse("Br").term}` to `ProjectorPerform.init`
  as the elaborated expression for the same segment. Expect None for
  HTML. Startup ID 1 accepted it. This isolates the API contract with a
  synthetic elaboration. I did not see an ordinary variable elaborate to Br.
* **ProjectorCatalog.re 26–28, 45–54, 70–81 and SyntaxProjectorTools.re
  4–6, 53–55, 165–167.** Check for the heading `- **html**` in
  `blurb_for_composition_prompt` and for `html` in
  `function.parameters.properties.kind.description` in both the place and
  toggle tool definitions. Removing HTML from the advertised menu kinds
  failed the latter check. This catches disagreement across the interfaces
  without pinning all the prose.

I would leave three groups out of the proposed quick tests. I checked
each in the clone to separate low value from equivalence.

* ProjectorCatalog.re 16–19 has three startup edits. IDs 2, 1 and 0 give
  check, slider and sliderf the next description respectively. Matching
  each heading's line against “boolean”, “integer” and “floating-point”
  caught all three. These are real differences in existing copy that was
  reformatted. A test tied to those words would hinder harmless rewording.
  The other startup text at 10, 14, 21–24, 32, 36, 56–68, 113–115 and
  129–131 needs no further assertion.
* HTMLProj.re 90 is a defensive fallback. Hold the model from
  `view_args("Br")` over `"x"` with `message_in`. It returns a generic
  non-HTML explanation and an error mark. Blanking the message failed
  this check. Normally init rejects the variable.
* LivelitProj.re 237 ignores a failed payload. Fire input text `bad`
  at the slider in `^^livelit(^slider(50))` using Test_LivelitProj's
  `view_of` and require zero syntax writes. Sending the old syntax failed
  this check. The simulated text bypasses the range input's constraints.

The remaining uncounted lines are imports, type and module declarations,
binding delimiters and registration data in HazelDOM.re 18–21, HTMLProj.re
1–4, 119, 123–128, 146, 164, 210 and ProjectorKind.re 21, 35. The menu
test exercises registration. No other executable span was cold.
ExhaustiveEditorCore reached Triggers.re 50, 69 and 213, and HTMLProj
reached 295 and CompositionView.re 137.

<details>
<summary>Checked Reason tests for #3452</summary>

Insert each list just above the module's `let tests` and prepend
`review_tests @` to the list of cases. The menu case uses the public view.

**Test_HTMLProj.re**

```reason
let review_tests = [
  test_case("editor error mark", `Quick, () => {
    let (bad, _, _) = view_args("Text(1)");
    check(bool, "error mark", true, HTMLProj.M.view(bad).error);
  }),
  test_case("rewrite stays inline", `Quick, () => {
    let after = only("click", click(counter));
    check(bool, "inline: " ++ after, false, String.contains(after, '\n'));
  }),
  test_case("public shortcut", `Quick, () => {
    let cell = Test_Autoprobe.(cell_of("Br¦") |> calculate_cell(~is_edited=true));
    let menu = Web.CellEditor.Update.update(~settings=Web.Settings.Model.init,
      MainEditor(ContextMenu(Toggle)), cell).model |> Test_Autoprobe.menu_text;
    check(bool, menu, true, List.exists(["Add HTML Alt+L", "Add HTML ⌥L"],
      ~f=substring => String.is_substring(menu, ~substring)));
  }),

  test_case("editor space", `Quick, () => {
    let z = PersistentZipper.parse_text(~source="review", ~root=Exp, {|^^html(Text("hi"))|}) |> Option.value_exn;
    let c = CachedSyntax.init(z);
    let id = List.hd_exn(c.projector_list);
    let shape_map = Id.Map.set(c.shape_map, ~key=id, ~data=ProjectorCore.Shape.inline(7));
    let nodes = Web.Code.view(~measured=c.measured, ~settings=Web.Settings.Model.init, ~shape_map,
      ~refractor_rows=c.refractor_rows, ~font_metrics=Web.FontMetrics.init, ~term_data=c.term_data, ~buffer_ids=[], c.segment);
    check(string, "seven spaces", "'       '", Test_HazelDOM.shape(H.unsafe_convert_exn(List.hd_exn(nodes))));
  }),
  test_case("catalog", `Quick, () => {
    let prompt = String.concat(~sep="\n", ProjectorCatalog.blurb_for_composition_prompt);
    check(bool, "invocation", true, String.is_substring(prompt, ~substring={|- **html**|}));
    List.iter([SyntaxProjectorTools.place_syntax_projector, SyntaxProjectorTools.toggle_syntax_projector], ~f=tool => {
      let desc = Yojson.Safe.Util.(
        tool |> member("function") |> member("parameters") |> member("properties")
        |> member("kind") |> member("description") |> to_string
      );
      check(bool, "html kind", true, String.is_substring(desc, ~substring="html"));
    });
  }),
  test_case("source only", `Quick, () => {
    let seg = segment("x");
    let e = switch (MakeTerm.for_projection(seg)) { | Some(Exp(e)) => e | _ => fail("no expression") };
    let elaborated = {...e, term: parse("Br").term};
    check(bool, "raw syntax only", false, Option.is_some(ProjectorPerform.init(HTML, seg, ~elaborated)));
  }),
];
```

</details>

# Changed-line trial on the backlog

I resolved the GitHub PR heads against dev at cf00c94ecb. The merge bases below
also match the base SHAs returned by GitHub. I did not merge, repair or push
any PR branch. These are different historical test programs, all run on batcat
with seed 42, cap 60 unless marked full, four build cores and up to two
concurrent Node processes. No CI job or permanent test was added.

Lines count added or replaced lines with source tokens in tracked `src/**/*.re`
and `.ml` files. The larger numbers in the brief include deletions and tests.
Generated edits have a whole replacement span inside a diff hunk.
Tried edits are those the quick tests reached in the sample. Noticed includes
hangs, startup exceptions and individually confirmed crashes. The Gaps
column counts surviving edits worth a test. The rest were equivalent or
not worth a test. Build and run costs are CPU seconds rounded to the nearest
second. Wall minutes include setup and waiting. Build cost depends on Dune's
shared cache. Runs include the full quick control, checks of each distinct
selection and the mutant processes.

| PR | Head | Merge base | Lines | Generated | Tried | Noticed | Hung | Unnoticed | Unreached | Left out | Gaps | Low value | Build | Runs | Min |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| #3127 | cd0b615b23 | dad0d53fb8 | 10 | 4 | 4 | 4 | 0 | 0 | 0 | 0 | 0 | 0 | 196 | 75 | 1.56 |
| #3117 | 614bfbb469 | 05039d1801 | 50 | 2 | 2 | 2 | 0 | 0 | 0 | 0 | 0 | 0 | 251 | 137 | 2.20 |
| #2970 | a32764dee7 | b387837973 | 84 | 9 | 9 | 6 | 0 | 3 | 0 | 0 | 0 | 3 | 221 | 95 | 1.75 |
| #3107 | 862ffa7060 | 004553cce8 | 128 | 4 | 3 | 2 | 0 | 1 | 1 | 0 | 0 | 1 | 24 | 71 | 1.03 |
| #2961 | 535d1ecd5a | 004553cce8 | 644 | 155 | 19 | 17 | 0 | 2 | 41 | 95 | 2 | 0 | 73 | 90 | 1.15 |
| #3159 | ca520b175a | 20b0331067 | 532 | 66 | 55 | 48 | 2 | 7 | 5 | 6 | 4 | 3 | 234 | 877 | 8.12 |
| #3053 | f6d38be717 | 895813ef50 | 1359 | 76 | 30 | 23 | 1 | 7 | 30 | 16 | 4 | 3 | 9 | 323 | 2.43 |
| #3036 | 8f5d71b3f0 | ef2cd48f0c | 1152 | 239 | 26 | 21 | 0 | 5 | 34 | 179 | 5 | 0 | 39 | 165 | 1.75 |
| #3036 full | 8f5d71b3f0 | ef2cd48f0c | 1152 | 239 | 156 | 128 | 0 | 28 | 83 | 0 | 28 | 0 | 47 | 512 | 3.72 |
| #3076 | a05f3df0da | 591c14cfb7 | 91 | 11 | 11 | 6 | 0 | 5 | 0 | 0 | 2 | 3 | 71 | 111 | 1.25 |
| #3141 | d456ee53d3 | e55e743611 | 500 | 33 | 33 | 17 | 0 | 16 | 0 | 0 | 6 | 10 | 8 | 505 | 3.53 |

**At cap 60, 23 of 46 survivors were worth a test, representing 20 distinct
test ideas.** Across ten PRs, 4,550 source lines gave 599 candidates. The
cap excluded 296. Quick cases missed 111 entirely and reached 192. Of those,
146 were noticed, including three hangs, ten startup exceptions and three
confirmed Node crashes. The runs cost 1,125 build and 2,447 test CPU seconds
in 24.78 wall minutes, summed before rounding.

Replacing the sample on #3036 with its full run gives 46 gaps among 69
survivors but only 22 distinct test ideas. The four older heads alone gave
12 gaps among 26 survivors. Neither total counts the same edit twice.

## What ran

* The original switch, `hazel-js-upgrade`, lacked `bonsai.web` for #3107, #3053, #3141 and #2961. For the retries I used `default` (OCaml 5.2.0, Bonsai v0.16.0) read-only. Its Dune 3.19 and PPXlib 0.35 predate Mutaml 0.4's requirements. In a temporary copy of the driver I built the same vendored PPX as a standalone executable under `_driver` in each clone with `hazel-js-upgrade`. I fed it binary syntax trees from `default`'s refmt with `-apply mutaml -seed 42 -mut-rate 100 -gadt false` and the original source paths. Hazel's original PPXs then processed those trees with `default`. This also avoided running the deriving pass twice. No switch installs. The checked-in script targets the newer switch only and stops on a process signal. I counted a signal only after reproducing the crash with that mutation active and seeing the same case pass unchanged. This temporary change applied to three mutations.
* These heads precede SuiteShard. Splitting #3107 by parity failed the unchanged AgentControlFlow dispatch case due to test order (see 796541aeb7). I used the original unsharded quick order on the older heads and up to two workers for filtered controls and mutations. The table covers completed runs, excluding failed attempts and probes. #3107 had a warm cache after the retry.
* On #3127 and #3117 the temporary wrapper split the cases by parity. The other four newer heads used SuiteShard. Later runs also checked activation of the selected mutation. Each completed measurement used one instrumented build and one complete quick pass, followed by unmutated controls for the distinct lists of covering cases and fresh mutant processes.
* #3159 took 91 CPU seconds inside the initial 7,333 cases and 504 more inside 23,225 case executions across 47 filtered controls. The remaining 282 CPU seconds include process overhead and mutant runs. Two changes to Select.re:952 hit the limit during line selection. Five edits were never reached, including one in Highlight.re.
* At cap 60, #3036 hit ten duplicate keys in the startup map after builtin names were merged. Those ten count as noticed, alongside eleven test failures. The first attempt stopped because Core printed an exception in a different format. After adding a check for Core's printer, I repeated the measurement in a new clone with the same 60 IDs. The table gives the completed run with a warm build cache. Setup alone does not give coverage to a case, so the 34 unreached edits include code to construct cached builtins.
* #3663 was only a smoke test. Its two edits were caught by Pattern Coverage case 7650 in the temporary numbering. The unchanged controls passed. I did not score it with the backlog.

## How much did the cap miss on #3036?

The full run at cap 240 confirmed the status of every original ID. Of the 179
additional edits, 49 were unreached, 76 produced duplicate keys at startup,
31 failed a test and **23 exposed a missing check**. Test CPU rose by 347.6
seconds, build CPU by 8.0 and wall time by 1.97 minutes. Both runs instrumented
all 239 edits. The cap affects testing, so the build difference is incidental.
The full run checked 71 distinct filtered controls.

Those 23 edits add just **two new test ideas**. The other 21 expose more
instances of the conversion gap that the sample already found. Replaying the
sampler on the complete manifest at seed 42 reproduced the first 60 IDs in
order. The two extra ideas appeared at picks 86 and 126. Thus 60 of 239
found three of five ideas, 120 found four, and 126 found all five. This
is one ordering on one PR, insufficient to set a general line threshold.

To check dependence on the ordering, I replayed `sample` at seeds 0 through
999 on the same 239 measured edits. Only the selection changed. These are
retrospective counts, with no extra test runs or changes to the PPX seed.

| Cap | Ideas at seed 42 | Mean ideas out of 5 | Samples finding all 5 out of 1,000 |
|---:|---:|---:|---:|
| 60 | 3 | 3.24 | 13 |
| 120 | 4 | 3.94 | 206 |
| 150 | 5 | 4.30 | 424 |
| 180 | 5 | 4.71 | 733 |
| 210 | 5 | 5.00 | 1,000 |

File balancing gives small files several chances even at 60. It can still
miss isolated defects in a large table. I would group all 24 conversion reports
as one finding. Only two of the 23 additional survivors
needed a reader to propose a new check.

## Review of the original 20 survivors

Eleven were worth reading, representing nine distinct test ideas. I checked each of the eleven against a focused example in the disposable builds, comparing the control with that one mutation at QCheck seed 42. The probes are outside the timings. They show what an edit would change. They do not establish bugs in the PRs. Numbers in parentheses are Mutaml's local IDs. In the selection examples `¦` marks the caret and `§` the anchor.

### #2970

* Comment.re:77 (0) means the same. Every caller omits `before`, so the empty prefix inserts no characters whose indentation could change.
* Comment.re:77 (1) means the same. The suffix `after` also defaults to empty at all four calls, including the retained rows inserted separately as pieces.
* Comment.re:265 (6) means the same here. The anchor is already Outer, so rounding it to Outer has no effect before replacement or unselection clears the flag.

### #3076

* PrettySegment.re:316 (2) is not worth a test. The lookup is for the piece after an unfinished tile, which resets the flag itself. The flag after a projector, grout or comment is irrelevant there.
* PrettySegment.re:319 (4) is not worth a test. Marking the first piece of a segment adds no line break after an unfinished tile in that segment.
* PrettySegment.re:653 (5) is a gap. At width 25, a probe of `of_jdmt consistent Int ~ Bool end` broke before `~`. The mutant kept `~` on the first line and broke after it.
* PrettySegment.re:670 (7) is a gap. At width 80 the same probe stayed on one line. The mutant forced `Bool` onto the next line like a binding body.
* PrettySegment.re:660 (9) is not worth a test. With no rest, the fallback adds an empty body and a group. The tested incomplete header has no soft break of its own.

### #3159

* Perform.re:394 (0) is not worth a test. Normalizing an empty selection keeps the caret, then destroying it only reassembles already joined relatives.
* Select.re:889 (12) is a gap. By-token selection down from just before `#a\nb\nc#` selected the comment across three rows. The mutant did not move.
* Zipper.re:712 (15) is a gap. Asking for the current focus in `§foo¦ + bar` left it alone. The mutant swapped the two ends.
* Selection.re:140 (6) means the same for its sole caller. When popping the last token from an inner anchor, Zipper.shrink discards the popped selection and keeps that token.
* Select.re:913 (13) is a gap. After three smart left steps from `ab¦cde fgh`, pointing by token at column 3 selected `de`. The mutant kept `abc` selected.
* CaretPreserving.re:295 (7) is not worth a formatting test. The primary place already wins for a surviving token with an inner caret. A transform that deletes the token could expose an invalid offset on its neighbor.
* CaretPreserving.re:277 (4) is a gap. Spacing `if (x)¦then 1 else 2` kept the caret after `)`. The mutant moved it past the new space.

### #3036 at cap 60

* Transition.re:272 (0) is a gap. Calling `string_sub("hello", 1, _)` through `apply` with a probe on `f(x)` produced a frame named `string_sub`. The mutant left it unnamed. Check the name directly, since CallStack.equal_frame compares only ids.
* Atom.re:365 (19) is a gap. From String, the probe found two conversions to Bool and none to Float. Check exactly one target of every other class for every source class.
* Atom.re:352 (32) is a gap. The same check found two Float to SInt conversions and none to Int.
* Atom.re:347 (37) is a gap. The same check found two Nat to SInt conversions and none to Int.
* BuiltinsTupleOperations.re:123 (1) is a gap. The existing `from_lvs` label-hole example returned a MultiHole containing an EmptyHole instead of an EmptyHole. Inspect the label constructor because the evaluator test helper ignores hole provenance.

### #3036 beyond 60

* Operators.re:415 (0) is a gap. Check `bool_and(true, false)`. It returned true. Infix `&&` has its own short-circuit rule and misses this defect.
* Operators.re:404 (9) is a gap. Check `2.0 **. 3.0`. It returned 0.6667 instead of 8. The old case used variables and checked the residual expression.

I ran both examples and a property over `Atom.all_of_cls` in the disposable
build. For every source, count each other target once and itself zero times
using `Test_Atom.targets`. This checks the menu labels built at
`TableRenderer.re:154`. Both controls passed and the probes failed for the
two operators and all 24 affected conversions individually, including the
three conversions above. The additional conversion findings follow.

* Atom.re:364 (20) is a gap. String to Nat disappears and String to Float occurs twice.
* Atom.re:363 (21) is a gap. String to SInt disappears and String to Nat occurs twice.
* Atom.re:362 (22) is a gap. String to Int disappears and String to SInt occurs twice.
* Atom.re:361 (23) is a gap. Bool to String disappears and String to Int occurs twice.
* Atom.re:360 (24) is a gap. Bool to Float disappears and Bool to String occurs twice.
* Atom.re:359 (25) is a gap. Bool to Nat disappears and Bool to Float occurs twice.
* Atom.re:358 (26) is a gap. Bool to SInt disappears and Bool to Nat occurs twice.
* Atom.re:357 (27) is a gap. Bool to Int disappears and Bool to SInt occurs twice.
* Atom.re:356 (28) is a gap. Float to String disappears and Bool to Int occurs twice.
* Atom.re:355 (29) is a gap. Float to Bool disappears and Float to String occurs twice.
* Atom.re:354 (30) is a gap. Float to Nat disappears and Float to Bool occurs twice.
* Atom.re:353 (31) is a gap. Float to SInt disappears and Float to Nat occurs twice.
* Atom.re:351 (33) is a gap. Nat to String disappears and Float to Int occurs twice.
* Atom.re:350 (34) is a gap. Nat to Bool disappears and Nat to String occurs twice.
* Atom.re:349 (35) is a gap. Nat to Float disappears and Nat to Bool occurs twice.
* Atom.re:348 (36) is a gap. Nat to SInt disappears and Nat to Float occurs twice.
* Atom.re:346 (38) is a gap. SInt to String disappears and Nat to Int occurs twice.
* Atom.re:345 (39) is a gap. SInt to Bool disappears and SInt to String occurs twice.
* Atom.re:344 (40) is a gap. SInt to Float disappears and SInt to Bool occurs twice.
* Atom.re:343 (41) is a gap. SInt to Nat disappears and SInt to Float occurs twice.
* Atom.re:342 (42) is a gap. SInt to Int disappears and SInt to Nat occurs twice.

## Review of the older heads

### #3107

* IncrEval.re:207 (1) is not worth a test. Starting the memo table at 17 instead of 16 changes neither the keys nor the cached answers.

The seeded versus cold result check for `?` becoming `??` caught dropping
annotations. The call count check caught skipping the memo insertion.
No quick case compared an ascribed projection on the left against a
non-ascribed one on the right at line 232. Just four edits were generated.
The conjunctions in the reuse guard itself did not get a mutation.

### #3053

Quick cases reached 22 of 26 sampled language edits and 8 of 34 web edits.
The completed run used a warm cache. The first build cost 93 CPU seconds.
That attempt stopped when Node crashed after the mutation at ModuleHelpers.re:172
gave the export entry and its label the same derived ID. I isolated the
AgentContext case `freshen_paths keeps valid module path M` (1101). Two
controls passed and two activated runs received SIGSEGV. For this confirmed
mutation only, I counted the crash as noticed on the repeat. The other
exceptional outcome was a hang at Globals.re:83 when the tint search kept
retrying the same occupied number.

* Statics.re:751 (0) is a gap. Give `x` an external binding with invalid binder ID and a fresh Int type, as allowed by ProofHacks.re:188. The local use lost its source. Builtin entries already have their IDs stripped.
* ModuleHelpers.re:171 (1) is not worth a test. The tuple and the entry use distinct inputs, the module ID and the pattern ID. Construction and lookup both change the salt together.
* Globals.re:203 (6) is a gap. Render the context of `let x = 1 in ?` with the default model. All clickable sources disappeared. Test_CursorInspector.re:201 overrides the flag even when testing the active view.
* Typ.re:57 (1) is not worth a test. Rebuilding the record with the same IDs changes allocation but preserves the complete annotation.
* CustomStatics.re:38 (0) is a gap. For ``omit_labels((?=1,b=true,c=3), `b`, `c`)``, check the remaining label's source at path [0,0]. It lost the call as its source when an internal unknown became a synthesis switch.
* FunctionSugar.re:48 (0) is a gap. In `let f() = 1 in let g() = 2 in (f,g)` the map held only one unit parameter instead of two. Test_TypSource.re:157 exercises just one.
* TypSource.re:136 (6) is not worth a test. The final Typ.valid_ids still removes duplicates. Keeping first versus last occurrences may change order, but membership is what the source checks and grouped tint selection require.

I reproduced the four differences in the disposable build with the helpers
in Test_TypSource.re and Test_CursorInspector.re. The label-hole check
compared the inferred constructor and source IDs. The existing test at
Test_Statics_BuiltinsTupleOperations.re:1042 checks the shape.

### #3141

The full quick pass reached all 33 edits. It took 18 distinct filtered
controls. Omitting either binding arm sends `binding_step` to `default_case`
and back with the same input. Mutations 20 and 21 both crashed Node.
I isolated `base type instead of constructor` (1718) for type aliases
and `Access non-existent module field` (1887) for lets. Each control
passed twice and each mutation received SIGSEGV twice. I counted these
two confirmed crashes as noticed in the repeat. The first build took
77 CPU seconds.

All locations below are in Statics.re. For review I compared elaborations,
types, error counts and missing surface IDs on 17 programs. I reused
`collect_ids` from Test_Statics_FunctionSugar.re:19 and ignored fresh UUID
values when comparing output. I also rendered the cursor inspector for
13 small programs using the setup at Test_CursorInspector.re:10.

* Line 2745 (6) is a gap. In `let f : Int = fun x -> f in f` an Int annotation wrongly allowed recursion. The mutant inserted a fixpoint and dropped the “f not found” error.
* Line 2764 (11) is a gap. At the literals in `let (x,y) = (1,true) in x` the inspector added “consistent with expected type” even though neither literal has a written expectation.
* Line 2794 (12) is not worth a test. This intermediate pass over a nonrecursive binder keeps just its context. Variable entries use an internal unknown for either flag at line 3562.
* Line 2807 (13) is not worth a test. The corresponding pass for a recursive binder also discards the pattern info and retains the same context.
* Line 2818 (14) is a gap. In `let f = fun x -> f in f` the definition lost the expected arrow in the inspector. Check the expectation on the function itself.
* Line 2892 (16) is not worth a test. The final pattern's synthesized unknown changed from Internal to SynSwitch in `let x = 1 in x`. The binding stayed Int and the inspector showed the same text in all 13 examples.
* Line 3176 (23) is a gap. Check `let x : (a=Int) = y in x` for just one “y not found” message. Forcing automatic labeling on an unknown reported it twice.
* Line 4841 (24) is not worth a test. Dropping the definition revisit lost no surface IDs, including on sugared definitions. Expression analysis already adds every ID at line 335.
* Line 4840 (25) is not worth a test. Pattern analysis at line 3282 had already populated the binder IDs, including tuple patterns.
* Line 4839 (26) is not worth a test. The let expression already records all its annotation IDs together.
* Line 4846 (27) is not worth a test. The type pass at line 4325 had already covered the right-hand type, including a product with multiple tokens.
* Line 4845 (28) is not worth a test. Type-pattern analysis at line 4576 already supplies the alias binder's info.
* Line 4844 (29) is not worth a test. The alias expression itself uses the same complete ID insertion as other expressions.
* Line 4843 (30) is a gap. Falling back to Grammar's recursive walk at an alias overflowed a 984 KB stack on the existing 4,000-binding chain.
* Line 4838 (31) is a gap. Taking the recursive walk at a let overflowed the same stack on that chain.
* Line 4850 (32) is not worth a separate test. Even skipping the complete final traversal left zero missing IDs on the 17 programs. This does not prove it redundant for malformed syntax.

For 30 and 31 I ran just `Statics.LongChains` via the filtered plan at
984 KB. The unchanged case passed and each mutant hit the test's explicit
stack overflow assertion. The suite's 8 MB setting masks both regressions.
Running the entire Alcotest case list with unrelated tests skipped also
overflowed the small stack during reporting, so the isolated plan matters.
These two survivors call for one change to the test environment.

### #2961

The quick suite reached 19 of 60 sampled edits, mostly through undo tests.
The two survivors affected what the history panel tells the user. The
control and both single-mutation runs used the existing undo and simulated
reply helpers. No assistant service was called.

* CodeEditable.re:42 (9) is a gap. Add `Project(NewlineInString)` to the metadata cases at Test_Undo.re:610. Its history label changed from “Edit projector” to “Toggle manual probe”.
* AgentResponse.re:102 (0) is a gap. Update `a` in `let a = 1 in a`, then unset the active task in the same reply. The edit remained historic but lost “Assistant edit”, leaving History.re's generic “Change”. Test_AgentMultiTool.re:70 discards the editor update.

## What I reused and checked

* `instrument` extends Mutaml 0.4's `src/ppx/entry.ml:53` and `mutaml_ppx.ml:235,310` in the clone. The existing mapper knows which patterns can share a branch. It has no changed-line filter or per-case counter. I kept its mutation IDs, restricted the mapper by path and span, and recorded hits at the switch it already emits. I used the compiler lexers for line counts and Git attributes for generated files.
* `exercise` uses `test/run_node.sh:101` for Node flags, `test/SuiteShard.re:43` for partitioning and the CPU measurement from `test/SuiteRunner.re:20`. The existing case timer has no mutation IDs and several heads predate SuiteRunner. The temporary wrapper numbers cases before sharding, clears hits before each case and keeps the original index through the filtered run. The driver checks the ordered indices against an unmutated selection and uses Alcotest bail. No extra generator or production traversal is involved.
* Temporary checks covered an empty diff, a rename, interfaces, generated files, comment-only changes and comment markers inside strings. Across 100 uneven collections of hunks and files I checked unique picks, repeatable prefixes and counts differing by at most one among groups with candidates remaining. Simulated runs checked ordering, skipped cases, rejection of runner errors and the tenfold deadline. There are zero extra seconds in the normal quick suite.
* In the original trial, on an unmodified Hazel checkout I ran `@check`, `make fmt`, `make ci-check`, the JS build, two direct quick shards (4,752 and 4,707 cases passed) and `make ci-test-perf`. All passed. I did not run the slow tests, try native execution or test browser interaction.
* For #3159 the existing selection laws at `test/Test_Editing.re:7754` draw focus changes but do not demand that setting the current focus is an identity. Their programs also miss a tall comment. For #3036, `test/Test_Atom.re:13` asks for full coverage from Int only, and `test/evaluator/Test_Evaluator_Prelude.re:6` explicitly ignores hole provenance. The probes used the existing targets, formatting, editing, evaluation and sample helpers. I left the PRs and their tests unchanged.

## Planning estimates

The measurements span 8–251 build CPU seconds, with a median of 72.
The two fastest builds reused the cache after a failed run. Allow about
60 CPU seconds for discovery, between the 21 and 33 seconds inside quick
cases on #2961 and #3053 and the 61 and 91 on #3036 and #3159. At the median
density of 0.114 edits per line, 100, 300 and 1,000 source lines give
about 11, 34 and 60 sampled edits at cap 60.

After subtracting discovery case time, #2961 used 1.14 CPU seconds per
sampled edit and #3141 used 14.47. These rates include unreached slots,
process startup and filtered controls. Using them as low and high examples
gives these rough totals. Builds with less cache reuse can cost another
180 CPU seconds. There was no 300-line measurement.

| Added or changed source lines | Sampled edits | Estimated build and run CPU seconds |
|---:|---:|---:|
| 100 | 11 | 145–290 |
| 300 | 34 | 170–625 |
| 1,000 | 60 | 200–1,000 |

## Recommendation

Keep this optional for changes to type checking, evaluation, builtins and editor behavior.
Review unreached code first on panel PRs, and check that reuse guards actually generated mutations.
Run all edits through 60 candidates, about 525 source lines at the median density, and treat 60 out of 200 or more as a first pass.
Budget by covering cases as well as size, since 33 edits on #3141 cost 505 test CPU seconds and 60 on #2961 cost 90.
Group repeated table defects, omit logging and capacity constants, and keep history labels that distinguish actions.
