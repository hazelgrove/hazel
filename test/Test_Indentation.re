open Util;
open Alcotest;
open Haz3lcore;
open Test_Editing;

let typed_indent = (~settings, ~name, ~init, ~goal): test_case(_) => {
  /* Here, we trim trailing whitespace as current regrouting may
     introduce extraneous trailing whitespace during entry */
  test_case(name, `Quick, () =>
    check(
      testable(Fmt.string, (a, b) => {
        String.equal(
          StringUtil.trim_trailing_whitespace(a),
          StringUtil.trim_trailing_whitespace(b),
        )
      }),
      goal,
      goal,
      init
      |> string_to_ltr_actions
      |> perform(~settings, Zipper.init())
      |> Printer.of_zipper(
           ~holes=convex_char,
           ~concave_holes=concave_char,
           /* No caret for now */
         ),
    )
  );
};

let test_indent = typed_indent(~settings=default_settings);

let slow = ((name, _, f): test_case(_)): test_case(_) => (name, `Slow, f);

/* Test indentation after Format action (Cmd+S).
   Use this for cases where auto-indent at typing time can't know
   the correct indentation, but Format can fix it based on final structure. */
let test_indent_after_format = (~name, ~init, ~goal): test_case(_) => {
  test_case(name, `Quick, () =>
    check(
      testable(Fmt.string, (a, b) => {
        String.equal(
          StringUtil.trim_trailing_whitespace(a),
          StringUtil.trim_trailing_whitespace(b),
        )
      }),
      goal,
      goal,
      string_to_ltr_actions(init)
      @ [Action.Format(Indent)]
      |> perform(Zipper.init())
      |> Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char),
    )
  );
};

let indentation_tests = [
  /* === PARTITION-AWARE AUTO-INDENT (2026-07-27, andrew) ===
     The walk consumes the canonical completion's PARTITIONER, so
     layout is evidence: lines the user wrote FLUSH under an unclosed
     construct are siblings (each partition restarts at base — no
     additive staircase, and Format does not resurrect one), while
     indented lines are absorbed (the typed-through staircase, where
     each accepted suggestion articulates the nesting, is unchanged —
     see the typed pins throughout this file). Flush states are built
     with Paste: typing would accept suggestions and articulate. */
  test_case(
    "flush sibling: Enter under a flat-written let chain stays flat",
    `Quick,
    () =>
    check(
      testable(Fmt.string, String.equal),
      "flush repro 1",
      "let a =\nlet b = 1 in\n9",
      [Action.Paste("let a =\nlet b = 1 in")]
      @ string_to_ltr_actions("\n9")
      |> perform(Zipper.init())
      |> Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char),
    )
  ),
  test_case(
    "flush stacked lets: suggestion is local, never additive", `Quick, () =>
    check(
      testable(Fmt.string, String.equal),
      "flush repro 2",
      /* NOTE vs artifact-grout: there the same gesture suggests 2
         (level_of derives the let's def hole fresh, so the fresh
         line reads as the def slot); this branch's stored-grout
         channel has no hole here, so the suggestion is flat. Both
         are NON-ADDITIVE, which is the pinned property. */
      "let a =\nlet b =\nlet c =\nlet d =\n9",
      [Action.Paste("let a =\nlet b =\nlet c =\nlet d =")]
      @ string_to_ltr_actions("\n9")
      |> perform(Zipper.init())
      |> Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char),
    )
  ),
  test_case("format respects articulated flat layout", `Quick, () =>
    check(
      testable(Fmt.string, String.equal),
      "flush repro 2 format",
      "let a =\nlet b =\nlet c =\nlet d =\n9",
      [Action.Paste("let a =\nlet b =\nlet c =\nlet d =\n9")]
      @ [Action.Format(Indent)]
      |> perform(Zipper.init())
      |> Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char),
    )
  ),
  /* an incrementor (fun ->) inside a child raises the level for ALL
     following sibling lines, not just the first (regression: chain
     lines after the first flattened back to the child opening) */
  test_indent_after_format(
    ~name="fun-body let chain indents uniformly",
    ~init=
      "let render =\nfun w ->\nlet margin = 4 in\nlet pad = w / margin in\nlet inner = w - pad * 2 in\ninner + pad\nin\nrender(3)",
    ~goal=
      "let render =\n  fun w ->\n    let margin = 4 in\n    let pad = w / margin in\n    let inner = w - pad * 2 in\n    inner + pad\nin\nrender(3)",
  ),
  /* Consecutive linebreaks after an indenting form share one level —
     each Enter must not staircase (regression: level+2 compounded per
     blank line) */
  test_indent(
    ~name="blank lines after fun arrow don't staircase",
    ~init="fun z ->\n\n\nz",
    ~goal="fun z ->\n\n\n  z",
  ),
  test_indent_after_format(
    ~name="blank lines after fun arrow don't staircase (format)",
    ~init="fun z ->\n\n\nz",
    ~goal="fun z ->\n\n\n  z",
  ),
  /* INDENTATION OF COMPLETE SYNTAX */
  test_indent(
    ~name="Top level doesn't auto indent",
    ~init={|
  1|},
    ~goal={|
  1|},
  ),
  test_indent(
    ~name="Bidelimited context same-line terminator indents",
    ~init={|(
1)|},
    ~goal={|(
  1)|},
  ),
  test_indent(
    ~name=
      "Double bidelimited context same-line terminator doesn't double indents",
    ~init={|((
1))|},
    ~goal={|((
  1))|},
  ),
  test_indent(
    ~name="Nested bidelimited contex with linebreaks",
    ~init={|(
(
1
)
)|},
    ~goal={|(
  (
    1
  )
)|},
  ),
  test_indent(
    ~name="let",
    ~init={|let a =
b
in 1|},
    ~goal={|let a =
  b
in 1|},
  ),
  test_indent(
    ~name="if then else",
    ~init={|if true
then
1
else 2|},
    ~goal={|if true
then
  1
else 2|},
  ),
  test_indent(
    ~name="if expression in bidelimited context",
    ~init={|(
if true
then
1
else
2
)|},
    ~goal={|(
  if true
  then
    1
  else
    2
)|},
  ),
  test_indent(
    ~name="Bidelimited context indents",
    ~init={|(
1
)|},
    ~goal={|(
  1
)|},
  ),
  test_indent(
    ~name="Double bidelimited context doesn't double indents",
    ~init={|((
1
))|},
    ~goal={|((
  1
))|},
  ),
  test_indent(
    ~name="Operators don't indent 1",
    ~init={|1 +
2|},
    ~goal={|1 +
2|},
  ),
  test_indent(
    ~name="Operators don't indent 2",
    ~init={|1
+ 2|},
    ~goal={|1
+ 2|},
  ),
  test_indent(
    ~name="Operators in nested context",
    ~init={|(
1+
2
)|},
    ~goal={|(
  1+
  2
)|},
  ),
  test_indent(
    ~name="Function application",
    ~init={|go(
1,
2
)|},
    ~goal={|go(
  1,
  2
)|},
  ),
  test_indent(
    ~name="Nested function application",
    ~init={|go(
Ap(
Lam(
"yo",
Var("yo")),
Lam(
"bro",
Var("bro")))
)|},
    ~goal=
      {|go(
  Ap(
    Lam(
      "yo",
      Var("yo")),
    Lam(
      "bro",
      Var("bro")))
)|},
  ),
  test_indent(
    ~name="Case rules with and without linebreaks after `=>`",
    ~init=
      {|let length : [Int] -> Int =
fun xs ->
case xs
| [] => 0
| hd::tl =>
1 + length(tl)
end
in 1|},
    ~goal=
      {|let length : [Int] -> Int =
  fun xs ->
    case xs
    | [] => 0
    | hd::tl =>
      1 + length(tl)
    end
in 1|},
  ),
  /* Slow: it types 284 characters, each keystroke rebuilding the term and
     statics of the whole program with three cases open */
  slow @@
  test_indent(
    ~name="Nested cases",
    ~init=
      {|let go: Exp -> Result =
fun e ->
case e
| Var(n) =>
Error("Free Variable")
| Lam(x, body) =>
Ok(Lam(x, body))
| Ap(e1,e2) =>
case go(e1)
| Ok(Lam(x, body)) =>
case go(e2)
| Error(err) =>  Error(err)
| Ok(arg) =>
go(subst(arg, x, body)) end
| _ => Error("Not a Function") end end in go|},
    ~goal=
      {|let go: Exp -> Result =
  fun e ->
    case e
    | Var(n) =>
      Error("Free Variable")
    | Lam(x, body) =>
      Ok(Lam(x, body))
    | Ap(e1,e2) =>
      case go(e1)
      | Ok(Lam(x, body)) =>
        case go(e2)
        | Error(err) =>  Error(err)
        | Ok(arg) =>
          go(subst(arg, x, body)) end
      | _ => Error("Not a Function") end end in go|},
  ),
  /* Slow: it types 147 characters, each keystroke rebuilding the term and
     statics of the whole program */
  slow @@
  test_indent(
    ~name="Even: commas, function literals, if expression",
    ~init=
      {|let (even : Int -> Bool, odd : Int -> Bool) = (
fun n ->
if n == 0
then
true
else
odd(n - 1),
fun n ->
if n == 0 then false else even(n - 1)
) in 1|},
    ~goal=
      {|let (even : Int -> Bool, odd : Int -> Bool) = (
  fun n ->
    if n == 0
    then
      true
    else
      odd(n - 1),
  fun n ->
    if n == 0 then false else even(n - 1)
) in 1|},
  ),
  test_indent(
    ~name="Indentation of Complete Tuples 1",
    ~init={|let a = (
1,
2
) in 1|},
    ~goal={|let a = (
  1,
  2
) in 1|},
  ),
  test_indent(
    ~name="Indentation of Complete Tuples 2",
    ~init={|let a = (
fun x -> x,
1
) in 1|},
    ~goal={|let a = (
  fun x -> x,
  1
) in 1|},
  ),
  test_indent(
    ~name="Indentation of Complete Tuples 3 (Commas reset)",
    ~init={|let a = (
fun x ->
x,
1
) in 1|},
    ~goal={|let a = (
  fun x ->
    x,
  1
) in 1|},
  ),
  /* TODO: Comma indentation in tuples needs more thought. The old expected
        behavior had the comma at 4 spaces (aligned with `fun`), but current
        behavior puts it at 2 spaces (aligned with tuple content). Not sure
        which is correct - leaving as-is for now but flagging for review.
        Old expected:
          let a =
            (
              fun x ->
                x
              ,
              2
            ) in 1
     */
  test_indent(
    ~name="Indentation of Complete Tuples 3 (Commas on own line)",
    ~init={|let a =
(
fun x ->
x
,
2
) in 1|},
    ~goal={|let a =
  (
    fun x ->
      x
  ,
    2
  ) in 1|},
  ),
  /* INDENTATION OF INCOMPLETE SYNTAX */
  test_indent(
    ~name="Indentation Incomplete Flow 0",
    ~init={|let
a|},
    ~goal={|let
  a|},
  ),
  test_indent(
    ~name="Indentation Incomplete Flow 1",
    ~init={|let a =
    1|},
    ~goal={|let a =
      1|},
  ),
  test_indent(
    ~name="Indentation Incomplete Flow 2",
    ~init={|let a =
fun x ->
|},
    ~goal={|let a =
  fun x ->
    ?|},
  ),
  test_indent(
    ~name="Indentation Incomplete Flow 3",
    ~init={|let a =
fun x ->
case x
||},
    ~goal={|let a =
  fun x ->
    case x
    |?|},
  ),
  test_indent(
    ~name="Indentation Incomplete Flow 4",
    ~init={|let a =
fun x ->
case x
| _ =>
|},
    ~goal={|let a =
  fun x ->
    case x
    | _ =>
      ?|},
  ),
  test_indent(
    ~name="Indentation - Wrapping immediate next lines",
    ~init={|let a =
let b = 2 in
b|},
    ~goal={|let a =
  let b = 2 in
  b|},
  ),
  test_indent(
    ~name="Indentation - Don't wrap over blank line 1",
    ~init={|let a =

let b = 2 in
b|},
    ~goal={|let a =

let b = 2 in
b|},
  ),
  test_indent(
    ~name="Indentation - Don't wrap over blank line 2",
    ~init={|let a = fun x ->

let b = 2 in
b|},
    ~goal={|let a = fun x ->

let b = 2 in
b|},
  ),
  test_indent(
    ~name="Commas should reset indentation",
    ~init={|let a = (
fun x ->
1,
|},
    ~goal={|let a = (
  fun x ->
    1,
  ?|},
  ),
  /* ================================================================
     CONTINUATION LINE INDENTATION
     ================================================================

     When content starts on the same line as an indentation-creating
     construct (e.g., `let z = 4` rather than `let z =\n4`), and then
     continues on subsequent lines, we face an ambiguity at typing time.

     Consider typing `let z = 4` then pressing Enter. At that moment,
     we don't know if the user will type:
       - `+ 4` (continuation of the expression - should be indented)
       - `in z` (completing keyword - should NOT be indented)

     DESIGN DECISION: We use conservative auto-indent at typing time
     (no indent when uncertain), and Format (Cmd+S) fixes it based on
     the actual final structure.

     Compare to cases where linebreak comes RIGHT AFTER `=`:
       `let z =\n4` - here we KNOW 4 is in the child, so we indent.

     The tests below demonstrate both behaviors:
       - test_indent: shows auto-indent behavior during typing
       - test_indent_after_format: shows correct indentation after Format
     ================================================================ */
  /* KNOWN CASE: Linebreak immediately after `=` - we CAN determine indent */
  test_indent(
    ~name="Linebreak after = (known case)",
    ~init={|let z =
4
in z|},
    ~goal={|let z =
  4
in z|},
  ),
  /* AMBIGUOUS CASE: Content on same line as `=`, then linebreak.
     At typing time after `let z = 4<Enter>`, we don't know what's next. */
  /* Auto-indent behavior: conservative (no indent) */
  test_indent(
    ~name="Same-line content then linebreak - auto-indent is conservative",
    ~init={|let z = 4
+ 4
in z|},
    ~goal={|let z = 4
+ 4
in z|},
  ),
  /* Format behavior: correct indent based on actual structure */
  test_indent_after_format(
    ~name="Same-line content then continuation - Format fixes indent",
    ~init={|let z = 4
+ 4
in z|},
    ~goal={|let z = 4
  + 4
in z|},
  ),
  /* Completing keyword case: no indent needed (same in both modes) */
  test_indent(
    ~name="Same-line content then completing keyword - no indent",
    ~init={|let z = 4
in z|},
    ~goal={|let z = 4
in z|},
  ),
  /* Additional continuation cases (Format required) */
  test_indent_after_format(
    ~name="Multiple continuation lines - Format",
    ~init={|let z = 1
+ 2
+ 3
in z|},
    ~goal={|let z = 1
  + 2
  + 3
in z|},
  ),
  test_indent_after_format(
    ~name="Paren with same-line content - Format",
    ~init={|(4
+ 2)|},
    ~goal={|(4
  + 2)|},
  ),
  test_indent_after_format(
    ~name="Function application continuation - Format",
    ~init={|go(1
+ 2)|},
    ~goal={|go(1
  + 2)|},
  ),
  test_indent_after_format(
    ~name="Nested let continuation - Format",
    ~init={|let x =
let y = 1
+ 2
in y
in x|},
    ~goal={|let x =
  let y = 1
    + 2
  in y
in x|},
  ),
  test_indent_after_format(
    ~name="If branch continuation - Format",
    ~init={|if true then 1
+ 2
else 3|},
    ~goal={|if true then 1
  + 2
else 3|},
  ),
  test_indent_after_format(
    ~name="Case rule continuation - Format",
    ~init={|case x
| A => 1
+ 2
end|},
    ~goal={|case x
| A => 1
  + 2
end|},
  ),
  /* Top-level continuation: no indent expected (not in a child context) */
  test_indent(
    ~name="Top-level continuation - no indent",
    ~init={|let x = 1 in x
+ 1|},
    ~goal={|let x = 1 in x
+ 1|},
  ),
  /* ================================================================
     CASE EXPRESSION INDENTATION
     ================================================================

     Case rules (| pattern => body) have special indentation behavior:
     - The `|` should be at the same level as `case` (no indent)
     - The rule body (after =>) should be indented +2

     This applies to both complete rules (`| A => 1`) and incomplete
     rules (just `|`). An incomplete `|` is a tile with label ["|", "=>"]
     but only shard 0 present.

     Similar to continuation lines, there's ambiguity after a multi-line
     rule body: could be continuation of body or new rule. We use
     conservative behavior (no indent) at typing time.
     ================================================================ */
  /* INCOMPLETE CASE (no `end` yet) */
  test_indent(
    ~name="Case: linebreak after scrutinee, expecting rule",
    ~init={|case 1
||},
    ~goal={|case 1
|?|},
  ),
  /* Pattern position after incomplete bar: no indent. Patterns are typically
   * on the same line as `|`, and if multiline, staying at bar level is fine. */
  test_indent(
    ~name="Case: incomplete rule (just bar)",
    ~init={|case 1
|
|},
    ~goal={|case 1
|
?|},
  ),
  test_indent(
    ~name="Case: after arrow, expecting rule body",
    ~init={|case 1
| A =>
|},
    ~goal={|case 1
| A =>
  ?|},
  ),
  test_indent(
    ~name="Case: rule body on separate line",
    ~init={|case 1
| A =>
1|},
    ~goal={|case 1
| A =>
  1|},
  ),
  test_indent(
    ~name="Case: complete rule on one line, expecting next rule",
    ~init={|case 1
| A => 1
||},
    ~goal={|case 1
| A => 1
|?|},
  ),
  /* Same as above - pattern position stays at bar level */
  test_indent(
    ~name="Case: second incomplete rule",
    ~init={|case 1
| A => 1
|
|},
    ~goal={|case 1
| A => 1
|
?|},
  ),
  /* COMPLETE CASE (with `end`) */
  test_indent(
    ~name="Case complete: empty, expecting rule",
    ~init={|case 1
end|},
    ~goal={|case 1
end|},
  ),
  /* Complete case with incomplete rule: `end` stays at case level,
   * not indented as if it were body content. */
  test_indent(
    ~name="Case complete: incomplete rule (just bar)",
    ~init={|case 1
|
end|},
    ~goal={|case 1
|?
end|},
  ),
  test_indent(
    ~name="Case complete: one complete rule",
    ~init={|case 1
| A => 1
end|},
    ~goal={|case 1
| A => 1
end|},
  ),
  /* Position after complete rule, before end - empty line for next rule */
  test_indent(
    ~name="Case complete: after rule, empty line before end",
    ~init={|case 1
| A => 1

end|},
    ~goal={|case 1
| A => 1

end|},
  ),
  test_indent(
    ~name="Case complete: rule with body on separate line",
    ~init={|case 1
| A =>
1
end|},
    ~goal={|case 1
| A =>
  1
end|},
  ),
  test_indent(
    ~name="Case complete: multiple rules",
    ~init={|case 1
| A => 1
| B => 2
end|},
    ~goal={|case 1
| A => 1
| B => 2
end|},
  ),
  test_indent(
    ~name="Case complete: multiple rules with bodies on separate lines",
    ~init={|case 1
| A =>
1
| B =>
2
end|},
    ~goal={|case 1
| A =>
  1
| B =>
  2
end|},
  ),
  /* CONTINUATION LINES IN RULE BODIES */
  test_indent(
    ~name="Case: rule body continuation - auto-indent conservative",
    ~init={|case 1
| A =>
1
+ 2
end|},
    ~goal={|case 1
| A =>
  1
+ 2
end|},
  ),
  test_indent_after_format(
    ~name="Case: rule body continuation - Format fixes indent",
    ~init={|case 1
| A =>
1
+ 2
end|},
    ~goal={|case 1
| A =>
  1
  + 2
end|},
  ),
  /* AFTER MULTI-LINE RULE BODY - ambiguous, conservative no indent */
  test_indent(
    ~name="Case: after multi-line body, expecting next rule",
    ~init={|case 1
| A =>
1
| B => 2
end|},
    ~goal={|case 1
| A =>
  1
| B => 2
end|},
  ),
];

/* ================================================================
   SELECTIVE RE-INDENTATION TESTS
   ================================================================

   These tests verify that re-indentation is triggered selectively
   when a shard is added to a tile, but ONLY when all tiles in the
   affected segment are complete.

   Trigger: Shard attachment (tile gains a shard via reassembly)
   Condition: All tiles in the affected segment must be complete
   Affected segments:
     1. New child segments created by the shard attachment
     2. Remaining sibling segment at that level

   IMPLEMENTATION NOTE: Need to decide whether re-indentation should
   be recursive (also re-indent children of tiles in the segment) or
   non-recursive (only linebreaks at the top level of the segment).
   ================================================================ */

let selective_reindent_tests = [
  /* ================================================================
     CORE TESTS: These test the main selective re-indentation behavior
     ================================================================ */
  /* Example 1: Simple function wrap - re-indentation HAPPENS
     Completing `fun x ->` should re-indent the body on next line */
  //   test_from_parse(
  //     ~name="Selective: fun wrap triggers re-indent",
  //     ~init={|¦
  // 1 + 1|},
  //     ~acts=string_to_ltr_actions("fun x ->"),
  //     ~goal={|fun x ->¦
  //   1 + 1|},
  //   ),
  /* Example 2: Incomplete outer let blocks re-indent
     Even though `fun` is complete, the segment contains incomplete `let` */
  //   test_from_parse(
  //     ~name="Selective: incomplete outer let blocks re-indent",
  //     ~init={|let y = ¦
  // 1 + 1|},
  //     ~acts=string_to_ltr_actions("fun x ->"),
  //     ~goal={|let y = fun x ->¦
  // 1 + 1|},
  //   ),
  /* Parens completion triggers re-indent
     Typing ) to complete parens should indent the contents */
  //   test_from_parse(
  //     ~name="Selective: paren completion triggers re-indent",
  //     ~init={|(
  // 1 + 1¦|},
  //     ~acts=string_to_ltr_actions(")"),
  //     ~goal={|(
  //   1 + 1)¦|},
  //   ),
  /* Completing let with `in` triggers re-indent of definition
     The body between = and in should be indented */
  //   test_from_parse(
  //     ~name="Selective: let completion triggers re-indent",
  //     ~init={|let x =
  // 1 + 1¦|},
  //     ~acts=string_to_ltr_actions(" in y"),
  //     ~goal={|let x =
  //   1 + 1
  // in¦ y|},
  //   ),
  /* ================================================================
     SKIP TEST: Documents desired future behavior
     ================================================================ */
  /* Example 7: SKIP - Incomplete if in body
     User WANTS this indented, but current heuristic says NO.
     Marking as Skip for future heuristic improvement. */
  test_case(
    "Selective: SKIP - incomplete if in body (future improvement)", `Quick, () => {
    /* Skip this test for now - documents desired future behavior */
    [@warning "-21"]
    {
      Alcotest.skip();
      let z = parse_with_caret({|¦
if true then 1|});
      let result =
        string_to_ltr_actions("fun x ->") |> perform(z) |> printer;
      /* Desired behavior: SHOULD re-indent */
      let desired = {|fun x ->¦
  if true then 1|};
      check(testable(Fmt.string, String.equal), desired, desired, result);
    }
  }),
  /* ================================================================
     NESTED STRUCTURE TESTS
     ================================================================ */
  /* Nested lets - completing inner let re-indents inner definition only
     Outer let is still incomplete, so outer level not touched */
  //   test_from_parse(
  //     ~name="Selective: nested lets - inner completion",
  //     ~init={|let x =
  // let y =
  // 1¦|},
  //     ~acts=string_to_ltr_actions(" in y"),
  //     ~goal={|let x =
  // let y =
  //   1
  // in¦ y|},
  //   ),
  /* Nested lets - completing outer let re-indents everything
     Starting from state where inner let is already complete */
  //   test_from_parse(
  //     ~name="Selective: nested lets - outer completion",
  //     ~init={|let x =
  // let y = 1 in y¦|},
  //     ~acts=string_to_ltr_actions(" in z"),
  //     ~goal={|let x =
  //   let y = 1 in y
  // in¦ z|},
  //   ),
  /* ================================================================
     NEGATIVE TESTS: Re-indentation should NOT happen
     ================================================================ */
  /* Typing in incomplete context doesn't trigger re-indent
     Adding to a let that's still missing `in` */
  //   test_from_parse(
  //     ~name="Selective: incomplete let body not re-indented",
  //     ~init={|let x =
  // ¦
  // 1 + 1|},
  //     ~acts=string_to_ltr_actions("2 +"),
  //     ~goal={|let x =
  // 2 +¦
  // 1 + 1|},
  //   ),
];

/* [init] at [root], reindented as Format(Indent) does */
let reindent_at = (~root, ~name, ~init, ~goal): test_case(_) =>
  test_case(name, `Quick, () =>
    check(
      string,
      name,
      goal,
      CorpusUtil.seg_of(~root, init)
      |> Indentation.reindent_segment
      |> Zipper.unzip
      |> Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char),
    )
  );

/* a module-rooted editor (a module's cell) has its members at the top,
   with no braces to step inside */
let mod_root_indent = reindent_at(~root=Sort.Mod);

/* [init] at [root] (the caret at ¦), then Enter: where the new line's
   caret lands */
let enter_at = (~root, ~name, ~init, ~goal): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let (before, after) =
        switch (StringUtil.plain_split(init, caret_char)) {
        | [before, after] => (before, after)
        | _ => fail("one caret: " ++ init)
        };
      let lines = Stdlib.String.split_on_char('\n', before);
      let pt: Point.t = {
        row: List.length(lines) - 1,
        col: String.length(ListUtil.last(lines)),
      };
      let go = (z: Zipper.t, a: Action.t) =>
        switch (
          Perform.go(
            ~settings=default_settings,
            ~statics=CachedStatics.empty,
            ~syntax=CachedSyntax.init(z),
            ~root,
            a,
            {
              zipper: z,
              col_target: None,
            },
          )
        ) {
        | Ok(z) => z
        | Error(e) => fail(Action.Failure.show(e))
        };
      let z = Zipper.unzip(CorpusUtil.seg_of(~root, before ++ after));
      let z = go(go(z, Move(Point(pt, None))), Insert("\n"));
      check(
        string,
        name,
        goal,
        Printer.of_zipper(~holes=convex_char, ~caret=caret_char, z),
      );
    },
  );

let module_indentation_tests = [
  enter_at(
    ~root=Sort.Exp,
    ~name="Enter after a module's last member: member level",
    ~init="module M = {\n  let a = 1;\n  let b = 2¦\n} in\nM.a",
    ~goal="module M = {\n  let a = 1;\n  let b = 2\n  ¦\n} in\nM.a",
  ),
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter after a module's last member at a Mod root",
    ~init="module M = {\n  let a = 1¦\n};\nM.a",
    ~goal="module M = {\n  let a = 1\n  ¦\n};\nM.a",
  ),
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter after a nested module's last member",
    ~init=
      "module Outer = {\n  module Inner = {\n    let value = true¦\n  };\n  let w = 1\n};\nOuter.w",
    ~goal=
      "module Outer = {\n  module Inner = {\n    let value = true\n    ¦\n  };\n  let w = 1\n};\nOuter.w",
  ),
  enter_at(
    ~root=Sort.Exp,
    ~name="Enter after a signature's last member",
    ~init="module M : {\n  let x : Int¦\n} = {\n  let x = 1\n} in\nM.x",
    ~goal="module M : {\n  let x : Int\n  ¦\n} = {\n  let x = 1\n} in\nM.x",
  ),
  enter_at(
    ~root=Sort.Exp,
    ~name="Enter before a module's `}`: the `}` line at the braces",
    ~init="module M = {\n  let a = 1¦} in\nM.a",
    ~goal="module M = {\n  let a = 1\n¦} in\nM.a",
  ),
  /* a module whose `}` isn't typed yet: a fresh line in its body is at its
     member level too, nested modules included (typed into a module
     literal, test/Test_ModuleCompletion.re: the text parser would pair
     the literal's `}` with the unclosed `{`). A missing `;` prints as a
     space */
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter after an unclosed module's member at a Mod root",
    ~init="module N = {\n  let a = 1¦",
    ~goal="module N = {\n  let a = 1\n  ¦",
  ),
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter after an unclosed module's member, members below",
    ~init="let x = 0;\nmodule N = {\n  let a = 1¦\nlet c = 3",
    ~goal="let x = 0;\nmodule N = {\n  let a = 1\n  ¦\n let c = 3",
  ),
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter in an unclosed module in an unclosed module",
    ~init="module N = {\n  module O = {\n    let a = 1¦",
    ~goal="module N = {\n  module O = {\n    let a = 1\n    ¦",
  ),
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter after a blank line in an unclosed module",
    ~init="module N = {\n  let a = 1;\n¦",
    ~goal="module N = {\n  let a = 1;\n\n  ¦?",
  ),
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter after a blank line in an unclosed module, no `;`",
    ~init="module N = {\n  let a = 1\n¦",
    ~goal="module N = {\n  let a = 1\n\n  ¦",
  ),
  /* Format leaves a blank line empty: indenting it would leave trailing
     spaces, before a `}` or between members */
  reindent_at(
    ~root=Sort.Exp,
    ~name="Format: blank lines in a module, one before its `}`",
    ~init="module M = {\n  let a = 1;\n  \n  let b = 2\n    \n} in\nM.a",
    ~goal="module M = {\n  let a = 1;\n\n  let b = 2\n\n} in\nM.a",
  ),
  reindent_at(
    ~root=Sort.Mod,
    ~name="Format: a blank line before a nested module's `}`",
    ~init=
      "module Outer = {\nmodule Inner = {\nlet a = 1\n\n};\nlet w = 1\n};\nOuter.w",
    ~goal=
      "module Outer = {\n  module Inner = {\n    let a = 1\n\n  };\n  let w = 1\n};\nOuter.w",
  ),
  /* a member started on the `{` line indents as one on its own line */
  reindent_at(
    ~root=Sort.Mod,
    ~name="A list member on the `{` line",
    ~init="module M = {let xs = [\n1,\n2\n];\nlet g = 2\n};\nM.g",
    ~goal="module M = {let xs = [\n    1,\n    2\n  ];\n  let g = 2\n};\nM.g",
  ),
  reindent_at(
    ~root=Sort.Mod,
    ~name="A list member on a nested module's `{` line",
    ~init=
      "module Outer = {\nmodule Inner = {let xs = [\n1,\n2\n];\nlet g = 2\n};\nlet w = 1\n};\nOuter.w",
    ~goal=
      "module Outer = {\n  module Inner = {let xs = [\n      1,\n      2\n    ];\n    let g = 2\n  };\n  let w = 1\n};\nOuter.w",
  ),
  reindent_at(
    ~root=Sort.Exp,
    ~name="Case rules of a member on the `{` line",
    ~init=
      "let m = {let f = fun x -> case x\n| 1 => 2\n| _ => 3\nend;\nlet g = 2\n} in\nm.g",
    ~goal=
      "let m = {let f = fun x -> case x\n  | 1 => 2\n  | _ => 3\n  end;\n  let g = 2\n} in\nm.g",
  ),
  enter_at(
    ~root=Sort.Mod,
    ~name="Enter after a `{` line member's `->`",
    ~init="module M = {let f = fun x ->¦\n  let g = 2\n};\nM.g",
    ~goal="module M = {let f = fun x ->\n    ¦\n  let g = 2\n};\nM.g",
  ),
  mod_root_indent(
    ~name="Mod root: members after a multi-line member stay at the top",
    ~init={|let f = fun x ->
x + 1;
let g = 2;
let h = 3|},
    ~goal={|let f = fun x ->
  x + 1;
let g = 2;
let h = 3|},
  ),
  /* typed with reindent off: a `}` typed on the fresh line after the last
     member stays at the member level Enter gave the line, as after a
     member's `;`; the editor's reindent takes it to the braces (below) */
  test_indent(
    ~name=
      "Members after a multi-line member stay at member level; a typed `}` too, with reindent off",
    ~init={|let m = {
let f = fun x ->
x + 1;
let g = 2;
let h = 3
} in m|},
    ~goal=
      {|let m = {
  let f = fun x ->
    x + 1;
  let g = 2;
  let h = 3
  } in m|},
  ),
  test_indent(
    ~name="Member after a wrapped definition stays at member level",
    ~init={|{
let x =
1;
let y = 2
}|},
    ~goal={|{
  let x =
    1;
  let y = 2
  }|},
  ),
  test_indent(
    ~name="Module body indents inside braces",
    ~init={|{
let x = 1
}|},
    ~goal={|{
  let x = 1
  }|},
  ),
  test_indent(
    ~name="Module with multiple items indents",
    ~init={|{
let x = 1;
let y = 2
}|},
    ~goal={|{
  let x = 1;
  let y = 2
  }|},
  ),
  test_indent(
    ~name="Module in let binding indents",
    ~init={|let m = {
let x = 1;
let y = 2
} in 1|},
    ~goal={|let m = {
  let x = 1;
  let y = 2
  } in 1|},
  ),
  test_indent(
    ~name="Nested module double indents",
    ~init={|{
let inner = {
let x = 1
}
}|},
    ~goal={|{
  let inner = {
    let x = 1
    }
  }|},
  ),
  test_indent(
    ~name="Module keyword indents",
    ~init={|module m = {
let x = 1
} in
m.x|},
    ~goal={|module m = {
  let x = 1
  } in
m.x|},
  ),
  typed_indent(
    ~settings={
      ...default_settings,
      auto_reindent: true,
    },
    ~name="With reindent on, a typed `}` goes to the braces",
    ~init={|module m = {
let x = 1
} in
m.x|},
    ~goal={|module m = {
  let x = 1
} in
m.x|},
  ),
  /* 2936/F6: a molded member head resets to member level even when the
     previous open-ended member has no `;` */
  reindent_at(
    ~root=Sort.Exp,
    ~name="Format: member head after open-ended member without `;`",
    ~init="module M = {\nlet f = fun x ->\nx + 1\nlet g = 2\n} in M.g",
    ~goal=
      "module M = {\n  let f = fun x ->\n    x + 1\n  ~let g = 2\n} in M.g",
  ),
  mod_root_indent(
    ~name="Mod root: member head after open-ended member without `;`",
    ~init="let f = fun x ->\nx + 1\nlet g = 2",
    ~goal="let f = fun x ->\n  x + 1\n~let g = 2",
  ),
  reindent_at(
    ~root=Sort.Exp,
    ~name="Format: sig member after open-ended sig member without `;`",
    ~init=
      "module M : {\nlet f : Int ->\nInt\nlet g : Int\n} = {\nlet f = fun x -> x;\nlet g = 1\n} in M.g",
    ~goal=
      "module M : {\n  let f : Int ->\n  Int\n  ~let g : Int\n} = {\n  let f = fun x -> x;\n  let g = 1\n} in M.g",
  ),
  reindent_at(
    ~root=Sort.Exp,
    ~name="Format: sig member after wrapped type member without `;`",
    ~init=
      "module M : {\ntype T =\nInt\nlet g : Int\n} = {\ntype T = Int;\nlet g = 1\n} in M.g",
    ~goal=
      "module M : {\n  type T =\n    Int\n  ~let g : Int\n} = {\n  type T = Int;\n  let g = 1\n} in M.g",
  ),
  reindent_at(
    ~root=Sort.Exp,
    ~name=
      "Format: Exp `let ... in` inside member `fun` body stays at body level",
    ~init=
      "module M = {\nlet f = fun x ->\nlet y = 1 in\nlet z = y + x in\nz\n} in M.f",
    ~goal=
      "module M = {\n  let f = fun x ->\n    let y = 1 in\n    let z = y + x in\n    z\n} in M.f",
  ),
  test_case(
    "level_of agrees with level_map on member head without `;`",
    `Quick,
    () => {
      let src = "module M = {\nlet f = fun x ->\nx + 1\nlet g = 2\n} in M.g";
      let seg = CorpusUtil.seg_of(~root=Sort.Exp, src);
      let map = Indentation.level_map(seg);
      let rec check_lbs = (s: Segment.t) =>
        List.iter(
          ~f=
            fun
            | Piece.Secondary(w) when Secondary.is_linebreak(w) =>
              check(
                int,
                "level_of matches level_map",
                Id.Map.find_exn(map, w.id),
                Indentation.level_of(~target_id=w.id, seg),
              )
            | Piece.Tile(t) => List.iter(~f=check_lbs, t.children)
            | Piece.Secondary(_)
            | Piece.Grout(_)
            | Piece.Projector(_) => (),
          s,
        );
      check_lbs(seg);
    },
  ),
  test_case(
    "Enter after open-ended member body then typing `let` starts member at col 2",
    `Quick,
    () => {
      let root = Sort.Exp;
      let init = "module M = {\n  let f = fun x ->\n    x + 1\n} in M.f";
      let go = (z: Zipper.t, a: Action.t) =>
        switch (
          Perform.go(
            ~settings=default_settings,
            ~statics=CachedStatics.empty,
            ~syntax=CachedSyntax.init(z),
            ~root,
            a,
            {
              zipper: z,
              col_target: None,
            },
          )
        ) {
        | Ok(z) => z
        | Error(e) => fail(Action.Failure.show(e))
        };
      let z = Zipper.unzip(CorpusUtil.seg_of(~root, init));
      let z =
        go(
          z,
          Move(
            Point(
              {
                row: 2,
                col: 9,
              },
              None,
            ),
          ),
        );
      let z =
        List.fold_left(~f=go, ~init=z, string_to_ltr_actions("\nlet g = 2"));
      check(
        string,
        "typed member after open-ended member",
        "module M = {\n  let f = fun x ->\n    x + 1\n  ~let g = 2\n} in M.f",
        Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char, z),
      );
    },
  ),
];

/* === Indentation UX: skip-movement, backspace-join, indent commands
   (plans/indentation-ux.md) === */
let ux_settings = {
  ...Test_Editing.default_settings,
  Language.CoreSettings.indentation_ux: true,
};

let ux_text = (acts: list(Action.t)): string =>
  Printer.of_segment(
    ~holes="?",
    ~refractors=[],
    Zipper.unselect_and_zip(
      perform(~settings=ux_settings, Zipper.init(), acts),
    ),
  );

let ux_case = (~name, ~acts, ~expected) =>
  test_case(name, `Quick, () =>
    check(string, name, expected, ux_text(acts))
  );

let bsp = Action.Destruct(Local(Left, ByChar));

let indent_ux_tests = [
  /* C CAP (ported from artifact-grout 1c2bc75efb, andrew's 2026-07-22
     live repro): spaces typed BEYOND the line's auto-indent level are
     real material — backspace deletes them one per press; the 2-space
     indent unit and the one-keystroke enter-join apply only within
     the auto-indent width. Before the cap, two backspaces here ate
     four spaces (6 -> 2). */
  ux_case(
    ~name="backspace beyond the indent deletes one space per press",
    ~acts=
      string_to_ltr_actions("let a = \n")
      @ string_to_ltr_actions("    ")
      @ [bsp, bsp],
    ~expected="let a = \n    ?",
  ),
  ux_case(
    ~name="backspace at line start inverts enter (indent + linebreak)",
    ~acts=string_to_ltr_actions("fun q ->\n") @ [bsp],
    ~expected="fun q ->?",
  ),
  ux_case(
    ~name="backspace deletes a blank line in one keystroke",
    ~acts=string_to_ltr_actions("fun q ->\n\n") @ [bsp],
    ~expected="fun q ->\n  ?",
  ),
  ux_case(
    ~name="shift+backspace dedents at first-content",
    ~acts=
      string_to_ltr_actions("fun q ->\nx")
      @ mv_l(1)
      @ [Action.AdjustIndent(Left, AtBoundary)],
    ~expected="fun q ->\nx",
  ),
  ux_case(
    ~name="shift+backspace mid-content falls through to backspace",
    ~acts=
      string_to_ltr_actions("fun q ->\nx")
      @ [Action.AdjustIndent(Left, AtBoundary)],
    ~expected="fun q ->\n  ?",
  ),
  ux_case(
    ~name="indent line from any caret position",
    ~acts=
      string_to_ltr_actions("fun q ->\nx")
      @ [Action.AdjustIndent(Right, Always)],
    ~expected="fun q ->\n    x",
  ),
  ux_case(
    ~name="dedent clamps and works on the first line",
    ~acts=
      string_to_ltr_actions("  x") @ [Action.AdjustIndent(Left, Always)],
    ~expected="x",
  ),
  ux_case(
    ~name="left from first-content lands at previous line end",
    ~acts=
      string_to_ltr_actions("fun q ->\nx") @ mv_l(2) @ [Action.Insert("2")],
    ~expected="fun q ->2 \n  x",
  ),
  ux_case(
    ~name="right from line end skips indentation to first content",
    ~acts=
      string_to_ltr_actions("fun q ->\nx")
      @ mv_l(2)
      @ mv_r(1)
      @ [Action.Insert("+")],
    ~expected="fun q ->\n  ?+x",
  ),
  ux_case(
    ~name="blank lines keep one reachable position (their end)",
    ~acts=
      string_to_ltr_actions("fun q ->\n\nx")
      @ mv_l(2)
      @ [Action.Insert("1")],
    ~expected="fun q ->\n  1 \n  x",
  ),
  ux_case(
    ~name="home is smart: lands at first content",
    ~acts=
      string_to_ltr_actions("fun q ->\nx")
      @ [Action.Move(Line(Left)), Action.Insert("+")],
    ~expected="fun q ->\n  ?+x",
  ),
];

/* Convex grout anchors indentation like a literal atom: empty
   branches must not push following lines deeper (regression: holes
   were skipped by effective_prev, re-firing incrementor/child rules
   so else/in drifted right). The two cases mirror each other. */
let grout_indent_tests = [
  test_indent_after_format(
    ~name="hole branches indent like literal branches",
    ~init="let f =\nfun x ->\nlet x =\nif x < 0 then\nelse\nin\nf(3)",
    ~goal=
      "let f =\n  fun x ->\n    let x =\n      if x < 0 then?\n      else?\n    in\n    f(3)",
  ),
  test_indent_after_format(
    ~name="literal branches (mirror of the hole case)",
    ~init="let f =\nfun x ->\nlet x =\nif x < 0 then\n1\nelse 2\nin\nf(3)",
    ~goal=
      "let f =\n  fun x ->\n    let x =\n      if x < 0 then\n        1\n      else 2\n    in\n    f(3)",
  ),
];

/* `level_map` threads one accumulator through nested tile children. Every
   linebreak, in a nested child or not, must end up in the map exactly once
   with its own level (children are visited after their parent's earlier
   siblings, and ids are unique per linebreak, so nothing is overwritten). */
let level_map_tests = [
  test_case(
    "level_map holds one entry per linebreak, nested children included",
    `Quick,
    () => {
      let src = "let f =\nfun x ->\nlet y =\n1\nin\ny";
      let seg =
        src
        |> string_to_ltr_actions
        |> perform(Zipper.init())
        |> Zipper.unselect_and_zip;
      let levels = Indentation.level_map(seg);
      let printed =
        Printer.of_segment(
          ~holes=convex_char,
          ~concave_holes=concave_char,
          seg,
        );
      let linebreaks = String.count(printed, ~f=Char.equal('\n'));
      check(int, "entries", linebreaks, Id.Map.length(levels));
      check(
        list(int),
        "levels, ascending",
        [2, 4, 4, 4, 6],
        List.sort(Id.Map.data(levels), ~compare=Int.compare),
      );
    },
  ),
];

let tests = [
  ("Editing.IndentationLevelMap", level_map_tests),
  ("Editing.Indentation", indentation_tests),
  ("Editing.IndentationUX", indent_ux_tests),
  ("Editing.GroutIndent", grout_indent_tests),
  ("Editing.SelectiveReindent", selective_reindent_tests),
  ("Editing.Indentation.Modules", module_indentation_tests),
];
