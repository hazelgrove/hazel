open Util;
open Alcotest;
open Haz3lcore;
open Test_Editing;

let test_indent = (~name, ~init, ~goal): test_case(_) => {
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
      |> perform(Zipper.init())
      |> Printer.of_zipper(
           ~holes=convex_char,
           ~concave_holes=concave_char,
           /* No caret for now */
         ),
    )
  );
};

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
      /* The caret is before the hole of the last definition, as when its
         `let` is typed, so the new line is the definition's. That it is
         one level in and not four is the pinned property. */
      "let a =\nlet b =\nlet c =\nlet d =\n  9",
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
    ~init={|fun x ->
case x
| 0 => 1
| _ =>
2
end|},
    ~goal={|fun x ->
  case x
  | 0 => 1
  | _ =>
    2
  end|},
  ),
  /* Typing the whole recursive function checks it after every character. */
  slow(
    test_indent(
      ~name="Case rules in the definition of length",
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
  /* A comma typed at the start of a line is a leading delimiter: the
     line moves to the tuple's element level (with `fun x ->`), and the
     next element follows there. (Before, the line kept the paren's
     level, 2, which the next element did not follow.) */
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
  /* Pattern position after incomplete bar: the line after `|` is in its
   * pattern (the `=>` is pending), indented like the pattern after
   * `let` on its own line. */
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
  /* Same as above - pattern position is inside the bar's pattern */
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
    /* Enter after `1` stays in the rule body (no `|` or `end` typed on
       the new line yet), so typing gives what Format gives */
    ~name="Case: rule body continuation - Enter keeps the body level",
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

let module_indentation_tests = [
  test_indent(
    ~name="Members after a multi-line member stay at member level",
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

/* Typing-time indentation follows two rules.
   1. Pending delimiters come last: while a tile is incomplete, lines
      after its last typed shard belong to that shard's child, so Enter
      keeps the level of the block being typed in.
   2. A typed leading delimiter dedents its line: when the first token
      on a line becomes a shard of an enclosing tile, the line moves to
      that tile's level.
   Each case starts from `init` (¦ marks the caret), types `typed`, and
   checks the text with the caret. Settings are the tests' defaults
   (auto_reindent off): only the current line follows a changed delimiter. */
let typed_with = (~settings, ~name, ~init, ~typed, ~expected) =>
  test_case(name, `Quick, () =>
    check(
      string,
      name,
      expected,
      string_to_ltr_actions(typed)
      |> perform(~settings, parse_with_caret(init))
      |> Test_Editing.printer,
    )
  );

let typed = typed_with(~settings=Test_Editing.default_settings);

let reindent_on = {
  ...Test_Editing.default_settings,
  Language.CoreSettings.auto_reindent: true,
};

let first_expression = (~typed, ~expected, ~completed) =>
  test_case("first expression: " ++ String.escaped(typed), `Quick, () =>
    List.iter(
      [default_settings, reindent_on],
      ~f=settings => {
        let z =
          perform(~settings, Zipper.init(), string_to_ltr_actions(typed));
        check(string, "typed indentation", expected, printer(z));
        check(
          string,
          "completion closes after the identifier",
          completed,
          Test_TabDispatch.completed_text(z),
        );
      },
    )
  );

let pending_delimiter_tests = [
  test_case(
    "Wrapping through a linebreak aligns the closer at the selection focus",
    `Quick,
    () => {
      let z = parse_zipper("  §1\n¦");
      check(
        string,
        "wrapped selection",
        "  (§1\n  ¦)",
        perform(z, [Insert("(")]) |> printer,
      );
    },
  ),
  test_case(
    "Pasting a newline and spaces before an existing closer is an exact splice",
    `Quick,
    () => {
      let widths = ["", " ", "  "];
      let check_line = ((margin, existing)) => {
        let before = margin ++ "(\n" ++ margin ++ "  1";
        let after = existing ++ ")";
        let z = parse_with_caret(before ++ "¦" ++ after);
        List.iter(
          widths,
          ~f=spaces => {
            let pasted = "\n" ++ spaces;
            check(
              string,
              "only the clipboard text was inserted",
              before ++ pasted ++ "¦" ++ after,
              perform(z, [Paste(pasted)]) |> printer,
            );
          },
        );
      };
      List.iter(List.cartesian_product(widths, widths), ~f=check_line);
    },
  ),
  test_case(
    "Backspace uses Enter's width in a manually indented block",
    `Quick,
    () => {
      let z = parse_with_caret("  (\n    1¦");
      let entered = perform(~settings=ux_settings, z, [Insert("\n")]);
      check(
        string,
        "an extra space comes off alone",
        printer(entered),
        perform(~settings=ux_settings, entered, [Insert(" "), bsp])
        |> printer,
      );
      check(
        string,
        "one press joins the lines",
        printer(z),
        perform(~settings=ux_settings, entered, [bsp]) |> printer,
      );
      check(
        string,
        "without join, one press removes an indent unit",
        "  (\n    1\n  ¦",
        perform(entered, [bsp]) |> printer,
      );
    },
  ),
  test_case(
    "A pasted closer aligns only the caret line with Auto re-indent off",
    `Quick,
    () => {
      let z = parse_with_caret("  (\n    1¦");
      let clipboard = Parser.prepare_clipboard(z, "\n    + 2\n    )");
      check(
        string,
        "align the closer and leave the other pasted row alone",
        "  (\n    1\n+ 2\n  )¦",
        perform(z, [Paste(clipboard)]) |> printer,
      );
    },
  ),
  typed(
    ~name="Enter stays inside a manually indented block",
    ~init="  (\n    1¦",
    ~typed="\n",
    ~expected="  (\n    1\n    ¦",
  ),
  typed(
    ~name="An opener after a multiline comment uses its last row",
    ~init="  #( hi\n      )# (\n        1\n        ¦",
    ~typed=")",
    ~expected="  #( hi\n      )# (\n        1\n      )¦",
  ),
  test_case(
    "The caret line can start inside an earlier child",
    `Quick,
    () => {
      let z =
        perform(
          parse_with_caret("let x\n= ¦1 in x"),
          [AdjustIndent(Right, Always)],
        );
      check(
        string,
        "indent the equals line",
        "let x\n  = ¦1 in x",
        printer(z),
      );
    },
  ),
  typed(
    ~name="A fold before a closer owns the start of the line",
    ~init="(\n    ^^fold(1)¦",
    ~typed=")",
    ~expected="(\n    ^^fold(1))¦",
  ),
  typed(
    ~name="Match a manually indented opening bracket",
    ~init="  (\n  ¦",
    ~typed=")",
    ~expected="  (?\n  )¦",
  ),
  typed(
    ~name="A comma stays with manually indented elements",
    ~init="  [\n    1\n    ¦",
    ~typed=",",
    ~expected="  [\n    1\n    ,¦?",
  ),
  test_case(
    "A pasted keyword becoming a name restores clamped comment rows",
    `Quick,
    () => {
      let z = parse_with_caret("let x =\n  1¦ #( a\nb\n c\n    d )#");
      let pasted = perform(~settings=reindent_on, z, [Paste("\n  in")]);
      check(
        string,
        "the keyword moves left with its comment",
        "let x =\n  1\nin¦? #( a\nb\nc\n  d )#",
        printer(pasted),
      );
      check(
        string,
        "each row returns to its original column",
        "let x =\n  1\n  ~inp¦ #( a\nb\n c\n    d )#",
        perform(~settings=reindent_on, pasted, [Insert("p")]) |> printer,
      );
    },
  ),
  test_case(
    "Backspacing a keyword restores the line and comment",
    `Quick,
    () => {
      let z = parse_with_caret("let x =\n  1\n  i¦ #(a\n   b)#");
      let restored = perform(z, [Insert("n"), bsp]);
      check(string, "back to i", printer(z), printer(restored));
      check(
        string,
        "continue with it",
        printer(perform(z, [Insert("t")])),
        printer(perform(restored, [Insert("t")])),
      );
    },
  ),
  test_case(
    "Backspace forming a keyword aligns it again",
    `Quick,
    () => {
      let z =
        perform(
          parse_with_caret("let x =\n  1¦"),
          [
            Insert("\n"),
            Insert("i"),
            Insert("n"),
            Insert("p"),
            bsp,
            Insert(" "),
            Insert("x"),
          ],
        );
      check(string, "corrected in", "let x =\n  1\nin x¦", printer(z));
    },
  ),
  test_case(
    "Deleting the buffer discards clamped comment originals",
    `Quick,
    () => {
      let z =
        perform(parse_with_caret("let x =\n  i¦ #(a\nb)#"), [Insert("n")]);
      check(int, "clamped", 1, List.length(z.clamped_comments));
      let empty = perform(z, [Select(All), bsp]);
      check(int, "discarded", 0, List.length(empty.clamped_comments));
    },
  ),
  test_case(
    "Nested block comments clamp and restore; line comments never clamp",
    `Quick,
    () => {
      let nested =
        parse_with_caret("let x =\n  1\n  i¦ #( a\n #( b )#\n   c )#");
      let clamped = perform(nested, [Insert("n")]);
      check(
        int,
        "nested block clamped",
        1,
        List.length(clamped.clamped_comments),
      );
      check(
        string,
        "nested block shifted",
        "let x =\n  1\nin¦ #( a\n#( b )#\n c )#?",
        printer(clamped),
      );
      let restored = perform(clamped, [Insert("p")]);
      check(
        int,
        "nested block restored",
        0,
        List.length(restored.clamped_comments),
      );
      check(
        string,
        "nested block margins restored",
        "let x =\n  1\n  ~inp¦ #( a\n #( b )#\n   c )#",
        printer(restored),
      );
      let line = parse_with_caret("let x =\n  1\n  i¦ # a\nb");
      let moved = perform(line, [Insert("n")]);
      check(
        int,
        "line comment never clamped",
        0,
        List.length(moved.clamped_comments),
      );
      let unclosed =
        perform(clamped, [move_point(~row=2, ~col=5, ()), bsp]);
      check(
        int,
        "turning a clamped block into a line comment prunes it",
        0,
        List.length(unclosed.clamped_comments),
      );
    },
  ),
  /* Cyrus's example: the second Enter used to land at column 0, as if
     the pending `in` sat right after `+ A` */
  typed(
    ~name="type: Enter after a summand keeps the summand level",
    ~init="¦",
    ~typed="type A =\n+ A\n",
    ~expected="type A =\n  + A\n  ¦",
  ),
  typed(
    ~name="type: the next summand stays at the summand level",
    ~init="¦",
    ~typed="type A =\n+ A\n+ B",
    ~expected="type A =\n  + A\n  + B¦",
  ),
  typed(
    ~name="type: `in` typed at line start goes to column 0",
    ~init="¦",
    ~typed="type A =\n+ A\n+ B\nin",
    ~expected="type A =\n  + A\n  + B\nin¦?",
  ),
  typed(
    ~name="type: the body after `in` is at column 0",
    ~init="¦",
    ~typed="type A =\n+ A\n+ B\nin\n1",
    ~expected="type A =\n  + A\n  + B\nin\n1¦",
  ),
  typed(
    ~name="let: Enter after the definition keeps its level",
    ~init="¦",
    ~typed="let x =\n1\n",
    ~expected="let x =\n  1\n  ¦",
  ),
  typed(
    ~name="let: `in` typed at line start dedents",
    ~init="¦",
    ~typed="let x =\n1\nin",
    ~expected="let x =\n  1\nin¦?",
  ),
  typed(
    ~name="let: same-line definition, Enter stays at the line's level",
    ~init="¦",
    ~typed="let x = 1\n",
    ~expected="let x = 1\n¦",
  ),
  typed(
    ~name="let: missing equals with in already present has no pending closer",
    ~init="¦",
    ~typed="let x in\n1\n",
    ~expected="let x in\n1\n¦",
  ),
  typed(
    ~name="nested lets: inner `in` dedents to the inner let",
    ~init="¦",
    ~typed="let x =\nlet y =\n1\n",
    ~expected="let x =\n  let y =\n    1\n    ¦",
  ),
  typed(
    ~name="nested lets: inner `in`, then the inner body at its level",
    ~init="¦",
    ~typed="let x =\nlet y =\n1\nin\ny\n",
    ~expected="let x =\n  let y =\n    1\n  in\n  y\n  ¦",
  ),
  typed(
    ~name="nested lets: outer `in` dedents to column 0",
    ~init="¦",
    ~typed="let x =\nlet y =\n1\nin\ny\nin",
    ~expected="let x =\n  let y =\n    1\n  in\n  y\nin¦?",
  ),
  typed(
    ~name="if: Enter in the then branch keeps its level",
    ~init="¦",
    ~typed="if c then\n1\n",
    ~expected="if c then\n  1\n  ¦",
  ),
  typed(
    ~name="if: `else` at line start dedents, its branch indents",
    ~init="¦",
    ~typed="if c then\n1\nelse\n2",
    ~expected="if c then\n  1\nelse\n  2¦",
  ),
  typed(
    ~name="if: `then` at line start dedents",
    ~init="¦",
    ~typed="if c\nthen\n1",
    ~expected="if c\nthen\n  1¦",
  ),
  typed(
    ~name="list: Enter after an element keeps the element level",
    ~init="¦",
    ~typed="[\n1,\n2\n",
    ~expected="[\n  1,\n  2\n  ¦",
  ),
  typed(
    ~name="list: `]` at line start dedents",
    ~init="¦",
    ~typed="[\n1,\n2\n]",
    ~expected="[\n  1,\n  2\n]¦",
  ),
  typed(
    ~name="tuple: `)` at line start dedents",
    ~init="¦",
    ~typed="(\n1,\n2\n)",
    ~expected="(\n  1,\n  2\n)¦",
  ),
  typed(
    ~name="module: Enter after a member keeps the member level",
    ~init="¦",
    ~typed="module M = {\nlet a = 1;\nlet b = 2;\n",
    ~expected="module M = {\n  let a = 1;\n  let b = 2;\n  ¦?",
  ),
  typed(
    ~name="module: `}` at line start dedents",
    ~init="¦",
    ~typed="module M = {\nlet a = 1;\nlet b = 2\n}",
    ~expected="module M = {\n  let a = 1;\n  let b = 2\n}¦",
  ),
  typed(
    ~name="case: align the second bar as soon as it is typed",
    ~init="¦",
    ~typed="case []\n| [] =>\n1 + 2\n|",
    ~expected="case []\n| [] =>\n  1 + 2\n|¦?",
  ),
  typed(
    ~name="case: rule of a function defined inline",
    ~init="¦",
    ~typed="let f = fun x -> case x | 0 => 5\n|",
    ~expected="let f = fun x -> case x | 0 => 5\n  |¦?",
  ),
  /* case, closed */
  typed(
    ~name="case: Enter after an arm body keeps the body level",
    ~init="case x\n| A =>\n  1¦\nend",
    ~typed="\n",
    ~expected="case x\n| A =>\n  1\n  ¦\nend",
  ),
  typed(
    ~name="case: continuing an arm above the next rule keeps the body level",
    ~init="case x\n| A =>\n  1¦\n| B => 2\nend",
    ~typed="\n+ 2",
    ~expected="case x\n| A =>\n  1\n  + 2¦\n| B => 2\nend",
  ),
  /* Slow cases type an entire second rule, checking each incomplete arrow. */
  slow @@
  typed(
    ~name="case: `| B =>` at line start moves to arm level",
    ~init="case x\n| A =>\n  1¦\nend",
    ~typed="\n| B =>",
    ~expected="case x\n| A =>\n  1\n| B =>¦?\nend",
  ),
  slow @@
  typed(
    ~name="case: the new rule's body follows at body level",
    ~init="case x\n| A =>\n  1¦\nend",
    ~typed="\n| B =>\n2",
    ~expected="case x\n| A =>\n  1\n| B =>\n  2¦\nend",
  ),
  typed(
    ~name="case: a bare `|` aligns immediately above end",
    ~init="case x\n| A =>\n  1¦\nend",
    ~typed="\n|",
    ~expected="case x\n| A =>\n  1\n|¦?\nend",
  ),
  test_case(
    "Format agrees with the typed bar before the arrow",
    `Quick,
    () => {
      let z = parse_with_caret("case x\n| A =>\n  1¦\nend");
      let z = perform(z, string_to_ltr_actions("\n|"));
      check(
        string,
        "after Format",
        printer(z),
        printer(perform(z, [Format(Indent)])),
      );
    },
  ),
  test_case(
    "pasting a rule dedents its existing line",
    `Quick,
    () => {
      let z = parse_with_caret("case x\n| A =>\n  1\n  ¦\nend");
      check(
        string,
        "pasted header and body",
        "case x\n| A =>\n  1\n| B =>\n  2¦\nend",
        perform(~settings=reindent_on, z, [Paste("| B =>\n2")]) |> printer,
      );
    },
  ),
  test_case(
    "accepting a rule arrow preserves the rule margin",
    `Slow,
    () => {
      /* Typing leaves the caret immediately after the equals, before
         the implicit operand hole. */
      let z =
        perform(
          parse_with_caret("case x\n| A =>\n  1\n  ¦\nend"),
          string_to_ltr_actions("| B ="),
        );
      let expected = "case x\n| A =>\n  1\n| B =>¦?\nend";
      let tab = CompletionQuery.tab_action(z) |> Option.value_exn;
      check(string, "Tab", expected, perform(z, [tab]) |> printer);
      check(
        string,
        "ApplyCompletion",
        expected,
        perform(z, [ApplyCompletion(Next)]) |> printer,
      );
      let z =
        Zipper.set_buffer(
          z,
          ~mode=Unparsed,
          ~content=TyDi.mk_unparsed_buffer(">"),
        );
      check(
        string,
        "accepted buffer",
        expected,
        perform(~settings=reindent_on, z, [Buffer(Accept)]) |> printer,
      );
    },
  ),
  typed(
    ~name="case: Enter after a one-line arm stays at arm level",
    ~init="case x\n| A => 1¦\nend",
    ~typed="\n",
    ~expected="case x\n| A => 1\n¦\nend",
  ),
  /* case, unclosed: the same rules, with `end` pending */
  typed(
    ~name="unclosed case: Enter after an arm body keeps the body level",
    ~init="¦",
    ~typed="case x\n| A =>\n1\n",
    ~expected="case x\n| A =>\n  1\n  ¦",
  ),
  slow @@
  typed(
    ~name="unclosed case: `| B =>` moves to arm level, body follows",
    ~init="¦",
    ~typed="case x\n| A =>\n1\n| B =>\n2",
    ~expected="case x\n| A =>\n  1\n| B =>\n  2¦",
  ),
  typed(
    ~name="unclosed case: `end` at line start dedents",
    ~init="¦",
    ~typed="case x\n| A =>\n1\nend",
    ~expected="case x\n| A =>\n  1\nend¦",
  ),
  typed(
    ~name="nested unclosed cases: a rule goes to the innermost case",
    ~init="¦",
    ~typed="case x\n| A =>\ncase y\n| C =>\n1\n| D =>",
    ~expected="case x\n| A =>\n  case y\n  | C =>\n    1\n  | D =>¦?",
  ),
  /* A case rule ends the pending child of an open tile before it: the
     next rule is the case's, not part of an unfinished `let`'s
     definition, nor of a bare `|`'s pattern */
  /* A flush 1 starts a new partition, even inside the case. Its
     indentation is the arm body's, outside the unfinished let. */
  test_case("an open `let` in an arm does not nest the next rule", `Quick, () =>
    check(
      string,
      "Format leaves the next rule at arm level",
      "case x\n| A =>\n  let y =\n  1\n| B => 2\nend",
      [Action.Format(Indent)]
      |> perform(
           parse_with_caret("case x\n| A =>\nlet y =\n1\n| B => 2\nend¦"),
         )
      |> Printer.of_zipper(~holes="", ~concave_holes=""),
    )
  ),
  test_case("a bare `|` in an unclosed case", `Quick, () =>
    check(
      string,
      "Format leaves the rules after a bare `|` at arm level",
      "case x\n| A => 1\n|\n| B =>\n  2\n| C => 3",
      [Action.Format(Indent)]
      |> perform(
           parse_with_caret("case x\n| A => 1\n|\n| B =>\n  2\n| C => 3¦"),
         )
      |> Printer.of_zipper(~holes="", ~concave_holes=""),
    )
  ),
  /* a keyword that turns out to start an identifier: the line moves to
     column 0 at `in`, and back to the block's level at `inp` */
  first_expression(
    ~typed="let x =\ninput",
    ~expected="let x =\n  input¦",
    ~completed="letx=inputin",
  ),
  first_expression(
    ~typed="if c then\nelsewhere",
    ~expected="if c then\n  elsewhere¦",
    ~completed="ifcthenelsewhereelse",
  ),
  typed(
    ~name="let: an identifier starting with `in` stays in the block",
    ~init="¦",
    ~typed="let x =\n1\ninput",
    ~expected="let x =\n  1\n  ~input¦",
  ),
  typed(
    ~name="case: an identifier starting with `end` stays in the body",
    ~init="¦",
    ~typed="case x\n| A =>\n1\nending",
    ~expected="case x\n| A =>\n  1\n  ~ending¦",
  ),
  /* a hand-placed line is not moved back on the next keystroke */
  test_case("a dedented line stays where the user puts it", `Quick, () =>
    check(
      string,
      "re-indented by hand after `in`",
      "let x =\n  1\n  in 2¦",
      string_to_ltr_actions(" 2")
      |> perform(parse_with_caret("let x =\n  1\n  in¦"))
      |> Test_Editing.printer,
    )
  ),
  /* #2708 (Enter on a block's last line, closer already below) */
  typed(
    ~name="2708: sum type: new line above `in` gets the summand level",
    ~init="type A =\n  + X\n  + Y¦\nin\n1",
    ~typed="\n+ Z",
    ~expected="type A =\n  + X\n  + Y\n  + Z¦\nin\n1",
  ),
  typed(
    ~name="2708: let definition: new line above `in` gets definition level",
    ~init="let x =\n  1¦\nin\nx",
    ~typed="\n+ 2",
    ~expected="let x =\n  1\n  + 2¦\nin\nx",
  ),
  typed(
    ~name="2708: nested: new line keeps the deeper level of the line above",
    ~init="let f =\n  fun y ->\n    y¦\nin\nf",
    ~typed="\n+ 1",
    ~expected="let f =\n  fun y ->\n    y\n    + 1¦\nin\nf",
  ),
  slow @@
  typed(
    ~name="2708: case: last arm still goes to arm level for the next `|`",
    ~init="case x\n| A => 1\n| B => 2¦\nend",
    ~typed="\n| C => 3",
    ~expected="case x\n| A => 1\n| B => 2\n| C => 3¦\nend",
  ),
  typed(
    ~name="2708: empty line: Enter on a blank line above `in`",
    ~init="let x =\n  1\n¦\nin\nx",
    ~typed="\n+ 2",
    ~expected="let x =\n  1\n\n  + 2¦\nin\nx",
  ),
  typed(
    ~name="2708: module member: new line stays inside the braces",
    ~init="module M = {\n  let a = 1;\n  let b = 2;¦\n}\nin\n1",
    ~typed="\nlet c = 3;",
    ~expected=
      "module M = {\n  let a = 1;\n  let b = 2;\n  let c = 3;¦?\n}\nin\n1",
  ),
  typed(
    ~name="2708: list: new element above `]` gets the element level",
    ~init="[\n  1,\n  2¦\n]",
    ~typed="\n, 3",
    ~expected="[\n  1,\n  2\n  , 3¦\n]",
  ),
  /* #2708 (case rule typed on its own line), now from rule 2 */
  typed_with(
    ~settings=reindent_on,
    ~name="2708: typed rule moves to arm level",
    ~init="case x\n| A =>\n  1¦\n# todo\nend",
    ~typed="\n| B =>\n2",
    ~expected="case x\n| A =>\n  1\n| B =>\n  2¦\n# todo\nend",
  ),
  slow @@
  typed_with(
    ~settings=reindent_on,
    ~name="2708: typed rule moves to arm level when nested tiles are complete",
    ~init="case x\n| A =>\n  f(let y = 1 in y)\n| C =>\n  3¦\n# todo\nend",
    ~typed="\n| B =>\n2",
    ~expected=
      "case x\n| A =>\n  f(let y = 1 in y)\n| C =>\n  3\n| B =>\n  2¦\n# todo\nend",
  ),
  /* changed from #2708, which kept these at body level */
  slow @@
  typed_with(
    ~settings=reindent_on,
    ~name=
      "2708 changed: typed rule moves even when a nested tile is incomplete",
    ~init="case x\n| A =>\n  f(let y = 1)\n| C =>\n  3¦\n# todo\nend",
    ~typed="\n| B =>\n2",
    ~expected=
      "case x\n| A =>\n  f(let y = 1)\n| C =>\n  3\n| B =>\n  2¦\n# todo\nend",
  ),
  slow @@
  typed(
    ~name="2708 changed: typed rule moves with auto_reindent off",
    ~init="case x\n| A =>\n  1¦\n# todo\nend",
    ~typed="\n| B =>\n2",
    ~expected="case x\n| A =>\n  1\n| B =>\n  2¦\n# todo\nend",
  ),
  slow @@
  typed_with(
    ~settings=reindent_on,
    ~name="2708 changed: typed rule in an unclosed case moves to arm level",
    ~init="case x\n| A =>\n  1\n  ¦",
    ~typed="| B =>",
    ~expected="case x\n| A =>\n  1\n| B =>¦?",
  ),
  /* F1: an enclosing tile's typed closer ends any unfinished inner tile's
     pending child, so the closer lands at the enclosing tile's level */
  typed(
    ~name="unfinished let in case arm: `end` dedents to case level",
    ~init="¦",
    ~typed="case x\n| A =>\nlet y =\n1\nend",
    ~expected="case x\n| A =>\n  let y =\n    1\nend¦",
  ),
  typed(
    ~name="unfinished let in parens: `)` dedents to paren level",
    ~init="¦",
    ~typed="(let y =\n1\n)",
    ~expected="(let y =\n  1\n)¦",
  ),
  typed(
    ~name="unfinished let in list: `]` dedents to list level",
    ~init="¦",
    ~typed="[\nlet y =\n1\n]",
    ~expected="[\n  let y =\n    1\n]¦",
  ),
  typed(
    ~name="unfinished let in if-then: `else` dedents to if level",
    ~init="¦",
    ~typed="if c then\nlet y =\n1\nelse",
    ~expected="if c then\n  let y =\n    1\nelse¦?",
  ),
  typed(
    ~name="unfinished let in test: `end` dedents to test level",
    ~init="¦",
    ~typed="test\nlet y =\n1\nend",
    ~expected="test\n  let y =\n    1\nend¦",
  ),
  typed(
    ~name="unfinished if in parens: `)` dedents to paren level",
    ~init="¦",
    ~typed="(\nif c then\n1\n)",
    ~expected="(\n  if c then\n    1\n)¦",
  ),
  typed(
    ~name="unfinished if in case arm: `end` dedents to case level",
    ~init="¦",
    ~typed="case x\n| A =>\nif c then\n1\nend",
    ~expected="case x\n| A =>\n  if c then\n    1\nend¦",
  ),
  typed(
    ~name="nested unfinished lets in case arm: `end` dedents to case level",
    ~init="¦",
    ~typed="case x\n| A =>\nlet y =\nlet z =\n1\nend",
    ~expected="case x\n| A =>\n  let y =\n    let z =\n      1\nend¦",
  ),
  typed(
    ~name=
      "unfinished let with blank line above `end`: blank line stays inside",
    ~init="¦",
    ~typed="case x\n| A =>\nlet y =\n1\n\nend",
    ~expected="case x\n| A =>\n  let y =\n    1\n    \nend¦",
  ),
  test_case(
    "Format: unfinished let in case arm puts `end` at case level", `Quick, () =>
    check(
      string,
      "Format puts `end` at column 0",
      "case x\n| A =>\n  let y =\n  1\nend",
      [Action.Format(Indent)]
      |> perform(parse_with_caret("case x\n| A =>\nlet y =\n1\nend¦"))
      |> Printer.of_zipper(~holes="", ~concave_holes=""),
    )
  ),
  /* F4: a comment directly above a case rule stays in the open let's
     pending child (matching where Enter placed it) while the rule goes
     to arm level */
  slow @@
  typed(
    ~name="comment above a rule after an open let stays in the let",
    ~init="¦",
    ~typed="case x\n| A =>\nlet y =\n1\n# c\n| B =>",
    ~expected="case x\n| A =>\n  let y =\n    1\n    # c\n| B =>¦?",
  ),
  test_case(
    "Format: a comment above a rule stays with the preceding expression",
    `Quick,
    () => {
      let check_body = (input, expected) =>
        check(
          string,
          "the next rule starts at arm level",
          "case x\n| A =>\n  let y =\n" ++ expected ++ "\n| B => 2\nend",
          [Action.Format(Indent)]
          |> perform(
               parse_with_caret(
                 "case x\n| A =>\nlet y =\n" ++ input ++ "\n| B => 2\nend¦",
               ),
             )
          |> Printer.of_zipper(~holes="", ~concave_holes=""),
        );
      check_body("1\n# c", "  1\n  # c");
      check_body("  1\n  # c", "    1\n    # c");
    },
  ),
  test_case(
    "Backspace reopens a paren at continuation level",
    `Quick,
    () => {
      let z = perform(Zipper.init(), string_to_ltr_actions("(\n1\n)"));
      check(string, "closed", "(\n  1\n)¦", printer(z));
      check(
        string,
        "reopened",
        "(\n  1\n  ¦",
        perform(z, [bsp]) |> printer,
      );
    },
  ),
  test_case(
    "Undo restores the line before the closing paren",
    `Quick,
    () => {
      let m = Test_Undo.mk_model();
      let closed =
        List.fold_left(Token.to_list("(\n1\n)"), ~init=m, ~f=(m, s) =>
          Test_Undo.apply(m, Test_Undo.insert(s))
        );
      let show = (m: Web.History.Model.t) =>
        printer(Web.Page.Update.get_editor(m.current).editor.state.zipper);
      check(string, "closed", "(\n  1\n)¦", show(closed));
      check(
        string,
        "undone",
        "(\n  1\n  ¦",
        Test_Undo.apply(closed, Test_Undo.undo) |> show,
      );
    },
  ),
  /* Merely exposing an existing delimiter leaves its line alone. */
  test_case(
    "Backspace leaving `in` at line start does not dedent it", `Quick, () =>
    check(
      string,
      "Backspace does not trigger rule 2",
      "let x =\n  1\n  ¦in x",
      [bsp, bsp]
      |> perform(parse_with_caret("let x =\n  1\n  y ¦in x"))
      |> Test_Editing.printer,
    )
  ),
  typed(
    ~name="leave a distant closing parenthesis alone",
    ~init="¦\n  1\n  )",
    ~typed="(",
    ~expected="(¦\n  1\n  )",
  ),
  typed(
    ~name="leave a distant in alone",
    ~init="¦\n  1\n  in x",
    ~typed="let x =",
    ~expected="let x =¦\n  1\n  in x",
  ),
  typed_with(
    ~settings=reindent_on,
    ~name="typing `(` above moves a distant `)` line to column 0",
    ~init="¦\n  1\n  )",
    ~typed="(",
    ~expected="(¦\n  1\n)",
  ),
  typed_with(
    ~settings=reindent_on,
    ~name="typing `let x =` above moves a distant `in` line to column 0",
    ~init="¦\n  1\n  in x",
    ~typed="let x =",
    ~expected="let x =¦\n  1\nin x",
  ),
  /* F13: multiline comment continuation rows follow any line moved by rule 2 */
  typed_with(
    ~settings=reindent_on,
    ~name="multiline comment follows a distant closer moved by rule 2",
    ~init="¦\n  1\n  ) #( a\n    b )#",
    ~typed="(",
    ~expected="(¦\n  1\n) #( a\n  b )#",
  ),
  typed_with(
    ~settings=reindent_on,
    ~name="multiline comment follows a typed rule moved by rule 2",
    ~init="case x\n| A =>\n  1\n  ¦ #( a\n     b )#",
    ~typed="|",
    ~expected="case x\n| A =>\n  1\n|¦? #( a\n   b )#",
  ),
  typed(
    ~name="multiline comment follows a typed `in` moved by rule 2",
    ~init="let x =\n  1\n  i¦ #( a\n     b )#",
    ~typed="n",
    ~expected="let x =\n  1\nin¦ #( a\n   b )#?",
  ),
  typed(
    ~name="multiline comment follows a lost delimiter moved back by rule 2",
    ~init="let x =\n  1\nin¦ #( a\n    b )#",
    ~typed="p",
    ~expected="let x =\n  1\n  ~inp¦ #( a\n      b )#",
  ),
  typed(
    ~name="temporary keyword preserves a comment at the left margin",
    ~init="let x =\n  1\n  i¦ #( a\nb )#",
    ~typed="np",
    ~expected="let x =\n  1\n  ~inp¦ #( a\nb )#",
  ),
  typed_with(
    ~settings=reindent_on,
    ~name="temporary keyword preserves each comment row's indentation",
    ~init="let x =\n  1\n  i¦ #( a\n b\n  c\n    d )#",
    ~typed="np",
    ~expected="let x =\n  1\n  ~inp¦ #( a\n b\n  c\n    d )#",
  ),
  typed_with(
    ~settings=reindent_on,
    ~name=
      "multiline comment is not double-shifted when LocalReformat and rule 2 both run",
    ~init="let x =\n1\n  i¦ #( a\n     b )#",
    ~typed="n",
    ~expected="let x =\n  1\nin¦ #( a\n   b )#?",
  ),
  test_case(
    "F15: clamped comment survives an unrelated delimiter edit elsewhere",
    `Quick,
    () => {
      let z0 =
        parse_with_caret("let x =\n  1\n  i¦ #( a\nb )#\nlet y =\n  2\n  i");
      let z1 = perform(z0, [Insert("n")]);
      let z2 = perform(z1, [move_point(~row=6, ~col=3, ()), Insert("n")]);
      let z3 = perform(z2, [move_point(~row=2, ~col=2, ()), Insert("p")]);
      check(
        string,
        "comment stays at left margin",
        "let x =\n  1\n  ~inp¦~ #( a\nb )#\nlet y =\n  2\nin?",
        printer(z3),
      );
    },
  ),
  test_case(
    "clamped comment edited before moving back shifts normally",
    `Quick,
    () => {
      let z0 = parse_with_caret("let x =\n  1\n  i¦ #( a\nb )#");
      let z1 = perform(z0, [Insert("n")]);
      /* edit the clamped comment so the saved original no longer matches */
      let z2 = perform(z1, [move_point(~row=3, ~col=1, ()), Insert("z")]);
      let z3 = perform(z2, [move_point(~row=2, ~col=2, ()), Insert("p")]);
      check(
        string,
        "edited comment shifts right with its line",
        "let x =\n  1\n  ~inp¦ #( a\n  bz )#",
        printer(z3),
      );
    },
  ),
  typed(
    ~name="rule directly after open let with no body moves to arm level",
    ~init="case x\n| A =>\n  let y =\n    ¦\nend",
    ~typed="| B =>",
    ~expected="case x\n| A =>\n  let y =?\n| B =>¦?\nend",
  ),
  typed(
    ~name=
      "rule after comment in open let moves to arm level while comment stays",
    ~init="case x\n| A =>\n  let y =\n    1\n    # c\n    ¦\nend",
    ~typed="| B =>",
    ~expected="case x\n| A =>\n  let y =\n    1\n    # c\n| B =>¦?\nend",
  ),
  test_case(
    "uncommenting a closer triggers LocalReformat.go and follows comments",
    `Quick,
    () => {
      let z0 = parse_with_caret("(\n1\n    + 2 #( a\n        b )#\n#)¦");
      let z1 = perform(~settings=reindent_on, z0, [ToggleLineComment]);
      check(
        string,
        "contents re-indented and multiline comment shifted with its row",
        "(\n  1\n  + 2 #( a\n      b )#\n§)¦",
        printer(z1),
      );
    },
  ),
  test_case(
    "F17: clamped comment survives materialization and caret_to_start",
    `Quick,
    () => {
      let z0 = parse_with_caret("let x =\n  1\n  i¦ #( a\nb )#");
      let z1 = perform(z0, [Insert("n")]);
      let z2 = perform(z1, [ApplyCompletion(All)]);
      let z3 = perform(z2, [Insert("p")]);
      check(
        string,
        "comment stays at left margin after ApplyCompletion(All)",
        "let x =\n  1\n  ~inp¦ #( a\nb )#",
        printer(z3),
      );
      let z4 = Zipper.caret_to_start(z1);
      let z5 = perform(z4, [move_point(~row=2, ~col=2, ()), Insert("p")]);
      check(
        string,
        "comment stays at left margin after caret_to_start",
        "let x =\n  1\n  ~inp¦ #( a\nb )#",
        printer(z5),
      );
    },
  ),
  test_case(
    "F18: Cut of a closing paren restores continuation indentation",
    `Quick,
    () => {
      let z = perform(Zipper.init(), string_to_ltr_actions("(\n1\n)"));
      let z = perform(z, [Select(Resize(Local(Left, ByChar))), Cut]);
      check(string, "reopened after Cut", "(\n  1\n  ¦", printer(z));
    },
  ),
  test_case(
    "F19: Backspace merging a leading delimiter across whitespace restores block indent",
    `Quick,
    () => {
      let z1 = perform(parse_with_caret("let x =\n  1\nin ¦x"), [bsp]);
      check(
        string,
        "space deletion merges `in` and `x` at block indent",
        "let x =\n  1~\n  in¦x",
        printer(z1),
      );
      let z2 = perform(parse_with_caret("let x =\n  1\nin\n¦x"), [bsp]);
      check(
        string,
        "linebreak deletion merges `in` and `x` at block indent",
        "let x =\n  1~\n  in¦x",
        printer(z2),
      );
      let z3 =
        perform(
          ~settings={
            ...default_settings,
            Language.CoreSettings.indentation_ux: true,
          },
          parse_with_caret("let a =\n  let x =\n    1\n  in\n  ¦x"),
          [bsp],
        );
      check(
        string,
        "indentation_ux line join merges `in` and `x` at block indent",
        "let a =\n  let x =\n    1~\n    in¦x",
        printer(z3),
      );
    },
  ),
];

/* Issue 1783: a leftover closing delimiter or middle shard (its opener
   deleted) must not open a block over the code after it when indentation is
   recomputed. */
let deleted_opener_tests = [
  test_case(
    "reindent after deleting an opening paren does not indent what follows",
    `Quick,
    () => {
      let z0 =
        [Action.Paste("let a = (1)\nin\na")] |> perform(Zipper.init());
      let z =
        [move_point(~row=0, ~col=9, ()), bsp, Action.Format(Indent)]
        |> perform(z0);
      check(
        string,
        "no extra indent",
        "let a = 1)\nin\na",
        Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char, z),
      );
    },
  ),
  test_case(
    "reindent after deleting fun does not indent what follows",
    `Quick,
    () => {
      let z0 =
        [Action.Paste("let go =\nfun x ->\nx\nin\ngo(1)")]
        |> perform(Zipper.init());
      let z =
        [
          move_point(~row=1, ~col=3, ()),
          bsp,
          bsp,
          bsp,
          Action.Format(Indent),
        ]
        |> perform(z0);
      check(
        string,
        "no extra indent",
        /* The flush x starts a new partition in the binding child.
           The leftover arrow no longer indents it as a function body. */
        "let go =\n   x ->\n  x\nin\ngo(1)",
        Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char, z),
      );
    },
  ),
  test_case(
    "reindent after deleting if does not indent what follows the leftover then/else",
    `Quick,
    () => {
      let z0 =
        [Action.Paste("let a =\nif true\nthen 1\nelse 2\nin\na")]
        |> perform(Zipper.init());
      let z =
        [move_point(~row=1, ~col=2, ()), bsp, bsp, Action.Format(Indent)]
        |> perform(z0);
      check(
        string,
        "no extra indent",
        "let a =\n   true\n  then 1\n  else 2\nin\na",
        Printer.of_zipper(~holes=convex_char, ~concave_holes=concave_char, z),
      );
    },
  ),
];

let tests = [
  Test_EnterAbove.tests,
  ("Editing.IndentationLevelMap", level_map_tests),
  ("Editing.Indentation", indentation_tests),
  ("Editing.Indentation.DeletedOpener", deleted_opener_tests),
  ("Editing.IndentationUX", indent_ux_tests),
  ("Editing.GroutIndent", grout_indent_tests),
  ("Editing.SelectiveReindent", selective_reindent_tests),
  ("Editing.Indentation.Modules", module_indentation_tests),
  ("Editing.Indentation.PendingDelimiters", pending_delimiter_tests),
];
