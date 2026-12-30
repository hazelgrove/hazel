/**
 * Tests for the Indicated module, which determines which piece
 * is "indicated" (under/near the cursor) at each caret position.
 *
 * Test format: each test specifies an input string with a ¦ caret
 * marker, and the expected indicated piece as a string with a tag
 * showing the direction and relation:
 *   [L,S] = Left side, Sibling
 *   [R,S] = Right side, Sibling
 *   [L,P] = Left side, Parent
 *   [R,P] = Right side, Parent
 *
 * Key insight: binary operators (+, -, *, etc.), prefix operators
 * (-, !), type annotations (:), and commas are all SIBLING tiles,
 * not parent tiles. Parent indication only occurs for delimited
 * forms like (...), [...], let...in, if...then...else, etc. when
 * the caret is at a child boundary.
 */
open Alcotest;
open Haz3lcore;
open Action;

let caret_char = "¦";
let convex_char = "?";
let concave_char = "~";

/* --- Test harness (adapted from Test_Editing) --- */

let string_to_ltr_actions = (s: string): list(Action.t) =>
  s |> Token.to_list |> List.map(~f=c => Action.Insert(c));

let mv_l = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Left, ByChar)));

let mv_r = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Right, ByChar)));

let perform = (zip: Zipper.t, actions: list(Action.t)): Zipper.t => {
  let perform = (a: Action.t, z: Zipper.t) =>
    Perform.go(
      ~settings=Language.CoreSettings.off,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root=Exp,
      a,
      {
        zipper: z,
        col_target: None,
      },
    );
  List.fold_left(
    ~f=
      (z: Zipper.t, a: Action.t) =>
        switch (perform(a, z)) {
        | Ok(z) => z
        | Error(err) =>
          Alcotest.fail("Failed on action: " ++ Action.Failure.show(err))
        },
    ~init=zip,
    actions,
  );
};

let mk = (init: string): list(Action.t) => {
  let rec split =
          (before: list(string), rest: list(string))
          : (list(string), list(string)) =>
    switch (rest) {
    | [] => Alcotest.fail("No caret in: " ++ init)
    | [hd, ...tl] =>
      String.equal(hd, caret_char)
        ? (List.rev(before), tl) : split([hd, ...before], tl)
    };
  let (before, after) = split([], Token.to_list(init));
  let s = Token.of_list(before @ after);
  string_to_ltr_actions(s) @ mv_l(List.length(after));
};

/* Convert a piece to a human-readable string */
let piece_to_string = (p: Piece.t): string =>
  Base.piece_to_string(
    ~holes=convex_char,
    ~concave_holes=concave_char,
    ~refractors=[],
    ~refractor_seg_to_seg=(r, s) => (r, s),
    ~projector_to_segment=Triggers.projector_to_invoke,
    p,
  );

/* Format the indication result as "piece_string [D,R]" */
let indicated_str = (z: Zipper.t): string =>
  switch (Indicated.for_decoration(z)) {
  | Some({ piece: p, side, relation }) =>
    let dir_s =
      switch (side) {
      | Left => "L"
      | Right => "R"
      };
    let rel_s =
      switch (relation) {
      | Sibling => "S"
      | Parent => "P"
      };
    piece_to_string(p) ++ " [" ++ dir_s ++ "," ++ rel_s ++ "]";
  | None => "<none>"
  };

let ind = (~name, ~input, ~indicated) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = mk(input) |> perform(Zipper.init());
      check(
        testable(Fmt.string, String.equal),
        indicated,
        indicated,
        indicated_str(z),
      );
    },
  );

/* Test helper for raw action sequences (for grout tests where the
 * caret marker approach doesn't give control over grout placement) */
let ind_acts = (~name, ~acts, ~indicated) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = perform(Zipper.init(), acts);
      check(
        testable(Fmt.string, String.equal),
        indicated,
        indicated,
        indicated_str(z),
      );
    },
  );

/* ==================================================================
 * TEST SUITES — Inward bias behavior
 *
 * Inward bias: when between two pieces at an Outer caret position,
 * we favor the piece whose caret-facing nib is Convex (term-shaped):
 * the inner one, which is a part of the other's term.
 * ================================================================== */

let literal_tests = [
  /* --- Integer literals --- */
  ind(~name="Before int", ~input={|¦1|}, ~indicated="1 [R,S]"),
  ind(~name="After int", ~input={|1¦|}, ~indicated="1 [L,S]"),
  ind(
    ~name="Before multi-digit int",
    ~input={|¦123|},
    ~indicated="123 [R,S]",
  ),
  ind(~name="After multi-digit int", ~input={|123¦|}, ~indicated="123 [L,S]"),
  /* --- Booleans --- */
  ind(~name="Before true", ~input={|¦true|}, ~indicated="true [R,S]"),
  ind(~name="After true", ~input={|true¦|}, ~indicated="true [L,S]"),
  /* --- Variables --- */
  ind(~name="Before var", ~input={|¦foo|}, ~indicated="foo [R,S]"),
  ind(~name="After var", ~input={|foo¦|}, ~indicated="foo [L,S]"),
  /* --- Explicit holes --- */
  ind(~name="Before explicit hole", ~input={|¦?|}, ~indicated="? [R,S]"),
  ind(~name="After explicit hole", ~input={|?¦|}, ~indicated="? [L,S]"),
];

let parens_tests = [
  /* --- Parenthesized expression (1) --- */
  ind(~name="Before parens", ~input={|¦(1)|}, ~indicated="(1) [R,S]"),
  ind(
    ~name="Inside parens before content (inward bias: child over parent)",
    ~input={|(¦1)|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Inside parens after content",
    ~input={|(1¦)|},
    ~indicated="1 [L,S]",
  ),
  ind(~name="After parens", ~input={|(1)¦|}, ~indicated="(1) [L,S]"),
  /* --- Nested parens ((1)) --- */
  ind(
    ~name="Nested: before inner parens (inward: child over parent)",
    ~input={|(¦(1))|},
    ~indicated="(1) [R,S]",
  ),
  ind(
    ~name="Nested: inside inner before content (inward: child over parent)",
    ~input={|((¦1))|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Nested: inside inner after content",
    ~input={|((1¦))|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="Nested: after inner parens",
    ~input={|((1)¦)|},
    ~indicated="(1) [L,S]",
  ),
  /* --- Parens with explicit hole --- */
  ind(
    ~name="Parens with hole: before hole (inward: child over parent)",
    ~input={|(¦?)|},
    ~indicated="? [R,S]",
  ),
  ind(
    ~name="Parens with hole: after hole",
    ~input={|(?¦)|},
    ~indicated="? [L,S]",
  ),
];

let binary_op_with_spaces_tests = [
  /* --- Addition with spaces: 1 + 2
   * Operators are SIBLINGS, so + appears as its own tile "+" */
  ind(
    ~name="Plus: before left operand",
    ~input={|¦1 + 2|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Plus: after left operand",
    ~input={|1¦ + 2|},
    ~indicated="1 [L,S]",
  ),
  ind(~name="Plus: before operator", ~input={|1 ¦+ 2|}, ~indicated="+ [R,S]"),
  ind(~name="Plus: after operator", ~input={|1 +¦ 2|}, ~indicated="+ [L,S]"),
  ind(
    ~name="Plus: before right operand",
    ~input={|1 + ¦2|},
    ~indicated="2 [R,S]",
  ),
  ind(
    ~name="Plus: after right operand",
    ~input={|1 + 2¦|},
    ~indicated="2 [L,S]",
  ),
  /* --- Subtraction with spaces --- */
  ind(
    ~name="Minus: after left operand",
    ~input={|3¦ - 1|},
    ~indicated="3 [L,S]",
  ),
  ind(
    ~name="Minus: before operator",
    ~input={|3 ¦- 1|},
    ~indicated="- [R,S]",
  ),
  ind(~name="Minus: after operator", ~input={|3 -¦ 1|}, ~indicated="- [L,S]"),
  ind(
    ~name="Minus: before right operand",
    ~input={|3 - ¦1|},
    ~indicated="1 [R,S]",
  ),
  /* --- Multi-char operator: ++ (string concat) --- */
  ind(
    ~name="Concat: after left operand",
    ~input={|"a"¦ ++ "b"|},
    ~indicated={|"a" [L,S]|},
  ),
  ind(
    ~name="Concat: before operator",
    ~input={|"a" ¦++ "b"|},
    ~indicated="++ [R,S]",
  ),
  ind(
    ~name="Concat: inside operator (inner caret)",
    ~input={|"a" +¦+ "b"|},
    ~indicated="++ [R,S]",
  ),
  ind(
    ~name="Concat: after operator",
    ~input={|"a" ++¦ "b"|},
    ~indicated="++ [L,S]",
  ),
  ind(
    ~name="Concat: before right operand",
    ~input={|"a" ++ ¦"b"|},
    ~indicated={|"b" [R,S]|},
  ),
  /* --- Comparison: == (multi-char) --- */
  ind(~name="Equals: after left", ~input={|1¦ == 2|}, ~indicated="1 [L,S]"),
  ind(~name="Equals: before right", ~input={|1 == ¦2|}, ~indicated="2 [R,S]"),
  /* --- Logical operators --- */
  ind(
    ~name="And: before operator",
    ~input={|true ¦&& false|},
    ~indicated="&& [R,S]",
  ),
  ind(
    ~name="Or: before operator",
    ~input={|true ¦|| false|},
    ~indicated={||| [R,S]|},
  ),
  /* --- List cons --- */
  ind(~name="Cons: after head", ~input={|1¦ :: []|}, ~indicated="1 [L,S]"),
  ind(~name="Cons: before tail", ~input={|1 :: ¦[]|}, ~indicated="[] [R,S]"),
  /* --- List concat --- */
  ind(
    ~name="List concat: after left",
    ~input={|[1]¦ @ [2]|},
    ~indicated="[1] [L,S]",
  ),
  ind(
    ~name="List concat: before right",
    ~input={|[1] @ ¦[2]|},
    ~indicated="[2] [R,S]",
  ),
  /* --- Pipeline --- */
  ind(~name="Pipeline: after left", ~input={|1¦ |> f|}, ~indicated="1 [L,S]"),
  ind(
    ~name="Pipeline: before right",
    ~input={|1 |> ¦f|},
    ~indicated="f [R,S]",
  ),
];

let binary_op_no_spaces_tests = [
  /* --- Without spaces: the operand on either side of the operator --- */
  ind(
    ~name="Plus no space: after left operand",
    ~input={|1¦+2|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="Plus no space: before right operand (inward bias)",
    ~input={|1+¦2|},
    ~indicated="2 [R,S]",
  ),
  /* --- Times no space --- */
  ind(
    ~name="Times no space: after left",
    ~input={|2¦*3|},
    ~indicated="2 [L,S]",
  ),
  ind(
    ~name="Times no space: before right (inward bias)",
    ~input={|2*¦3|},
    ~indicated="3 [R,S]",
  ),
];

let type_annotation_tests = [
  /* --- Type ascription: 1 : Int
   * The colon is a sibling tile, not parent --- */
  ind(
    ~name="Ascription: after expr",
    ~input={|1¦ : Int|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="Ascription: before colon",
    ~input={|1 ¦: Int|},
    ~indicated=": [R,S]",
  ),
  ind(
    ~name="Ascription: after colon",
    ~input={|1 :¦ Int|},
    ~indicated=": [L,S]",
  ),
  ind(
    ~name="Ascription: before type",
    ~input={|1 : ¦Int|},
    ~indicated="Int [R,S]",
  ),
  ind(
    ~name="Ascription: after type",
    ~input={|1 : Int¦|},
    ~indicated="Int [L,S]",
  ),
];

let let_binding_tests = [
  /* --- let x = 1 in x
   * The let tile includes its children (pattern, bound expr)
   * but the body is a sibling (right operand of prefix form).
   * Spaces after keywords are inside the child, so "let ¦x"
   * has caret after the space, indicating x not the let tile. */
  ind(
    ~name="Let: before let keyword",
    ~input={|¦let x = 1 in x|},
    ~indicated="let x = 1 in [R,S]",
  ),
  ind(
    ~name="Let: after in keyword",
    ~input={|let x = 1 in¦ x|},
    ~indicated="let x = 1 in [L,S]",
  ),
  ind(
    ~name="Let: before body (after space)",
    ~input={|let x = 1 in ¦x|},
    ~indicated="x [R,S]",
  ),
  ind(
    ~name="Let: after body",
    ~input={|let x = 1 in x¦|},
    ~indicated="x [L,S]",
  ),
  /* --- Inside the let binding's children --- */
  ind(
    ~name="Let: before pattern (after space)",
    ~input={|let ¦x = 1 in x|},
    ~indicated="x [R,S]",
  ),
  ind(
    ~name="Let: after pattern",
    ~input={|let x¦ = 1 in x|},
    ~indicated="x [L,S]",
  ),
  ind(
    ~name="Let: before bound expr (after space)",
    ~input={|let x = ¦1 in x|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Let: after bound expr",
    ~input={|let x = 1¦ in x|},
    ~indicated="1 [L,S]",
  ),
];

let fun_tests = [
  /* --- fun x -> x
   * The fun tile includes pattern child; body is right operand --- */
  ind(
    ~name="Fun: before fun keyword",
    ~input={|¦fun x -> x|},
    ~indicated="fun x -> [R,S]",
  ),
  ind(
    ~name="Fun: before pattern (after space)",
    ~input={|fun ¦x -> x|},
    ~indicated="x [R,S]",
  ),
  ind(
    ~name="Fun: after pattern",
    ~input={|fun x¦ -> x|},
    ~indicated="x [L,S]",
  ),
  ind(
    ~name="Fun: after arrow",
    ~input={|fun x ->¦ x|},
    ~indicated="fun x -> [L,S]",
  ),
  ind(
    ~name="Fun: before body (after space)",
    ~input={|fun x -> ¦x|},
    ~indicated="x [R,S]",
  ),
  ind(~name="Fun: after body", ~input={|fun x -> x¦|}, ~indicated="x [L,S]"),
];

let if_tests = [
  /* --- if true then 1 else 2
   * The if tile includes condition, then-branch children
   * but body (after else) is right operand --- */
  ind(
    ~name="If: before if keyword",
    ~input={|¦if true then 1 else 2|},
    ~indicated="if true then 1 else [R,S]",
  ),
  ind(
    ~name="If: before condition (after space)",
    ~input={|if ¦true then 1 else 2|},
    ~indicated="true [R,S]",
  ),
  ind(
    ~name="If: after condition",
    ~input={|if true¦ then 1 else 2|},
    ~indicated="true [L,S]",
  ),
  ind(
    ~name="If: before then branch (after space)",
    ~input={|if true then ¦1 else 2|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="If: after then branch",
    ~input={|if true then 1¦ else 2|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="If: before else branch (after space)",
    ~input={|if true then 1 else ¦2|},
    ~indicated="2 [R,S]",
  ),
  ind(
    ~name="If: after else branch",
    ~input={|if true then 1 else 2¦|},
    ~indicated="2 [L,S]",
  ),
];

let application_tests = [
  /* --- f(1)
   * Application is two tiles: Tile(f) and postfix Tile("("...")").
   * The parent inside (...) is the parens tile, NOT f(...) --- */
  ind(~name="App: before function", ~input={|¦f(1)|}, ~indicated="f [R,S]"),
  ind(
    ~name="App: after function name",
    ~input={|f¦(1)|},
    ~indicated="f [L,S]",
  ),
  ind(
    ~name="App: inside app before arg (inward: child over parent)",
    ~input={|f(¦1)|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="App: inside app after arg",
    ~input={|f(1¦)|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="App: after close paren",
    ~input={|f(1)¦|},
    ~indicated="(1) [L,S]",
  ),
  /* --- Nested: f(g(1)) --- */
  ind(
    ~name="Nested app: before inner arg (inward: child over parent)",
    ~input={|f(g(¦1))|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Nested app: after inner arg",
    ~input={|f(g(1¦))|},
    ~indicated="1 [L,S]",
  ),
  /* --- App inside tuple: (myfun(arg), 1) --- */
  ind(
    ~name="App in tuple: after function name",
    ~input={|(myfun¦(arg), 1)|},
    ~indicated="myfun [L,S]",
  ),
];

let list_tests = [
  /* --- [1, 2, 3] --- */
  ind(
    ~name="List: before bracket",
    ~input={|¦[1, 2, 3]|},
    ~indicated="[1, 2, 3] [R,S]",
  ),
  ind(
    ~name="List: before first element (inward: child over parent)",
    ~input={|[¦1, 2, 3]|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="List: after first element",
    ~input={|[1¦, 2, 3]|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="List: before second element (after space)",
    ~input={|[1, ¦2, 3]|},
    ~indicated="2 [R,S]",
  ),
  ind(
    ~name="List: after last element",
    ~input={|[1, 2, 3¦]|},
    ~indicated="3 [L,S]",
  ),
  ind(
    ~name="List: after bracket",
    ~input={|[1, 2, 3]¦|},
    ~indicated="[1, 2, 3] [L,S]",
  ),
  /* --- Empty list --- */
  ind(~name="Empty list: before", ~input={|¦[]|}, ~indicated="[] [R,S]"),
  ind(~name="Empty list: after", ~input={|[]¦|}, ~indicated="[] [L,S]"),
];

let tuple_tests = [
  /* --- (1, 2)
   * Commas are sibling tiles inside the parens child --- */
  ind(
    ~name="Tuple: before parens",
    ~input={|¦(1, 2)|},
    ~indicated="(1, 2) [R,S]",
  ),
  ind(
    ~name="Tuple: before first element (inward: child over parent)",
    ~input={|(¦1, 2)|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Tuple: after first element",
    ~input={|(1¦, 2)|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="Tuple: before second element (after space)",
    ~input={|(1, ¦2)|},
    ~indicated="2 [R,S]",
  ),
  ind(
    ~name="Tuple: after second element",
    ~input={|(1, 2¦)|},
    ~indicated="2 [L,S]",
  ),
  ind(
    ~name="Tuple: after parens",
    ~input={|(1, 2)¦|},
    ~indicated="(1, 2) [L,S]",
  ),
];

let constructor_tests = [
  /* --- Some(1)
   * The constructor name is one tile, (...) is the postfix app tile --- */
  ind(
    ~name="Constructor: before name",
    ~input={|¦Some(1)|},
    ~indicated="Some [R,S]",
  ),
  ind(
    ~name="Constructor: after name",
    ~input={|Some¦(1)|},
    ~indicated="Some [L,S]",
  ),
  ind(
    ~name="Constructor: before arg (inward: child over parent)",
    ~input={|Some(¦1)|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Constructor: after arg",
    ~input={|Some(1¦)|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="Constructor: after close paren",
    ~input={|Some(1)¦|},
    ~indicated="(1) [L,S]",
  ),
];

let prefix_op_tests = [
  /* --- Negation: -1
   * Prefix operators are siblings, not parents.
   * Inward bias: at -¦1, the 1 (Convex left nib) is inward. --- */
  ind(~name="Negation: before minus", ~input={|¦-1|}, ~indicated="- [R,S]"),
  ind(
    ~name="Negation: between minus and operand (inward bias)",
    ~input={|-¦1|},
    ~indicated="1 [R,S]",
  ),
  ind(~name="Negation: after operand", ~input={|-1¦|}, ~indicated="1 [L,S]"),
  /* --- Logical not: !true --- */
  ind(~name="Not: before bang", ~input={|¦!true|}, ~indicated="! [R,S]"),
  ind(
    ~name="Not: between bang and operand (inward bias)",
    ~input={|!¦true|},
    ~indicated="true [R,S]",
  ),
  ind(~name="Not: after operand", ~input={|!true¦|}, ~indicated="true [L,S]"),
];

let precedence_tests = [
  /* --- 1 + 2 * 3 (parsed as 1 + (2 * 3) by precedence)
   * All operators and operands are siblings --- */
  ind(
    ~name="Precedence: before 1",
    ~input={|¦1 + 2 * 3|},
    ~indicated="1 [R,S]",
  ),
  ind(
    ~name="Precedence: after 1",
    ~input={|1¦ + 2 * 3|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="Precedence: before 2 (after +space)",
    ~input={|1 + ¦2 * 3|},
    ~indicated="2 [R,S]",
  ),
  ind(
    ~name="Precedence: after 2",
    ~input={|1 + 2¦ * 3|},
    ~indicated="2 [L,S]",
  ),
  ind(
    ~name="Precedence: before 3 (after *space)",
    ~input={|1 + 2 * ¦3|},
    ~indicated="3 [R,S]",
  ),
  ind(
    ~name="Precedence: after 3",
    ~input={|1 + 2 * 3¦|},
    ~indicated="3 [L,S]",
  ),
];

let case_tests = [
  /* --- case x | 1 => 2 | 3 => 4 end --- */
  ind(
    ~name="Case: before case keyword",
    ~input={|¦case x | 1 => 2 | 3 => 4 end|},
    ~indicated="case x | 1 => 2 | 3 => 4 end [R,S]",
  ),
  ind(
    ~name="Case: before scrutinee (after space)",
    ~input={|case ¦x | 1 => 2 | 3 => 4 end|},
    ~indicated="x [R,S]",
  ),
  ind(
    ~name="Case: after scrutinee",
    ~input={|case x¦ | 1 => 2 | 3 => 4 end|},
    ~indicated="x [L,S]",
  ),
];

let whitespace_tests = [
  /* --- Spaces around operands --- */
  ind(~name="Space before operand", ~input={| ¦1|}, ~indicated="1 [R,S]"),
  ind(
    ~name="Trailing space after operand",
    ~input={|1 ¦|},
    ~indicated="<none>",
  ),
  /* --- Multiple spaces between operands --- */
  ind(~name="Between two spaces", ~input={|1  ¦ + 2|}, ~indicated="<none>"),
];

let inner_caret_tests = [
  /* --- Inner caret positions (inside tokens)
   * For Inner caret, the Outer bias lines don't fire,
   * so direction is often R (falls to default cases) --- */
  ind(
    ~name="Inner: middle of variable",
    ~input={|f¦oo|},
    ~indicated="foo [R,S]",
  ),
  ind(
    ~name="Inner: middle of keyword let",
    ~input={|l¦et x = 1 in x|},
    ~indicated="let x = 1 in [R,S]",
  ),
  ind(~name="Inner: middle of int", ~input={|1¦23|}, ~indicated="123 [R,S]"),
  ind(
    ~name="Inner: middle of multi-char op",
    ~input={|1 =¦= 2|},
    ~indicated="== [R,S]",
  ),
];

let complex_tests = [
  /* --- let f = fun x -> x + 1 in f(2) --- */
  ind(
    ~name="Complex: before let",
    ~input={|¦let f = fun x -> x + 1 in f(2)|},
    ~indicated="let f = fun x -> x + 1 in [R,S]",
  ),
  ind(
    ~name="Complex: function body operand",
    ~input={|let f = fun x -> x¦ + 1 in f(2)|},
    ~indicated="x [L,S]",
  ),
  ind(
    ~name="Complex: app arg (inward: child over parent)",
    ~input={|let f = fun x -> x + 1 in f(¦2)|},
    ~indicated="2 [R,S]",
  ),
  /* --- Nested lets --- */
  ind(
    ~name="Nested let: inner body",
    ~input={|let x = 1 in let y = 2 in x¦ + y|},
    ~indicated="x [L,S]",
  ),
];

let type_arrow_tests = [
  /* --- 1 : Int -> Int
   * The -> is a sibling inside the type annotation --- */
  ind(
    ~name="Type arrow: before left type (after :space)",
    ~input={|1 : ¦Int -> Int|},
    ~indicated="Int [R,S]",
  ),
  ind(
    ~name="Type arrow: after left type",
    ~input={|1 : Int¦ -> Int|},
    ~indicated="Int [L,S]",
  ),
  ind(
    ~name="Type arrow: before right type (after ->space)",
    ~input={|1 : Int -> ¦Int|},
    ~indicated="Int [R,S]",
  ),
  ind(
    ~name="Type arrow: after right type",
    ~input={|1 : Int -> Int¦|},
    ~indicated="Int [L,S]",
  ),
];

let semicolon_tests = [
  /* --- Cell join: 1; 2 --- */
  ind(~name="Semi: after left expr", ~input={|1¦; 2|}, ~indicated="1 [L,S]"),
  ind(
    ~name="Semi: before right expr (after ;space)",
    ~input={|1; ¦2|},
    ~indicated="2 [R,S]",
  ),
  ind(~name="Semi: after right expr", ~input={|1; 2¦|}, ~indicated="2 [L,S]"),
];

/* ==================================================================
 * Inward bias specific tests — scenarios that specifically test
 * the difference between left-bias and inward-bias behavior
 * ================================================================== */

let inward_bias_tests = [
  /* --- Core motivation: inside delimiters, indicate child not parent --- */
  ind(
    ~name="Parens hole: (¦?) indicates hole for type feedback",
    ~input={|(¦?)|},
    ~indicated="? [R,S]",
  ),
  ind(
    ~name="App hole: f(¦?) indicates hole",
    ~input={|f(¦?)|},
    ~indicated="? [R,S]",
  ),
  ind(
    ~name="List hole: [¦?] indicates hole",
    ~input={|[¦?]|},
    ~indicated="? [R,S]",
  ),
  /* --- Postfix tile right edge: after content, indicate content not parent --- */
  ind(
    ~name="Inside parens at right edge: (1¦) indicates 1",
    ~input={|(1¦)|},
    ~indicated="1 [L,S]",
  ),
  ind(
    ~name="Inside list at right edge: [1¦] indicates 1",
    ~input={|[1¦]|},
    ~indicated="1 [L,S]",
  ),
  /* --- Prefix operators: inward means toward the operand --- */
  ind(
    ~name="Prefix -: inward picks operand",
    ~input={|-¦42|},
    ~indicated="42 [R,S]",
  ),
  ind(
    ~name="Prefix !: inward picks operand",
    ~input={|!¦false|},
    ~indicated="false [R,S]",
  ),
  /* --- Before an operator: inward means the left operand --- */
  ind(~name="1 in 1¦+2", ~input={|1¦+2|}, ~indicated="1 [L,S]"),
  ind(~name="3 in 3¦-1", ~input={|3¦-1|}, ~indicated="3 [L,S]"),
  ind(~name="1 in (1¦,2)", ~input={|(1¦,2)|}, ~indicated="1 [L,S]"),
  ind(
    ~name="Before ++: the left operand",
    ~input={|"a"¦++"b"|},
    ~indicated={|"a" [L,S]|},
  ),
  /* --- Inward at operator right edge picks operand --- */
  ind(
    ~name="After + before 2 (no space): inward picks 2",
    ~input={|1+¦2|},
    ~indicated="2 [R,S]",
  ),
  ind(
    ~name="After * before 3 (no space): inward picks 3",
    ~input={|2*¦3|},
    ~indicated="3 [R,S]",
  ),
  /* --- Let/fun child boundaries: spaces put you inside child --- */
  ind(
    ~name="Let before pattern: in child, indicates pattern",
    ~input={|let ¦x = 1 in x|},
    ~indicated="x [R,S]",
  ),
  ind(
    ~name="Let before body: after space, indicates body",
    ~input={|let x = 1 in ¦x|},
    ~indicated="x [R,S]",
  ),
  ind(
    ~name="Fun before pattern: in child, indicates pattern",
    ~input={|fun ¦x -> x|},
    ~indicated="x [R,S]",
  ),
  ind(
    ~name="If before condition: in child, indicates condition",
    ~input={|if ¦true then 1 else 2|},
    ~indicated="true [R,S]",
  ),
  /* --- Case scrutinee: in child, indicates scrutinee --- */
  ind(
    ~name="Case before scrutinee: in child, indicates scrutinee",
    ~input={|case ¦x | 1 => 2 end|},
    ~indicated="x [R,S]",
  ),
  /* --- Nested delimiters: each level prefers its own child --- */
  ind(
    ~name="Nested: outer paren left edge indicates inner paren",
    ~input={|(¦(1))|},
    ~indicated="(1) [R,S]",
  ),
  ind(
    ~name="Nested: inner paren left edge indicates content",
    ~input={|((¦1))|},
    ~indicated="1 [R,S]",
  ),
];

/* Real grout tests — uses raw action sequences since the caret marker
 * approach doesn't give control over grout placement. Grout is the
 * implicit hole that appears in incomplete expressions. */
let grout_tests = [
  /* Convex grout: after incomplete paren "f(" — grout fills the hole */
  ind_acts(
    ~name="Incomplete paren: convex grout indicated (inward)",
    ~acts=string_to_ltr_actions("f("),
    ~indicated="? [R,S]",
  ),
  /* Convex grout: after "1+" — grout is the missing right operand */
  ind_acts(
    ~name="After operator: convex grout indicated (inward)",
    ~acts=string_to_ltr_actions("1+"),
    ~indicated="? [R,S]",
  ),
  /* Concave grout: "1 1" produces concave grout between the operands.
   * Move left 1 to be between grout and second 1 */
  ind_acts(
    ~name="Concave grout left, operand right: operand wins (inward)",
    ~acts=string_to_ltr_actions("1 1") @ mv_l(1),
    ~indicated="1 [R,S]",
  ),
  /* Concave grout: "1 1" move left 2 puts caret between ws and grout */
  ind_acts(
    ~name="Whitespace left, concave grout right: grout indicated",
    ~acts=string_to_ltr_actions("1 1") @ mv_l(2),
    ~indicated="~ [R,S]",
  ),
  /* 2770/F9: With the caret between an operand and concave grout (`1|⊔"a"`),
     inward bias picks the inner operand `1` on the left, not the multi-hole. */
  ind_acts(
    ~name="Operand left, concave grout right (no space): operand indicated",
    ~acts=string_to_ltr_actions("1\"a\"") @ mv_l(4),
    ~indicated="1 [L,S]",
  ),
  /* Between operator and operand: inward bias picks operand (Convex) */
  ind_acts(
    ~name="Operator left, operand right: inward picks operand",
    ~acts=string_to_ltr_actions("+1") @ mv_l(1),
    ~indicated="1 [R,S]",
  ),
  /* Complete parens with grout inside: "()¦" — parens tile indicated */
  ind_acts(
    ~name="Complete parens at right edge",
    ~acts=string_to_ltr_actions("()"),
    ~indicated="() [L,S]",
  ),
  /* Complete parens "¦()" — move to left edge, inward picks parens */
  ind_acts(
    ~name="Complete parens at left edge",
    ~acts=string_to_ltr_actions("()") @ mv_l(1),
    ~indicated="() [R,S]",
  ),
];

/* --- The tiles drawn at the caret --- */

/* The columns of the tiles drawn with the caret at the column, as a line of ^
   to go below the program. */
let drawn_at = (program: string, col: int): string => {
  let z =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | None => Alcotest.fail("Failed to parse: " ++ program)
    | Some(z) => perform(z, mv_l(String.length(program) - col))
    };
  let syntax = CachedSyntax.init(z);
  let cols =
    switch (Indicated.for_decoration(z)) {
    | Some({ piece: Tile(t), _ }) =>
      Web.Arms.tiles_data(
        ~term_data=syntax.term_data,
        ~terms=syntax.terms,
        ~measured=syntax.measured,
        t,
      )
      |> List.concat_map(~f=((_, _, shards)) =>
           List.concat_map(shards, ~f=((_, m: Measured.measurement)) =>
             List.range(m.origin.col, m.last.col)
           )
         )
    | Some(_)
    | None => []
    };
  /* a tile drawn twice shows as a 2 */
  String.init(String.length(program), ~f=i =>
    switch (List.count(cols, ~f=Int.equal(i))) {
    | 0 => ' '
    | 1 => '^'
    | n => Char.of_string(string_of_int(n))
    }
  )
  |> String.rstrip;
};

/* A tuple is drawn with its commas and its entries' `=`s, wherever among them
   the caret is. Each line of marks is one form of the program. The `=`s have a
   blank on both sides, as next to a label or a value that is indicated. */
let test_tuple_forms_drawn = () =>
  List.iter(
    [
      ("(b =3 , a =10)", ["   ^  ^   ^"]),
      ("(ab =3)", ["    ^"]),
      (
        "((a =1 , b =2) , c =(d =3))",
        ["    ^  ^   ^", "               ^   ^", "                       ^"],
      ),
      ("f(b =3 , a =10)", ["    ^  ^   ^"]),
      ("f(a =_ , b =2)", [" ^  ^  ^   ^ ^"]),
      ("f(a =_)", [" ^  ^ ^"]),
      ("let (a =x , b =y) = 1 in 2", ["       ^  ^   ^"]),
      ("let (ab =x) = 1 in 2", ["        ^"]),
      ("type T = (a =Int , b =Bool) in 1", ["            ^    ^   ^"]),
      ("type T = (ab =Int) in 1", ["             ^"]),
    ],
    ~f=((program, forms)) =>
    List.iter(forms, ~f=marks =>
      String.iteri(marks, ~f=(col, mark) =>
        switch (mark, program.[col]) {
        | ('^', '=' | ',') =>
          check(
            string,
            Printf.sprintf("%s at column %d", program, col),
            marks,
            drawn_at(program, col),
          )
        | _ => ()
        }
      )
    )
  );

/* A projection is drawn as one postfix shard around its dot and label,
   wherever in the label the caret is */
let test_projections_drawn = () =>
  List.iter(
    [
      ("p.a", 2, " ^^"),
      ("p.a", 3, " ^^"),
      ("p.ab", 3, " ^^^"),
      ("p.b.d", 3, " ^^"),
      ("p.b.d", 5, "   ^^"),
      ("f(x).a", 6, "    ^^"),
      ("let y : M.T = 1 in y", 11, "         ^^"),
    ],
    ~f=((program, col, marks)) =>
    check(
      string,
      Printf.sprintf("%s at column %d", program, col),
      marks,
      drawn_at(program, col),
    )
  );

/* The error at the caret in (a=1, a¦=2) is the label's */
let test_duplicate_label = () => {
  let editor = Test_ProblemCollection.editor_of_src("(a=1, a=2)");
  let info_map = Test_ProblemCollection.statics_of_editor(editor).info_map;
  let z = perform(editor.state.zipper, [Move(Start)] @ mv_r(7));
  switch (Indicated.ci_of(z, info_map)) {
  | Some(info) =>
    check(
      string,
      "message",
      "Duplicate label",
      ErrorPrint.string_of_marks(info, Language.Info.marks_of(info)),
    )
  | None => Alcotest.fail("nothing indicated")
  };
};

/* --- Between a label and its `=` the label is indicated --- */
let label_tests = [
  ind(~name="0", ~input="¦(b=3, a=10)", ~indicated="(b=3, a=10) [R,S]"),
  ind(~name="1", ~input="(¦b=3, a=10)", ~indicated="b [R,S]"),
  ind(~name="2: label", ~input="(b¦=3, a=10)", ~indicated="b [L,S]"),
  ind(~name="3", ~input="(b=¦3, a=10)", ~indicated="3 [R,S]"),
  ind(~name="4", ~input="(b=3¦, a=10)", ~indicated="3 [L,S]"),
  ind(~name="5", ~input="(b=3,¦ a=10)", ~indicated=", [L,S]"),
  ind(~name="6", ~input="(b=3, ¦a=10)", ~indicated="a [R,S]"),
  ind(~name="7: label", ~input="(b=3, a¦=10)", ~indicated="a [L,S]"),
  ind(~name="8", ~input="(b=3, a=¦10)", ~indicated="10 [R,S]"),
  ind(~name="9", ~input="(b=3, a=1¦0)", ~indicated="10 [R,S]"),
  ind(~name="10", ~input="(b=3, a=10¦)", ~indicated="10 [L,S]"),
  ind(~name="11", ~input="(b=3, a=10)¦", ~indicated="(b=3, a=10) [L,S]"),
  ind(~name="blank", ~input="(b ¦=3, a=10)", ~indicated="= [R,S]"),
  ind(~name="pattern", ~input="let (a¦=x) = 1 in 2", ~indicated="a [L,S]"),
  ind(~name="type", ~input="type T = (a¦=Int) in 1", ~indicated="a [L,S]"),
  ind(~name="call", ~input="f(b=3, a¦=10)", ~indicated="a [L,S]"),
  ind(~name="wild", ~input="(_¦=1, a=2)", ~indicated="_ [L,S]"),
  ind(~name="invalid", ~input="(1¦=1, a=2)", ~indicated="1 [L,S]"),
  ind(~name="hole", ~input="(?¦=1, a=2)", ~indicated="? [L,S]"),
  /* A projection's label shows the projection, at its dot */
  ind(~name="after a projection", ~input="(p.a¦, m)", ~indicated=". [L,S]"),
  ind(~name="projection", ~input="p.¦a", ~indicated=". [R,S]"),
  ind(~name="inside its label", ~input="p.a¦b", ~indicated=". [R,S]"),
  ind(~name="what it projects from", ~input="p¦.a", ~indicated="p [L,S]"),
  ind(~name="inner projection", ~input="p.b¦.d", ~indicated=". [L,S]"),
  test_case("duplicate label", `Quick, test_duplicate_label),
];

/* --- The caret walked through the forms --- */

/* For each term that some caret position in the program shows, a line with a |
   at these positions, before the term. Then the forms that no position shows. */
let walk = (program: string): list(string) => {
  let z =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | None => Alcotest.fail("Failed to parse: " ++ program)
    | Some(z) => z
    };
  let syntax = CachedSyntax.init(z);
  let form_ids = (id: Id.t): list(Id.t) =>
    Id.Map.find_exn(syntax.terms, id) |> Language.Any.form_ids;
  let shown =
    List.init(
      String.length(program) + 1,
      ~f=col => {
        open Util.OptUtil.Syntax;
        let z = perform(z, [Move(Start)] @ mv_r(col));
        let* id = Indicated.index(z);
        let+ term =
          Select.current_term(
            syntax.term_data,
            ~defs_exclude_bodies=false,
            ~case_rules=false,
            z,
          );
        (Printer.of_segment(~holes="?", term.selection.content), id);
      },
    );
  let terms = List.filter_map(shown, ~f=Option.map(~f=fst));
  let lines =
    List.stable_dedup(terms, ~compare=String.compare)
    |> List.map(~f=term =>
         String.concat(
           List.map(shown, ~f=s =>
             switch (s) {
             | Some((t, _)) when String.equal(t, term) => "|"
             | Some(_) => "."
             | None => " "
             }
           ),
         )
         ++ "  "
         ++ term
       );
  let reached =
    List.concat_map(shown, ~f=s =>
      Option.value_map(s, ~default=[], ~f=((_, id)) => form_ids(id))
    );
  let unreached =
    Id.Map.to_alist(syntax.measured.tiles)
    |> List.filter_map(~f=((id, _)) =>
         List.mem(reached, id, ~equal=Id.equal)
           ? None
           : Option.map(TermData.root_tile(id, syntax.term_data), ~f=t =>
               "nowhere: " ++ piece_to_string(Tile(t))
             )
       );
  lines @ List.sort(unreached, ~compare=String.compare);
};

/* The inner of the two terms at the caret is shown: f in f¦(n), and n in
   f(¦n) and f(n¦). An operator of one character without a space beside it is
   shown nowhere; a space is enough, and so is a longer operator. */
let walks = [
  (
    "let f(x) = x in f",
    [
      "||||.....||..|||..  let f(x) = x in f",
      "....||..........||  f",
      "......||...||.....  x",
      "........|.........  f(x)",
    ],
  ),
  ("n+m", ["||..  n", "..||  m", "nowhere: +"]),
  ("n + m", ["||....  n", "..||..  n + m", "....||  m"]),
  ("n +m", ["||...  n", "..|..  n +m", "...||  m"]),
  ("n==m", ["||...  n", "..|..  n==m", "...||  m"]),
  ("n::m", ["||...  n", "..|..  n::m", "...||  m"]),
  ("n:Int", ["||....  n", "..||||  Int", "nowhere: :"]),
  ("n : Int", ["||......  n", "..||....  n : Int", "....||||  Int"]),
  ("p.a", ["||..  p", "..||  p.a"]),
  ("p.b.d", ["||....  p", "..||..  p.b", "....||  p.b.d"]),
  ("f(n)", ["||...  f", "..||.  n", "....|  f(n)"]),
  (
    "f(n,m)",
    [
      "||.....  f",
      "..||...  n",
      "....||.  m",
      "......|  f(n,m)",
      "nowhere: ,",
    ],
  ),
  (
    "f(n, m)",
    ["||......  f", "..||....  n", "....|..|  f(n, m)", ".....||.  m"],
  ),
  ("f@<Int>", ["||......  f", "..|....|  f@<Int>", "...||||.  Int"]),
  ("-n", ["|..  -n", ".||  n"]),
  ("!n", ["|..  !n", ".||  n"]),
  ("[n,m]", ["|....|  [n,m]", ".||...  n", "...||.  m"]),
  ("n;m", ["||..  n", "..||  m", "nowhere: ;"]),
  ("n; m", ["||...  n", "..|..  n; m", "...||  m"]),
  ("(n,m)", ["|....|  (n,m)", ".||...  n", "...||.  m", "nowhere: ,"]),
  ("(a=n)", ["|....|  (a=n)", ".||...  a", "...||.  n", "nowhere: ="]),
  ("n<m", ["||..  n", "..||  m", "nowhere: <"]),
  ("s++t", ["||...  s", "..|..  s++t", "...||  t"]),
  ("fun x->x", ["||||..|..  fun x->x", "....||.||  x"]),
  (
    "(fun x:Int->x)",
    [
      "|.............|  (fun x:Int->x)",
      ".||||......|...  fun x:Int->x",
      ".....||.....||.  x",
      ".......||||....  Int",
      "nowhere: :",
    ],
  ),
];

let walk_tests =
  List.map(walks, ~f=((program, shown)) =>
    test_case(program, `Quick, () =>
      check(list(string), program, shown, walk(program))
    )
  );

let tests = [
  ("Indication.Walk", walk_tests),
  ("Indication.Labels", label_tests),
  (
    "Indication.TupleForms",
    [
      test_case(
        "The `=`s and commas of a tuple are drawn together",
        `Quick,
        test_tuple_forms_drawn,
      ),
      test_case(
        "The dot and the label of a projection are drawn together",
        `Quick,
        test_projections_drawn,
      ),
    ],
  ),
  ("Indication.Grout", grout_tests),
  ("Indication.Literals", literal_tests),
  ("Indication.Parens", parens_tests),
  ("Indication.BinaryOpsSpaces", binary_op_with_spaces_tests),
  ("Indication.BinaryOpsNoSpaces", binary_op_no_spaces_tests),
  ("Indication.TypeAnnotation", type_annotation_tests),
  ("Indication.LetBinding", let_binding_tests),
  ("Indication.Fun", fun_tests),
  ("Indication.If", if_tests),
  ("Indication.Application", application_tests),
  ("Indication.Lists", list_tests),
  ("Indication.Tuples", tuple_tests),
  ("Indication.Constructors", constructor_tests),
  ("Indication.PrefixOps", prefix_op_tests),
  ("Indication.Precedence", precedence_tests),
  ("Indication.Case", case_tests),
  ("Indication.Whitespace", whitespace_tests),
  ("Indication.InnerCaret", inner_caret_tests),
  ("Indication.Complex", complex_tests),
  ("Indication.TypeArrow", type_arrow_tests),
  ("Indication.Semicolon", semicolon_tests),
  ("Indication.InwardBias", inward_bias_tests),
];
