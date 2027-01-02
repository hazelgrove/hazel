/**
 * This file contains tests to validate the `MakeTerm` module's ability to convert
 * zippers into expressions.
 */
open Util;
open Alcotest;
open Haz3lcore;
open Action;
module Fresh = Language.IdTagged.FreshGrammar;

/* The following special characters are used in the tests to represent
 * grout and the caret. I'd like to use extended ascii/unicode chars
 * to avoid collisions (and be prettier) but some of the below logic
 * seems to choke on fancy chars... */

let caret_char = "¦"; /* Note this is two bytes */
let convex_char = "?";
let concave_char = "~";
let selection_char = "§"; /* Note this is two bytes */
let printer = (z: Zipper.t): string => {
  Printer.of_zipper(
    ~holes=convex_char,
    ~concave_holes=concave_char,
    ~caret=caret_char,
    ~selection_anchor=selection_char,
    z,
  );
};

let default_settings = {
  ...Language.CoreSettings.off,
  statics: true,
};

/* Read the action's own pre-state as source, as in CellEditor. A result
   has already been elaborated, but source can have open signatures.
   Build anew because two parses of one text differ in ids. */
let statics_of =
    (~settings: Language.CoreSettings.t, ~root=Sort.Exp, z: Zipper.t)
    : CachedStatics.t =>
  CachedStatics.init_from_term(
    ~settings,
    ~is_dynamic_term=false,
    MakeTerm.from_zip_for_sem(z, ~root).term,
  );

let perform_one =
    (
      ~settings=default_settings,
      ~root=Sort.Exp,
      ~syntax=?,
      ~statics=?,
      a: Action.t,
      z: Zipper.t,
    ) =>
  Perform.go(
    ~settings,
    ~statics=
      Option.value_or_thunk(statics, ~default=() =>
        statics_of(~settings, ~root, z)
      ),
    ~syntax=
      Option.value_or_thunk(syntax, ~default=() => CachedSyntax.init(z)),
    a,
    {
      zipper: z,
      col_target: None,
    },
    ~root,
  );

/* Several alternative actions can start at this exact zipper. */
let perform_from = (~settings=default_settings, ~root=Sort.Exp, z: Zipper.t) => {
  let statics = statics_of(~settings, ~root, z);
  let syntax = CachedSyntax.init(z);
  a => perform_one(~settings, ~root, ~syntax, ~statics, a, z);
};

let perform =
    (~settings=default_settings, zip: Zipper.t, actions: list(Action.t))
    : Zipper.t =>
  List.fold_left(
    ~f=
      (z: Zipper.t, a: Action.t) =>
        switch (perform_one(~settings, a, z)) {
        | Ok(z) =>
          /* Term construction must be total on every reachable editor state
           * (statics/display consume it after every action). Checking here
           * (rather than only on the pre-state of the NEXT action) means the
           * final state of every test is covered too. */
          switch (MakeTerm.from_zip_for_sem(z, ~root=Exp)) {
          | _ => z
          | exception e =>
            print_endline("Zipper: " ++ Zipper.show(z));
            Alcotest.fail(
              "Malformed state after action "
              ++ Action.show(a)
              ++ ": "
              ++ Exn.to_string(e),
            );
          }
        | Error(err) =>
          print_endline("Zipper: " ++ Zipper.show(z));
          Alcotest.fail("Failed on action: " ++ Action.Failure.show(err));
        },
    ~init=zip,
    actions,
  );

let string_to_ltr_actions = EditorKeys.typed;

let mv_l = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Left, ByChar)));

let mv_r = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Right, ByChar)));

let mv_l_token = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Left, ByToken)));

let mv_r_token = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Right, ByToken)));

/* ByChar movement for use in mk — moves through Inner positions */
let mv_l_char = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Left, ByChar)));

/* Compact constructors for Point-based actions. Tests routinely
 * span 10+ lines on the nested `Action.Select(Resize(Point({row,
 * col}, chunk)))` shape; these helpers compress that to a single
 * call. `chunk=None` defers to the settings-driven default at
 * action execution time (the typical case for tests that don't
 * exercise modifier overrides). */
let resize_point =
    (~row: int=0, ~col: int, ~chunk: option(Action.chunkiness)=None, ())
    : Action.t =>
  Action.Select(
    Resize(
      Point(
        {
          row,
          col,
        },
        chunk,
      ),
    ),
  );

let move_point = (~row: int=0, ~col: int, ()): Action.t =>
  Action.Move(
    Point(
      {
        row,
        col,
      },
      None,
    ),
  );

/* Split on the one caret: the text, and how many chars follow the caret */
let split_one_caret = (init: string): (string, int) =>
  switch (StringUtil.plain_split(init, caret_char)) {
  | [before, after] => (before ++ after, List.length(Token.to_list(after)))
  | _ => Alcotest.fail("Expected exactly one caret in: " ++ init)
  };

let mk = (init: string): list(Action.t) => {
  /* Builds actions from a string with ¦ for caret position.
   * Does not support § — use mk_zipper for selections. */
  if (List.exists(
        ~f=c => String.equal(c, selection_char),
        Token.to_list(init),
      )) {
    Alcotest.fail("mk() does not support §. Use mk_zipper(): " ++ init);
  };
  let (clean, chars_after_caret) = split_one_caret(init);
  string_to_ltr_actions(clean) @ mv_l_char(chars_after_caret);
};

/* mk_zipper: builds a zipper with optional selection from a string.
 * Uses ¦ for caret (focus) and § for selection anchor.
 *
 * Implementation:
 * 1. Create two single-caret versions of the input string
 *    - version_a: caret at the § position (anchor)
 *    - version_b: caret at the ¦ position (focus)
 * 2. Build zippers for both: type their shared text once, then move
 *    the caret left to each version's caret
 * 3. Get Point.t coordinates from each via Measured
 * 4. Apply Select(PointToPoint) to create the selection
 *
 * Carets are placed by counting the literal's characters, here and in
 * parse_zipper, but a hole the editor adds is one more caret stop. Write
 * it as ? in the literal if it follows a caret, or that caret lands one
 * character too far right. */
let mk_zipper = (~settings=default_settings, init: string): Zipper.t => {
  let chars = Token.to_list(init);
  let has_anchor =
    List.exists(~f=c => String.equal(c, selection_char), chars);
  if (!has_anchor) {
    /* No selection — just use mk */
    mk(init) |> perform(~settings, Zipper.init());
  } else {
    /* version_a: replace § with ¦, remove original ¦ */
    let version_a =
      chars
      |> List.map(~f=c =>
           if (String.equal(c, selection_char)) {
             caret_char;
           } else if (String.equal(c, caret_char)) {
             "";
           } else {
             c;
           }
         )
      |> List.filter(~f=c => !String.equal(c, ""))
      |> Token.of_list;
    /* version_b: remove §, keep ¦ */
    let version_b =
      chars
      |> List.filter(~f=c => !String.equal(c, selection_char))
      |> Token.of_list;
    /* Build zippers */
    let (text, after_anchor) = split_one_caret(version_a);
    let (_, after_focus) = split_one_caret(version_b);
    let typed =
      string_to_ltr_actions(text) |> perform(~settings, Zipper.init());
    let z_a = mv_l_char(after_anchor) |> perform(~settings, typed);
    let z_b = mv_l_char(after_focus) |> perform(~settings, typed);
    /* Get caret Points from each */
    let measured_a = CachedSyntax.init(z_a).measured;
    let measured_b = CachedSyntax.init(z_b).measured;
    let anchor_pt = Zipper.Caret.point(measured_a, z_a);
    let focus_pt = Zipper.Caret.point(measured_b, z_b);
    /* Apply PointToPoint: moves to anchor, selects to focus */
    [Action.Select(PointToPoint((anchor_pt, focus_pt)))]
    |> perform(~settings, z_b);
  };
};

let test = (~name, ~acts, ~goal): test_case(_) =>
  test_case(name, `Quick, () =>
    check(
      testable(Fmt.string, String.equal),
      goal,
      goal,
      acts |> perform(Zipper.init()) |> printer,
    )
  );

/* Parse a string with caret position using Parser.to_zipper (no auto-indent).
 * This is useful for tests that need to start from a specific state
 * without the double-indentation issue from mk(). */
let parse_text = (text: string): Zipper.t =>
  switch (Parser.to_zipper(~root=Exp, text)) {
  | None => Alcotest.fail("Failed to parse: " ++ text)
  | Some(z) => z
  };

let parse_with_caret = (init: string): Zipper.t => {
  let (text, chars_after) = split_one_caret(init);
  /* Use mv_l to generate move actions, then perform them */
  mv_l(chars_after) |> perform(parse_text(text));
};

/* Like mk_zipper but builds the buffer via Parser (no auto-indent), so it
 * matches the literal exactly — including explicit indentation. Use for
 * user-managed-indentation scenarios: mk()/mk_zipper() place carets by
 * counting the literal's characters, which lands them mid-indentation
 * once auto-indent has inserted spaces the literal doesn't contain. */
let parse_zipper = (~settings=default_settings, init: string): Zipper.t => {
  let chars = Token.to_list(init);
  let has_anchor =
    List.exists(~f=c => String.equal(c, selection_char), chars);
  if (!has_anchor) {
    parse_with_caret(init);
  } else {
    /* version_a: replace § with ¦, remove original ¦ */
    let version_a =
      chars
      |> List.map(~f=c =>
           if (String.equal(c, selection_char)) {
             caret_char;
           } else if (String.equal(c, caret_char)) {
             "";
           } else {
             c;
           }
         )
      |> List.filter(~f=c => !String.equal(c, ""))
      |> Token.of_list;
    /* version_b: remove §, keep ¦ */
    let version_b =
      chars
      |> List.filter(~f=c => !String.equal(c, selection_char))
      |> Token.of_list;
    /* the same text with the caret in two places: parsed once */
    let (text, after_anchor) = split_one_caret(version_a);
    let (_, after_focus) = split_one_caret(version_b);
    let parsed = parse_text(text);
    let z_a = mv_l(after_anchor) |> perform(parsed);
    let z_b = mv_l(after_focus) |> perform(parsed);
    let measured_a = CachedSyntax.init(z_a).measured;
    let measured_b = CachedSyntax.init(z_b).measured;
    let anchor_pt = Zipper.Caret.point(measured_a, z_a);
    let focus_pt = Zipper.Caret.point(measured_b, z_b);
    [Action.Select(PointToPoint((anchor_pt, focus_pt)))]
    |> perform(~settings, z_b);
  };
};

/* Test variant that parses initial state (no auto-indent) then applies actions */
let test_from_parse = (~name, ~init, ~acts, ~goal): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = parse_with_caret(init);
      check(
        testable(Fmt.string, String.equal),
        goal,
        goal,
        acts |> perform(z) |> printer,
      );
    },
  );

/* Test that the selected text (what would be copied to clipboard)
 * matches the expected string. Prints the selection content and
 * trims for char-level boundaries, mirroring the copy path. */
let test_copy =
    (~name, ~z: unit => Zipper.t, ~expected: string): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let actual = Printer.copied(~holes=convex_char, ~shown=false, z()).text;
      check(testable(Fmt.string, String.equal), name, expected, actual);
    },
  );

/* What Cmd+C writes to the clipboard. */
let copied_text = (z: Zipper.t): string =>
  Printer.copied(~shown=false, z).text;

let test_with_settings = (~settings, ~name, ~acts, ~goal): test_case(_) =>
  test_case(name, `Quick, () =>
    check(
      testable(Fmt.string, String.equal),
      goal,
      goal,
      acts |> perform(~settings, Zipper.init()) |> printer,
    )
  );

let basic_tests = [
  test(
    ~name="Two sum signs leave a space for the missing variant",
    ~acts=mk({|type  = + +C in ¦|}),
    ~goal={|type?  = + ?+C in ¦?|},
  ),
  test(
    ~name="Missing variant after an infix sum sign",
    ~acts=mk({|type T = A + +C in 0¦|}),
    ~goal={|type T = A + ?+C in 0¦|},
  ),
  test(
    ~name="A comment between sum signs leaves the variant missing",
    ~acts=mk({|type T = + #(gap)# +A in 0¦|}),
    ~goal={|type T = + #(gap)# ?+A in 0¦|},
  ),
  test(
    ~name="Initialize caret position from string",
    ~acts=mk("¦foo"),
    ~goal="¦foo",
  ),
  test(
    ~name="Paste string duo-splitting empty tuple",
    ~acts=mk("(¦)") @ [Paste({|"foo"|})],
    ~goal={|("foo"¦)|},
  ),
  test(
    ~name="Paste string splitting token",
    ~acts=mk("1¦1") @ [Paste({|"foo"|})],
    ~goal={|1~"foo"¦~1|},
  ),
  /* `(¦)` is a caret INSIDE the `()` duo-token, so these two take the
     slow token-splitting path (the fast gate requires an Outer caret);
     the Outer-caret-at-depth cases below take the fast path. */
  test(
    ~name="Paste complete term inside empty parens (token split)",
    ~acts=mk("(¦)") @ [Paste("1 + 2")],
    ~goal="(1 + 2¦)",
  ),
  test(
    ~name="Paste binding chain inside let-def parens",
    ~acts=mk("let x = (¦) in x") @ [Paste("let y = 2 in y")],
    ~goal="let x = (let y = 2 in y¦) in x",
  ),
  test(
    ~name="Paste complete term at Outer caret at depth (nested fast path)",
    ~acts=mk("let x = ¦ in x") @ [Paste("1 + 2")],
    ~goal="let x = 1 + 2¦ in x",
  ),
  /* Body-less fragments (the common copy: definitions ending in `in`)
     take the fast path via its append-a-hole completion rung; goals are
     the typed-out (slow-path) states, trailing convex grout included. */
  test(
    ~name="Paste body-less binding at Outer caret at depth",
    ~acts=mk("let x = ¦ in x") @ [Paste("let y = 2 in")],
    ~goal="let x = let y = 2 in¦? in x",
  ),
  test(
    ~name="Paste body-less binding chain at top level",
    ~acts=mk("¦") @ [Paste("let a = 1 in let b = 2 in")],
    ~goal="let a = 1 in let b = 2 in¦?",
  ),
  test(
    ~name="Paste body-less binding inside empty parens (token split)",
    ~acts=mk("(¦)") @ [Paste("let y = 2 in")],
    ~goal="(let y = 2 in¦?)",
  ),
  test(
    ~name="Paste trailing-operator fragment",
    ~acts=mk("¦") @ [Paste("1 +")],
    ~goal="1 +¦?",
  ),
  test(
    ~name="Paste multiline body-less chain keeps layout",
    ~acts=mk("¦") @ [Paste("let a = 1 in\nlet b = 2 in")],
    ~goal="let a = 1 in\nlet b = 2 in¦?",
  ),
  /* A linebreak at either edge of the clipboard is pasted too */
  test(
    ~name="Paste ending in a linebreak keeps it",
    ~acts=mk("¦x") @ [Paste("let a = 1 in\n")],
    ~goal="let a = 1 in\n¦x",
  ),
  test(
    ~name="Paste starting with a linebreak keeps it",
    ~acts=mk("let a = 1 in¦") @ [Paste("\na")],
    ~goal="let a = 1 in\na¦",
  ),
  test(
    ~name="Paste plaintext into token at Inner caret",
    ~acts=mk("hel¦lo") @ [Paste("abc")],
    ~goal="helabc¦lo",
  ),
  test(
    ~name="Paste into string literal at Inner caret",
    ~acts=mk({|"hel¦lo"|}) @ [Paste("abc")],
    ~goal={|"helabc¦lo"|},
  ),
  test(
    ~name="Paste into token inside parens at Inner caret",
    ~acts=mk("(hel¦lo)") @ [Paste("abc")],
    ~goal="(helabc¦lo)",
  ),
  test(
    ~name="Paste splitting text into token at Inner caret",
    ~acts=mk("hel¦lo") @ [Paste("a b")],
    /* Caret lands after the pasted text (at the end of "b"), not before it */
    ~goal="hela~b¦lo",
  ),
  test(
    ~name="Paste into token inside let expression",
    ~acts=mk("let a = sdf¦ssdf in a") @ [Paste("abc")],
    ~goal="let a = sdfabc¦ssdf in a",
  ),
  test(
    ~name="Paste into token inside let expression (beginning)",
    ~acts=mk("let a = s¦dfssdf in a") @ [Paste("abc")],
    ~goal="let a = sabc¦dfssdf in a",
  ),
  test(
    ~name="Insert char into comment at Inner caret",
    ~acts=mk("#(hel¦lo)#") @ [Insert("X")],
    ~goal="#(helX¦lo)#?",
  ),
  test(
    ~name="Paste into comment at Inner caret",
    ~acts=mk("#(hel¦lo)#") @ [Paste("abc")],
    ~goal="#(helabc¦lo)#?",
  ),
  test(
    ~name="Paste string splitting consecutive delimiters",
    ~acts=mk("if¦then") @ [Paste({|"foo"|})],
    ~goal={|if"foo"¦then?|},
  ),
  test(
    ~name="Paste string with a backpack glom false friend",
    ~acts=mk("¦") @ [Paste({|([)(|})],
    ~goal={|([?)(¦?|},
  ),
  test(
    ~name="Split two prefix op !s into bin op !!",
    ~acts=mk("--1¦") @ mv_l(2) @ [Insert(" ")],
    // caret pos is invalid here in a way not represented in these tetesl
    ~goal={|- ¦-1|},
  ),
  test(
    ~name="Delete leading constructor in sum type with prefix plus",
    ~acts=mk("1:(+A¦ +A)") @ [Destruct(Local(Left, ByChar))],
    ~goal={|1:(+¦? +A)|},
  ),
  test(
    ~name="Split ++ op in type sort context",
    ~acts=mk({|1:(++A)¦|}) @ mv_l(3) @ [Insert(" ")],
    ~goal={|1:(+?¦+A)|},
  ),
  test(
    ~name="Split !! infix op !s into prefix ops !]",
    ~acts=mk("!¦! X") @ [Insert(" ")],
    ~goal={|! ¦! X|},
  ),
  /* `!!` is no operator, so the two prefix ops stay apart */
  test(
    ~name="Deleting the space between prefix ops ! keeps them apart",
    ~acts=mk("! ! X¦") @ mv_l(3) @ [Destruct(Local(Left, ByChar))],
    ~goal={|!¦! X|},
  ),
  test(
    ~name="Merge + + ops in type sort context",
    /* Cross the new hole to reach the space. */
    ~acts=mk({|1:(+ +A)¦|}) @ mv_l(4) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1:(?+¦+A)|},
  ),
];

let missing_delimiters = z =>
  Zipper.zip(z)
  |> Segment.global_missing_shards
  |> List.concat_map(~f=Tile.effective_label);

/* Disconnected shards can print just like a complete tile. After retyping
   an opener, only the gaps left deliberately elsewhere should remain. */
let test_reconnection = (~name, ~acts, ~goal, ~missing): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = perform(Zipper.init(), acts);
      check(string, "text and caret", goal, printer(z));
      check(
        list(string),
        "missing delimiters",
        missing,
        missing_delimiters(z),
      );
    },
  );

let insertion_tests = [
  /* INSERTION : BASIC*/
  test(
    ~name="Insert whitespace",
    ~acts=mk({|¦|}) @ [Insert(" ")],
    ~goal={| ¦?|},
  ),
  test(
    ~name="Insert comment",
    ~acts=mk({|¦|}) @ [Insert("#")],
    ~goal={|#¦?|},
  ),
  test(
    ~name="Insert string",
    ~acts=mk({|¦|}) @ [Insert({|"|})],
    ~goal={|"¦"|},
  ),
  test(
    ~name="Insert string after concave grout",
    ~acts=mk({|1 ¦|}) @ [Insert({|"|})],
    ~goal={|1 ~"¦"|},
  ),
  /* Negative exponents typed char by char (the editor's Insert/paste path):
   * the `-` must stay in the number, so no operator grout appears. */
  test(
    ~name="Type float with negative exponent",
    ~acts=string_to_ltr_actions("1e-5"),
    ~goal={|1e-5¦|},
  ),
  test(
    ~name="Type float with fraction and negative exponent",
    ~acts=string_to_ltr_actions("1.e-5"),
    ~goal={|1.e-5¦|},
  ),
  /* What follows can rule the number out, and then the `-` is a subtraction
   * after all: no operator grout between it and what was typed. */
  test(
    ~name="Type name after unfinished exponent",
    ~acts=string_to_ltr_actions("1e-x"),
    ~goal={|1e-x¦|},
  ),
  test(
    ~name="Type letter after negative exponent",
    ~acts=string_to_ltr_actions("1e-5a"),
    ~goal={|1e-5a¦|},
  ),
  test(
    ~name="Type space after unfinished exponent",
    ~acts=string_to_ltr_actions("1e- x"),
    ~goal={|1e- x¦|},
  ),
  test(
    ~name="Close parens on unfinished exponent",
    ~acts=string_to_ltr_actions("(1e-)"),
    ~goal={|(1e-?)¦|},
  ),
  test(
    ~name="Type name inside negative exponent literal",
    ~acts=mk({|1e-¦5|}) @ [Insert("x")],
    ~goal={|1e-x¦5|},
  ),
  test(
    ~name="Paste name after unfinished exponent",
    ~acts=mk({|1e-¦|}) @ [Paste("x")],
    ~goal={|1e-x¦|},
  ),
  test(
    ~name="Delete space joining minus to e with a name following",
    ~acts=
      mk({|1e -x¦|}) @ mv_l(2) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|1e¦-x|},
  ),
  test(
    ~name="Delete space joining minus to e with digits following",
    ~acts=
      mk({|1e -5¦|}) @ mv_l(2) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|1e¦-5|},
  ),
  test(
    ~name="Delete space joining trailing minus to e, then finish the number",
    ~acts=
      mk({|1e -¦|})
      @ mv_l(1)
      @ [Action.Destruct(Local(Left, ByChar))]
      @ mv_r(1)
      @ [Insert("5")],
    ~goal={|1e-5¦|},
  ),
  test(
    ~name="Finish negative exponent in front of a delimiter",
    ~acts=mk({|(1¦, 2)|}) @ string_to_ltr_actions("e-5"),
    ~goal={|(1e-5¦, 2)|},
  ),
  test(
    ~name="Type e before the decimal point of a number",
    ~acts=mk({|1¦2.5|}) @ [Insert("e")],
    ~goal={|1e¦2.5|},
  ),
  test(
    ~name="Insert char at end of token",
    ~acts=mk({|fo¦|}) @ [Insert("o")],
    ~goal={|foo¦|},
  ),
  test(
    ~name="Insert char at start of token",
    ~acts=mk({|¦oo|}) @ [Insert("f")],
    ~goal={|f¦oo|},
  ),
  test(
    ~name="Insert char at start of token inside function application",
    ~acts=mk({|length(¦oo)|}) @ [Insert("f")],
    ~goal={|length(f¦oo)|},
  ),
  test(
    ~name="Insert char at start of token in let body",
    ~acts=mk({|let x = 1 in ¦oo|}) @ [Insert("f")],
    ~goal={|let x = 1 in f¦oo|},
  ),
  test(
    ~name="Insert char inside token",
    ~acts=mk({|fi¦me|}) @ [Insert("x")],
    ~goal={|fix¦me|},
  ),
  test(
    ~name="Inserting string quote inserts closing quote as well",
    ~acts=mk({|¦|}) @ [Insert("\"")],
    ~goal={|"¦"|},
  ),
  test(
    ~name="Paste emoji inside string",
    ~acts=mk({|"¦"|}) @ [Paste("😄")],
    ~goal={|"😄¦"|},
  ),
  test(
    ~name="Insert char before emoji",
    ~acts=mk({|"¦😄"|}) @ [Insert("x")],
    ~goal={|"x¦😄"|},
  ),
  test(
    ~name="Insert char after emoji",
    ~acts=mk({|"😄¦"|}) @ [Insert("x")],
    ~goal={|"😄x¦"|},
  ),
  test(
    ~name="Insert emoji before emoji",
    ~acts=mk({|"¦😄"|}) @ [Insert("😊")],
    ~goal={|"😊¦😄"|},
  ),
  test(
    ~name="Insert emoji after emoji",
    ~acts=mk({|"😄¦"|}) @ [Insert("😊")],
    ~goal={|"😄😊¦"|},
  ),
  /* INSERTION: GROUT/SPACE TRANSMUTATION */
  /* Prefixes of trailing delimiters get a special concave
     mold option to avoid grout insertion jank during entry */
  test(
    ~name="Delimiter prefix molding 1",
    ~acts=mk({|let a = 1 ¦|}) @ [Insert("i")],
    ~goal={|let a = 1 i¦?|},
  ),
  /* Then, when you drop the n, the concave grout that appears in the
     above case should disappear, leaving a space */
  test(
    ~name="Delimiter prefix molding 2",
    ~acts=mk({|let a = 1 i¦|}) @ [Insert("n")],
    ~goal={|let a = 1 in¦?|},
  ),
  test(
    ~name="Delimiter prefix molding 3",
    ~acts=mk({|let a = 1 in¦|}) @ [Insert(" ")],
    ~goal={|let a = 1 in ¦?|},
  ),
  /* INSERTION: SUPPRESSED SPACE TRACKING */
  /* Space suppression tracking: space reappears when grout is consumed */
  test(
    ~name="Suppressed space reappears on grout fill",
    ~acts=mk({|1¦1|}) @ [Insert(" "), Insert("+")],
    ~goal={|1 +¦1|},
  ),
  /* INSERTION: TOKEN SPLITTING */
  test(
    ~name="Split empty list",
    ~acts=mk({|[¦]|}) @ [Insert(" ")],
    ~goal={|[?¦]|},
  ),
  test(
    ~name="Split case end",
    ~acts=mk({|case¦end|}) @ [Insert(" ")],
    ~goal={|case?¦end|},
  ),
  test(
    ~name="Split number literal",
    ~acts=mk({|1¦1|}) @ [Insert(" ")],
    ~goal={|1~¦1|},
  ),
  /* Spliting tokens when the latter must drop from backpack */
  test(
    ~name="Split 1st and 2nd delims of 3-delim form with space",
    ~acts=mk({|if¦then|}) @ [Insert(" ")],
    ~goal={|if?¦then?|},
  ),
  test(
    ~name="Split mono child and 2nd delim of 3-delim form",
    ~acts=mk({|if true¦then|}) @ [Insert(" ")],
    ~goal={|if true ¦then?|},
  ),
  test(
    ~name="Split 1st and 2nd delims of 3-delim form with instant expander",
    ~acts=mk({|if¦then|}) @ [Insert("(")],
    ~goal={|if(?¦then?|},
  ),
  /* Spliting tokens when both must expand */
  test(
    ~name="Split two leading delated expander delims with bin op",
    ~acts=mk({|if¦if|}) @ [Insert("+")],
    ~goal={|if?+¦if?|},
  ),
  test_case(
    "Putting down a missing bracket at the caret keeps selected code",
    `Quick,
    () =>
    List.iter(
      [
        ("1 + ¦)", "1 + ()"),
        ("f ¦)", "f ()"),
        ("(§1¦", "(1)"),
        ("§1¦)", "1()"),
        ("f(§1¦", "f(1)"),
        ("[§1¦", "[1]"),
        ("{§1¦", "{1}"),
      ],
      ~f=((input, expected)) => {
        let z = perform(mk_zipper(input), [Put_down]);
        check(string, input, expected, Printer.of_zipper(~holes="?", z));
        let wrapped = perform(z, [Select(All), Insert("{")]);
        check(string, "still selected", expected, copied_text(wrapped));
      },
    )
  ),
  test_case(
    "Putting down then before a digit leaves the caret after then",
    `Quick,
    () => {
      let z = perform(Zipper.init(), mk("if|¦1") @ [Put_down]);
      check(
        option(string),
        "delimiter",
        Some("then"),
        Zipper.neighbor_token(Left, z),
      );
      check(
        bool,
        "between tokens",
        true,
        Zipper.equal_caret(Outer, z.caret),
      );
      ignore(perform(z, [Destruct(Local(Left, ByChar))]));
    },
  ),
  test_case(
    "Putting down a keyword separates it across ancestors, holes, and closers",
    `Quick,
    () =>
    List.iter(
      [
        ("if true¦ else 1", "if true then else 1"),
        ("hint a¦ end", "hint a test end"),
        ("if¦ else 1", "if then else 1"),
        ("if (1)¦else 1", "if (1) then else 1"),
        (
          "if true then let x = (1)¦else 2",
          "if true then let x = (1) in else 2",
        ),
        ("let a = if (1)¦in a", "let a = if (1) then in a"),
        ("case x | 1 => if (1)¦end", "case x | 1 => if (1) then end"),
        ("if let x = 1 in¦", "if let x = 1 in then"),
        ("let x = if true then 1 else¦", "let x = if true then 1 else in"),
      ],
      ~f=((input, expected_raw)) => {
        let z = perform(mk_zipper(input), [Put_down]);
        let raw = Printer.of_zipper(~holes="", z);
        check(string, input ++ " raw", expected_raw, raw);
        let seg = Zipper.unselect_and_zip(z);
        let reread = Option.value_exn(Parser.to_segment(~root=Exp, raw));
        check(
          bool,
          input ++ " re-reads identically",
          true,
          EditingPrelude.equal_segment(
            EditingPrelude.holes_first(reread),
            EditingPrelude.holes_first(seg),
          ),
        );
      },
    )
  ),
  test_case(
    "Materialize.all separates child-ending keywords across trailing holes",
    `Quick,
    () =>
    List.iter(
      [
        ("if let x = 1 in¦", "if let x = 1 in then else"),
        ("let x = if true then 1 else¦", "let x = if true then 1 else in"),
        ("test let x = 1 in¦", "test let x = 1 in end"),
      ],
      ~f=((input, expected_raw)) => {
        let z = perform(mk_zipper(input), [ApplyCompletion(All)]);
        let raw = Printer.of_zipper(~holes="", z);
        check(string, input ++ " raw", expected_raw, raw);
        let seg = Zipper.unselect_and_zip(z);
        let reread = Option.value_exn(Parser.to_segment(~root=Exp, raw));
        check(
          bool,
          input ++ " re-reads identically",
          true,
          EditingPrelude.equal_segment(
            EditingPrelude.holes_first(reread),
            EditingPrelude.holes_first(seg),
          ),
        );
      },
    )
  ),
  /* The next three tests cover issue #1907. They are slightly awkwardly
     written; the details don't matter so much here. The important thing
     is in this situation we are likely wanting to wrap the existing form,
     so we want the rightwards leading token to match the existing
     delimiters, not the leftwards one. */
  test(
    ~name="Inserting if before existing if doesn't steal delimiters",
    ~acts=
      mk({|¦if 1 then 2 else 3|})
      @ [Insert("i"), Insert("f"), Insert(" "), Put_down, Put_down],
    ~goal={|if? then? else¦ if 1 then 2 else 3|},
  ),
  test(
    ~name="Inserting let before existing let doesn't steal delimiters",
    ~acts=
      mk({|¦let x = 2 in 3|})
      @ [
        Insert("l"),
        Insert("e"),
        Insert("t"),
        Insert(" "),
        Put_down,
        Put_down,
      ],
    ~goal={|let? =? in¦ let x = 2 in 3|},
  ),
  test(
    ~name="Inserting let before existing type doesn't steal delimiters",
    ~acts=
      mk({|¦type x = 2 in 3|})
      @ [
        Insert("l"),
        Insert("e"),
        Insert("t"),
        Insert(" "),
        Put_down,
        Put_down,
      ],
    ~goal={|let? =? in¦ type x = 2 in 3|},
  ),
  /* Below test is slightly precious. Can't directly write
     `if then¦else` as then will instantly expand, so need
     to do this indirectly. The space after the first hole
     isn't perfect but it'll do for now */
  test(
    ~name="Split 2nd delim of 3-delim form with space",
    ~acts=mk({|if the¦else|}) @ [Insert("n"), Insert(" ")],
    ~goal={|if? then?¦else?|},
  ),
  /* INSERTTION: AMPHIBIOUS PREFIX/INFIX OP */
  test(
    ~name="Amphibious Plus 0",
    ~acts=mk({|type T = A ¦|}),
    ~goal={|type T = A ¦|},
  ),
  test(
    ~name="Amphibious Plus - At End - 1",
    ~acts=mk({|type T = A ¦|}) @ [Insert("+")],
    ~goal={|type T = A +¦?|},
  ),
  test(
    ~name="Amphibious Plus - At End - 2",
    ~acts=mk({|type T = A + B + ¦|}) @ [Insert("C")],
    ~goal={|type T = A + B + C¦|},
  ),
  test(
    ~name="Amphibious Plus - At End - 3",
    ~acts=mk({|type T = + ¦|}),
    ~goal={|type T = + ¦?|},
  ),
  test(
    ~name="Amphibious Plus - At End - 4",
    ~acts=mk({|type T = + ¦|}) @ [Insert("A")],
    ~goal={|type T = + A¦|},
  ),
  test(
    ~name="Amphibious Plus - At End - 5",
    ~acts=mk({|type T = + A + B + C¦|}),
    ~goal={|type T = + A + B + C¦|},
  ),
  test(
    ~name="Amphibious Plus - Before - 1",
    ~acts=mk({|type T = ¦A|}) @ [Insert("+")],
    ~goal={|type T = +¦A|},
  ),
  test(
    ~name="Amphibious Plus - Before - 2",
    ~acts=mk({|type T = ¦+ B|}) @ [Insert("A")],
    ~goal={|type T = A¦+ B|},
  ),
  test(
    ~name="Amphibious Plus - Before - 3 (Prelude)",
    ~acts=mk({|type T = A ¦ B|}),
    ~goal={|type T = A  ¦~B|},
  ),
  test(
    ~name="Amphibious Plus - Before - 3",
    ~acts=mk({|type T = A ¦ B|}) @ [Insert("+")],
    ~goal={|type T = A  +¦B|},
  ),
  test(
    ~name="Inserting a leading plus before another leaves a missing variant",
    ~acts=mk({|type T = ¦ + A + B|}) @ [Insert("+")],
    ~goal={|type T = +¦? + A + B|},
  ),
  /* DROPPING */
  test(
    ~name="Insert between non-leading delims when leading in backpack",
    ~acts=
      mk({|if¦ 1 then 2 else 3|})
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))]
      @ mv_r(8)
      @ [Insert(" ")],
    ~goal={| 1 then  ¦2 else 3|},
  ),
  test(
    ~name="Insert let binding before prefix negation",
    ~acts=
      mk({|¦-1|})
      @ [
        Insert("l"),
        Insert("e"),
        Insert("t"),
        Insert(" "),
        Insert("x"),
        Insert(" "),
        Insert("="),
        Insert(" "),
        Move(Local(Right, ByChar)),
      ],
    ~goal={|let x = -¦1|},
  ),
  /* INSERTING WITHIN/ADJACENT TO POLYTILE DELIMITERS */
  /* Some of the below grout placements feel inconsistent...
   * it's okay if they change */
  test(
    ~name="Prepending to leading delimiter: if",
    ~acts=mk({|¦if 1 then 2 else 3|}) @ [Insert("x")],
    ~goal={|x¦~if 1 then 2 else 3|},
  ),
  test(
    ~name="Prepending to middle delimiter: if",
    ~acts=mk({|if 1 ¦then 2 else 3|}) @ [Insert("x")],
    ~goal={|if 1 ~x¦then~ 2 else 3|},
  ),
  test(
    ~name="Prepending to trailing delimiter: if",
    ~acts=mk({|if 1 then 2 ¦else 3|}) @ [Insert("x")],
    ~goal={|if 1 then 2 ~x¦else~ 3|},
  ),
  test(
    ~name="Within leading delimiter: if",
    ~acts=mk({|i¦f 1 then 2 else 3|}) @ [Insert("x")],
    ~goal={|ix¦f~ 1 then 2 else 3|},
  ),
  test(
    ~name="Within middle delimiter: if",
    ~acts=mk({|if 1 th¦en 2 else 3|}) @ [Insert("x")],
    ~goal={|if 1~ thx¦en~ 2 else 3|},
  ),
  test(
    ~name="Within trailing delimiter: if",
    ~acts=mk({|if 1 then 2 e¦lse 3|}) @ [Insert("x")],
    ~goal={|if 1 then 2~ ex¦lse~ 3|},
  ),
  test(
    ~name="Postpending to leading delimiter: if",
    ~acts=mk({|if¦ 1 then 2 else 3|}) @ [Insert("x")],
    ~goal={|ifx¦~ 1 then 2 else 3|},
  ),
  test(
    ~name="Postpending to middle delimiter: if",
    ~acts=mk({|if 1 then¦ 2 else 3|}) @ [Insert("x")],
    ~goal={|if 1 ~thenx¦~ 2 else 3|},
  ),
  test(
    ~name="Postpending to trailing delimiter: if",
    ~acts=mk({|if 1 then 2 else¦ 3|}) @ [Insert("x")],
    ~goal={|if 1 then 2 ~elsex¦~ 3|},
  ),
  test(
    ~name="Grout inserted on correct side of caret when adding if before",
    ~acts=mk({|¦[]|}) @ [Insert("i")],
    ~goal={|i¦~[]|},
  ),
  /* SPLITTING */
  test(
    ~name="Split ap (Make sure outside gets remolded)",
    ~acts=mk({|ap(¦)|}) @ [Insert(" ")],
    ~goal={|ap(?¦)|},
  ),
  /* MERGING */
  test(
    ~name="Retyping the first letter restores else",
    ~acts=
      mk({|if 1 then 2 e¦lse 3|})
      @ [Destruct(Local(Left, ByChar)), Insert("e")],
    ~goal={|if 1 then 2 e¦lse 3|},
  ),
  test(
    ~name="Nested parens edge case (See Insert.parens_edge_case)",
    ~acts=mk({|f(g¦)|}) @ [Insert("("), Insert(")")],
    ~goal={|f(g()¦)|},
  ),
  test(
    ~name="Issue #1914 regression test",
    ~acts=mk({|((1)¦|}) @ [Put_down],
    ~goal={|((1))¦|},
  ),
  test(
    ~name=
      "Poly (formerly Forall) regrouting edge case (debatable behavior) (#1913)",
    ~acts=mk({|?:pol¦(?)|}) @ [Insert("y")],
    ~goal={|?:poly¦(?)|},
  ),
  test(
    ~name=
      "Poly (formerly Forall) regrouting edge case (non-debatable) (#1913)",
    ~acts=mk({|?:pol¦(?)|}) @ [Insert("y"), Insert("-"), Insert(">")],
    ~goal={|?:poly?->¦(?)|},
  ),
  /* In below test, we first cause the two `=`s to merge, then split them.
     The first `=` should not get matched to the `let` because of the parens.
     If it does, then it will prevent the Put_down from dropping the parens.
     This was previously causes by the misssing ancestor shards being in the
     local backpack in front of the missing sibling shards, so if the `let`
     and `in` are down, but their `=` is up, the `=` would appear before
     the `(` in the local_missing_shards.  */
  test(
    ~name="Split paren rematch (Regression guard for #1948)",
    ~acts=
      mk({|let(a=1)¦= 1 in 1|})
      @ [
        Destruct(Local(Left, ByChar)),
        Destruct(Local(Left, ByChar)),
        Insert("1"),
        Put_down,
      ],
    ~goal={|let(a=1)¦= 1 in 1|},
  ),
  /* DELIMITER REASSOCIATION */
  /* Test that the rescan doesn't incorrectly convert standalone operators
   * that are shadowed by a closer incomplete tile's scope */
  test(
    ~name="Labeled tuple = inside parens not stolen by let",
    ~acts=mk({|let x : (l=String) = ("a") in x¦|}),
    ~goal={|let x : (l=String) = ("a") in x¦|},
  ),
  /* Test fun with parens and arrow */
  test(
    ~name="Fun with parenthesized pattern",
    ~acts=mk({|fun (a, b) -> x¦|}),
    ~goal={|fun (a, b) -> x¦|},
  ),
  /* Test that typing `fun` before a standalone `->` reassociates them.
   * Type `-> x`, move to start, type `fun a `. The rescan should convert
   * the standalone `->` to fun's trailing delimiter. */
  test(
    ~name="Rescan: fun typed before existing standalone ->",
    ~acts=mk({|-> x¦|}) @ mv_l(4) @ string_to_ltr_actions("fun a "),
    ~goal={|fun a ¦-> x|},
  ),
  /* REMOLDING REGRESSION: inserting ( to split a token into
   * function application should not leave concave grout.
   * Bug: `string_capitalize(1)` gets concave grout before `(`.
   * The paren insertion splits the token but remolding should
   * eliminate the need for grout between the function and its arg. */
  test(
    ~name="Insert ( to split fn application (no concave grout)",
    ~acts=mk({|string_capitalize¦1)|}) @ [Insert("(")],
    ~goal={|string_capitalize(¦1)|},
  ),
  /* Regression for #2373: the () glommed from ( and an orphan ) replaces
     the ) and its grout, rather than sitting beside stale convex grout
     (?¦()). Fixed by #2392 (put_down_core keeps the caret Outer). */
  test(
    ~name="Glom ( onto orphan ) leaves no stale grout (#2373)",
    ~acts=[Insert(")")] @ mv_l(1) @ [Insert("(")],
    ~goal={|(¦)|},
  ),
  test(
    ~name="Move out of ( glommed onto orphan ) (#2373)",
    ~acts=[Insert(")")] @ mv_l(1) @ [Insert("(")] @ mv_l(1),
    ~goal={|¦()|},
  ),
  test(
    ~name="Glom ( onto orphan ) operand in a binop (#2373)",
    ~acts=mk({|1 + )¦|}) @ mv_l(1) @ [Insert("(")] @ mv_r(1),
    ~goal={|1 + ()¦|},
  ),
  test_case(
    "Glom ) onto orphan (",
    `Quick,
    () => {
      let z = perform(mk_zipper("()¦"), [Destruct(Local(Left, ByChar))]);
      check(list(string), "orphan opener", [")"], missing_delimiters(z));
      let z = perform(z, [Insert(")")]);
      check(string, "text and caret", "()¦", printer(z));
      check(list(string), "joined", [], missing_delimiters(z));
    },
  ),
  /* Regression for #2074. */
  test(
    ~name="Tuple label keyword-expanding to `let` doesn't crash",
    ~acts=string_to_ltr_actions("(le=)") @ mv_l(3) @ [Insert("t")],
    ~goal={|(let¦?=?)|},
  ),
  /* A retyped opener takes back its closer past the incomplete forms around
     them. */
  test_reconnection(
    ~name="Retype a deleted ( under a let missing its in",
    ~acts=
      mk("let a = f(x) in¦ a")
      @ [Destruct(Local(Left, ByToken))]
      @ mv_l(3)
      @ [Destruct(Local(Left, ByChar)), Insert("(")],
    ~goal="let a = f(¦x) ~ a",
    ~missing=["in"],
  ),
  test_reconnection(
    ~name="Retype a deleted ( under a case missing its end",
    ~acts=
      mk("case 1 | _ => f(x) end¦")
      @ [Destruct(Local(Left, ByToken))]
      @ mv_l(3)
      @ [Destruct(Local(Left, ByChar)), Insert("(")],
    ~goal="case 1 | _ => f(¦x) ",
    ~missing=["end"],
  ),
  test_reconnection(
    ~name="Retype a deleted inner ( under an orphaned outer )",
    ~acts=
      mk("(¦1 + f(x))")
      @ [Destruct(Local(Left, ByChar))]
      @ mv_r(6)
      @ [Destruct(Local(Left, ByChar)), Insert("(")],
    ~goal="1 + f(¦x))",
    ~missing=["("],
  ),
  test_reconnection(
    ~name="Retype a deleted let under a case missing its end",
    ~acts=
      mk("case 1 | _ => let a = 1 in a end¦")
      @ [Destruct(Local(Left, ByToken))]
      @ mv_l(12)
      @ [
        Destruct(Local(Left, ByToken)),
        Insert("l"),
        Insert("e"),
        Insert("t"),
      ],
    ~goal="case 1 | _ => let¦ a = 1 in a ",
    ~missing=["end"],
  ),
  test_reconnection(
    ~name="Retype a deleted let whose in is gone",
    ~acts=
      mk("let a = f(x) in a¦")
      @ mv_l(2)
      @ [Destruct(Local(Left, ByToken))]
      @ mv_l(10)
      @ [
        Destruct(Local(Left, ByToken)),
        Insert("l"),
        Insert("e"),
        Insert("t"),
      ],
    ~goal="let¦ a = f(x) ~ a",
    ~missing=["in"],
  ),
  /* `=>` is also an operator by itself (`e => t` in derivations), so a rule
     takes it only at the top of the missing-shard stack. Typed left to right,
     it joins its `|` past a closed paren in the pattern, and stays apart past
     an unclosed one. */
  test_case(
    "Type a case rule's => past a paren in its pattern",
    `Quick,
    () => {
      let rule_shards = (typed: string): list(int) => {
        let z = string_to_ltr_actions(typed) |> perform(Zipper.init());
        Zipper.zip(z)
        |> List.filter_map(~f=Piece.is_tile)
        |> List.find(~f=Tile.is_case_rule)
        |> Option.value_map(~default=[], ~f=(t: Tile.t) => t.shards);
      };
      check(
        list(int),
        "closed paren",
        [0, 1],
        rule_shards("case 1 | (a) =>"),
      );
      check(
        list(int),
        "unclosed paren",
        [0],
        rule_shards("case 1 | (a =>"),
      );
    },
  ),
  test_reconnection(
    ~name="Retype a deleted test inside parens",
    ~acts=
      mk("let a = (1 + test¦ 2 end) in a")
      @ [
        Destruct(Local(Left, ByToken)),
        Insert("t"),
        Insert("e"),
        Insert("s"),
        Insert("t"),
      ],
    ~goal="let a = (1 + test¦ 2 end) in a",
    ~missing=[],
  ),
  /* Both closers wait here, the `)` before the `in`. If `let` did not take
     back its `in` past the `)`, then `(` would take the `)` without a rescan,
     and leave the `in` cut off. */
  test_reconnection(
    ~name="Retype a deleted let a = ( in one go",
    ~acts=
      mk("let a = (¦1, 2) in a")
      @ List.init(9, ~f=_ => Destruct(Local(Left, ByChar)))
      @ string_to_ltr_actions("let a = ("),
    ~goal="let a = (¦1, 2) in a",
    ~missing=[],
  ),
  /* The inner `test` must not fill the hint's own `test`, which would then
     be filled twice. */
  test_reconnection(
    ~name="Type a hint whose hint expression holds a test",
    ~acts=string_to_ltr_actions("hint (test 1 end) test 2 end"),
    ~goal="hint (test 1 end) test 2 end¦",
    ~missing=[],
  ),
  /* TODO(#2755): tell a hint's `test` from a test's own. */
  test(
    ~name="Test typed past an unclosed paren in a hint starts its own test",
    ~acts=string_to_ltr_actions("hint (1 test"),
    ~goal="hint (1 ~test¦?",
  ),
];

/* Removing a whole operand leaves its ID on a hole at exactly that
   position, with the caret on the same side as the deletion key. */
let replacement_in_place = ((before, operand, after, offset)) => {
  let check_key = (operand, d, chunk, pos) => {
    let (l, r) = Token.split_nth(operand, pos);
    let start = before ++ l ++ caret_char ++ r ++ after;
    let z = parse_with_caret(start);
    let result = perform(z, [Destruct(Local(d, chunk))]);
    let hole = Poly.(d == Right) ? "?¦" : "¦?";
    check(string, start, before ++ hole ++ after, printer(result));
    let ids = z => Segment.IDs.all(Zipper.zip(z));
    check(
      bool,
      "piece ids in order",
      true,
      List.equal(Id.equal, ids(z), ids(result)),
    );
  };
  check_key(operand, Right, ByToken, offset);
  check_key(operand, Left, ByToken, offset);
  check_key("1", Right, ByChar, 0);
  check_key("1", Left, ByChar, 1);
  true;
};

let replacement_law = {
  let draws = rs => {
    open QCheck.Gen;
    let gap = () => QCheck_Util.fuzz_whitespace([|int_bound(5, rs)|], " ");
    let (l, r) =
      oneof_list(
        [
          ("", ""),
          ("(", ")"),
          ("(1 +", ")"),
          ("#comment#", "+ 2"),
          ("let x = 5 in", "+ 2"),
          ("if true then", "else 3"),
          ("[1,", ", 3]"),
        ],
        rs,
      );
    let name =
      oneof_list(["total", "v" ++ Int.to_string(int_bound(9999, rs))], rs);
    let suffix = String.equal(r, ")") && bool(rs) ? r : gap() ++ r;
    (l ++ gap(), name, suffix, int_range(1, String.length(name) - 1, rs));
  };
  QuickAndSlow.law(
    ~quick=3,
    ~count=200,
    "A replacement hole occupies the deleted operand's place and inherits its ID",
    QCheck.make(
      ~print=((l, x, r, i)) => Printf.sprintf("%S %s %S at %d", l, x, r, i),
      draws,
    ),
    replacement_in_place,
  );
};

let destruct_tests = [
  /* DESTRUCTION: BASIC */
  test(
    ~name="Backspace just the closing hash",
    ~acts=mk({|#()#¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|#()¦?|},
  ),
  test(
    ~name="Delete string",
    ~acts=mk({|""¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦?|},
  ),
  test(
    ~name="Backspace just the opening hash",
    ~acts=mk({|#¦()#|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦()#|},
  ),
  test(
    ~name="Deleting string delimiter deletes string",
    ~acts=mk({|"¦"|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦?|},
  ),
  test(
    ~name="Delete char from token by backspacing",
    ~acts=mk({|f¦oo|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦oo|},
  ),
  test(
    ~name="Merge to empty list by backspacing",
    ~acts=mk({|[1¦]|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|[¦]|},
  ),
  test(
    ~name="Merge to empty tuple by deleting",
    ~acts=mk({|(¦1)|}) @ [Destruct(Local(Right, ByChar))],
    ~goal={|(¦)|},
  ),
  test(
    ~name="Merge number literals across bin op by backspacing",
    ~acts=mk({|1+¦1|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1¦1|},
  ),
  /* DESTRUCTION: MATCHING */
  test(
    ~name="Destruct leading delim in convex 2-form",
    ~acts=mk({|(¦1)|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦1)|},
  ),
  test(
    ~name="Destruct leading delim in prefix 3-form",
    ~acts=
      mk({|if¦ 1 then 2 else 3|})
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))],
    ~goal={|¦ 1 then 2 else 3|},
  ),
  /* DESTRUCTION: RE-LEXING OPERATOR TOKENS (#2988) */
  test(
    ~name="Backspace inside operator re-lexes the remainder",
    ~acts=mk({|1 =¦>> 2|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1 ¦>?> 2|},
  ),
  test(
    ~name="Delete inside operator re-lexes the remainder",
    ~acts=mk({|1 ¦=>> 2|}) @ [Destruct(Local(Right, ByChar))],
    ~goal={|1 ¦>?> 2|},
  ),
  test(
    ~name="Backspace inside longer operator re-lexes the remainder",
    ~acts=mk({|1 =¦>>> 2|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1 ¦>?>?> 2|},
  ),
  test(
    ~name="Delete mid-operator (inner caret) re-lexes the remainder",
    ~acts=mk({|1 =>¦>> 2|}) @ [Destruct(Local(Right, ByChar))],
    ~goal={|1 =>¦> 2|},
  ),
  test(
    ~name="Backspace mid-operator (inner caret) re-lexes the remainder",
    ~acts=mk({|1 =>¦>> 2|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1 =¦>> 2|},
  ),
  test(
    ~name="Backspace a float's leading digit, then retype it",
    ~acts=mk({|1¦.5|}) @ [Destruct(Local(Left, ByChar)), Insert("2")],
    ~goal={|2¦.5|},
  ),
  test(
    ~name="Delete a float's leading digit, then retype it",
    ~acts=mk({|¦1.5|}) @ [Destruct(Local(Right, ByChar)), Insert("2")],
    ~goal={|2¦.5|},
  ),
  /* DESTRUCTION: AMPHIBIOUS PREFIX/INFIX OP */
  test(
    ~name="Amphibious Plus Destruct 1",
    ~acts=mk({|type T = A +¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = A ¦|},
  ),
  test(
    ~name="Amphibious Plus Destruct 2",
    ~acts=mk({|type T = A + B +¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = A + B ¦|},
  ),
  test(
    ~name="Amphibious Plus Destruct 3",
    ~acts=mk({|type T = A + B + C¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = A + B + ¦?|},
  ),
  test(
    ~name="Amphibious Plus Destruct 4",
    ~acts=mk({|type T = + A¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = + ¦?|},
  ),
  test(
    ~name="Amphibious Plus Destruct 5",
    ~acts=mk({|type T = + A +¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = + A ¦|},
  ),
  test(
    ~name="Amphibious Plus Destruct 6",
    ~acts=mk({|type T = + A + B¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = + A + ¦?|},
  ),
  test(
    ~name="Amphibious Plus Destruct 7",
    ~acts=mk({|type T = + A + B +¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = + A + B ¦|},
  ),
  test(
    ~name="Amphibious Plus Destruct 8",
    ~acts=mk({|type T = +¦ A + B + C|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = ¦ A + B + C|},
  ),
  test(
    ~name="Deleting the first variant leaves a hole after the leading plus",
    ~acts=mk({|type T = + A¦ + B + C|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = + ¦? + B + C|},
  ),
  test(
    ~name="Amphibious Plus Destruct 9",
    ~acts=mk({|type T = + A + B +¦ C|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = + A + B ¦~ C|},
  ),
  test(
    ~name="Deleting a middle variant leaves a hole between the plus signs",
    ~acts=mk({|type T = + A + B¦ + C|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|type T = + A + ¦? + C|},
  ),
  /* Regressions */
  test(
    ~name="Regrouting edge case 1",
    ~acts=mk({|if 1then else¦|}) @ mv_l(9) @ [Insert(" ")],
    ~goal={|if 1 ¦then? else?|},
  ),
  test(
    ~name="Regrouting edge case 2",
    ~acts=mk({|if thena¦ else|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|if? then¦? else?|},
  ),
  /* If the below fails, it's likely zipper.caret isn't being
   * properly updated during insert/delete actions */
  test(
    ~name="Inner Caret position maintenance",
    ~acts=
      mk({|if 1 the¦n|})
      @ [
        Insert(" "),
        Destruct(Local(Left, ByChar)),
        Destruct(Local(Left, ByChar)),
      ],
    ~goal={|if 1 ~th¦n|},
  ),
  /* DELETING WITHIN/ADJACENT TO POLYTILE DELIMITERS */
  /* Some of the below grout placements feel inconsistent...
   * it's okay if they change */
  test(
    ~name="Within leading delimiter: if",
    ~acts=mk({|i¦f 1 then 2 else 3|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦f~ 1 then 2 else 3|},
  ),
  test(
    ~name="Within middle delimiter: if",
    ~acts=mk({|if 1 th¦en 2 else 3|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|if 1 ~t¦en~ 2 else 3|},
  ),
  test(
    ~name="Within trailing delimiter: if",
    ~acts=mk({|if 1 then 2 e¦lse 3|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|if 1 then 2~ ¦lse~ 3|},
  ),
  test(
    ~name="At end of leading delimiter: if",
    ~acts=mk({|if¦ 1 then 2 else 3|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|i¦~ 1 then 2 else 3|},
  ),
  test(
    ~name="At end of middle delimiter: if",
    ~acts=mk({|if 1 then¦ 2 else 3|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|if 1 the¦ 2 else 3|} /* No grout bc delim prefix special case */
  ),
  test(
    ~name="At end of trailing delimiter: if",
    ~acts=mk({|if 1 then 2 else¦ 3|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|if 1 then 2 els¦ 3|},
  ),
  test(
    ~name="Delete emoji inside string",
    ~acts=mk({|"😄¦😊"|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|"¦😊"|},
  ),
  test(
    ~name="Delete emoji at start of string",
    ~acts=mk({|"😄¦a"|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|"¦a"|},
  ),
  test(
    ~name="Delete emoji at end of string",
    ~acts=mk({|"a😄¦"|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|"a¦"|},
  ),
  /* INDENT-LEVEL BACKSPACE — capped at the line's AUTO-INDENT level
     (andrew 2026-07-22, ported from artifact-grout 1c2bc75efb): this
     body line's level is 0, so typed spaces are real material, one
     per press; the 2-space unit dedent applies only within the
     auto-indent width */
  test(
    ~name="Backspace beyond auto-indent deletes 1 space",
    ~acts=mk({|let x = 1 in
    ¦x|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|let x = 1 in
   ¦x|},
  ),
  test(
    ~name="Backspace beyond auto-indent deletes 1 of 4 spaces twice",
    ~acts=
      mk({|let x = 1 in
    ¦x|})
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))],
    ~goal={|let x = 1 in
  ¦x|},
  ),
  test(
    ~name="Indent-level backspace deletes 1 space when only 1 exists",
    ~acts=mk({|let x = 1 in
 ¦x|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|let x = 1 in
¦x|},
  ),
  test(
    ~name="Backspace beyond auto-indent deletes 1 of 3 spaces",
    ~acts=mk({|let x = 1 in
   ¦x|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|let x = 1 in
  ¦x|},
  ),
  test(
    ~name="Normal backspace when content before cursor",
    ~acts=mk({|let x = 1 in
  x¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|let x = 1 in
  ¦?|} /* Hole appears because body is now empty */
  ),
  /* Regression: indent-level backspace should NOT trigger inside parens on same line */
  test(
    ~name="No indent-level backspace inside parens (deletes 1 space not 2)",
    ~acts=mk({|(  ¦1)|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|( ¦1)|},
  ),
  /* Regression: backspace with selection should delete the selection */
  test(
    ~name="Backspace with selection deletes selection",
    ~acts=
      mk({|let x = 10 in ¦x|})
      @ [
        Select(Resize(Local(Right, ByChar))),
        Destruct(Local(Left, ByChar)),
      ],
    ~goal={|let x = 10 in ¦?|},
  ),
  /* TOKEN/HUNGRY DELETE */
  test(
    ~name="Token delete removes entire token",
    ~acts=mk({|let foo¦ = 1 in foo|}) @ [Destruct(Local(Left, ByToken))],
    ~goal={|let ¦? = 1 in foo|} /* Hole appears for binding site */
  ),
  test(
    ~name="Hungry delete removes spaces and linebreak",
    ~acts=mk({|let x = 1 in
  ¦x|}) @ [Destruct(Local(Left, ByToken))],
    ~goal={|let x = 1~ in¦x|} /* Grout appears for shape consistency */
  ),
  test(
    ~name="Hungry delete stops after one linebreak",
    ~acts=mk({|let x = 1 in

  ¦x|}) @ [Destruct(Local(Left, ByToken))],
    ~goal={|let x = 1 in
¦x|},
  ),
  test(
    ~name="Token delete on single space",
    ~acts=mk({|let ¦x = 1 in x|}) @ [Destruct(Local(Left, ByToken))],
    ~goal={|let¦x = 1 in x|},
  ),
];

let format_tests = [
  /* TRAILING WHITESPACE CLEANUP */
  /* Note: Format adjusts cursor position, so we test without relying on exact cursor pos */
  test(
    ~name="Format removes trailing space at end of line",
    ~acts=
      mk({|let x = 1¦
in x|})
      @ [Insert(" "), Move(Local(Right, ByChar)), Format(Indent)],
    ~goal={|let x = 1
¦in x|} /* Trailing space removed, cursor moves */
  ),
  test(
    ~name="Format fixes indentation",
    ~acts=mk({|let x = 1
¦in x|}) @ [Format(Indent)],
    ~goal={|let x = 1
¦in x|} /* `in` at column 0 is the body, no indentation needed */
  ),
];

let comma_indent_tests = [
  /* Test auto-indent behavior when pressing Enter in tuples.
   * Unlike case rules, tuple elements are CHILDREN of the parens,
   * so they should be at base+2 (not base). This is correct! */
  test(
    ~name="Tuple indent: Enter after element before comma",
    ~acts=mk({|(1¦, 2)|}) @ [Action.Insert("\n")],
    ~goal={|(1
  ¦, 2)|} /* 2-space indent is correct - tuple element level */
  ),
  test(
    ~name="Tuple indent: Enter after comma",
    ~acts=mk({|(1,¦ 2)|}) @ [Action.Insert("\n")],
    ~goal={|(1,
  ¦ 2)|} /* 2-space indent is correct */
  ),
];

let case_indent_tests = [
  /* Test auto-indent behavior when pressing Enter in complete case expressions.
   * The cursor should NOT be indented when adding new rules - rules are siblings,
   * not nested children. */
  test(
    ~name="Case indent: Enter after scrutinee in complete case",
    ~acts=mk({|case 1¦
| _ => 1
end|}) @ [Action.Insert("\n")],
    ~goal={|case 1
¦
| _ => 1
end|} /* Expecting no indent - cursor at column 0 */
  ),
  test(
    ~name="Case indent: Enter after rule in complete case",
    ~acts=mk({|case 1
| _ => 1¦
end|}) @ [Action.Insert("\n")],
    ~goal={|case 1
| _ => 1
¦
end|} /* Expecting no indent - cursor at column 0 */
  ),
];

/* Tests for nested case expressions - exploring indentation behavior.
 * These use test_from_parse to avoid double-indentation from mk(). */
let nested_case_tests = [
  /* Basic nested case - just format, no editing */
  test_from_parse(
    ~name="Nested case: format only",
    ~init={|case 1
| A =>
  case 2
  | X => 1
  end
end¦|},
    ~acts=[Action.Format(Indent)],
    ~goal={|case 1
| A =>
  case 2
  | X => 1
  end
end¦|},
  ),
  /* Parse and print round-trip (no edit) */
  test_from_parse(
    ~name="Nested case: parse and print (no edit)",
    ~init={|case 1
| A =>
  case 2
  | X => 1
  end
end¦|},
    ~acts=[],
    ~goal={|case 1
| A =>
  case 2
  | X => 1
  end
end¦|},
  ),
  /* Single line nested case */
  test_from_parse(
    ~name="Nested case: single line parse",
    ~init={|case 1 | A => case 2 | X => 1 end end¦|},
    ~acts=[],
    ~goal={|case 1 | A => case 2 | X => 1 end end¦|},
  ),
  /* Move in nested case (no insert) */
  test_from_parse(
    ~name="Nested case: move right (no insert)",
    ~init={|case 1
| A =>
  case 2
  | X => 1¦
  end
end|},
    ~acts=[Action.Move(Local(Right, ByChar))],
    ~goal={|case 1
| A =>
  case 2
  | X => 1
¦  end
end|} /* Cursor lands at start of line, before spaces */
  ),
  /* Nested case: Enter after inner rule */
  test_from_parse(
    ~name="Nested case: Enter after inner rule body",
    ~init={|case 1
| A =>
  case 2
  | X => 1¦
  end
end|},
    ~acts=[Action.Insert("\n")],
    ~goal={|case 1
| A =>
  case 2
  | X => 1
  ¦
  end
end|} /* New line should be at inner case level (2 spaces) */
  ),
];

/* Tests for inserting newlines in the middle of existing code.
 * These test "going back and editing" rather than left-to-right typing.
 *
 * Key insight: Existing spaces after cursor are PRESERVED.
 * If you have `in¦ x` and press Enter, the space stays: `in\n<indent>¦ x`
 */
let insert_in_middle_tests = [
  /* Scenario: Split a let body by inserting newline after `in`
   * The body after `in` is at base level (0 for top-level) */
  test(
    ~name="Split let body: Enter after in",
    ~acts=mk({|let x = 1 in¦ x + 2|}) @ [Action.Insert("\n")],
    ~goal={|let x = 1 in
¦ x + 2|} /* Body at base level (0), space preserved */
  ),
  /* Scenario: Insert newline between case rules */
  test(
    ~name="Insert between case rules",
    ~acts=mk({|case 1
| A => 1¦
| B => 2
end|}) @ [Action.Insert("\n")],
    ~goal={|case 1
| A => 1
¦
| B => 2
end|} /* Should be at case level, not indented */
  ),
  /* Scenario: Split function body - body is indented inside fun */
  test(
    ~name="Split fun body: Enter after arrow",
    ~acts=mk({|fun x ->¦ x + 1|}) @ [Action.Insert("\n")],
    ~goal={|fun x ->
  ¦ x + 1|} /* Body indented (2 spaces), space preserved */
  ),
  /* Scenario: Insert newline after = in let binding - RHS is indented */
  test(
    ~name="Split let definition: Enter after =",
    ~acts=mk({|let x =¦ 1 in x|}) @ [Action.Insert("\n")],
    ~goal={|let x =
  ¦ 1 in x|} /* Definition indented (2 spaces), space preserved */
  ),
  /* Scenario: Split if expression before else - else at same level as if */
  test(
    ~name="Split if expression: Enter before else",
    ~acts=mk({|if true then 1¦ else 2|}) @ [Action.Insert("\n")],
    ~goal={|if true then 1
¦ else 2|} /* else at base level (0), space preserved */
  ),
  /* Scenario: Insert in list between elements */
  test(
    ~name="Insert in list: Enter after comma",
    ~acts=mk({|[1,¦ 2, 3]|}) @ [Action.Insert("\n")],
    ~goal={|[1,
  ¦ 2, 3]|} /* Element indented inside list, space preserved */
  ),
  /* Scenario: Enter immediately after opening paren */
  test(
    ~name="Enter after opening paren",
    ~acts=mk({|(¦1, 2)|}) @ [Action.Insert("\n")],
    ~goal={|(
  ¦1, 2)|} /* Content indented inside parens */
  ),
  /* Scenario: Enter immediately after opening bracket */
  test(
    ~name="Enter after opening bracket",
    ~acts=mk({|[¦1, 2]|}) @ [Action.Insert("\n")],
    ~goal={|[
  ¦1, 2]|} /* Content indented inside list */
  ),
  /* Scenario: Enter in empty parens - creates a hole. The hole
     anchors indentation like a literal atom (enter after `(1` also
     gives column 0), so the closer lands unindented. */
  test(
    ~name="Enter in empty parens",
    ~acts=mk({|(¦)|}) @ [Action.Insert("\n")],
    ~goal={|(?
¦)|},
  ),
  /* Scenario: Two consecutive Enters after case rule */
  test(
    ~name="Two Enters after case rule",
    ~acts=
      mk({|case 1
| A => 1¦
end|})
      @ [Action.Insert("\n"), Action.Insert("\n")],
    ~goal={|case 1
| A => 1

¦
end|} /* Both new lines at case level */
  ),
  /* Document current behavior: operator continuation doesn't auto-indent (TODO) */
  test(
    ~name="Operator continuation: Enter after +",
    ~acts=mk({|1 +¦ 2|}) @ [Action.Insert("\n")],
    ~goal={|1 +
¦ 2|} /* Currently no indent - ideally would be indented as continuation */
  ),
];

let move_tests = [
  // ByToken Right Complete Syntax
  test(
    ~name="Caret movement by token 1",
    ~acts=mk({|¦let foo = 1 in foo|}) @ mv_r_token(1),
    ~goal={|let¦ foo = 1 in foo|},
  ),
  test(
    ~name="Caret movement by token 2",
    ~acts=mk({|let¦ foo = 1 in foo|}) @ mv_r_token(1),
    ~goal={|let ¦foo = 1 in foo|},
  ),
  test(
    ~name="Caret movement by token 3",
    ~acts=mk({|let ¦foo = 1 in foo|}) @ mv_r_token(1),
    ~goal={|let foo¦ = 1 in foo|},
  ),
  test(
    ~name="Caret movement by token 4",
    ~acts=mk({|let foo¦ = 1 in foo|}) @ mv_r_token(1),
    ~goal={|let foo ¦= 1 in foo|},
  ),
  test(
    ~name="Caret movement by token 5",
    ~acts=mk({|let foo ¦= 1 in foo|}) @ mv_r_token(1),
    ~goal={|let foo =¦ 1 in foo|},
  ),
  test(
    ~name="Caret movement by token 6",
    ~acts=mk({|let foo =¦ 1 in foo|}) @ mv_r_token(1),
    ~goal={|let foo = ¦1 in foo|},
  ),
  test(
    ~name="Caret movement by token 7",
    ~acts=mk({|let foo = ¦1 in foo|}) @ mv_r_token(1),
    ~goal={|let foo = 1¦ in foo|},
  ),
  test(
    ~name="Caret movement by token 8",
    ~acts=mk({|let foo = 1¦ in foo|}) @ mv_r_token(1),
    ~goal={|let foo = 1 ¦in foo|},
  ),
  test(
    ~name="Caret movement by token 9",
    ~acts=mk({|let foo = 1 ¦in foo|}) @ mv_r_token(1),
    ~goal={|let foo = 1 in¦ foo|},
  ),
  test(
    ~name="Caret movement by token 10",
    ~acts=mk({|let foo = 1 in¦ foo|}) @ mv_r_token(1),
    ~goal={|let foo = 1 in ¦foo|},
  ),
  test(
    ~name="Caret movement by token 11",
    ~acts=mk({|let foo = 1 in ¦foo|}) @ mv_r_token(1),
    ~goal={|let foo = 1 in foo¦|},
  ),
  // ByToken Left Complete Syntax
  test(
    ~name="Caret movement by token Left 1",
    ~acts=mk({|let foo = 1 in foo¦|}) @ mv_l_token(1),
    ~goal={|let foo = 1 in ¦foo|},
  ),
  test(
    ~name="Caret movement by token Left 2",
    ~acts=mk({|let foo = 1 in ¦foo|}) @ mv_l_token(1),
    ~goal={|let foo = 1 in¦ foo|},
  ),
  test(
    ~name="Caret movement by token Left 3",
    ~acts=mk({|let foo = 1 in¦ foo|}) @ mv_l_token(1),
    ~goal={|let foo = 1 ¦in foo|},
  ),
  test(
    ~name="Caret movement by token Left 4",
    ~acts=mk({|let foo = 1 ¦in foo|}) @ mv_l_token(1),
    ~goal={|let foo = 1¦ in foo|},
  ),
  test(
    ~name="Caret movement by token Left 5",
    ~acts=mk({|let foo = 1¦ in foo|}) @ mv_l_token(1),
    ~goal={|let foo = ¦1 in foo|},
  ),
  test(
    ~name="Caret movement by token Left 6",
    ~acts=mk({|let foo = ¦1 in foo|}) @ mv_l_token(1),
    ~goal={|let foo =¦ 1 in foo|},
  ),
  test(
    ~name="Caret movement by token Left 7",
    ~acts=mk({|let foo =¦ 1 in foo|}) @ mv_l_token(1),
    ~goal={|let foo ¦= 1 in foo|},
  ),
  test(
    ~name="Caret movement by token Left 8",
    ~acts=mk({|let foo ¦= 1 in foo|}) @ mv_l_token(1),
    ~goal={|let foo¦ = 1 in foo|},
  ),
  test(
    ~name="Caret movement by token Left 9",
    ~acts=mk({|let foo¦ = 1 in foo|}) @ mv_l_token(1),
    ~goal={|let ¦foo = 1 in foo|},
  ),
  test(
    ~name="Caret movement by token Left 10",
    ~acts=mk({|let ¦foo = 1 in foo|}) @ mv_l_token(1),
    ~goal={|let¦ foo = 1 in foo|},
  ),
  test(
    ~name="Caret movement by token Left 11",
    ~acts=mk({|let¦ foo = 1 in foo|}) @ mv_l_token(1),
    ~goal={|¦let foo = 1 in foo|},
  ),
  // ByToken Escapes inside if starts inside token
  test(
    ~name="ByToken escapes token left",
    ~acts=mk({|foo¦bar|}) @ mv_l_token(1),
    ~goal={|¦foobar|},
  ),
  test(
    ~name="ByToken escapes token right",
    ~acts=mk({|foo¦bar|}) @ mv_r_token(1),
    ~goal={|foobar¦|},
  ),
  // ByChar Complete Syntax
  test(
    ~name="Caret movement 3-delim R 1",
    ~acts=mk({|¦if 1 then 2 else 3|}) @ mv_r(1),
    ~goal={|i¦f 1 then 2 else 3|},
  ),
  test(
    ~name="Caret movement 3-delim R 2",
    ~acts=mk({|if 1 ¦then 2 else 3|}) @ mv_r(1),
    ~goal={|if 1 t¦hen 2 else 3|},
  ),
  test(
    ~name="Caret movement 3-delim R 3",
    ~acts=mk({|if 1 the¦n 2 else 3|}) @ mv_r(1),
    ~goal={|if 1 then¦ 2 else 3|},
  ),
  test(
    ~name="Caret movement 3-delim L 1",
    ~acts=mk({|if 1 then¦ 2 else 3|}) @ mv_l(1),
    ~goal={|if 1 the¦n 2 else 3|},
  ),
  test(
    ~name="Caret movement 3-delim L 2",
    ~acts=mk({|if 1 th¦en 2 else 3|}) @ mv_l(1),
    ~goal={|if 1 t¦hen 2 else 3|},
  ),
  test(
    ~name="Caret movement 3-delim L 3",
    ~acts=mk({|if 1 t¦hen 2 else 3|}) @ mv_l(1),
    ~goal={|if 1 ¦then 2 else 3|},
  ),
  test(
    ~name="Caret movement takes into account which shards are down - Right",
    ~acts=
      mk({|if¦ 1 then 2 else 3|})
      @ [
        Destruct(Local(Left, ByChar)),
        Destruct(Local(Left, ByChar)),
        ...mv_r(4),
      ],
    ~goal={| 1 t¦hen 2 else 3|},
  ),
  test(
    ~name="Caret movement takes into account which shards are down - Left",
    ~acts=
      mk({|if¦ 1 then 2 else 3|})
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))]
      @ mv_r(7)
      @ mv_l(1),
    ~goal={| 1 the¦n 2 else 3|},
  ),
];

let selection_tests = [
  /* mk_zipper round-trip tests. */
  test_case(
    "mk_zipper: single-line anchor left",
    `Quick,
    () => {
      let z = mk_zipper({|let x = §1 in¦ x|});
      let goal = {|let x = §1 in¦ x|};
      check(testable(Fmt.string, String.equal), goal, goal, printer(z));
    },
  ),
  test_case(
    "mk_zipper: single-line anchor right",
    `Quick,
    () => {
      let z = mk_zipper({|let x = ¦1 in§ x|});
      let goal = {|let x = ¦1 in§ x|};
      check(testable(Fmt.string, String.equal), goal, goal, printer(z));
    },
  ),
  test_case(
    "mk_zipper: multi-line let selection",
    `Quick,
    () => {
      let z = mk_zipper({|let x = 1 in
§let y = 2 in¦
x + y|});
      let goal = {|let x = 1 in
§let y = 2 in¦
x + y|};
      check(testable(Fmt.string, String.equal), goal, goal, printer(z));
    },
  ),
  test_case(
    "mk_zipper: multi-line if/then/else selection",
    `Quick,
    () => {
      let z = mk_zipper({|if a then
§fun b ->
if c then d ¦else e
else f|});
      let result = printer(z);
      /* Check selection was created (has both markers) */
      let has_anchor =
        List.exists(
          ~f=c => String.equal(c, selection_char),
          Token.to_list(result),
        );
      let has_caret =
        List.exists(
          ~f=c => String.equal(c, caret_char),
          Token.to_list(result),
        );
      if (!has_anchor || !has_caret) {
        Alcotest.fail("mk_zipper failed to create selection");
      };
    },
  ),
  test(
    ~name="Select term from a module item's definition selects the item",
    ~acts=
      mk({|let m = { let x = ¦1; let y = 2 } in m|})
      @ [Action.Select(Term(Current)), Action.Select(Term(Current))],
    ~goal={|let m = { §let x = 1¦; let y = 2 } in m|},
  ),
  test(
    ~name="Select term from a selected module item selects the module",
    ~acts=
      mk({|let m = { let x = ¦1; let y = 2 } in m|})
      @ [
        Action.Select(Term(Current)),
        Action.Select(Term(Current)),
        Action.Select(Term(Current)),
      ],
    ~goal={|let m = §{ let x = 1; let y = 2 }¦ in m|},
  ),
  test(
    ~name="Move to right from selection",
    ~acts=mk({|¦(1,2,3,4,5)|}) @ [Action.Select(Term(Current))] @ mv_r(1),
    ~goal={|(1,2,3,4,5)¦|},
  ),
  test(
    ~name="Select term with selection",
    ~acts=mk({|¦(1,2,3,4,5)|}) @ [Action.Select(Term(Current))],
    ~goal={|§(1,2,3,4,5)¦|},
  ),
  test(
    ~name="Select term from right",
    ~acts=mk({|(1,2,3,4,5)¦|}) @ [Select(Term(Current))],
    ~goal={|§(1,2,3,4,5)¦|},
  ),
  test(
    ~name="Select subterm with selection",
    ~acts=mk({|(1 + (2 ¦+ 3)|}) @ [Action.Select(Term(Current))],
    ~goal={|(1 + (§2 + 3¦)|},
  ),
  test(
    ~name="Select term with let binding does not select body",
    ~acts=mk({|¦let x = 1 in x|}) @ [Action.Select(Term(Current))],
    ~goal={|§let x = 1 in¦ x|},
  ),
  test(
    ~name="Select term when on comma in tuple selects whole tuple",
    ~acts=mk({|let x = 1 in (x, 1,¦ ?)|}) @ [Action.Select(Term(Current))],
    ~goal={|let x = 1 in §(x, 1, ?)¦|},
  ),
  test(
    ~name="Move to left from selection starting at left",
    ~acts=mk({|¦(1,2,3,4,5)|}) @ [Action.Select(Term(Current))] @ mv_l(1),
    ~goal={|¦(1,2,3,4,5)|},
  ),
  test(
    ~name="Move to left from selection starting at right",
    ~acts=mk({|(1,2,3,4,5)¦|}) @ [Action.Select(Term(Current))] @ mv_l(1),
    ~goal={|¦(1,2,3,4,5)|},
  ),
  test(
    ~name="Move to right from selection starting at right",
    ~acts=mk({|(1,2,3,4,5)¦|}) @ [Action.Select(Term(Current))] @ mv_r(1),
    ~goal={|(1,2,3,4,5)¦|},
  ),
  test(
    ~name="Move to right from selection starting at right",
    ~acts=mk({|¦(1,2,3,4,5)|}) @ [Action.Select(Term(Current))] @ mv_r(1),
    ~goal={|(1,2,3,4,5)¦|},
  ),
  test(
    ~name="ht by token from selection",
    ~acts=
      mk({|(1, ¦(2, 3), 4, 5)|})
      @ [Action.Select(Term(Current))]
      @ mv_r_token(1),
    ~goal={|(1, (2, 3),¦ 4, 5)|},
  ),
  test(
    ~name="Move left by token from selection",
    ~acts=
      mk({|(1, ¦(2, 3), 4, 5)|})
      @ [Action.Select(Term(Current))]
      @ mv_l_token(1),
    ~goal={|(1,¦ (2, 3), 4, 5)|},
  ),
  test(
    ~name="Move left by token when selecting everything",
    ~acts=mk({|(1, 2,¦ 3, 4)|}) @ [Action.Select(All)] @ mv_l_token(1),
    ~goal={|¦(1, 2, 3, 4)|},
  ),
  test(
    ~name="Move right by token when selecting everything",
    ~acts=mk({|(1, 2,¦ 3, 4)|}) @ [Action.Select(All)] @ mv_r_token(1),
    ~goal={|(1, 2, 3, 4)¦|},
  ),
  test(
    ~name="Move extreme left with multiline selection",
    ~acts=
      mk({|(12345,
23456789,
¦345678,
45678,
56789)|})
      @ [Action.Select(All)]
      @ [Action.Move(Line(Left))],
    ~goal={|(12345,
  23456789,
  345678,
  45678,
  ¦56789)|},
  ),
  /* A line of only spaces has no content for Home/End to skip to */
  test_from_parse(
    ~name="End on a whitespace-only line goes to its end",
    ~init="x +\n  ¦  \n  y",
    ~acts=[Action.Move(Line(Right))],
    ~goal="x +\n    ¦\n  y",
  ),
  test_from_parse(
    ~name="Home on a whitespace-only line goes to its start",
    ~init="x +\n  ¦  \n  y",
    ~acts=[Action.Move(Line(Left))],
    ~goal="x +\n¦    \n  y",
  ),
  test_case(
    "End on a whitespace-only line goes to its end (indentation UX)",
    `Quick,
    () =>
    check(
      testable(Fmt.string, String.equal),
      "End",
      "x +\n    ¦\n  y",
      perform(
        ~settings={
          ...default_settings,
          indentation_ux: true,
        },
        parse_with_caret("x +\n  ¦  \n  y"),
        [Action.Move(Line(Right))],
      )
      |> printer,
    )
  ),
  test_case(
    "Home on a whitespace-only line stays at its end (indentation UX)",
    `Quick,
    () =>
    check(
      testable(Fmt.string, String.equal),
      "Home",
      "x +\n    ¦\n  y",
      perform(
        ~settings={
          ...default_settings,
          indentation_ux: true,
        },
        parse_with_caret("x +\n  ¦  \n  y"),
        [Action.Move(Line(Left))],
      )
      |> printer,
    )
  ),
  test_from_parse(
    ~name="End from the start of a whitespace-only line goes to its end",
    ~init="x +\n¦    \n  y",
    ~acts=[Action.Move(Line(Right))],
    ~goal="x +\n    ¦\n  y",
  ),
  test_from_parse(
    ~name="End on a whitespace-only first line goes to its end",
    ~init="  ¦  \nx",
    ~acts=[Action.Move(Line(Right))],
    ~goal="    ¦\nx",
  ),
  test_from_parse(
    ~name="End on a line of spaces then a comment goes past the comment",
    ~init="x +\n  ¦  #( c )#\n  y",
    ~acts=[Action.Move(Line(Right))],
    ~goal="x +\n    #( c )#¦\n  y",
  ),
  test(
    ~name="Extend selection left by token",
    ~acts=
      mk({|let x = 1 in (x, 12345¦, ?)|})
      @ [Action.Select(Resize(Local(Left, ByToken)))],
    ~goal={|let x = 1 in (x, ¦12345§, ?)|},
  ),
  /* --- Double-click (Smart(2)) and triple-click (Smart(3)) tests --- */
  test_case("Double-click inside a token selects it from the edge", `Quick, () =>
    List.iter(
      [
        ("a¦bc", "§abc¦"),
        ("true &¦& false", "true §&&¦ false"),
        ("if true th¦en a else b", "if true §then¦ a else b"),
        ("type t = I¦nt in 1", "type t = §Int¦ in 1"),
        ("#(a¦bc)#1", "§#(abc)#¦1"),
      ],
      ~f=((input, expected)) =>
      List.iter(
        Direction.[Left, Right],
        ~f=side => {
          let z = perform(mk_zipper(input), [Select(Smart(2, side))]);
          check(string, input, expected, printer(z));
        },
      )
    )
  ),
  test(
    ~name="Double-click on multi-char infix: select &&",
    ~acts=mk({|true ¦&& false|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|true §&&¦ false|},
  ),
  test(
    ~name="Double-click on single-char infix: select +",
    ~acts=mk({|1 ¦+ 2|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|1 §+¦ 2|},
  ),
  test(
    ~name="Double-click on operand: select operand",
    ~acts=mk({|1 + ¦2|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|1 + §2¦|},
  ),
  /* Between two tokens, the one under the mouse */
  test(
    ~name="Double-click on + without spaces",
    ~acts=mk({|n¦+m|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|n§+¦m|},
  ),
  test(
    ~name="Double-click on the end of n before +",
    ~acts=mk({|n¦+m|}) @ [Action.Select(Smart(2, Left))],
    ~goal={|§n¦+m|},
  ),
  test(
    ~name="Double-click on the start of m after +",
    ~acts=mk({|n+¦m|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|n+§m¦|},
  ),
  test(
    ~name="Double-click on the end of + before m",
    ~acts=mk({|n+¦m|}) @ [Action.Select(Smart(2, Left))],
    ~goal={|n§+¦m|},
  ),
  test(
    ~name="Double-click on the comma",
    ~acts=mk({|(1¦, 2)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|(1§,¦ 2)|},
  ),
  test(
    ~name="Double-click on the parenthesis of a call",
    ~acts=mk({|f¦(1)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|f§(¦1)|},
  ),
  test(
    ~name="Double-click on the dot",
    ~acts=mk({|p¦.a|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|p§.¦a|},
  ),
  test(
    ~name="Double-click on the colon",
    ~acts=mk({|n¦:Int|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|n§:¦Int|},
  ),
  test(
    ~name="Triple-click on infix operator: select full expression",
    ~acts=
      mk({|true ¦&& false|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§true && false¦|},
  ),
  test(
    ~name="Triple-click on single-char infix: select full expression",
    ~acts=
      mk({|1 ¦+ 2|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§1 + 2¦|},
  ),
  test_from_parse(
    ~name="Triple-click ends at the sequence separator",
    ~init="test 2 + 2 == 4 end¦;\nlet x = 1 in\nx",
    ~acts=[Select(Smart(2, Right)), Select(Smart(3, Right))],
    ~goal="§test 2 + 2 == 4 end;¦\nlet x = 1 in\nx",
  ),
  test_from_parse(
    ~name="Triple-click includes the whole preceding statement",
    ~init="a; (b +\n c);¦ d",
    ~acts=[Select(Smart(2, Left)), Select(Smart(3, Left))],
    ~goal="a; §(b +\n c);¦ d",
  ),
  test_from_parse(
    ~name="Expanding a statement selects its sequence",
    ~init="a; b¦; c; d",
    ~acts=[
      Select(Smart(2, Right)),
      Select(Smart(3, Right)),
      Select(Term(Current)),
    ],
    ~goal="a; §b; c; d¦",
  ),
  /* --- Tile edge Smart(2): select indicated child, not delimiter --- */
  test(
    ~name="Double-click at left paren edge: select indicated child",
    ~acts=mk({|(¦0 + 1, 1)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|(§0¦ + 1, 1)|},
  ),
  test(
    ~name="Double-click at right paren edge: select indicated child",
    ~acts=mk({|(0 + 1, 1¦)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|(0 + 1, §1¦)|},
  ),
  test(
    ~name="Double-click at left bracket edge: select indicated child",
    ~acts=mk({|[¦1, 2, 3]|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|[§1¦, 2, 3]|},
  ),
  test(
    ~name="Double-click at right bracket edge: select indicated child",
    ~acts=mk({|[1, 2, 3¦]|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|[1, 2, §3¦]|},
  ),
  /* --- Nested/compound terms --- */
  test(
    ~name="Double-click outside nested parens: select outer close paren",
    ~acts=mk({|((c))¦|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|((c)§)¦|},
  ),
  test(
    ~name="Triple-click outside nested parens: select outer term",
    ~acts=
      mk({|((c))¦|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§((c))¦|},
  ),
  test(
    ~name="Triple-click outside function application: select whole app",
    ~acts=
      mk({|f(n + 1)¦|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§f(n + 1)¦|},
  ),
  /* --- Function application inside tuple --- */
  test(
    ~name="Triple-click on first tuple element fn app: select fn app",
    ~acts=
      mk({|(¦odd(n), 1)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|(§odd(n)¦, 1)|},
  ),
  test(
    ~name="Triple-click on second tuple element fn app: select fn app",
    ~acts=
      mk({|(1, ¦odd(n))|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|(1, §odd(n)¦)|},
  ),
  /* --- Smart(3) for non-term tokens (comma, operator inside parens) ---
   * These don't need statics because the indicated piece is not a term,
   * so Smart(3) uses current_term (term_data only) not parent_of. */
  test(
    ~name="Double-click on comma in parens: select comma",
    ~acts=mk({|(0 + 1¦, 1)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|(0 + 1§,¦ 1)|},
  ),
  test(
    ~name="Triple-click on comma in parens: select paren expression",
    ~acts=
      mk({|(0 + 1¦, 1)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§(0 + 1, 1)¦|},
  ),
  test(
    ~name="Triple-click on + inside parens: select plus expression",
    ~acts=
      mk({|(0 ¦+ 1, 1)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|(§0 + 1¦, 1)|},
  ),
  test(
    ~name="Double-click on comma in list: select comma",
    ~acts=mk({|[1¦, 2, 3]|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|[1§,¦ 2, 3]|},
  ),
  test(
    ~name="Triple-click on comma in list: select list expression",
    ~acts=
      mk({|[1¦, 2, 3]|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§[1, 2, 3]¦|},
  ),
  /* --- More Smart(2) tests: various syntactic forms --- */
  test(
    ~name="Double-click on identifier",
    ~acts=mk({|¦foo|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§foo¦|},
  ),
  test(
    ~name="Double-click on integer literal",
    ~acts=mk({|¦42|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§42¦|},
  ),
  test(
    ~name="Double-click on float literal",
    ~acts=mk({|¦3.14|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§3.14¦|},
  ),
  test(
    ~name="Double-click on boolean",
    ~acts=mk({|¦true|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§true¦|},
  ),
  test(
    ~name="Double-click on string literal",
    ~acts=mk({|¦"hello"|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§"hello"¦|},
  ),
  test(
    ~name="Double-click on negation operator",
    ~acts=mk({|¦- 5|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§-¦ 5|},
  ),
  test(
    ~name="Double-click on :: operator",
    ~acts=mk({|1 ¦:: []|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|1 §::¦ []|},
  ),
  test(
    ~name="Double-click on == operator",
    ~acts=mk({|x ¦== y|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|x §==¦ y|},
  ),
  test(
    ~name="Double-click on pipe operator",
    ~acts=mk({|x ¦|> f|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|x §|>¦ f|},
  ),
  /* --- Smart(2) edge cases with spacing --- */
  test(
    ~name="Double-click on infix without spaces: select operator",
    ~acts=mk({|1¦+2|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|1§+¦2|},
  ),
  test(
    ~name="Triple-click on infix without spaces: select expression",
    ~acts=
      mk({|1¦+2|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§1+2¦|},
  ),
  /* --- More Smart(3) tests: escalation from term to parent --- */
  test(
    ~name="Triple-click on operand in binary op: select expression",
    ~acts=
      mk({|1 + ¦2|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§1 + 2¦|},
  ),
  test(
    ~name="Triple-click on left operand: select expression",
    ~acts=
      mk({|¦1 + 2|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§1 + 2¦|},
  ),
  test(
    ~name="Triple-click on boolean in &&: select expression",
    ~acts=
      mk({|¦true && false|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§true && false¦|},
  ),
  test(
    ~name="Triple-click on identifier in binary op: select expression",
    ~acts=
      mk({|¦x + y|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§x + y¦|},
  ),
  /* --- Smart(3) for let expressions --- */
  test(
    ~name="Triple-click on let keyword: select let tile only",
    ~acts=
      mk({|¦let x = 1 in x|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§let x = 1 in¦ x|},
  ),
  test(
    ~name="Triple-click on let body: select whole let expression",
    ~acts=
      mk({|let x = 1 in ¦x|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§let x = 1 in x¦|},
  ),
  /* --- Smart(3) for nested structures --- */
  test(
    ~name="Triple-click inside parens: select paren contents term",
    ~acts=
      mk({|(¦1 + 2)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|(§1 + 2¦)|},
  ),
  test(
    ~name="Triple-click on inner term in nested parens: select inner paren",
    ~acts=
      mk({|((¦c))|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|(§(c)¦)|},
  ),
  /* --- Smart(2) and Smart(3) for function application --- */
  test(
    ~name="Double-click on function name in app: select function name",
    ~acts=mk({|¦f(x)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§f¦(x)|},
  ),
  test(
    ~name="Triple-click on function name in app: select whole app",
    ~acts=
      mk({|¦f(x)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§f(x)¦|},
  ),
  test(
    ~name="Double-click on argument inside app parens: select argument",
    ~acts=mk({|f(¦x)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|f(§x¦)|},
  ),
  test(
    ~name="Triple-click on argument inside app parens: select whole app",
    ~acts=
      mk({|f(¦x)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§f(x)¦|},
  ),
  /* --- Between a function and the parenthesis of its call --- */
  test(
    ~name="Double-click between fn and app parens: select open paren token",
    ~acts=mk({|f¦(x)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|f§(¦x)|},
  ),
  test(
    ~name="Triple-click between fn and app parens: select whole app",
    ~acts=
      mk({|f¦(x)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§f(x)¦|},
  ),
  test(
    ~name="Double-click between fn and app parens in tuple: select open paren",
    ~acts=mk({|(myfun¦(arg), 1)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|(myfun§(¦arg), 1)|},
  ),
  test(
    ~name="Triple-click between fn and app parens in tuple: select app",
    ~acts=
      mk({|(myfun¦(arg), 1)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|(§myfun(arg)¦, 1)|},
  ),
  /* --- Smart(3) on the label of a projection: the projection --- */
  test(
    ~name="Triple-click on the label of a projection",
    ~acts=
      mk({|p.a¦ + 1|})
      @ [Action.Select(Smart(2, Left)), Action.Select(Smart(3, Left))],
    ~goal={|§p.a¦ + 1|},
  ),
  test(
    ~name="Triple-click on the label of an inner projection",
    ~acts=
      mk({|p.¦b.d|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§p.b¦.d|},
  ),
  test(
    ~name="Triple-click on the label of a projection in a rule",
    ~acts=
      mk({|case x | 1 => p.¦a end|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|case x | 1 => §p.a¦ end|},
  ),
  /* --- Smart(2) for list and constructor --- */
  test(
    ~name="Double-click on element in list",
    ~acts=mk({|[1, ¦2, 3]|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|[1, §2¦, 3]|},
  ),
  test(
    ~name="Triple-click on element in list: select whole list",
    ~acts=
      mk({|[1, ¦2, 3]|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§[1, 2, 3]¦|},
  ),
  /* --- Smart(2) for constructor --- */
  test(
    ~name="Double-click on constructor name",
    ~acts=mk({|¦Some(1)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|§Some¦(1)|},
  ),
  test(
    ~name="Triple-click on constructor name: select whole constructor app",
    ~acts=
      mk({|¦Some(1)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§Some(1)¦|},
  ),
  /* --- Between a constructor and the parenthesis of its call --- */
  test(
    ~name="Double-click between constructor and app parens: select open paren",
    ~acts=mk({|Some¦(1)|}) @ [Action.Select(Smart(2, Right))],
    ~goal={|Some§(¦1)|},
  ),
  test(
    ~name="Triple-click between constructor and app parens: select whole app",
    ~acts=
      mk({|Some¦(1)|})
      @ [Action.Select(Smart(2, Right)), Action.Select(Smart(3, Right))],
    ~goal={|§Some(1)¦|},
  ),
  /* --- Select(Term(Current)) with existing selection --- */
  /* When selection matches a term, Cmd+D escalates to parent */
  test(
    ~name="Cmd+D from no selection: select indicated term",
    ~acts=mk({|1 + ¦2|}) @ [Select(Term(Current))],
    ~goal={|1 + §2¦|},
  ),
  test(
    ~name="Cmd+D from term selection: escalate to parent",
    ~acts=
      mk({|1 + ¦2|}) @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§1 + 2¦|},
  ),
  test(
    ~name="Cmd+D on operand in tuple: escalate to binop",
    ~acts=
      mk({|(¦1 + 2, 3)|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|(§1 + 2¦, 3)|},
  ),
  test(
    ~name="Cmd+D on operand in tuple: escalate to tuple/parens",
    ~acts=
      mk({|(¦1 + 2, 3)|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§(1 + 2, 3)¦|},
  ),
  /* The `typfun` and the `poly` that statics puts around these are no terms to
     select (2955/F26). */
  test(
    ~name=
      "Cmd+D on a function whose type variable is implicit: escalate to let",
    ~acts=
      mk({|let f = ¦fun (x : a) -> x in f|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§let f = fun (x : a) -> x in¦ f|},
  ),
  test(
    ~name="Cmd+D on a function without type variables: escalate to let",
    ~acts=
      mk({|let f = ¦fun (x : Int) -> x in f|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§let f = fun (x : Int) -> x in¦ f|},
  ),
  test(
    ~name=
      "Cmd+D on an annotation with an implicit type variable: escalate to the pattern",
    ~acts=
      mk({|let x : ¦a = ? in x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|let §x : a¦ = ? in x|},
  ),
  test(
    ~name="Cmd+D from Smart(2) token: round up to containing term",
    ~acts=
      mk({|1 ¦+ 2|}) @ [Select(Smart(2, Right)), Select(Term(Current))],
    ~goal={|§1 + 2¦|},
  ),
  test(
    ~name="Cmd+D on function name: select fn, then escalate to app",
    ~acts=mk({|¦f(x)|}) @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§f(x)¦|},
  ),
  test(
    ~name="Cmd+D on arg inside app: select arg, then app",
    ~acts=mk({|f(¦x)|}) @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§f(x)¦|},
  ),
  test(
    ~name="Cmd+D on inner parens: escalate from inner to outer",
    ~acts=
      mk({|((¦c))|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§((c))¦|},
  ),
  test(
    ~name="Cmd+D keeps the projection when expanding to its module binding",
    ~acts=
      mk({|module M = { let x = 1 } in M.x¦|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§module M = { let x = 1 } in M.x¦|},
  ),
  test(
    ~name="Cmd+D expands from a module body through the surrounding let",
    ~acts=
      mk({|let y = 1 in module M = { let x = y } in M.x¦|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§let y = 1 in module M = { let x = y } in M.x¦|},
  ),
  test(
    ~name="Triple-click on a module body selects the whole binding",
    ~acts=
      mk({|module M = {} in ¦0|})
      @ [Select(Smart(2, Right)), Select(Smart(3, Right))],
    ~goal={|§module M = {} in 0¦|},
  ),
  test(
    ~name="Selecting the module keyword leaves the body out",
    ~acts=mk({|¦module M = {} in 0|}) @ [Select(Term(Current))],
    ~goal={|§module M = {} in¦ 0|},
  ),
  test(
    ~name="Cmd+D on let body: select body",
    ~acts=mk({|let x = 1 in ¦x|}) @ [Select(Term(Current))],
    ~goal={|let x = 1 in §x¦|},
  ),
  test(
    ~name="Cmd+D on let body: body then full let",
    ~acts=
      mk({|let x = 1 in ¦x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§let x = 1 in x¦|},
  ),
  test(
    ~name="Cmd+D on nested let body: select body",
    ~acts=mk({|let x = 1 in let y = 2 in ¦y|}) @ [Select(Term(Current))],
    ~goal={|let x = 1 in let y = 2 in §y¦|},
  ),
  test(
    ~name="Cmd+D on nested let body: body then inner let",
    ~acts=
      mk({|let x = 1 in let y = 2 in ¦y|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|let x = 1 in §let y = 2 in y¦|},
  ),
  test(
    ~name="Cmd+D on nested let body: body through outer let",
    ~acts=
      mk({|let x = 1 in let y = 2 in ¦y|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§let x = 1 in let y = 2 in y¦|},
  ),
  test(
    ~name="Cmd+D on def header then full let: no cycling",
    ~acts=
      mk({|¦let x = 1 in x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§let x = 1 in x¦|},
  ),
  /* Every definition form (DefForm) escalates from its body to the whole
     definition, and selects only its header from the keyword, like `let`. */
  test(
    ~name="Cmd+D on module body: body then full module",
    ~acts=
      mk({|module M = {let a = 1} in ¦x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§module M = {let a = 1} in x¦|},
  ),
  test(
    ~name="Cmd+D on theorem body: body then full theorem",
    ~acts=
      mk({|theorem t = true in ¦x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§theorem t = true in x¦|},
  ),
  test(
    ~name="Cmd+D on use body: body then full use",
    ~acts=
      mk({|use Float in ¦x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§use Float in x¦|},
  ),
  test(
    ~name="Cmd+D on type alias body: body then full alias",
    ~acts=
      mk({|type T = Int in ¦x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§type T = Int in x¦|},
  ),
  test(
    ~name="Cmd+D on theorem keyword: select header only",
    ~acts=mk({|¦theorem t = true in x|}) @ [Select(Term(Current))],
    ~goal={|§theorem t = true in¦ x|},
  ),
  test(
    ~name="Cmd+D on use keyword: select header only",
    ~acts=mk({|¦use Float in x|}) @ [Select(Term(Current))],
    ~goal={|§use Float in¦ x|},
  ),
  test(
    ~name="Cmd+D on hide keyword: select header only",
    ~acts=mk({|¦hide 1 in x|}) @ [Select(Term(Current))],
    ~goal={|§hide 1 in¦ x|},
  ),
  test(
    ~name="Cmd+D on eval keyword: select header only",
    ~acts=mk({|¦eval 1 in x|}) @ [Select(Term(Current))],
    ~goal={|§eval 1 in¦ x|},
  ),
  test(
    ~name="Cmd+D on pause keyword: select header only",
    ~acts=mk({|¦pause 1 in x|}) @ [Select(Term(Current))],
    ~goal={|§pause 1 in¦ x|},
  ),
  test(
    ~name="Cmd+D on debug keyword: select header only",
    ~acts=mk({|¦debug 1 in x|}) @ [Select(Term(Current))],
    ~goal={|§debug 1 in¦ x|},
  ),
  test(
    ~name="Cmd+D on module keyword: select header only",
    ~acts=mk({|¦module M = {let a = 1} in x|}) @ [Select(Term(Current))],
    ~goal={|§module M = {let a = 1} in¦ x|},
  ),
  test(
    ~name="Cmd+D inside tuple element: select element, then parens",
    ~acts=
      mk({|(1, ¦2, 3)|}) @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§(1, 2, 3)¦|},
  ),
  test(
    ~name="Cmd+D in case rule body: select body",
    ~acts=mk({|case x | A => ¦1 | B => 2 end|}) @ [Select(Term(Current))],
    ~goal={|case x | A => §1¦ | B => 2 end|},
  ),
  test(
    ~name="Cmd+D in case rule body: body then rule",
    ~acts=
      mk({|case x | A => ¦1 | B => 2 end|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|case x §| A => 1¦ | B => 2 end|},
  ),
  test(
    ~name="Cmd+D in case rule body: body then rule then case",
    ~acts=
      mk({|case x | A => ¦1 | B => 2 end|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§case x | A => 1 | B => 2 end¦|},
  ),
  test(
    ~name="Cmd+D nested case: body then inner rule",
    ~acts=
      mk({|case x | A => case y | C => ¦1 | D => 2 end | B => 3 end|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|case x | A => case y §| C => 1¦ | D => 2 end | B => 3 end|},
  ),
  test(
    ~name="Cmd+D nested case: inner rule then inner case",
    ~acts=
      mk({|case x | A => case y | C => ¦1 | D => 2 end | B => 3 end|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|case x | A => §case y | C => 1 | D => 2 end¦ | B => 3 end|},
  ),
  test(
    ~name="Cmd+D nested case: inner case then outer rule",
    ~acts=
      mk({|case x | A => case y | C => ¦1 | D => 2 end | B => 3 end|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|case x §| A => case y | C => 1 | D => 2 end¦ | B => 3 end|},
  ),
  test(
    ~name="Cmd+D nested case in last rule: step 1 cursor to inner case",
    ~acts=
      mk(
        {|case x | A => 1 | B => 2 | C => ¦case y | D => 3 | E => 4 end end|},
      )
      @ [Select(Term(Current))],
    ~goal=
      {|case x | A => 1 | B => 2 | C => §case y | D => 3 | E => 4 end¦ end|},
  ),
  test(
    ~name="Cmd+D nested case in last rule: step 2 inner case to outer rule",
    ~acts=
      mk(
        {|case x | A => 1 | B => 2 | C => ¦case y | D => 3 | E => 4 end end|},
      )
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal=
      {|case x | A => 1 | B => 2 §| C => case y | D => 3 | E => 4 end¦ end|},
  ),
  test(
    ~name="Cmd+D nested let compound body: step 1 cursor to x",
    ~acts=
      mk({|let x = 1 in let y = 2 in ¦x + y|}) @ [Select(Term(Current))],
    ~goal={|let x = 1 in let y = 2 in §x¦ + y|},
  ),
  test(
    ~name="Cmd+D nested let compound body: step 2 x to x+y",
    ~acts=
      mk({|let x = 1 in let y = 2 in ¦x + y|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|let x = 1 in let y = 2 in §x + y¦|},
  ),
  test(
    ~name="Cmd+D nested let compound body: step 3 x+y to inner let",
    ~acts=
      mk({|let x = 1 in let y = 2 in ¦x + y|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|let x = 1 in §let y = 2 in x + y¦|},
  ),
  test(
    ~name="Cmd+D nested let compound body: step 4 inner let to outer let",
    ~acts=
      mk({|let x = 1 in let y = 2 in ¦x + y|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§let x = 1 in let y = 2 in x + y¦|},
  ),
  test(
    ~name="Cmd+D nested case in last rule: step 3 outer rule to outer case",
    ~acts=
      mk(
        {|case x | A => 1 | B => 2 | C => ¦case y | D => 3 | E => 4 end end|},
      )
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal=
      {|§case x | A => 1 | B => 2 | C => case y | D => 3 | E => 4 end end¦|},
  ),
  /* --- Single let with compound body --- */
  test(
    ~name="Cmd+D single let compound body: x to x+y",
    ~acts=
      mk({|let x = 1 in ¦x + y|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|let x = 1 in §x + y¦|},
  ),
  test(
    ~name="Cmd+D single let compound body: x+y to let",
    ~acts=
      mk({|let x = 1 in ¦x + y|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§let x = 1 in x + y¦|},
  ),
  /* --- Fun with compound body --- */
  test(
    ~name="Cmd+D fun compound body: x to x+y",
    ~acts=
      mk({|fun a -> ¦x + y|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|fun a -> §x + y¦|},
  ),
  test(
    ~name="Cmd+D fun compound body: x+y to fun",
    ~acts=
      mk({|fun a -> ¦x + y|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§fun a -> x + y¦|},
  ),
  /* --- If/then/else --- */
  test(
    ~name="Cmd+D in if condition: select cond then if",
    ~acts=
      mk({|if ¦x then y else z|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§if x then y else z¦|},
  ),
  test(
    ~name="Cmd+D in then branch: select body then if",
    ~acts=
      mk({|if x then ¦y else z|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§if x then y else z¦|},
  ),
  test(
    ~name="Cmd+D in else branch: select body then if",
    ~acts=
      mk({|if x then y else ¦z|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§if x then y else z¦|},
  ),
  /* --- Let inside case rule --- */
  test(
    ~name="Cmd+D let in case rule: body to let",
    ~acts=
      mk({|case x | A => let y = 1 in ¦y | B => 2 end|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|case x | A => §let y = 1 in y¦ | B => 2 end|},
  ),
  test(
    ~name="Cmd+D let in case rule: let to rule",
    ~acts=
      mk({|case x | A => let y = 1 in ¦y | B => 2 end|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|case x §| A => let y = 1 in y¦ | B => 2 end|},
  ),
  test(
    ~name="Cmd+D let in case rule: rule to case",
    ~acts=
      mk({|case x | A => let y = 1 in ¦y | B => 2 end|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§case x | A => let y = 1 in y | B => 2 end¦|},
  ),
  /* --- Case with single rule --- */
  test(
    ~name="Cmd+D in single-rule case: body to rule",
    ~acts=
      mk({|case x | A => ¦y end|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|case x §| A => y¦ end|},
  ),
  test(
    ~name="Cmd+D in single-rule case: rule to case",
    ~acts=
      mk({|case x | A => ¦y end|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§case x | A => y end¦|},
  ),
  /* --- Compound def expression --- */
  test(
    ~name="Cmd+D compound def: f to f(y)",
    ~acts=
      mk({|let x = ¦f(y) in x|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|let x = §f(y)¦ in x|},
  ),
  test(
    ~name="Cmd+D compound def: f(y) to let header",
    ~acts=
      mk({|let x = ¦f(y) in x|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§let x = f(y) in¦ x|},
  ),
  test(
    ~name="Cmd+D compound def: let header to full let",
    ~acts=
      mk({|let x = ¦f(y) in x|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§let x = f(y) in x¦|},
  ),
  /* --- Pipeline / chained binops --- */
  test(
    ~name="Cmd+D in chained binop: x to x+y (left assoc)",
    ~acts=
      mk({|¦x + y + z|}) @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|§x + y¦ + z|},
  ),
  test(
    ~name="Cmd+D in chained binop: x+y to x+y+z",
    ~acts=
      mk({|¦x + y + z|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|§x + y + z¦|},
  ),
  /* --- Sum types with leading prefix + --- */
  test(
    ~name=
      "Cmd+D on infix + in sum type with leading +: select includes leading +",
    ~acts=mk({|1:(+A ¦+ B)|}) @ [Select(Term(Current))],
    ~goal={|1:(§+A + B¦)|},
  ),
  test(
    ~name="Cmd+D on leading + in sum type: select includes leading +",
    ~acts=mk({|1:(¦+ A + B)|}) @ [Select(Term(Current))],
    ~goal={|1:(§+ A + B¦)|},
  ),
];

/* Check that no incomplete tiles exist anywhere in a segment (recursive). */
let rec seg_has_incomplete = (seg: Segment.t): bool =>
  List.exists(
    ~f=
      fun
      | Piece.Tile(t) =>
        !Tile.is_complete(t)
        || List.exists(~f=seg_has_incomplete, t.children)
      | _ => false,
    seg,
  );

let zip_has_incomplete = (z: Zipper.t): bool =>
  seg_has_incomplete(Zipper.zip(z));

/* Test helper that checks printer output AND absence of incomplete tiles. */
let test_complete = (~name, ~acts, ~goal): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = acts |> perform(Zipper.init());
      let printed = printer(z);
      check(
        testable(Fmt.string, String.equal),
        "printer output",
        goal,
        printed,
      );
      if (zip_has_incomplete(z)) {
        Alcotest.fail("Incomplete tiles remain after rescan");
      };
    },
  );

let rescan_tests = [
  /* PHASE 1: Basic sibling-level rescan.
   * These test out-of-order typing where the rescan retroactively
   * matches standalone monotiles with incomplete tiles' missing shards.
   * Each test fails on dev (incomplete tiles remain) but passes with rescan. */
  /* fun/-> : type `a -> x`, go to start, type `fun ` */
  test_complete(
    ~name="Rescan: fun before standalone ->",
    ~acts=mk({|¦a -> x|}) @ string_to_ltr_actions("fun "),
    ~goal={|fun ¦a -> x|},
  ),
  /* let/=/in : type `= 1 in x`, go to start, type `let y ` */
  test_complete(
    ~name="Rescan: let before standalone = and in",
    ~acts=mk({|¦= 1 in x|}) @ string_to_ltr_actions("let y "),
    ~goal={|let y ¦= 1 in x|},
  ),
  /* if/then/else : type `a then b else c`, go to start, type `if ` */
  test_complete(
    ~name="Rescan: if before standalone then and else",
    ~acts=mk({|¦a then b else c|}) @ string_to_ltr_actions("if "),
    ~goal={|if ¦a then b else c|},
  ),
  /* Baseline: left-to-right typing should also have no incomplete tiles */
  test_complete(
    ~name="Baseline: fun a -> x (left-to-right)",
    ~acts=mk({|fun a -> x¦|}),
    ~goal={|fun a -> x¦|},
  ),
  test_complete(
    ~name="Baseline: let y = 1 in x (left-to-right)",
    ~acts=mk({|let y = 1 in x¦|}),
    ~goal={|let y = 1 in x¦|},
  ),
  /* Out-of-order delimiter tests: these type delimiters in non-label order.
   * Rescan should NOT match a delimiter whose shard index is lower than
   * an already-matched shard to its left (monotonicity constraint). */
  /* if/then/else : type `if 1 else 2 then` (then after else) */
  test(
    ~name="Rescan: if with then typed after else",
    ~acts=string_to_ltr_actions("if 1 else 2 then"),
    ~goal={|if 1 else 2 then¦?|},
  ),
  /* let/=/in : type `let x in 1 = 2` (= after in) */
  test(
    ~name="Rescan: let with = typed after in",
    ~acts=string_to_ltr_actions("let x in 1 = 2"),
    ~goal={|let x in 1 = 2¦|},
  ),
  /* type/=/in : type `type x in y = z` (= after in) */
  test(
    ~name="Rescan: type with = typed after in",
    ~acts=string_to_ltr_actions("type x in y = z"),
    ~goal={|type x in y = z¦|},
  ),
  /* PHASE 2: Effective-label matching (cross-form re-association).
   * These test that orphaned shards from one form can be matched by
   * a different form with compatible delimiters.
   * These should FAIL until effective-label matching is implemented. */
  /* Delete fun from `fun a -> x`, retype as fix.
   * The orphaned ->[1] (label ["fun","->"]) should match fix's ->. */
  test_complete(
    ~name="Effective label: fix reuses orphaned fun arrow",
    ~acts=
      mk({|¦fun a -> x|})
      @ [
        Destruct(Local(Right, ByChar)),
        Destruct(Local(Right, ByChar)),
        Destruct(Local(Right, ByChar)),
      ]
      @ string_to_ltr_actions("fix"),
    ~goal={|fix¦ a -> x|},
  ),
  /* Delete let from `let y = 1 in x`, retype as type.
   * The orphaned =[1] and in[2] should match type's = and in. */
  test_complete(
    ~name="Effective label: type reuses orphaned let = and in",
    ~acts=
      mk({|¦let y = 1 in x|})
      @ [
        Destruct(Local(Right, ByChar)),
        Destruct(Local(Right, ByChar)),
        Destruct(Local(Right, ByChar)),
      ]
      @ string_to_ltr_actions("type"),
    ~goal={|type¦ y = 1 in x|},
  ),
  /* Recovery workflow: fun (a, b -> ), insert ) after b, delete old ).
   * After inserting ), the new ) matches ( (backpack). Move to old ),
   * delete it. The rescan should then match fun with ->. */
  test_complete(
    ~name="Recovery: fun (a, b -> a) via insert-then-delete",
    ~acts=
      mk({|fun (a, b -> a)¦|})
      @ mv_l(6)  /* fun (a, b¦ -> ) */
      @ string_to_ltr_actions(")")  /* fun (a, b)¦ -> ) */
      @ mv_r(6)  /* fun (a, b) -> )¦ */
      @ [Destruct(Local(Left, ByChar))], /* delete old ) */
    ~goal={|fun (a, b) -> a¦|},
  ),
  /* #2446: completing `use _ in` remolds the following `-` from infix
   * back to prefix; the convex grout inserted for the infix reading must
   * not survive (it left a malformed grout-prefix junction whose tiles
   * MakeTerm dropped from the terms map, crashing the view). */
  test_complete(
    ~name="Regrout: use-in typed before -5 leaves no stale grout",
    ~acts=mk({|¦-5|}) @ string_to_ltr_actions("use Float in "),
    ~goal={|use Float in ¦-5|},
  ),
  test_complete(
    ~name="Regrout: use-in typed before prefix-only op",
    ~acts=mk({|¦!true|}) @ string_to_ltr_actions("use Float in "),
    ~goal={|use Float in ¦!true|},
  ),
  test_complete(
    ~name="Regrout: let-in typed before -5",
    ~acts=mk({|¦-5|}) @ string_to_ltr_actions("let x = 1 in "),
    ~goal={|let x = 1 in ¦-5|},
  ),
];

/* ===== PASTE CORRECTNESS TESTS =====
   These test paste behavior in various contexts. Tests marked [VALIDATED]
   produce WRONG results when the fast paste optimization is forced (guards
   bypassed). Tests marked [BASELINE] are correctness checks that happen to
   pass under both paths; their guards are either redundant with other guards
   or their edge case doesn't manifest in text output differences. */
let paste_tests = [
  /* TOKEN MERGING: LEFT BOUNDARY [VALIDATED]
     Clipboard first char merges with left neighbor token.
     Fast paste would parse clipboard in isolation, producing separate
     tokens with concave grout between them instead of merging. */
  test(
    ~name="Paste merging with left neighbor token",
    ~acts=mk("foo¦") @ [Paste("bar")],
    ~goal={|foobar¦|},
  ),
  test(
    ~name="Paste single char merging left into number",
    ~acts=mk("12¦") @ [Paste("3")],
    ~goal={|123¦|},
  ),
  /* TOKEN MERGING: RIGHT BOUNDARY [VALIDATED]
     Clipboard last char merges with right neighbor token.
     Fast paste keeps them separate with grout. Slow path merges. */
  test(
    ~name="Paste merging with right neighbor token",
    ~acts=mk("¦bar") @ [Paste("foo")],
    ~goal={|foo¦bar|},
  ),
  test(
    ~name="Paste number merging with right neighbor",
    ~acts=mk("¦23") @ [Paste("1")],
    ~goal={|1¦23|},
  ),
  /* INNER CARET (inside a token) [VALIDATED]
     Caret is between characters of a token. Fast paste can't split
     a token and produces a completely wrong structure. */
  test(
    ~name="Paste at inner caret position",
    ~acts=mk("fo¦o") @ [Paste("x")],
    ~goal={|fox¦o|},
  ),
  test(
    ~name="Paste multiple chars at inner caret",
    ~acts=mk("he¦o") @ [Paste("ll")],
    ~goal={|hell¦o|},
  ),
  /* INSIDE NESTED STRUCTURE (ancestors non-empty) [VALIDATED]
     Caret is inside parens/brackets. Fast paste splices at the wrong
     level, placing content outside the delimiters instead of inside. */
  test(
    ~name="Paste expression inside parens",
    ~acts=mk("(¦)") @ [Paste("1 + 2")],
    ~goal={|(1 + 2¦)|},
  ),
  test(
    ~name="Paste inside nested parens",
    ~acts=mk("((¦))") @ [Paste("42")],
    ~goal={|((42¦))|},
  ),
  test(
    ~name="Paste inside list literal",
    ~acts=mk("[¦]") @ [Paste("1, 2, 3")],
    ~goal={|[1, 2, 3¦]|},
  ),
  /* NON-EMPTY BACKPACK [BASELINE]
     Insert "(" puts caret inside parens (ancestors non-empty), so
     fast_paste returns None via ancestors check before backpack check.
     This tests correctness of paste inside an incomplete form. */
  test(
    ~name="Paste with pending close paren in backpack",
    ~acts=mk("¦") @ [Insert("(")] @ [Paste("1 + 2")],
    ~goal={|(1 + 2¦|},
  ),
  /* NON-EXP SORT [BASELINE]
     At top level ancestors==[] implies sort==Exp, so the sort guard
     is redundant with the ancestors guard. Inside a type ascription,
     ancestors!=[] catches it first. This tests paste correctness in
     type position regardless. */
  test(
    ~name="Paste type arrow in type annotation position",
    ~acts=mk("1 : ¦") @ [Paste("Int -> Int")],
    ~goal={|1 : Int -> Int¦|},
  ),
  /* UNBALANCED DELIMITERS IN CLIPBOARD [VALIDATED]
     Clipboard with unmatched parens/brackets. Fast paste would lose
     the unmatched delimiters (they end up in parsing backpack, which
     is discarded during segment extraction). Slow path preserves
     them in the target zipper's backpack. */
  test(
    ~name="Paste unbalanced parens (backpack glom)",
    ~acts=mk("¦") @ [Paste({|([)(|})],
    ~goal={|([?)(¦?|},
  ),
  test(
    ~name="Paste unmatched open paren",
    ~acts=mk("¦") @ [Paste("(1 + 2")],
    ~goal={|(1 + 2¦|},
  ),
  /* NORMAL TOP-LEVEL PASTE (fast path eligible)
     These work correctly regardless of which path is taken.
     They serve as baseline correctness checks. */
  test(
    ~name="Paste simple expression at top level",
    ~acts=mk("¦") @ [Paste("1 + 2")],
    ~goal={|1 + 2¦|},
  ),
  test(
    ~name="Paste let binding at top level",
    ~acts=mk("¦") @ [Paste("let x = 1 in x")],
    ~goal={|let x = 1 in x¦|},
  ),
  test(
    ~name="Paste after complete expression with space separator",
    ~acts=mk("1 + 2 ¦") @ [Paste("+ 3")],
    ~goal={|1 + 2 + 3¦|},
  ),
  /* MULTI-LINE PASTE */
  test(
    ~name="Paste multi-line let bindings",
    ~acts=mk("¦") @ [Paste("let x = 1 in\nlet y = 2 in\nx + y")],
    ~goal={|let x = 1 in
let y = 2 in
x + y¦|},
  ),
  /* A second item typed before its predecessor's `;` is an expression
     `let` owed an `in`; adding the `;` puts it in the module body, where
     its shards spell the item form, so no `in` stays in the backpack. */
  test_complete(
    ~name="Module: a let typed before the missing ; becomes an item",
    ~acts=
      mk({|{¦}|})
      @ string_to_ltr_actions("let x = 1 let y = 2")
      @ mv_l(10)
      @ [Insert(";")],
    ~goal={|{let x = 1 ;¦let y = 2}|},
  ),
  test_complete(
    ~name="Module: a type typed before the missing ; becomes an item",
    ~acts=
      mk({|{¦}|})
      @ string_to_ltr_actions("let x = 1 type T = Int")
      @ mv_l(13)
      @ [Insert(";")],
    ~goal={|{let x = 1 ;¦type T = Int}|},
  ),
  test_complete(
    ~name="Module: a module item typed before the missing ; becomes an item",
    ~acts=
      mk({|{ module Inner = { let y = 1 } ¦let x = Inner.y }|})
      @ [Insert(";")],
    ~goal={|{ module Inner = { let y = 1 } ;¦let x = Inner.y }|},
  ),
  test_complete(
    ~name=
      "Module: a tuple-pattern let typed before the missing ; becomes an item",
    ~acts=mk({|{ let x = 1 ¦let (a, b) = (2, 3) }|}) @ [Insert(";")],
    ~goal={|{ let x = 1 ;¦let (a, b) = (2, 3) }|},
  ),
  test_complete(
    ~name=
      "Signature: a type member typed before the missing ; becomes an item",
    ~acts=
      mk(
        {|let m : { let x : Int ¦type T = Int } = { let x = 1; type T = Int } in m.x|},
      )
      @ [Insert(";")],
    ~goal=
      {|let m : { let x : Int ;¦type T = Int } = { let x = 1; type T = Int } in m.x|},
  ),
];

/* ===== MODULE EDITING TESTS =====
   NOTE: These test basic module syntax editing behavior.
   `{` is an instant-expanding delimiter that creates `{¦}`.
   Inside braces is Mod sort, where `let` creates ModLet forms. */
let module_tests = [
  /* { is an instant expander: typing { puts } in the backpack.
     The printer shows backpack contents as missing, so } doesn't
     appear until Put_down. The ? inside is the empty Mod hole. */
  test(
    ~name="Module: Insert open brace (} in backpack)",
    ~acts=mk({|¦|}) @ [Insert("{")],
    ~goal={|{¦?|},
  ),
  test(
    ~name="Module: Complete empty module with Put_down",
    ~acts=mk({|¦|}) @ [Insert("{"), Put_down],
    ~goal={|{}¦|},
  ),
  test(
    ~name="Module: Type let inside module",
    ~acts=
      mk({|¦|})
      @ [Insert("{")]
      @ string_to_ltr_actions(" let x = 1 ")
      @ [Put_down],
    ~goal={|{ let x = 1 }¦|},
  ),
  test(
    ~name="Module: Empty module as let definition",
    ~acts=mk({|let m = ¦|}) @ [Insert("{"), Put_down],
    ~goal={|let m = {}¦|},
  ),
  /* --- Module Cmd+D selection tests --- */
  test(
    ~name="Module Cmd+D: step 1 value to ModLet",
    ~acts=
      mk({|let m = { let x = ¦1; let y = 2 } in m|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|let m = { §let x = 1¦; let y = 2 } in m|},
  ),
  test(
    ~name="Module: Select from a broken item to the module",
    ~acts=
      mk({|let m = { let x = 1; 1 ¦@@ 2; let y = 3 } in m|})
      @ [
        Action.Select(Smart(2, Right)),
        Select(Smart(3, Right)),
        Select(Term(Current)),
      ],
    ~goal={|let m = §{ let x = 1; 1 @@ 2; let y = 3 }¦ in m|},
  ),
  test(
    ~name="Module: Select from a stray item to the module",
    ~acts=
      mk({|let m = { let x = 1 1 ¦@@ 2 } in m|})
      @ [
        Action.Select(Smart(2, Right)),
        Select(Smart(3, Right)),
        Select(Term(Current)),
      ],
    ~goal={|let m = §{ let x = 1 ~1 @@ 2 }¦ in m|},
  ),
  test(
    ~name="Module Cmd+D: step 2 ModLet to module",
    ~acts=
      mk({|let m = { let x = ¦1; let y = 2 } in m|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|let m = §{ let x = 1; let y = 2 }¦ in m|},
  ),
  test(
    ~name="Module Cmd+D: second ModLet to module",
    ~acts=
      mk({|let m = { let x = 1; let y = ¦2 } in m|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|let m = §{ let x = 1; let y = 2 }¦ in m|},
  ),
  test(
    ~name="Module Cmd+D: ModType to module",
    ~acts=
      mk({|let m = { type T = ¦Int; let x = 1 } in m|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|let m = §{ type T = Int; let x = 1 }¦ in m|},
  ),
  /* --- Module with 3 items: shouldn't jump between items --- */
  test(
    ~name="Module Cmd+D: last of 3 items to module",
    ~acts=
      mk({|let m = { let a = 1; let b = 2; let c = ¦3 } in m|})
      @ [
        Select(Term(Current)),
        Select(Term(Current)),
        Select(Term(Current)),
      ],
    ~goal={|let m = §{ let a = 1; let b = 2; let c = 3 }¦ in m|},
  ),
];

/* A signature's `type` starts a declaration. A following `=` makes
   it a definition. In a module body every `type` needs a definition. */
let sig_abstract_tests = [
  Alcotest.test_case(
    "A displayed pattern or cast reads the checked signature", `Quick, () =>
    List.iter(
      [
        "let m : {type T} = {type T=Int} in 1",
        "let m : {type T = {type U}} = {type T = {type U}} in 1",
        "({type T=Int} : {type T})",
        "({type T = {type U}} : {type T = {type U}})",
        "case {type T=Bool} | (m : {type T=Bool}) => 0 end",
        "case ({type T=Bool}:{type T}) | (m : {type T}) => 0 end",
        "(fun (m : {type T}) -> 1)({type T=Int})",
      ],
      ~f=src => {
        let e = Test_Evaluator_Prelude.parse_exp(src);
        let checked =
          CachedStatics.init_from_term(
            ~settings=default_settings,
            ~is_dynamic_term=true,
            e,
          );
        check(bool, src, true, List.is_empty(checked.error_ids));
      },
    )
  ),
  test_complete(
    ~name="Sig abstract: bare type member typed left-to-right",
    ~acts=
      mk(
        {|let m : { type T; let x : T } = { type T = Int; let x = 1 } in m¦|},
      ),
    ~goal=
      {|let m : { type T; let x : T } = { type T = Int; let x = 1 } in m¦|},
  ),
  test_complete(
    ~name="Sig abstract: = upgrades a bare member to a manifest one",
    ~acts=
      mk({|let m : { type T¦ } = 1 in m|}) @ string_to_ltr_actions(" = Int"),
    ~goal={|let m : { type T = Int¦ } = 1 in m|},
  ),
  /* The hole lands before the space, as it does when `=` is put down after
     `type ` in a module body or an expression. */
  test_complete(
    ~name="Sig abstract: = after a hole type pattern",
    ~acts=
      mk({|let m : { type ¦ } = 1 in m|}) @ string_to_ltr_actions("= Int"),
    ~goal={|let m : { type? = Int¦ } = 1 in m|},
  ),
  test(
    ~name="Sig abstract: = typed before the closing brace",
    ~acts=mk({|let m : { type T¦|}) @ string_to_ltr_actions(" = Int"),
    ~goal={|let m : { type T = Int¦|},
  ),
  test(
    ~name="Sig abstract: no upgrade across a semicolon",
    ~acts=mk({|let m : { type T; ¦} = 1 in m|}) @ [Insert("=")],
    ~goal={|let m : { type T;? =¦?} = 1 in m|},
  ),
  /* The declaration between the pattern and the signature is a term. */
  test(
    ~name="Sig abstract Cmd+D: type pattern, then the declaration",
    ~acts=
      mk({|let m : { type ¦T; let x : T } = 1 in m|})
      @ [Select(Term(Current)), Select(Term(Current))],
    ~goal={|let m : { §type T¦; let x : T } = 1 in m|},
  ),
  test_complete(
    ~name="Mod: type in a module body still expands to a definition",
    ~acts=mk({|{ type T = Int; let x = 1 }¦|}),
    ~goal={|{ type T = Int; let x = 1 }¦|},
  ),
];

/* ===== SHARD THEFT / PREPEND EDITING TESTS =====
   These test scenarios where typing new code directly before existing
   multi-delimiter forms (let/=/in, fun/->, if/then/else) causes delimiter
   mis-association. The core issue: appending a character to an adjacent
   shard of a complete tile disassembles it, and rescan greedily steals
   the orphaned shards for the nearest incomplete tile.

   The test_complete helper checks both printer output AND that no
   incomplete tiles remain, which catches the structural breakage. */

let shard_theft_tests = [
  /* Baseline: typing `let y = 2 in let x = 1 in x` left-to-right
   * should produce a complete program with no incomplete tiles. */
  test_complete(
    ~name="Baseline: nested let (left-to-right)",
    ~acts=mk({|let y = 2 in let x = 1 in x¦|}),
    ~goal={|let y = 2 in let x = 1 in x¦|},
  ),
  /* Core bug: type `let x = 1 in x`, move to start, type `let y = 2 in `.
   * This should produce the same complete program as the baseline.
   * Currently FAILS: the first `let` steals `=` and `in` from the
   * original `let x = 1 in x` when `y` merges with the original `let`
   * shard, and sort-specific expansion prevents recovery. */
  test_complete(
    ~name="Prepend let definition before existing let",
    ~acts=mk({|¦let x = 1 in x|}) @ string_to_ltr_actions("let y = 2 in "),
    ~goal={|let y = 2 in ¦let x = 1 in x|},
  ),
  /* Diagnostic: trace the zipper state after each character of "let y"
   * typed before an existing `let x = 1 in x`. */
  test_case(
    "Prepend let y: trace intermediate states",
    `Quick,
    () => {
      let init_acts = mk({|¦let x = 1 in x|});
      let z0 = init_acts |> perform(Zipper.init());
      let piece_summary = (p: Piece.t): string =>
        switch (p) {
        | Tile(t) =>
          let eff = Tile.effective_label(t);
          let sstr =
            t.shards |> List.map(~f=string_of_int) |> String.concat(~sep=",");
          Printf.sprintf(
            "T(%s shards=[%s]%s)",
            String.concat(~sep=" ", eff),
            sstr,
            Tile.is_complete(t) ? "" : " INCOMPLETE",
          );
        | Secondary(s) =>
          Printf.sprintf("S(%s)", Secondary.get_string(s.content))
        | Grout(g) =>
          Printf.sprintf(
            "G(%s)",
            switch (g.shape) {
            | Convex => "convex"
            | Concave => "concave"
            },
          )
        | Projector(_) => "Proj"
        };
      let (l0, r0) = z0.relatives.siblings;
      Printf.printf(
        "INIT left=[%s] right=[%s]\n",
        l0 |> List.map(~f=piece_summary) |> String.concat(~sep=", "),
        r0 |> List.map(~f=piece_summary) |> String.concat(~sep=", "),
      );
      let (lt0, rt0) = Zipper.neighbor_tokens(z0);
      Printf.printf(
        "INIT neighbor_tokens: left=%s right=%s\n",
        switch (lt0) {
        | None => "None"
        | Some(t) => Printf.sprintf("Some(%s)", t)
        },
        switch (rt0) {
        | None => "None"
        | Some(t) => Printf.sprintf("Some(%s)", t)
        },
      );
      let chars = Token.to_list("let y = 2 in ");
      let _ =
        List.fold_left(
          ~f=
            (z, c) => {
              let z' = perform(z, [Action.Insert(c)]);
              let text = printer(z');
              let bp = Zipper.local_missing_shards(z');
              let bp_labels =
                bp
                |> List.map(~f=(t: Tile.t) =>
                     String.concat(~sep=",", Tile.label(t))
                   )
                |> String.concat(~sep="; ");
              let global_seg = Relatives.zip(z'.relatives);
              let global_bp =
                Segment.global_missing_shards(global_seg)
                |> List.map(~f=(t: Tile.t) =>
                     String.concat(~sep=",", Tile.label(t))
                   )
                |> String.concat(~sep="; ");
              let anc_info =
                switch (z'.relatives.ancestors) {
                | [] => "no ancestor"
                | [(a, _), ..._] =>
                  let label = String.concat(~sep=",", Ancestor.label(a));
                  let (sl, sr) = a.shards;
                  let shards =
                    sl
                    @ sr
                    |> List.map(~f=string_of_int)
                    |> String.concat(~sep=",");
                  Printf.sprintf("ancestor: %s shards=[%s]", label, shards);
                };
              let (ls, rs) = z'.relatives.siblings;
              let l_summary =
                ls |> List.map(~f=piece_summary) |> String.concat(~sep=", ");
              let r_summary =
                rs |> List.map(~f=piece_summary) |> String.concat(~sep=", ");
              Printf.printf(
                "After '%s': %s | local=[%s] | global=[%s] | %s\n  L=[%s]\n  R=[%s]\n",
                c,
                text,
                bp_labels,
                global_bp,
                anc_info,
                l_summary,
                r_summary,
              );
              z';
            },
          ~init=z0,
          chars,
        );
      let z_final =
        mk({|¦let x = 1 in x|})
        @ string_to_ltr_actions("let y = 2 in ")
        |> perform(Zipper.init());
      let has_incomplete = zip_has_incomplete(z_final);
      Printf.printf(
        "FINAL: %s | has_incomplete=%b\n",
        printer(z_final),
        has_incomplete,
      );
      if (has_incomplete) {
        Alcotest.fail(
          "Incomplete tiles remain after prepending let y = 2 in",
        );
      };
    },
  ),
  /* Similar bug with fun/->: type `fun x -> e`, prepend `fun y -> `. */
  test_complete(
    ~name="Prepend fun definition before existing fun",
    ~acts=mk({|¦fun x -> e|}) @ string_to_ltr_actions("fun y -> "),
    ~goal={|fun y -> ¦fun x -> e|},
  ),
  /* Similar bug with if/then/else */
  test_complete(
    ~name="Prepend if before existing if",
    ~acts=
      mk({|¦if a then b else c|})
      @ string_to_ltr_actions("if d then e else "),
    ~goal={|if d then e else ¦if a then b else c|},
  ),
  /* Baseline: fresh-typed nested fun should be complete */
  test_complete(
    ~name="Baseline: nested fun (left-to-right)",
    ~acts=mk({|fun y -> fun x -> e¦|}),
    ~goal={|fun y -> fun x -> e¦|},
  ),
  /* Prepend type before existing type */
  test_complete(
    ~name="Prepend type before existing type",
    ~acts=
      mk({|¦type T = Int in T|}) @ string_to_ltr_actions("type S = Bool in "),
    ~goal={|type S = Bool in ¦type T = Int in T|},
  ),
  /* Delete leading char of keyword, retype it.
   * After deletion, tile decomposes (et is a monotile, not multi-shard),
   * so the guard doesn't interfere. Retyping `l` creates a new let form
   * that picks up orphaned = and in shards. Result has no incomplete tiles. */
  test_complete(
    ~name="Delete and retype leading char of let keyword",
    ~acts=
      mk({|let x = 1 in x¦|})
      @ mv_l(14)
      @ [Destruct(Local(Right, ByChar))]
      @ [Insert("l")],
    ~goal={|l¦et x = 1 in x|},
  ),
  /* Type identifier before complete let — guard blocks merge,
   * identifier stays separate. Grout (~) inserted between y and let. */
  test_complete(
    ~name="Type identifier before complete let",
    ~acts=mk({|¦let x = 1 in x|}) @ string_to_ltr_actions("y "),
    ~goal={|y ¦~let x = 1 in x|},
  ),
];

/* ===== TYPING BEFORE AN UNFINISHED FORM =====
   As above, but the form after the caret still misses a delimiter. */

/* A program that ends before a form has all its delimiters, and the rest of it. */
let unfinished_forms = [
  ("let c = 3", " in c"),
  ("let f = fun a -> a", " in f(1)"),
  ("let a = 1 in let b = 2", " in b"),
  ("type S = Int", " in 1"),
  ("theorem t = 1", " in t"),
  ("module M = {let a = 1}", " in M"),
  ("if true then 1", " else 2"),
  ("if true", " then 1 else 2"),
  ("case 1 | _ => 3", " end"),
  ("fun a", " -> a"),
  ("typfun a", " -> 1"),
  ("fix a", " -> a"),
  ("test 1", " end"),
  ("hint 1 test 2", " end"),
  ("use Int", " in 1"),
  ("hide 1", " in 2"),
  ("(1", ")"),
  ("[1", "]"),
  ("{let a = 1", "}"),
];

/* Each form typed once, with the caret at its start, where every test below
   begins. */
let at_start_of_unfinished = {
  let typed =
    List.map(unfinished_forms, ~f=((form, _)) =>
      (
        form,
        lazy(
          string_to_ltr_actions(form)
          @ [Move(Start)]
          |> perform(Zipper.init())
        ),
      )
    );
  form => Lazy.force(List.Assoc.find_exn(typed, form, ~equal=String.equal));
};

let first_word = (form: string): string =>
  List.hd_exn(String.split(form, ~on=' '));

let check_reads_as = (text: string) => {
  /* Keep typing from left to right as the independent reference. */
  let expected =
    switch (Parser.to_zipper(text, ~root=Exp)) {
    | None => fail("Cannot parse " ++ text)
    | Some(parsed) => MakeTerm.from_zip_for_sem(parsed, ~root=Exp).term
    };
  z =>
    check(
      testable(Fmt.using(Language.Exp.show, Fmt.string), (e1, e2) =>
        Language.Equality.syntactic.exp(e1, e2)
      ),
      text,
      expected,
      MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
    );
};

let type_before_and_finish = ((form, rest)) =>
  test_case("Type before `" ++ form ++ "`, then finish it", `Quick, () =>
    List.iter(["x + ", "12+", "-", " ", "x; "], ~f=typed =>
      string_to_ltr_actions(typed)
      @ [Move(End)]
      @ string_to_ltr_actions(rest)
      |> perform(at_start_of_unfinished(form))
      |> check_reads_as(typed ++ form ++ rest)
    )
  );

/* A letter put into the form's first delimiter and deleted again, and each of
   the delimiter's own letters deleted and put back. */
let break_and_restore_first_delimiter = ((form, _)) =>
  test_case(
    "Break and restore the first delimiter of `" ++ form ++ "`",
    `Quick,
    () => {
      let reads_as_before = check_reads_as(form);
      let edit = (z, actions) => reads_as_before(perform(z, actions));
      let backspace = Destruct(Local(Left, ByChar));
      let _: Zipper.t =
        List.fold(
          Token.to_list(first_word(form)),
          ~init=at_start_of_unfinished(form),
          ~f=(before, char) => {
            let after = perform(before, mv_r(1));
            edit(before, [Insert("x"), backspace]);
            edit(after, [backspace, Insert(char)]);
            after;
          },
        );
      ();
    },
  );

let arb_edits = (~show, ~most, ~place, ~shrink, edits, programs) =>
  QCheck.make(
    ~print=
      ((form, n, edits)) =>
        Printf.sprintf(
          "`%s`, %d right of its start: %s",
          form,
          n,
          String.concat(~sep=", ", List.map(edits, ~f=show)),
        ),
    ~shrink=
      ((form, n, edits)) =>
        QCheck.Iter.map(edits => (form, n, edits), shrink(edits)),
    QCheck.Gen.(
      oneof_list(programs)
      >>= (
        form =>
          triple(
            return(form),
            place(form),
            list_size(int_range(1, most), edits),
          )
      )
    ),
  );

let edit_unfinished_form = {
  let cases =
    arb_edits(
      ~show=Action.show,
      ~most=4,
      ~place=
        form =>
          QCheck.Gen.(
            /* Sample the first delimiter as often as the whole form. */
            oneof([
              int_bound(String.length(first_word(form))),
              int_bound(String.length(form)),
            ])
          ),
      ~shrink=EditorKeys.shrink_actions,
      EditorKeys.action(),
      List.map(unfinished_forms, ~f=fst),
    );
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "Every short edit of an unfinished form has a term",
    cases,
    ((form, n, edits)) => {
      let edit = (z, action) =>
        switch (perform_one(action, z)) {
        | Ok(z) =>
          let _ = MakeTerm.from_zip_for_sem(z, ~root=Exp);
          z;
        /* Such as a move past the end. */
        | Error(_) => z
        };
      let _: Zipper.t =
        List.fold(
          mv_r(n) @ edits,
          ~init=at_start_of_unfinished(form),
          ~f=edit,
        );
      true;
    },
  );
};

let unfinished_form_tests =
  [
    test(
      ~name="A letter before an unfinished let is a piece of its own",
      ~acts=mk("¦let c = 3") @ [Insert("x")],
      ~goal="x¦~let c = 3",
    ),
    test(
      ~name="A letter before an unfinished if is a piece of its own",
      ~acts=mk("¦if true then 1") @ [Insert("x")],
      ~goal="x¦~if true then 1",
    ),
    test(
      ~name="Joining the lines of two lets keeps the unfinished one",
      ~acts=
        mk("let a = 1 in\n¦let b = 2") @ [Destruct(Local(Left, ByChar))],
      ~goal="let a = 1 in¦let b = 2",
    ),
    test(
      ~name="An operator joins the = left by deleting a let",
      ~acts=
        mk("¦let a = 3 in a")
        @ List.init(4, ~f=_ => Destruct(Local(Right, ByChar)))
        @ mv_r(2)
        @ [Insert("!")],
      ~goal="a !¦= 3 in a",
    ),
  ]
  @ List.map(unfinished_forms, ~f=type_before_and_finish)
  @ List.map(unfinished_forms, ~f=break_and_restore_first_delimiter)
  @ edit_unfinished_form;

/* Segment paste cache tests.
 * These test the internal optimization where copy/paste reuses the
 * parsed segment tree instead of re-parsing from text. If this
 * optimization is removed, these tests can be deleted.
 *
 * We test try_segment_paste directly since the cache is populated
 * at the UI layer (Page.re) which isn't available in unit tests. */

let segment_cache_test =
    (~name, ~setup: string, ~cache_text: string, ~paste_text: string, ~expect)
    : test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = perform(Zipper.init(), mk(setup));
      /* Populate the segment cache */
      let seg = Parser.to_segment(cache_text, ~root=Exp);
      Parser.set_segment_cache(seg, cache_text);
      let result = Parser.try_segment_paste(paste_text, z, ~root=Exp);
      let got =
        switch (result) {
        | Some(_) => `Hit
        | None => `Miss
        };
      check(
        testable(Fmt.string, String.equal),
        name,
        switch (expect) {
        | `Hit => "Hit"
        | `Miss => "Miss"
        },
        switch (got) {
        | `Hit => "Hit"
        | `Miss => "Miss"
        },
      );
    },
  );

let segment_cache_tests = [
  segment_cache_test(
    ~name="Cache hit: paste matching text at token boundary",
    ~setup="1 + ¦",
    ~cache_text="2 + 3",
    ~paste_text="2 + 3",
    ~expect=`Hit,
  ),
  segment_cache_test(
    ~name="Cache miss: left token merge (foo + bar = foobar)",
    ~setup="foo¦",
    ~cache_text="bar",
    ~paste_text="bar",
    ~expect=`Miss,
  ),
  segment_cache_test(
    ~name="Cache miss: right token merge (bar + foo = barfoo)",
    ~setup="¦foo",
    ~cache_text="bar",
    ~paste_text="bar",
    ~expect=`Miss,
  ),
  test_case(
    "Cache hit: paste over a selection whose edges would merge",
    `Quick,
    () => {
      /* Cmd+A, Cmd+C, Cmd+V: the selected `foo` is replaced, not a
         neighbor, so the copy pastes back as its segment */
      let z = perform(Zipper.init(), mk("foo¦") @ [Select(All)]);
      Parser.set_segment_cache(Parser.to_segment("foo", ~root=Exp), "foo");
      check(
        bool,
        "hit",
        true,
        Option.is_some(Parser.try_segment_paste("foo", z, ~root=Exp)),
      );
    },
  ),
  segment_cache_test(
    ~name="Cache miss: inner caret",
    ~setup="fo¦o",
    ~cache_text="bar",
    ~paste_text="bar",
    ~expect=`Miss,
  ),
  segment_cache_test(
    ~name="Cache miss: text doesn't match cache",
    ~setup="1 + ¦",
    ~cache_text="2 + 3",
    ~paste_text="something else",
    ~expect=`Miss,
  ),
  /* Verify the full paste pipeline produces correct results
   * when segment cache is populated (integration-style) */
  test(
    ~name="Paste with warm cache produces same result as cold paste",
    ~acts={
      let text = "2 + 3";
      let seg = Parser.to_segment(text, ~root=Exp);
      Parser.set_segment_cache(seg, text);
      mk("1 + ¦") @ [Paste(text)];
    },
    ~goal="1 + 2 + 3¦",
  ),
];

/* ===== REMOLD SORT TESTS =====
   These test that tile mold sorts remain correct after editing operations.
   The bug: editing inside a child segment (e.g., inserting a space inside
   parentheses in type position) can cause the parentheses to be remolded
   as Exp instead of Typ. */

let find_tiles_by_label = (label: list(string)) =>
  EditingPrelude.find_tiles(t => Tile.has_label(t, label));

/* The tiles with this label, in document order, have their molds in these
   sorts. */
let test_tile_sorts =
    (~name, ~acts, ~label, ~sorts: list(Sort.t)): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = acts |> perform(Zipper.init());
      switch (find_tiles_by_label(label, Zipper.zip(z))) {
      | [] =>
        Alcotest.fail("No tile labeled " ++ String.concat(~sep=" ", label))
      | tiles =>
        check(
          testable(Fmt.(list(string)), List.equal(String.equal)),
          "mold sorts",
          List.map(~f=Sort.show, sorts),
          List.map(~f=(t: Tile.t) => Sort.show(Tile.mold(t).out), tiles),
        )
      };
    },
  );

let remold_sort_tests = [
  /* BUG: Type `1:(Int)`, place caret inside parens at `1:(Int|)`,
   * press space. The parentheses should remain molded as Typ (they
   * are in the type position of an ascription), but they get
   * incorrectly remolded as Exp. */
  test_tile_sorts(
    ~name="Remold: space inside type parens preserves Typ sort",
    ~acts=mk({|1:(Int¦)|}) @ [Insert(" ")],
    ~label=["(", ")"],
    ~sorts=[Typ],
  ),
  /* Baseline: the same program without the space edit should have Typ parens. */
  test_tile_sorts(
    ~name="Baseline: type parens in 1:(Int) have Typ sort",
    ~acts=mk({|1:(Int¦)|}),
    ~label=["(", ")"],
    ~sorts=[Typ],
  ),
];

/* The delimiters each incomplete tile still owes, in document order: one
   list per run of missing shards. */
let owed_delimiters = (z: Zipper.t): list(list(string)) =>
  Zipper.unselect_and_zip(~erase_buffer=true, z)
  |> Segment.incomplete_tiles_deep
  |> List.concat_map(~f=Tile.missing_shards)
  |> List.map(~f=Tile.effective_label);

/* The printed state, and the delimiters owed across the program. Compared
   as a set: which delimiters are owed is the property, not their order. */
let test_owed =
    (~name, ~acts, ~goal, ~owed: list(list(string))): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = acts |> perform(Zipper.init());
      check(
        testable(Fmt.string, String.equal),
        "printer output",
        goal,
        printer(z),
      );
      let sorted = List.sort(~compare=List.compare(String.compare));
      check(
        testable(
          Fmt.(list(list(string))),
          List.equal(List.equal(String.equal)),
        ),
        "owed delimiters",
        sorted(owed),
        sorted(owed_delimiters(z)),
      );
    },
  );

let backspace = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Destruct(Local(Left, ByChar)));

/* Module and signature bodies mold their keywords in their own sorts, so
   a `let` there owes only what its item form owes. */
let module_obligation_tests = [
  test_owed(
    ~name="Module body: let owes only its =",
    ~acts=string_to_ltr_actions("{ let"),
    ~goal={|{ let¦?|},
    ~owed=[["="], ["}"]],
  ),
  test_owed(
    ~name="Module body: type after an item owes only its =",
    ~acts=string_to_ltr_actions("{ let x = 1; type"),
    ~goal={|{ let x = 1; type¦?|},
    ~owed=[["="], ["}"]],
  ),
  test_owed(
    ~name="Module body: module owes only its =",
    ~acts=string_to_ltr_actions("{ module"),
    ~goal={|{ module¦?|},
    ~owed=[["="], ["}"]],
  ),
  test_tile_sorts(
    ~name="Signature: { after : is a signature body",
    ~acts=string_to_ltr_actions("let m : {"),
    ~label=["{", "}"],
    ~sorts=[Typ],
  ),
  test_owed(
    ~name="Signature: let is complete alone",
    ~acts=string_to_ltr_actions("let m : { let"),
    ~goal={|let m : { let¦?|},
    ~owed=[["}"], ["="], ["in"]],
  ),
  test_owed(
    ~name="Signature: type is complete alone",
    ~acts=string_to_ltr_actions("let m : { type"),
    ~goal={|let m : { type¦?|},
    ~owed=[["}"], ["="], ["in"]],
  ),
  test_owed(
    ~name="Signature: module is complete alone",
    ~acts=string_to_ltr_actions("let m : { module"),
    ~goal={|let m : { module¦?|},
    ~owed=[["}"], ["="], ["in"]],
  ),
  test_owed(
    ~name="Module body after a signature: { owes } inside the let",
    ~acts=string_to_ltr_actions("let m : { let x : Int } = {"),
    ~goal={|let m : { let x : Int } = {¦?|},
    ~owed=[["}"], ["in"]],
  ),
  test_tile_sorts(
    ~name="Module body after a signature: signature then module body",
    ~acts=string_to_ltr_actions("let m : { let x : Int } = {"),
    ~label=["{", "}"],
    ~sorts=[Typ, Exp],
  ),
  /* What a deleted keyword leaves is read as on its own: the lone `=` spells the
     labeled-tuple form, and the `->` of `poly` the arrow type. The keyword
     typed again takes it back. */
  test_owed(
    ~name="Module: deleting an item's let leaves the = to itself",
    ~acts=mk({|{ let¦ x = 1 }|}) @ backspace(3),
    ~goal={|{ ¦ x = 1 }|},
    ~owed=[],
  ),
  test_owed(
    ~name="Module: an item's let typed again takes the = back",
    ~acts=
      mk({|{ let¦ x = 1 }|}) @ backspace(3) @ string_to_ltr_actions("let"),
    ~goal={|{ let¦ x = 1 }|},
    ~owed=[],
  ),
  test_owed(
    ~name="Module: deleting an item's type leaves the = to itself",
    ~acts=mk({|{ type¦ T = Int }|}) @ backspace(4),
    ~goal={|{ ¦ T = Int }|},
    ~owed=[],
  ),
  test_owed(
    ~name="Module: an item's type typed again takes the = back",
    ~acts=
      mk({|{ type¦ T = Int }|})
      @ backspace(4)
      @ string_to_ltr_actions("type"),
    ~goal={|{ type¦ T = Int }|},
    ~owed=[],
  ),
  test_owed(
    ~name="Module: deleting an item's module leaves the = to itself",
    ~acts=mk({|{ module¦ M = { let y = 1 } }|}) @ backspace(6),
    ~goal={|{ ¦ M = { let y = 1 } }|},
    ~owed=[],
  ),
  test_owed(
    ~name="Module: an item's module typed again takes the = back",
    ~acts=
      mk({|{ module¦ M = { let y = 1 } }|})
      @ backspace(6)
      @ string_to_ltr_actions("module"),
    ~goal={|{ module¦ M = { let y = 1 } }|},
    ~owed=[],
  ),
  test_owed(
    ~name="Type: deleting poly leaves the -> to itself",
    ~acts=mk({|let f : poly¦ X -> Int = 1 in f|}) @ backspace(4),
    ~goal={|let f : ¦ X -> Int = 1 in f|},
    ~owed=[],
  ),
  test_owed(
    ~name="Type: poly typed again takes the -> back",
    ~acts=
      mk({|let f : poly¦ X -> Int = 1 in f|})
      @ backspace(4)
      @ string_to_ltr_actions("poly"),
    ~goal={|let f : poly¦ X -> Int = 1 in f|},
    ~owed=[],
  ),
];

/* Typing in this order reaches the term that typing `goal` left to right
   reaches, not only its text: a piece molded before its tile was complete
   can keep the wrong sort and still print the same. */
let test_same_term_as_ltr = (~name, ~acts, ~goal): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = acts |> perform(Zipper.init());
      check(
        testable(Fmt.string, String.equal),
        "printer output",
        goal,
        printer(z),
      );
      let term = (z: Zipper.t) =>
        MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let ltr =
        goal
        |> Token.to_list
        |> List.filter(~f=c => !String.equal(c, caret_char))
        |> Token.of_list
        |> string_to_ltr_actions
        |> perform(Zipper.init());
      check(
        testable(
          Fmt.using(Language.Exp.show, Fmt.string),
          Language.Equality.(
            equality({
              ...syntactic_settings,
              ignore_parens: true,
              ignore_projectors: true,
            }).
              exp
          ),
        ),
        "term of left-to-right typing",
        term(ltr),
        term(z),
      );
    },
  );

/* A piece typed after a tile still owed shards is that tile's next child,
   whatever the sort of what came before the tile. */
let incomplete_child_sort_tests = [
  test_tile_sorts(
    ~name="Module body: a binder typed after a type item's let is a pattern",
    ~acts=string_to_ltr_actions("{ type T = Int let x"),
    ~label=["x"],
    ~sorts=[Pat],
  ),
  test_tile_sorts(
    ~name="Expression: a binder typed after an alias's let is a pattern",
    ~acts=string_to_ltr_actions("type T = Int let x"),
    ~label=["x"],
    ~sorts=[Pat],
  ),
  test_same_term_as_ltr(
    ~name="Module: an annotated let typed after a type item, ; added later",
    ~acts=mk({|{ type T = Int ¦let x : T = 5 }|}) @ [Insert(";")],
    ~goal={|{ type T = Int ;¦let x : T = 5 }|},
  ),
  test_same_term_as_ltr(
    ~name="Module: a tuple let typed after a type item, ; added later",
    ~acts=mk({|{ type T = Int ¦let (a, b) = (1, 2) }|}) @ [Insert(";")],
    ~goal={|{ type T = Int ;¦let (a, b) = (1, 2) }|},
  ),
  test_same_term_as_ltr(
    ~name="Expression: an annotated let typed after an alias, in added later",
    ~acts=
      mk({|type T = Int ¦let x : T = 5 in x|}) @ string_to_ltr_actions("in "),
    ~goal={|type T = Int in ¦let x : T = 5 in x|},
  ),
  test_complete(
    ~name="Module: items typed into the {} token",
    ~acts=mk({|{¦}|}) @ string_to_ltr_actions(" let x = 1 "),
    ~goal={|{ let x = 1 ¦}|},
  ),
  /* Other orders a module program is typed in reach linear typing's term. */
  test_same_term_as_ltr(
    ~name="Signature: members typed into the {} token",
    ~acts=
      mk({|let m : {¦} = { let x = 1 } in m.x|})
      @ string_to_ltr_actions(" let x : Int "),
    ~goal={|let m : { let x : Int ¦} = { let x = 1 } in m.x|},
  ),
  test_same_term_as_ltr(
    ~name="Signature: annotation added to an existing module binding",
    ~acts=
      mk({|let m¦ = { let x = 1 } in m.x|})
      @ string_to_ltr_actions(" : { let x : Int }"),
    ~goal={|let m : { let x : Int }¦ = { let x = 1 } in m.x|},
  ),
];

/* A label is the operand before a labeled-tuple `=` or after a `.`, and
   remolding has to settle on Label for exactly those tokens however the
   program was typed. */
let label_sort_tests = {
  let sort = testable(Fmt.of_to_string(Sort.show), Sort.equal);
  let check_label_tiles_parse_as_labels = (~root=?, z: Zipper.t) =>
    check(
      list(string),
      "Label tiles that are no labels",
      [],
      EditingPrelude.misread_label_tiles(~root?, z),
    );
  let check_sorts = (~token, ~expected, acts) => {
    let z = acts |> perform(Zipper.init());
    check(
      list(sort),
      token ++ " tile sorts",
      expected,
      find_tiles_by_label([token], Zipper.zip(z))
      |> List.map(~f=t => Tile.mold(t).out),
    );
    check_label_tiles_parse_as_labels(z);
  };
  let typed = (~token, ~expected, text) =>
    test_case(text, `Quick, () =>
      check_sorts(~token, ~expected, mk(text ++ "¦"))
    );
  [
    typed(~token="x", ~expected=[Label], "x=1"),
    typed(~token="a", ~expected=[Label, Label], "(a=1, a=2)"),
    typed(~token="a", ~expected=[Label], "e.a"),
    typed(~token="`a b`", ~expected=[Label], "(`a b`=1)"),
    typed(~token="_", ~expected=[Label], "(_=1)"),
    /* a type's `_` is Wild's type mold */
    typed(~token="_", ~expected=[Typ], "let x : _ = 1 in x"),
    typed(~token="a", ~expected=[Label], "fun (a=x) -> x"),
    typed(
      ~token="a",
      ~expected=[Label, Label],
      "let t : (a=Int) = ? in t.a",
    ),
    typed(~token="?", ~expected=[Label], "(?=1)"),
    typed(~token="??", ~expected=[Label], "(??=1)"),
    typed(~token="?", ~expected=[Label], "e.?"),
    typed(~token="¿", ~expected=[Label], "(¿=1)"),
    typed(~token="x", ~expected=[Exp], "x==1"),
    /* operators tighter than `=` take the operand before it */
    typed(~token="x", ~expected=[Exp], "(y + x = 1)"),
    typed(~token="x", ~expected=[Exp], "(-x = 1)"),
    typed(~token="a", ~expected=[Exp], "fun x -> a = x"),
    typed(~token="a", ~expected=[Typ], "let t : (Int -> a = Int) = ? in t"),
    /* the `=` typed on the way to `=>` briefly makes A a label */
    typed(~token="A", ~expected=[Pat], "case x | A => 1 end"),
    /* the `=` of `let` is a shard as soon as it is typed */
    typed(~token="y", ~expected=[Pat, Exp], "let y = 1 in y"),
    test_case("Deleting what took the operand remolds the label", `Quick, () =>
      check_sorts(
        ~token="x",
        ~expected=[Label],
        mk("(x + y¦=1)")
        @ List.init(3, ~f=_ => Action.Destruct(Local(Left, ByChar))),
      )
    ),
    test_case("Deleting what followed the dot remolds the label", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Label],
        mk("e.b + ¦a")
        @ List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar))),
      )
    ),
    test_case(
      "Deleting an operator after an empty label remolds the label", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Label],
        mk("e. +¦ a") @ [Destruct(Local(Left, ByChar))],
      )
    ),
    test_case(
      "Deleting an operator after an empty type label remolds the label",
      `Quick,
      () =>
      check_sorts(
        ~token="a",
        ~expected=[Label],
        mk("let x : T. +¦ a = ? in x") @ [Destruct(Local(Left, ByChar))],
      )
    ),
    test_case("A dot starting a module item takes a label", `Quick, () =>
      check_sorts(~token="a", ~expected=[Label], mk("{ .a¦ }"))
    ),
    test_case("A dot starting a later module item takes a label", `Quick, () =>
      check_sorts(~token="a", ~expected=[Label], mk("{ let x = 1; .a¦ }"))
    ),
    /* 2782/F106: parentheses around what was a label */
    test_case("A paren closed after a label remolds it", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Exp],
        mk("¦a=1")
        @ [Insert("("), Move(Local(Right, ByToken)), Insert(")")],
      )
    ),
    test_case("Wrapping a dot's label remolds it", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Exp],
        mk("e.¦a") @ [Select(Resize(Local(Right, ByToken))), Insert("(")],
      )
    ),
    test_case("Wrapping a type projection's label remolds it", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Typ],
        mk("let t : T.¦a = ? in t")
        @ [Select(Resize(Local(Right, ByToken))), Insert("(")],
      )
    ),
    /* 2782/F112: braces, whose sort in a type has no form for a name: it is an
       expression there, as anything without a form in its place (2888) */
    test_case("Wrapping a type's label in braces remolds it", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Exp],
        mk("let t : (¦a=Int) = ? in t")
        @ [Select(Resize(Local(Right, ByToken))), Insert("{")],
      )
    ),
    test_case(
      "Wrapping a type projection's label in braces remolds it", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Exp],
        mk("let t : T.¦a = ? in t")
        @ [Select(Resize(Local(Right, ByToken))), Insert("{")],
      )
    ),
    test_case("Wrapping a type's `_` label in braces remolds it", `Quick, () =>
      check_sorts(
        ~token="_",
        ~expected=[Exp],
        mk("let t : (¦_=Int) = ? in t")
        @ [Select(Resize(Local(Right, ByToken))), Insert("{")],
      )
    ),
    test_case("A brace closed after a type's label remolds it", `Quick, () =>
      check_sorts(
        ~token="a",
        ~expected=[Exp],
        mk("let t : (¦a=Int) = ? in t")
        @ [Insert("{"), Move(Local(Right, ByToken)), Insert("}")],
      )
    ),
    /* The `let`, cut from its `in`, still has an expression after its `=` */
    test_case("A label typed where a `let`'s `in` was wrapped", `Quick, () =>
      check_sorts(
        ~token="b",
        ~expected=[Label],
        mk("let t = 1 ¦in t")
        @ [
          Select(Resize(Local(Right, ByToken))),
          Insert("("),
          Insert("."),
          Insert("b"),
        ],
      )
    ),
    test_case(
      "Wrapping a `let`'s `=` leaves its body an expression", `Quick, () =>
      check_sorts(
        ~token="y",
        ~expected=[Exp],
        mk("let x ¦= 1 in y")
        @ [Select(Resize(Local(Right, ByToken))), Insert("(")],
      )
    ),
    /* No edit is known to bring a label into a type or module pattern that has
       no form for it, so their segments are molded here by themselves. */
    test_case("A label in a segment of another sort is none", `Quick, () =>
      List.iter(
        ["a", "A", "_", "`a b`", "?"],
        ~f=token => {
          let labels =
            find_tiles_by_label(
              [token],
              Zipper.zip(
                mk("(" ++ token ++ "=1)¦") |> perform(Zipper.init()),
              ),
            )
            |> List.map(~f=t => Piece.Tile(t));
          check(int, token ++ " tiles", 1, List.length(labels));
          List.iter(
            [Sort.Exp, Pat, Typ, TPat, Mod, Sig, MPat],
            ~f=sort => {
              let molded = Segment.remold(labels, sort);
              check(
                int,
                Printf.sprintf(
                  "labels left of %s at %s",
                  token,
                  Sort.show(sort),
                ),
                0,
                EditingPrelude.find_tiles(
                  t => Sort.equal(Tile.mold(t).out, Label),
                  molded,
                )
                |> List.length,
              );
            },
          );
        },
      )
    ),
    test_case("Deleting the = remolds the label", `Quick, () =>
      check_sorts(
        ~token="x",
        ~expected=[Exp],
        mk("x =¦ 1") @ [Destruct(Local(Left, ByChar))],
      )
    ),
    /* 2782/F120: a derivation has no form for these texts */
    test_case("A label taken into a derivation is one no more", `Quick, () =>
      List.iter(["¦e.`a` end", "¦e.? end", "¦e.a end"], ~f=text =>
        string_to_ltr_actions("of_alfa_exp ")
        |> perform(parse_with_caret(text))
        |> check_label_tiles_parse_as_labels
      )
    ),
    test_case(
      "A label opening a module item",
      `Quick,
      () => {
        let z = Option.value_exn(Parser.to_zipper(~root=Mod, "a = 1"));
        check(
          list(sort),
          "a tile sorts",
          [Label],
          find_tiles_by_label(["a"], Zipper.zip(z))
          |> List.map(~f=t => Tile.mold(t).out),
        );
        check_label_tiles_parse_as_labels(~root=Mod, z);
      },
    ),
    test_case(
      "An opening paren after a dot label closes in a module body", `Quick, () =>
      check(
        string,
        "the ) waits in the backpack, as after N.f in an expression",
        "module M = { N.f(¦? } in 1",
        [Action.Insert("(")]
        |> perform(parse_with_caret("module M = { N.f¦ } in 1"))
        |> printer,
      )
    ),
    /* as an expression, or the editor shows its root tile as
       sort-inconsistent */
    test_case("A form left of a lone = parses at its own sort", `Quick, () =>
      [
        ("(x + y =", ["+"]),
        ("fun x -> a = x", ["fun", "->"]),
        ("typfun a -> x = 1", ["typfun", "->"]),
      ]
      |> List.iter(~f=((text, label)) => {
           let z = mk(text ++ "¦") |> perform(Zipper.init());
           let syntax = CachedSyntax.init(z);
           switch (find_tiles_by_label(label, Zipper.zip(z))) {
           | [] => fail("no " ++ String.concat(label) ++ " tile in " ++ text)
           | tiles =>
             List.iter(
               tiles,
               ~f=(t: Tile.t) => {
                 check(
                   sort,
                   text ++ ": term_data sort",
                   Tile.mold(t).out,
                   TermData.sort(t.id, syntax.term_data),
                 );
                 switch (Id.Map.find(syntax.terms, t.id)) {
                 | Some(Exp(_)) => ()
                 | Some(any) =>
                   fail(text ++ ": term is " ++ Language.Any.show(any))
                 | None => fail(text ++ ": no term")
                 };
               },
             )
           };
         })
    ),
    /* so the label's errors land on tiles, and on the same ids each parse */
    test_case(
      "A malformed label has the ids of the term it holds",
      `Quick,
      () => {
        let z = mk("(x + y = 1)¦") |> perform(Zipper.init());
        let plus_ids =
          find_tiles_by_label(["+"], Zipper.zip(z))
          |> List.map(~f=(t: Tile.t) => t.id);
        switch (MakeTerm.from_zip_for_sem(z, ~root=Exp).term.term) {
        | Parens({ term: Tuple([Labeled(_, label, _)]), _ }) =>
          check(
            list(testable(Fmt.of_to_string(Id.to_string), Id.equal)),
            "label ids",
            plus_ids,
            Language.IdTagged.ids(label),
          )
        | _ => fail("not a parenthesized labeled tuple")
        };
      },
    ),
    /* rather than its operands, which drops the grout between them */
    test_case(
      "A missing operator in a label is held as one term",
      `Quick,
      () => {
        let z = mk("(x y = 1)¦") |> perform(Zipper.init());
        switch (MakeTerm.from_zip_for_sem(z, ~root=Exp).term.term) {
        | Parens({
            term:
              Tuple([
                Labeled(
                  _,
                  { term: MultiHole([Exp({ term: MultiHole(_), _ })]), _ },
                  _,
                ),
              ]),
            _,
          }) =>
          ()
        | term => fail("label is " ++ Language.Exp.show_term(term))
        };
      },
    ),
  ];
};

/* === Selection Wrapping Tests ===
 * Test wrapping selected content in delimiters by typing the
 * opening delimiter with an active selection. */
let wrap_selection_tests = [
  /* --- Balanced delimiter wrapping (parens, brackets, braces) --- */
  test(
    ~name="Wrap single token in parens",
    ~acts=
      mk({|¦x + y|})
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Insert("(")],
    ~goal={|(§x¦) + y|},
  ),
  test(
    ~name="Wrap expression in parens via Select(All)",
    ~acts=mk({|¦1 + 2|}) @ [Action.Select(All)] @ [Action.Insert("(")],
    ~goal={|(§1 + 2¦)|},
  ),
  test(
    ~name="Wrap expression in square brackets via Select(All)",
    ~acts=mk({|¦1 + 2|}) @ [Action.Select(All)] @ [Action.Insert("[")],
    ~goal={|[§1 + 2¦]|},
  ),
  test(
    ~name="Wrap expression in curly braces via Select(All)",
    ~acts=mk({|¦1 + 2|}) @ [Action.Select(All)] @ [Action.Insert("{")],
    ~goal={|{§1 + 2¦}|},
  ),
  test(
    ~name="Wrap single operand via Term(Current)",
    ~acts=
      mk({|¦1 + 2|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("(")],
    ~goal={|(§1¦) + 2|},
  ),
  test(
    ~name="Wrap subexpression in parens",
    ~acts=
      mk({|1 + ¦2 * 3|})
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Insert("(")],
    ~goal={|1 + (§2¦) * 3|},
  ),
  test(
    ~name="Wrap in parens then unselect and type after",
    ~acts=
      mk({|¦x|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("(")]
      @ [Action.Unselect]
      @ string_to_ltr_actions(" + z"),
    ~goal={|(x + z¦)|},
  ),
  /* --- Quote wrapping (string, label, comment) --- */
  test(
    ~name="Wrap token in string quotes",
    ~acts=
      mk({|¦abc|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert({|"|})],
    ~goal={|"abc"¦|},
  ),
  test(
    ~name="Wrap token in backtick quotes",
    ~acts=
      mk({|¦abc|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("`")],
    ~goal={|`abc`¦|},
  ),
  test(
    ~name="Wrap token in comment delimiters",
    ~acts=
      mk({|¦abc|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("#")],
    ~goal={|?#(abc)#¦|},
  ),
  /* --- Quote wrapping validation (fallthrough to replacement) --- */
  test(
    ~name=
      "String wrap fails with embedded quote: falls through to replacement",
    ~acts=
      mk({|¦"hello"|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert({|"|})],
    ~goal={|"¦"|},
  ),
  /* --- Closing delimiter does NOT wrap (replaces selection) --- */
  test(
    ~name="Closing paren replaces selection, does not wrap",
    ~acts=
      mk({|¦x + y|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert(")")],
    ~goal={|?)¦ + y|},
  ),
  test(
    ~name="Closing bracket replaces selection, does not wrap",
    ~acts=
      mk({|¦x + y|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("]")],
    ~goal={|?]¦ + y|},
  ),
  /* --- Edge cases --- */
  test(
    ~name="Wrap empty hole in parens",
    ~acts=
      mk({|let x = ¦? in x|})
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Insert("(")],
    ~goal={|let x = (§?¦) in x|},
  ),
  test(
    ~name="Wrap parenthesized expression adds outer parens",
    ~acts=
      mk({|¦(1 + 2)|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("(")],
    ~goal={|(§(1 + 2)¦)|},
  ),
  test(
    ~name="Wrap multi-token selection in parens via token select",
    ~acts=
      mk({|¦x + y|})
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Select(Resize(Local(Right, ByToken)))]
      @ [Action.Insert("(")],
    ~goal={|(§x + y¦)|},
  ),
  test(
    ~name="Wrap single number in brackets",
    ~acts=
      mk({|¦42|}) @ [Action.Select(Term(Current))] @ [Action.Insert("[")],
    ~goal={|[§42¦]|},
  ),
  test(
    ~name="Double wrap: parens then brackets",
    ~acts=
      mk({|¦x|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("(")]
      @ [Action.Insert("[")],
    ~goal={|([§x¦])|},
  ),
  test(
    ~name="Wrap string literal in parens",
    ~acts=
      mk({|¦"hello"|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("(")],
    ~goal={|(§"hello"¦)|},
  ),
  test(
    ~name="Wrap in pattern context",
    ~acts=
      mk({|let ¦x = 1 in x|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("(")],
    ~goal={|let (§x¦) = 1 in x|},
  ),
  test(
    ~name="Backtick wrap fails on backtick content: falls through",
    ~acts=
      mk({|¦abc|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("`")]
      @ [Action.Select(Term(Current))]
      @ [Action.Insert("`")],
    ~goal={|`¦`|},
  ),
  test(
    ~name="Left-focused selection wraps correctly",
    ~acts=
      mk({|x + y¦|})
      @ [Action.Select(Resize(Local(Left, ByToken)))]
      @ [Action.Insert("(")],
    ~goal={|x + (§y¦)|},
  ),
];

let unwrap_quote_tests = [
  /* --- String unwrapping --- */
  test(
    ~name="Backspace string from right unwraps content",
    ~acts=mk({|"hello"¦|}) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|hello¦|},
  ),
  test(
    ~name="Delete string from left unwraps content",
    ~acts=mk({|¦"hello"|}) @ [Action.Destruct(Local(Right, ByChar))],
    ~goal={|hello¦|},
  ),
  test(
    ~name="Backspace empty string just deletes",
    ~acts=mk({|""¦|}) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|¦?|},
  ),
  test(
    ~name="Single char string unwraps",
    ~acts=mk({|"a"¦|}) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|a¦|},
  ),
  /* --- Backtick label unwrapping --- */
  test(
    ~name="Backspace backtick label unwraps",
    ~acts=mk({|`abc`¦|}) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|abc¦|},
  ),
  /* --- Comments have no automatic partner. --- */
  test(
    ~name="Delete just the opening hash",
    ~acts=mk({|¦#(stuff)#|}) @ [Action.Destruct(Local(Right, ByChar))],
    ~goal={|¦(stuff)#|},
  ),
  /* --- Context preservation --- */
  test(
    ~name="Unwrap string in expression context",
    ~acts=mk({|x + "hello"¦|}) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|x + hello¦|},
  ),
  test(
    ~name="Unwrap string in let binding",
    ~acts=
      mk({|let x = "hello"¦ in x|})
      @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|let x = hello¦ in x|},
  ),
  /* --- Content re-parses as code --- */
  test(
    ~name="Unwrap string with spaces produces separate tokens",
    ~acts=mk({|"hello world"¦|}) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|hello ~world¦|},
  ),
  test(
    ~name="Unwrap string with operators re-parses as expression",
    ~acts=mk({|"1 + 2"¦|}) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|1 + 2¦|},
  ),
  /* --- Inner boundary deletion --- */
  test(
    ~name="Backspace at opening delimiter boundary unwraps",
    ~acts=
      mk({|¦"hello"|}) @ mv_r(1) @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|hello¦|},
  ),
  test(
    ~name="Delete at closing delimiter boundary unwraps",
    ~acts=
      mk({|"hello"¦|}) @ mv_l(1) @ [Action.Destruct(Local(Right, ByChar))],
    ~goal={|hello¦|},
  ),
  /* --- Roundtrip with wrapping --- */
  test(
    ~name="Wrap then unwrap is identity",
    ~acts=
      mk({|¦abc|})
      @ [Action.Select(Term(Current))]
      @ [Action.Insert({|"|})]
      @ [Action.Destruct(Local(Left, ByChar))],
    ~goal={|abc¦|},
  ),
];

/* --- Comment Toggle tests --- */
let comment_toggle_tests = [
  /* Single line commenting */
  test(
    ~name="Comment a code line",
    ~acts=mk({|¦hello|}) @ [Action.ToggleLineComment],
    ~goal={|§# hello?¦|},
  ),
  test(
    ~name="Comment an expression",
    ~acts=mk({|¦1 + 2|}) @ [Action.ToggleLineComment],
    ~goal={|§# 1 + 2?¦|},
  ),
  test(
    ~name="Comment with caret in middle of line",
    ~acts=mk({|he¦llo|}) @ [Action.ToggleLineComment],
    ~goal={|§# hello?¦|},
  ),
  /* An empty row takes a marker */
  test(
    ~name="Toggle empty line",
    ~acts=mk({|¦|}) @ [Action.ToggleLineComment],
    ~goal={|§# ?¦|},
  ),
  /* Roundtrip: comment then uncomment */
  test(
    ~name="Roundtrip: comment then uncomment identifier",
    ~acts=
      mk({|¦hello|})
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
    ~goal={|¦hello|},
  ),
  test(
    ~name="Roundtrip: comment then uncomment expression",
    ~acts=
      mk({|¦1 + 2|})
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
    ~goal={|¦1 + 2|},
  ),
  test(
    ~name="Roundtrip: comment then uncomment with caret in middle",
    ~acts=
      mk({|he¦llo|})
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
    ~goal={|he¦llo|},
  ),
  /* Single line in multiline context */
  test(
    ~name="Comment second line only",
    ~acts=
      mk({|x¦|})
      @ string_to_ltr_actions("\n")
      @ string_to_ltr_actions("y")
      @ [Action.ToggleLineComment],
    ~goal="x\n§# y¦",
  ),
  test(
    ~name="Comment second line roundtrip",
    ~acts=
      mk({|x¦|})
      @ string_to_ltr_actions("\n")
      @ string_to_ltr_actions("y")
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
    ~goal="x\n~y¦",
  ),
  /* Multi-line with selection: comment all lines */
  test(
    ~name="Multi: select all and comment two lines",
    ~acts=
      mk({|x¦|})
      @ string_to_ltr_actions("\n")
      @ string_to_ltr_actions("y")
      @ [Action.Select(All)]
      @ [Action.ToggleLineComment],
    ~goal="§# x\n# y?¦",
  ),
  /* Multi-line: select one line and comment */
  test(
    ~name="Multi: select line 2 and comment",
    ~acts=
      mk({|x¦|})
      @ string_to_ltr_actions("\n")
      @ string_to_ltr_actions("y")
      @ [Action.Select(Resize(Line(Left)))]
      @ [Action.ToggleLineComment],
    ~goal="x\n§# y¦",
  ),
  /* Multi-line: mixed rows all take a marker */
  test(
    ~name="Multi: mixed code and block",
    ~acts=
      mk({|x¦|})
      @ string_to_ltr_actions("\n")
      @ string_to_ltr_actions("#(y)#")
      @ [Action.Select(All)]
      @ [Action.ToggleLineComment],
    ~goal="§# x\n# #(y)#?¦",
  ),
  /* Multi-line roundtrip */
  test(
    ~name="Multi: comment all then uncomment all",
    ~acts=
      mk({|x¦|})
      @ string_to_ltr_actions("\n")
      @ string_to_ltr_actions("y")
      @ [Action.Select(All)]
      @ [Action.ToggleLineComment]
      @ [Action.Select(All)]
      @ [Action.ToggleLineComment],
    ~goal="§x\n~y¦",
  ),
];

/* Collect (token, sort) pairs from all tiles in a segment, recursively */
let rec tile_sorts_of_seg = (seg: Segment.t): list((string, Sort.t)) =>
  List.concat_map(~f=tile_sorts_of_piece, seg)
and tile_sorts_of_piece = (p: Piece.t): list((string, Sort.t)) =>
  switch (p) {
  | Tile(t) =>
    let label_sorts =
      List.map(~f=tok => (tok, Tile.mold(t).out), Tile.label(t));
    let child_sorts = List.concat_map(~f=tile_sorts_of_seg, t.children);
    label_sorts @ child_sorts;
  | Projector({ syntax, _ }) => tile_sorts_of_piece(syntax)
  | Grout(_)
  | Secondary(_) => []
  };

let tile_sorts_of_zip = (z: Zipper.t): list((string, Sort.t)) =>
  tile_sorts_of_seg(Zipper.zip(z));

let show_tile_sorts = (sorts: list((string, Sort.t))): string =>
  sorts
  |> List.map(~f=((tok, sort)) => tok ++ ":" ++ Sort.show(sort))
  |> String.concat(~sep=" ");

/* Test that molds match between fresh typing and comment roundtrip */
let remold_test = (~name, ~fresh_acts, ~roundtrip_acts) =>
  test_case(
    name,
    `Quick,
    () => {
      let fresh_z = fresh_acts |> perform(Zipper.init());
      let roundtrip_z = roundtrip_acts |> perform(Zipper.init());
      let fresh_str = show_tile_sorts(tile_sorts_of_zip(fresh_z));
      let roundtrip_str = show_tile_sorts(tile_sorts_of_zip(roundtrip_z));
      check(
        testable(Fmt.string, String.equal),
        name,
        fresh_str,
        roundtrip_str,
      );
    },
  );

let comment_remold_tests = [
  /* Single-line let roundtrip */
  remold_test(
    ~name="Molds: single-line let roundtrip",
    ~fresh_acts=mk({|¦let a = 1 in a|}),
    ~roundtrip_acts=
      mk({|¦let a = 1 in a|})
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
  ),
  /* Multi-line let: comment/uncomment first line */
  remold_test(
    ~name="Molds: multi-line let roundtrip line 1",
    ~fresh_acts=mk({|let a =
1
in a¦|}),
    ~roundtrip_acts=
      mk({|let a =
1
in a¦|})
      @ [Action.Move(Start)]
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
  ),
  /* Annotated let roundtrip */
  remold_test(
    ~name="Molds: annotated let roundtrip",
    ~fresh_acts=mk({|¦let a : (Int) = 1 in a|}),
    ~roundtrip_acts=
      mk({|¦let a : (Int) = 1 in a|})
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
  ),
];

/* Additional comment toggle coverage */
let comment_toggle_extra_tests = [
  /* Uncomment a manually-typed comment */
  test(
    ~name="Uncomment manually typed comment",
    ~acts=mk({|¦# hello|}) @ [Action.ToggleLineComment],
    ~goal={|§hello¦|},
  ),
  /* Mixed single line (code + comment) */
  test(
    ~name="Mixed single line gets a marker",
    ~acts=mk({|x ¦#(hello)#|}) @ [Action.ToggleLineComment],
    ~goal={|§# x #(hello)#?¦|},
  ),
  /* Multi-shard tile: comment then branch of if-then-else */
  test(
    ~name="Comment then branch of if-then-else",
    ~acts=
      mk({|if true
then 1
else 2¦|})
      @ [Action.Move(Start)]
      @ [Action.Move(Vertical(Down, ByChar))]
      @ [Action.ToggleLineComment],
    ~goal="if true\n§# then 1¦\nelse 2",
  ),
  /* Multi-shard tile roundtrip */
  test(
    ~name="If-then-else roundtrip then branch",
    ~acts=
      mk({|if true
then 1
else 2¦|})
      @ [Action.Move(Start)]
      @ [Action.Move(Vertical(Down, ByChar))]
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
    ~goal="if true\n¦then 1\nelse 2",
  ),
  /* Multi-line with empty line in between */
  test(
    ~name="Comment with empty line between",
    ~acts=
      mk({|x¦|})
      @ string_to_ltr_actions("\n\n")
      @ string_to_ltr_actions("y")
      @ [Action.Select(All)]
      @ [Action.ToggleLineComment],
    ~goal="§# x\n# \n# y?¦",
  ),
];

/* Ancestor.sort fix: molds preserved in non-comment contexts */
let ancestor_sort_tests = [
  /* Deleting = from let preserves Pat mold on a */
  remold_test(
    ~name="Molds: delete = from let preserves Pat",
    ~fresh_acts=mk({|let a ¦1 in a|}),
    ~roundtrip_acts=
      mk({|let a =¦ 1 in a|}) @ [Action.Destruct(Local(Left, ByChar))],
  ),
  /* type...=...in roundtrip preserves TPat mold */
  remold_test(
    ~name="Molds: type alias roundtrip line 1",
    ~fresh_acts=mk({|type t =
Int
in 1¦|}),
    ~roundtrip_acts=
      mk({|type t =
Int
in 1¦|})
      @ [Action.Move(Start)]
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
  ),
  /* If-then-else roundtrip preserves Exp molds */
  remold_test(
    ~name="Molds: if-then-else roundtrip then line",
    ~fresh_acts=mk({|if true
then 1
else 2¦|}),
    ~roundtrip_acts=
      mk({|if true
then 1
else 2¦|})
      @ [Action.Move(Start)]
      @ [Action.Move(Vertical(Down, ByChar))]
      @ [Action.ToggleLineComment]
      @ [Action.ToggleLineComment],
  ),
];

let sel_r_token = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Right, ByToken))));

let cross_boundary_paste_tests = [
  /* Select `comparison = (0` from `let comparison = (0 == 0) in comparison`,
   * cutting the `=` shard out of the let form and the `(` out of parens.
   * After paste, both should be structurally restored. */
  test_case(
    "Cut-paste spanning = delimiter in let: structural integrity",
    `Quick,
    () => {
      let z =
        mk({|let ¦comparison = (0 == 0) in comparison|})
        |> perform(Zipper.init());
      let z = perform(z, sel_r_token(6));
      let clipboard =
        Printer.of_segment(~holes=convex_char, z.selection.content);
      let z = perform(z, [Cut, Paste(clipboard)]);
      let seg = Zipper.unselect_and_zip(z);
      let inc = Segment.incomplete_tiles(seg);
      check(
        Alcotest.int,
        "no incomplete tiles (labels: "
        ++ String.concat(
             ~sep="; ",
             List.map(
               ~f=(t: Tile.t) => String.concat(~sep=",", Tile.label(t)),
               inc,
             ),
           )
        ++ ")",
        0,
        List.length(inc),
      );
    },
  ),
];

/* Test that wrapping a selection across a tile boundary doesn't cause
 * stack overflow. Scenario: (§1)¦ + Insert("(") produces orphan shards
 * from the original (...) tile at different nesting levels. Without the
 * fix, duplicate IDs cause infinite recursion in the elaborator. */
let wrap_calculate_test = [
  test_case(
    "Wrap across tile boundary: no stack overflow in statics",
    `Quick,
    () => {
      let acts =
        mk({|(1)¦|})
        @ [
          Action.Select(Resize(Local(Left, ByToken))),
          Action.Select(Resize(Local(Left, ByToken))),
          Action.Insert("("),
        ];
      let z = perform(Zipper.init(), acts);
      let _statics =
        CachedStatics.init(
          ~settings=Language.CoreSettings.on,
          ~stitch=x => x,
          ~is_dynamic_term=false,
          z,
        );
      check(testable(Fmt.string, String.equal), "ok", "ok", "ok");
    },
  ),
];

/* Test helpers for char-level selection */
let sel_r = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Right, ByChar))));

let sel_l = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Left, ByChar))));

let sel_l_token = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Left, ByToken))));

let char_selection_tests = [
  /* A hash starts a line note. Typing another hash over a selection
     wraps it in a block. In either direction the missing operand
     still belongs immediately after =, before the trailing note. */
  test(
    ~name=
      "Wrap the selection in a note after selecting through the following hole",
    ~acts=
      mk({|x=¦|})
      @ [Insert("#")]
      @ sel_r(1)
      @ [Select(Resize(Line(Right))), Insert("#")],
    ~goal={|x=?##( )#¦|},
  ),
  test(
    ~name=
      "Wrap the selection in a note after selecting back through the operand",
    ~acts=mk({|x=1¦|}) @ [Insert("#")] @ sel_l(2) @ [Insert("#")],
    ~goal={|x=?#(1#)#¦|},
  ),
  test_case(
    "Word, line and document selection start inside a token",
    `Quick,
    () => {
      let z = mk_zipper("a¦bc");
      let check_range = (m, expected) =>
        check(
          string,
          expected,
          expected,
          printer(perform(z, [Select(Resize(m))])),
        );
      List.iter(Action.[Start, Line(Left), Local(Left, ByToken)], ~f=m =>
        check_range(m, "¦a§bc")
      );
      List.iter(Action.[End, Line(Right), Local(Right, ByToken)], ~f=m =>
        check_range(m, "a§bc¦")
      );
      check(
        string,
        "select all",
        "§abc¦",
        printer(perform(z, [Select(Resize(Start)), Select(All)])),
      );
    },
  ),
  test_case(
    "a new point range starts afresh, even from inside another token",
    `Quick,
    () => {
      let range = (a, b) =>
        Action.Select(
          PointToPoint((
            Point.mk(~row=0, ~col=a),
            Point.mk(~row=0, ~col=b),
          )),
        );
      let z = mk_zipper("alpha + bravo¦");
      List.iter([range(8, 12), range(12, 8), range(10, 11)], ~f=first =>
        List.iter(
          [range(1, 3), range(3, 1)],
          ~f=second => {
            let selected = perform(z, [first, second]);
            check(
              testable(Fmt.string, String.equal),
              "copied",
              "lp",
              Printer.copied(~shown=false, selected).text,
            );
            check(
              testable(Fmt.string, String.equal),
              "cut",
              "a¦ha + bravo",
              printer(perform(selected, [Cut])),
            );
          },
        )
      );
      ignore(
        perform(
          mk_zipper("if true then else ¦"),
          [range(13, 17), range(10, 7), Insert("{")],
        ),
      );
    },
  ),
  test_case(
    "Reversing a line selection keeps its anchor inside then",
    `Quick,
    () => {
      let line = d => Action.Select(Resize(Line(d)));
      let expect = (z, text) => check(string, text, text, printer(z));
      let reverse = (start, left, right) => {
        let z = perform(start, sel_l(1) @ [line(Left)]);
        expect(z, "¦" ++ left ++ "§" ++ right);
        List.iter(
          [z, perform(z, [Format(Spacing)])],
          ~f=z => {
            let z = perform(z, [line(Right)]);
            expect(z, left ++ "§" ++ right ++ "¦");
            expect(
              perform(z, [Destruct(Local(Left, ByChar))]),
              left ++ "¦?",
            );
          },
        );
      };
      let typed = mk_zipper("if true then else 1¦");
      reverse(
        perform(typed, [move_point(~col=10, ())]),
        "if true th",
        "en? else 1",
      );
      let tab = perform(mk_zipper("if true¦ else 1"), [Put_down]);
      reverse(perform(tab, mv_l_char(1)), "if true the", "n? else 1");
    },
  ),
  /* A. Intra-token selections */
  test(
    ~name="Select 1 char right from start of identifier",
    ~acts=mk({|¦hello|}) @ sel_r(1),
    ~goal={|§h¦ello|},
  ),
  test(
    ~name="Select 2 chars right from start of identifier",
    ~acts=mk({|¦hello|}) @ sel_r(2),
    ~goal={|§he¦llo|},
  ),
  test(
    ~name="Select entire single-char token",
    ~acts=mk({|¦1 + 2|}) @ sel_r(1),
    ~goal={|§1¦ + 2|},
  ),
  test(
    ~name="Select single-char token then space",
    ~acts=mk({|¦1 + 2|}) @ sel_r(2),
    ~goal={|§1 ¦+ 2|},
  ),
  test(
    ~name="Select across multiple single-char tokens",
    ~acts=mk({|¦1 + 2|}) @ sel_r(5),
    ~goal={|§1 + 2¦|},
  ),
  /* B. Starting from Inner caret */
  test(
    ~name="Select 1 char right from inner caret",
    ~acts=mk({|he¦llo|}) @ sel_r(1),
    ~goal={|he§l¦lo|},
  ),
  test(
    ~name="Select 2 chars right from inner caret",
    ~acts=mk({|he¦llo|}) @ sel_r(2),
    ~goal={|he§ll¦o|},
  ),
  test(
    ~name="Select 1 char left from inner caret",
    ~acts=mk({|hel¦lo|}) @ sel_l(1),
    ~goal={|he¦l§lo|},
  ),
  test(
    ~name="Select by token left extends a selection whose caret is Inner",
    ~acts=
      mk({|foo hel¦lo|})
      @ sel_l(1)
      @ [Select(Resize(Local(Left, ByToken)))],
    ~goal={|foo ~¦hel§lo|},
  ),
  test(
    ~name="Select by token left from an Inner caret with empty selection",
    ~acts=mk({|foo hel¦lo|}) @ [Select(Resize(Local(Left, ByToken)))],
    ~goal={|foo ~¦hel§lo|},
  ),
  /* The line ends past the word the caret is in */
  test(
    ~name="Select to line start from inside its first word",
    ~acts=
      mk("let x = 1 in\nhel¦lo")
      @ sel_r(1)
      @ [Select(Resize(Line(Left)))],
    ~goal="let x = 1 in\n¦hel§lo",
  ),
  test(
    ~name="Select to line start back to inside its first word",
    ~acts=
      mk("let x = 1 in\nhello¦")
      @ sel_l(2)
      @ [Select(Resize(Line(Left)))],
    ~goal="let x = 1 in\n¦hello§",
  ),
  test(
    ~name="Select to line end from inside its last word",
    ~acts=
      mk("if hel¦lo\nthen 1 else 2")
      @ sel_r(1)
      @ [Select(Resize(Line(Right)))],
    ~goal="if hel§lo¦\nthen 1 else 2",
  ),
  test(
    ~name="Delete to line start from inside its first word",
    ~acts=mk("let x = 1 in\nhel¦lo + 1") @ [Destruct(Line(Left))],
    ~goal="let x = 1 in\n¦lo + 1",
  ),
  test(
    ~name="Delete to line start from inside the program's first word",
    ~acts=mk("hel¦lo + 1") @ [Destruct(Line(Left))],
    ~goal="¦lo + 1",
  ),
  /* Extending moves only the focus: the starting point stays put, even
   * when the focus crosses it within one token. */
  test(
    ~name="Select by token left across a starting point in the same token",
    ~acts=mk({|foo hel¦lo|}) @ sel_r(1) @ sel_l_token(1),
    ~goal={|foo ~¦hel§lo|},
  ),
  test(
    ~name="Select by token right across a starting point in the same token",
    ~acts=mk({|foo hel¦lo|}) @ sel_l(1) @ sel_r_token(1),
    ~goal={|foo ~hel§lo¦|},
  ),
  test(
    ~name="Select by token left back over several tokens, then across",
    ~acts=
      mk({|let he¦llo = 1 in hello|})
      @ sel_r(1)
      @ sel_r_token(3)
      @ sel_l_token(3),
    ~goal={|let ¦he§llo = 1 in hello|},
  ),
  test(
    ~name="Select by token right back over several tokens, then across",
    ~acts=
      mk({|let hel¦lo = 1 in hello|})
      @ sel_l(1)
      @ sel_l_token(3)
      @ sel_r_token(3),
    ~goal={|let hel§lo¦ = 1 in hello|},
  ),
  /* The selection takes in every delimiter of the let */
  test(
    ~name="Select by token left from the end of a let that holds the start",
    ~acts=
      mk({|l¦et x = 1 in x|}) @ sel_r(1) @ sel_r_token(9) @ sel_l_token(1),
    ~goal={|l§et x = 1 ¦in x|},
  ),
  test(
    ~name="Select by token left from inside the last delimiter of a let",
    ~acts=mk({|let x = 1 i¦n x|}) @ sel_l(1) @ sel_l_token(8),
    ~goal={|¦let x = 1 i§n x|},
  ),
  test(
    ~name="Toggle focus with the start inside the last delimiter of a let",
    ~acts=
      mk({|let x = 1 i¦n x|})
      @ sel_l(1)
      @ sel_l_token(8)
      @ [Select(ToggleFocus)],
    ~goal={|§let x = 1 i¦n x|},
  ),
  test(
    ~name="Shrink by char after toggling focus on all of a let",
    ~acts=
      mk({|l¦et x = 1 in x|})
      @ sel_r(1)
      @ sel_r_token(9)
      @ [Select(ToggleFocus)]
      @ sel_r(1),
    ~goal={|le¦t x = 1 in§ x|},
  ),
  test(
    ~name="Deleting from inside a let to its end keeps the unselected letter",
    ~acts=
      mk({|l¦et x = 1 in x|})
      @ sel_r(1)
      @ sel_r_token(9)
      @ [Destruct(Local(Left, ByChar))],
    ~goal={|l¦~ x|},
  ),
  test(
    ~name="Deleting back from inside a let's end keeps the unselected letter",
    ~acts=
      mk({|let x = 1 i¦n x|})
      @ sel_l(1)
      @ sel_l_token(8)
      @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦n~ x|},
  ),
  test(
    ~name="Shrink by char from the end of a let selected whole",
    ~acts=mk({|¦let x = 1 in x|}) @ sel_r_token(9) @ sel_l(1),
    ~goal={|§let x = 1 i¦n x|},
  ),
  test(
    ~name="Toggle focus with nothing selected leaves the caret in its token",
    ~acts=mk({|foo hel¦lo|}) @ [Select(ToggleFocus)] @ sel_r(1),
    ~goal={|foo ~hel§l¦o|},
  ),
  test(
    ~name="Setting the focus side keeps both ends of a char selection",
    ~acts=mk({|foo hel¦lo|}) @ sel_r(1) @ [Select(SetFocus(Left))],
    ~goal={|foo ~hel¦l§o|},
  ),
  /* C. Grow then shrink (round-trip) */
  test(
    ~name="Grow right 2 then shrink left 2 returns to start",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ sel_l(2),
    ~goal={|he¦llo|},
  ),
  test(
    ~name="Grow right 1 then shrink left 1 returns to start",
    ~acts=mk({|¦hello|}) @ sel_r(1) @ sel_l(1),
    ~goal={|¦hello|},
  ),
  /* D. Cross-token selections */
  test(
    ~name="Select across token boundary right (single char tokens)",
    ~acts=mk({|1¦ + 2|}) @ sel_r(3),
    ~goal={|1§ + ¦2|},
  ),
  test(
    ~name="Select 1 char right from middle of 'hello' (check anchor pos)",
    ~acts=mk({|hel¦lo|}) @ sel_r(1),
    ~goal={|hel§l¦o|},
  ),
  test(
    ~name="Select across token boundary right (multi-char tokens)",
    ~acts=mk({|le¦t x = 1 in x|}) @ sel_r(3),
    ~goal={|le§t x¦ = 1 in x|},
  ),
  test(
    ~name="Select left across token boundary",
    ~acts=mk({|let x = 12¦34 in x|}) @ sel_l(4),
    ~goal={|let x ¦= 12§34 in x|},
  ),
  /* E. Grow then shrink (round-trip) */
  test(
    ~name="Grow right 3 then shrink left 1",
    ~acts=mk({|he¦llo|}) @ sel_r(3) @ sel_l(1),
    ~goal={|he§ll¦o|},
  ),
  test(
    ~name="Grow right across token boundary then shrink",
    ~acts=mk({|1¦ + 2|}) @ sel_r(3) @ sel_l(1),
    ~goal={|1§ +¦ 2|},
  ),
  test(
    ~name="Grow left then shrink right to empty",
    ~acts=mk({|hel¦lo|}) @ sel_l(2) @ sel_r(2),
    ~goal={|hel¦lo|},
  ),
  test(
    ~name="Grow right then shrink right completely",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ sel_l(2),
    ~goal={|he¦llo|},
  ),
  /* F. Edge cases */
  test(
    ~name="Select over grout (single char, no inner)",
    ~acts=mk({|1 + ¦? + 2|}) @ sel_r(1),
    ~goal={|1 + §?¦ + 2|},
  ),
  test(
    ~name="Select at end of program going left",
    ~acts=mk({|hello¦|}) @ sel_l(1),
    ~goal={|hell¦o§|},
  ),
  test(
    ~name="Select at start of program going right",
    ~acts=mk({|¦hello|}) @ sel_r(1),
    ~goal={|§h¦ello|},
  ),
  test(
    ~name="Select entire token char by char right",
    ~acts=mk({|¦hello|}) @ sel_r(5),
    ~goal={|§hello¦|},
  ),
  test(
    ~name="Select entire token char by char left",
    ~acts=mk({|hello¦|}) @ sel_l(5),
    ~goal={|¦hello§|},
  ),
  test(
    ~name="Select single-char token (parens open)",
    ~acts=mk({|¦(1, 2)|}) @ sel_r(1),
    ~goal={|§(¦1, 2)|},
  ),
  /* G. Toggle focus and unselect with char selections */
  test(
    ~name="Toggle focus on intra-token selection",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ [Select(ToggleFocus)],
    ~goal={|he¦ll§o|},
  ),
  test(
    ~name="Toggle focus twice returns to original",
    ~acts=
      mk({|he¦llo|})
      @ sel_r(2)
      @ [Select(ToggleFocus), Select(ToggleFocus)],
    ~goal={|he§ll¦o|},
  ),
  test(
    ~name="Move left from char selection (to anchor)",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ [Move(Local(Left, ByChar))],
    ~goal={|he¦llo|},
  ),
  test(
    ~name="Move right from char selection (to focus)",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ [Move(Local(Right, ByChar))],
    ~goal={|hell¦o|},
  ),
  /* H. Destruct over char selections */
  test(
    ~name="Delete intra-token char selection",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ [Destruct(Local(Left, ByChar))],
    ~goal={|he¦o|},
  ),
  test(
    ~name="Backspace intra-token char selection",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ [Destruct(Local(Right, ByChar))],
    ~goal={|he¦o|},
  ),
  test(
    ~name="Delete entire token via char selection",
    ~acts=mk({|¦hello|}) @ sel_r(5) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦?|},
  ),
  test(
    ~name="Delete first char of token",
    ~acts=mk({|¦hello|}) @ sel_r(1) @ [Destruct(Local(Left, ByChar))],
    ~goal={|¦ello|},
  ),
  test(
    ~name="Delete last char of token",
    ~acts=mk({|hell¦o|}) @ sel_r(1) @ [Destruct(Local(Left, ByChar))],
    ~goal={|hell¦|},
  ),
  test(
    ~name="Delete intra-token left selection",
    ~acts=mk({|hel¦lo|}) @ sel_l(2) @ [Destruct(Local(Left, ByChar))],
    ~goal={|h¦lo|},
  ),
  /* I. Insert over char selections */
  test(
    ~name="Insert char over intra-token selection",
    ~acts=mk({|he¦llo|}) @ sel_r(2) @ [Insert("X")],
    ~goal={|heX¦o|},
  ),
  test(
    ~name="Insert char over entire token selection",
    ~acts=mk({|¦hello|}) @ sel_r(5) @ [Insert("X")],
    ~goal={|X¦|},
  ),
  /* J. Cross-token destruct and insert (piece-level, not char-level) */
  test(
    ~name="Delete cross-token piece-level selection (1+2)",
    ~acts=mk({|1¦ + 2|}) @ sel_r(3) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1¦2|},
  ),
  /* K. String literal edge cases */
  test(
    ~name="Select within string literal",
    ~acts=mk({|"he¦llo"|}) @ sel_r(2),
    ~goal={|"he§ll¦o"|},
  ),
  test(
    ~name="Select entire string content char by char",
    ~acts=mk({|"¦hello"|}) @ sel_r(5),
    ~goal={|"§hello¦"|},
  ),
  test(
    ~name="Select string including opening quote",
    ~acts=mk({|¦"hello"|}) @ sel_r(1),
    ~goal={|§"¦hello"|},
  ),
  test(
    ~name="Delete within string literal",
    ~acts=mk({|"he¦llo"|}) @ sel_r(2) @ [Destruct(Local(Left, ByChar))],
    ~goal={|"he¦o"|},
  ),
  /* L. Multi-delimiter tile selections */
  test(
    ~name="Select part of let keyword",
    ~acts=mk({|¦let x = 1 in x|}) @ sel_r(2),
    ~goal={|§le¦t x = 1 in x|},
  ),
  test(
    ~name="Select entire let keyword char by char",
    ~acts=mk({|¦let x = 1 in x|}) @ sel_r(3),
    ~goal={|§let¦ x = 1 in x|},
  ),
  test(
    ~name="Select part of in keyword",
    ~acts=mk({|let x = 1 i¦n x|}) @ sel_r(1),
    ~goal={|let x = 1 i§n¦ x|},
  ),
  /* M. Nested structures */
  test(
    ~name="Select within nested let keyword",
    ~acts=mk({|let x = (le¦t y = 1 in y) in x|}) @ sel_r(1),
    ~goal={|let x = (le§t¦ y = 1 in y) in x|},
  ),
  test(
    ~name="Select within number literal",
    ~acts=mk({|let x = 12¦345 in x|}) @ sel_r(2),
    ~goal={|let x = 12§34¦5 in x|},
  ),
  test(
    ~name="Delete within number literal",
    ~acts=
      mk({|let x = 12¦345 in x|})
      @ sel_r(2)
      @ [Destruct(Local(Left, ByChar))],
    ~goal={|let x = 12¦5 in x|},
  ),
  test(
    ~name="Insert over partial number literal",
    ~acts=mk({|let x = 12¦345 in x|}) @ sel_r(2) @ [Insert("9")],
    ~goal={|let x = 129¦5 in x|},
  ),
  /* N. Grow past token boundary then shrink back within token */
  test(
    ~name="Grow right 3, shrink left 1 (stays in token)",
    ~acts=mk({|he¦llo|}) @ sel_r(3) @ sel_l(1),
    ~goal={|he§ll¦o|},
  ),
  test(
    ~name="Grow left 3, shrink right 1 (stays in token)",
    ~acts=mk({|hel¦lo|}) @ sel_l(3) @ sel_r(1),
    ~goal={|h¦el§lo|},
  ),
  /* O. Copy text (selected_text_segment) */
  test_copy(
    ~name="Copy middle of token: ppl from apple",
    ~z=() => mk_zipper({|a§ppl¦e|}),
    ~expected="ppl",
  ),
  test_copy(
    ~name="Copy suffix of token: ple from apple",
    ~z=() => mk_zipper({|ap§ple¦|}),
    ~expected="ple",
  ),
  test_copy(
    ~name="Copy prefix of token: ap from apple",
    ~z=() => mk_zipper({|§ap¦ple|}),
    ~expected="ap",
  ),
  test_copy(
    ~name="Copy entire token: apple",
    ~z=() => mk_zipper({|§apple¦|}),
    ~expected="apple",
  ),
  test_copy(
    ~name="Copy single char from token: p from apple",
    ~z=() => mk_zipper({|a§p¦ple|}),
    ~expected="p",
  ),
  test_copy(
    ~name="Copy cross-token: partial let + space + x",
    ~z=() => mk_zipper({|l§et x¦ = 1 in x|}),
    ~expected="et x",
  ),
  test_copy(
    ~name="Copy whole token selection (anchor=Outer, caret=Outer)",
    ~z=() => mk_zipper({|§apple¦|}),
    ~expected="apple",
  ),
  test_copy(
    ~name="Copy middle of string literal: ll from \"hello\"",
    ~z=() => mk_zipper({|"he§ll¦o"|}),
    ~expected="ll",
  ),
  test_copy(
    ~name="Copy inside int literal: 45 from 123456",
    ~z=() => mk_zipper({|123§45¦6|}),
    ~expected="45",
  ),
  test_copy(
    ~name="Copy cross-token, both ends inside: t x = tr",
    ~z=() => mk_zipper({|le§t x = tr¦ue|}),
    ~expected="t x = tr",
  ),
  /* focus Left: the caret's offset is in the first piece, the anchor's
     in the last */
  test_case(
    "Copy cross-token backward, both ends inside: t x = tr",
    `Quick,
    () => {
      let z = mk_zipper({|le¦t x = tr§ue|});
      check(
        testable(Fmt.string, String.equal),
        "focus",
        "Left",
        Direction.show(z.selection.focus),
      );
      check(
        testable(Fmt.string, String.equal),
        "clipboard",
        "t x = tr",
        Printer.copied(~holes=convex_char, ~shown=false, z).text,
      );
    },
  ),
  test_copy(
    ~name="Copy cross-token ending inside string: x ++ \"wo",
    ~z=() => mk_zipper({|§x ++ "wo¦rld"|}),
    ~expected={|x ++ "wo|},
  ),
  test_copy(
    ~name="Copy emoji inside string literal (multi-codepoint char)",
    ~z=() => mk_zipper({|"§😀¦"|}),
    ~expected={|😀|},
  ),
  test_copy(
    ~name="Copy ascii char before emoji in string",
    ~z=() => mk_zipper({|"§a¦😀"|}),
    ~expected="a",
  ),
  /* Indentation is real space pieces: printing adds nothing on top. */
  test_case(
    "Copy multi-line selection keeps its indentation",
    `Quick,
    () => {
      let text = "let x =\n  1\nin x";
      check(
        testable(Fmt.string, String.equal),
        "clipboard",
        text,
        copied_text(parse_zipper("§" ++ text ++ "¦")),
      );
    },
  ),
  test_case(
    "Copy nested multi-line selection keeps its indentation",
    `Quick,
    () => {
      let text = "let x =\n  let y =\n    1\n  in y\nin x";
      check(
        testable(Fmt.string, String.equal),
        "clipboard",
        text,
        copied_text(parse_zipper("§" ++ text ++ "¦")),
      );
    },
  ),
  test_case(
    "Copy selection starting mid-line keeps later lines' indentation",
    `Quick,
    () => {
      let before = "let x =\n  let y =\n    ";
      let selected = "1\n  in y\nin x";
      let after = "";
      check(
        testable(Fmt.string, String.equal),
        "clipboard",
        selected,
        copied_text(parse_zipper(before ++ "§" ++ selected ++ "¦" ++ after)),
      );
    },
  ),
  test_case(
    "Copy multi-line tuple keeps its indentation",
    `Quick,
    () => {
      let before = "let t = ";
      let selected = "(\n  1,\n  2\n)";
      let after = " in t";
      check(
        testable(Fmt.string, String.equal),
        "clipboard",
        selected,
        copied_text(parse_zipper(before ++ "§" ++ selected ++ "¦" ++ after)),
      );
    },
  ),
  test_case(
    "Copy multi-line module keeps its indentation",
    `Quick,
    () => {
      let before = "let m = ";
      let selected = "{\n  let x = 1;\n  let y = 2\n}";
      let after = " in m";
      check(
        testable(Fmt.string, String.equal),
        "clipboard",
        selected,
        copied_text(parse_zipper(before ++ "§" ++ selected ++ "¦" ++ after)),
      );
    },
  ),
  test_case(
    "Copy selection through a module starting mid-line",
    `Quick,
    () => {
      let before = "let m = {\n  let x = ";
      let selected = "1;\n  let y = 2\n} in m";
      let after = "";
      check(
        testable(Fmt.string, String.equal),
        "clipboard",
        selected,
        copied_text(parse_zipper(before ++ "§" ++ selected ++ "¦" ++ after)),
      );
    },
  ),
  test_case(
    "Probe text keeps the program's indentation",
    `Quick,
    () => {
      let z =
        perform(
          parse_zipper("let x =\n  ¦1\nin x"),
          [Probe(ToggleManual)],
        );
      check(
        testable(Fmt.string, String.equal),
        "probe text",
        "let x =\n  ⟦1⟧     ≡ ∅\nin x",
        ProbeText.of_zipper(~probe_map=Language.Sample.Map.empty, z),
      );
    },
  ),
  /* P. Cut and paste with char-level selections */
  test_case(
    "Cut and paste partial keyword (via Cut)",
    `Quick,
    () => {
      let z = mk_zipper({|§fu¦n x -> x|});
      let z = perform(z, [Cut, Paste("fu")]);
      let actual = printer(z);
      let expected = {|fu¦n x -> x|};
      /* Verify text round-trips AND internal state is clean */
      let bp = Zipper.local_missing_shards(z);
      let inc = Segment.incomplete_tiles(snd(z.relatives.siblings));
      check(testable(Fmt.string, String.equal), "text", expected, actual);
      check(Alcotest.int, "backpack empty", 0, List.length(bp));
      check(Alcotest.int, "no incomplete tiles", 0, List.length(inc));
    },
  ),
  test_case(
    "Cut and paste partial keyword (via Destruct)",
    `Quick,
    () => {
      let z = mk_zipper({|§fu¦n x -> x|});
      let z = perform(z, [Destruct(Local(Right, ByChar)), Paste("fu")]);
      let actual = printer(z);
      let expected = {|fu¦n x -> x|};
      let bp = Zipper.local_missing_shards(z);
      let inc = Segment.incomplete_tiles(snd(z.relatives.siblings));
      check(testable(Fmt.string, String.equal), "text", expected, actual);
      check(Alcotest.int, "backpack empty", 0, List.length(bp));
      check(Alcotest.int, "no incomplete tiles", 0, List.length(inc));
    },
  ),
  test(
    ~name="Unselect inside a word, then type",
    ~acts=mk({|let a¦bx = 1 in 2|}) @ sel_r(1) @ [Unselect, Insert("7")],
    ~goal={|let ab7¦x = 1 in 2|},
  ),
  test_case(
    "Probe with a selection that ends inside a word, then type",
    `Quick,
    () => {
      let z =
        perform(
          mk_zipper({|let a§b¦x = 1 in 2|}),
          [Probe(ToggleManual), Insert("7")],
        );
      check(
        string,
        "typed at the selection's end",
        "let ab7x = 1 in 2",
        Printer.of_segment(Zipper.unselect_and_zip(z)),
      );
    },
  ),
];

/* Paste over a selection (#2707). A paste replaces exactly the selected
   text, whichever path it takes: the segment cache (a matching copy), the
   FastParse splice, the typing-parser splice, or char-by-char typing.
   A char-level selection (an edge inside a token) must keep the token's
   unselected characters; a whole-piece selection's own edge tokens are
   not neighbors the pasted text can merge with. */

/* Mirror CodeEditable.copy_selection: the clipboard text of the selection,
   cached as a segment when nothing was trimmed */
let copy_selection = (z: Zipper.t): string => {
  let Printer.{ segment, text, is_whole } = Printer.copied(~shown=false, z);
  let ids = Segment.ids(segment);
  let has_probe =
    List.exists(z.refractors.manuals, ~f=((id, _)) =>
      List.mem(ids, id, ~equal=Id.equal)
    );
  if (is_whole && !has_probe) {
    Parser.set_segment_cache(Some(segment), text);
  };
  text;
};

/* Paste [text] after [acts], with the segment cache cold, or warm with
   [text] (as when it was just copied); the cache is set inside the test
   so other tests' copies cannot interfere. */
let paste_test = (~cache, ~name, ~acts, ~text, ~goal): test_case(_) =>
  test_case(
    name ++ (cache ? " (warm cache)" : " (cold cache)"),
    `Quick,
    () => {
      let z = perform(Zipper.init(), acts);
      if (cache) {
        Parser.set_segment_cache(Parser.to_segment(text, ~root=Exp), text);
      } else {
        Parser.segment_cache := None;
      };
      check(
        testable(Fmt.string, String.equal),
        name,
        goal,
        perform(z, [Paste(text)]) |> printer,
      );
    },
  );

let paste_both = (~name, ~acts, ~text, ~goal): list(test_case(_)) => [
  paste_test(~cache=false, ~name, ~acts, ~text, ~goal),
  paste_test(~cache=true, ~name, ~acts, ~text, ~goal),
];

let set_col = "let setCol(grove: Grove, col: Col, plant: Plant): Grove =";

let select_all_copy_paste = z0 => {
  let z1 = perform(z0, [Select(All)]);
  let clipboard = copy_selection(z1);
  let z2 = perform(z1, [Paste(StringUtil.trim_leading(clipboard))]);
  /* Paste re-indents the pasted region (known: it also re-indents the
     `update` case arms, out of scope for #2707, see #2708), so compare
     the lines' content rather than the exact text */
  let lines = z =>
    MarkerParse.to_text(z)
    |> String.split(~on='\n')
    |> List.map(~f=String.strip);
  let rec after = (l: string) =>
    fun
    | [x, y, ..._] when String.equal(x, l) => Some(y)
    | [_, ...rest] => after(l, rest)
    | [] => None;
  check(
    option(string),
    "the setCol stub's hole stays on its own line",
    Some("¿"),
    after(set_col, lines(z2)),
  );
  check(list(string), "same lines", lines(z0), lines(z2));
};

/* boundary_merges on a char-level selection: Perform normalizes first, so
   this guard is only reachable by calling it directly */
let boundary_merges_char_selection = () => {
  let z = perform(Zipper.init(), mk({|foo¦bar|}) @ sel_r(3));
  check(bool, "char selection merges", true, Parser.boundary_merges("1", z));
  check(
    bool,
    "whole-piece selection does not",
    false,
    Parser.boundary_merges(
      "1 +",
      perform(Zipper.init(), mk({|x = ¦foo + bar|}) @ sel_r(3)),
    ),
  );
};

let paste_over_selection_tests =
  [
    test_case(
      "Crop Plotter: select all, copy, paste keeps the stub", `Quick, () =>
      select_all_copy_paste(AtOnce.zipper(set_col ++ "\n  ¿\nin setCol"))
    ),
    /* Building the entire lesson and checking it on each edit takes a second. */
    test_case(
      "Crop Plotter: select all, copy, paste keeps the program", `Slow, () =>
      select_all_copy_paste(
        OneLessonPage.lesson("Probes / Task - Crop Plotter").your_impl,
      )
    ),
    test_case(
      "boundary_merges treats a char selection as a merge",
      `Quick,
      boundary_merges_char_selection,
    ),
  ]
  /* Char-level selections: the unselected rest of the word survives */
  @ paste_both(
      ~name="Paste over the end of a word",
      ~acts=mk({|foo¦bar|}) @ sel_r(3),
      ~text="qux",
      ~goal={|fooqux¦|},
    )
  @ paste_both(
      ~name="Paste over the start of a word",
      ~acts=mk({|foo¦bar|}) @ sel_l(3),
      ~text="qux",
      ~goal={|qux¦bar|},
    )
  @ paste_both(
      ~name="Paste over the end of a bound word",
      ~acts=mk({|let foobar = 1 in foo¦bar|}) @ sel_r(3),
      ~text="baz",
      ~goal={|let foobar = 1 in foobaz¦|},
    )
  @ paste_both(
      ~name="Paste over the middle of a word",
      ~acts=mk({|fo¦obar|}) @ sel_r(2),
      ~text="x",
      ~goal={|fox¦ar|},
    )
  /* The unfinished let rules out the faster ways to paste */
  @ paste_both(
      ~name="Paste text starting with a bracket over a word",
      ~acts=mk({|let x = ¦12|}) @ sel_r(2),
      ~text="(1 + zz)",
      ~goal={|let x = (1 + zz)¦|},
    )
  @ paste_both(
      ~name="Paste over part of a string literal's text",
      ~acts=mk({|"he¦llo"|}) @ sel_r(2),
      ~text="x",
      ~goal={|"hex¦o"|},
    )
  @ paste_both(
      ~name="Paste non-merging text over a selection from inside a word",
      ~acts=mk({|foob¦ar + baz|}) @ sel_r(8),
      ~text="(1 + 2)",
      ~goal={|foob(1 + 2)¦|},
    )
  /* Selection starting inside a keyword shard */
  @ paste_both(
      ~name="Paste over a selection starting inside a keyword",
      ~acts=mk({|le¦t x = 1 in x|}) @ sel_r(4),
      ~text="y",
      ~goal={|ley¦= 1 in x|},
    )
  /* Clipboards the splice path rejects (unbalanced) or that span lines,
     pasted over a char-level selection */
  @ paste_both(
      ~name="Paste unbalanced text over a char selection",
      ~acts=mk({|foo¦bar + 1|}) @ sel_r(3),
      ~text="(1 +",
      ~goal={|foo(1 +¦? + 1|},
    )
  @ paste_both(
      ~name="Paste multi-line text over a char selection",
      ~acts=mk({|foo¦bar + 1|}) @ sel_r(3),
      ~text="1 +\n2",
      ~goal="foo1 +\n2¦ + 1",
    )
  /* No selection */
  @ paste_both(
      ~name="Paste with no selection",
      ~acts=mk({|1 + ¦|}),
      ~text="2 * 3",
      ~goal={|1 + 2 * 3¦|},
    )
  @ paste_both(
      ~name="Paste with no selection merging into the word on the left",
      ~acts=mk({|foo¦|}),
      ~text="bar",
      ~goal={|foobar¦|},
    )
  /* Whole-word selections: the selection's edge words are replaced, not
     merged with */
  @ paste_both(
      ~name="Paste over a whole word",
      ~acts=mk({|let x = ¦foo + bar in x|}) @ sel_r(3),
      ~text="baz",
      ~goal={|let x = baz¦ + bar in x|},
    )
  @ paste_both(
      ~name="Paste over whole words spanning an operator",
      ~acts=mk({|let x = ¦foo + bar in x|}) @ sel_r(9),
      ~text="qux",
      ~goal={|let x = qux¦ in x|},
    )
  @ paste_both(
      ~name="Select all, paste the same word back",
      ~acts=mk({|foo¦|}) @ [Select(All)],
      ~text="foo",
      ~goal={|foo¦|},
    );

/* Regression tests for Inner-caret/multi-shard interactions: shift-
 * arrow extension and plain-arrow break-out from positions inside the
 * shards of multi-delimiter tiles (let-in, case-end, if-then-else). */
let multi_delim_selection_bug_tests = [
  /* Bug A: shift+right from Inner(n) of a multi-shard tile's shard
   * over-selects because pre-fix max_idx was read from the whole tile
   * (token_of=None → 0) rather than the shard. */
  test(
    ~name="Bug A1: shift+right from Inner(0) of 'let' selects 1 char (e)",
    ~acts=mk({|l¦et x = 1 in x|}) @ sel_r(1),
    ~goal={|l§e¦t x = 1 in x|},
  ),
  test(
    ~name="Bug A2: shift+right from Inner(0) of 'case' selects 1 char (a)",
    ~acts=mk({|c¦ase 1 | _ => 1 end|}) @ sel_r(1),
    ~goal={|c§a¦se 1 | _ => 1 end|},
  ),
  test(
    ~name="Bug A3: shift+right from Inner(1) of 'case' selects 1 char (s)",
    ~acts=mk({|ca¦se 1 | _ => 1 end|}) @ sel_r(1),
    ~goal={|ca§s¦e 1 | _ => 1 end|},
  ),
  test(
    ~name="Bug A4: shift+right from Inner(0) of 'end' selects 1 char (n)",
    ~acts=mk({|case 1 | _ => 1 e¦nd|}) @ sel_r(1),
    ~goal={|case 1 | _ => 1 e§n¦d|},
  ),
  /* Control: shift+left from the same positions is unaffected by the bug. */
  test(
    ~name="Control: shift+left from Inner(0) of 'let' selects 1 char (l)",
    ~acts=mk({|l¦et x = 1 in x|}) @ sel_l(1),
    ~goal={|¦l§et x = 1 in x|},
  ),
  test(
    ~name="Control: shift+left from Inner(1) of 'case' selects 1 char (a)",
    ~acts=mk({|ca¦se 1 | _ => 1 end|}) @ sel_l(1),
    ~goal={|c¦a§se 1 | _ => 1 end|},
  ),
  /* Bug B: plain arrow to break a char-level selection — caret should
   * land at the column where the focus or anchor was, not at some
   * column reassemble's redistribution happens to leave us at. */
  test(
    ~name="Bug B1: Move(Right) after sel_r(1) lands at right of first char",
    ~acts=
      mk({|let ¦variable = 1 in variable|})
      @ sel_r(1)
      @ [Move(Local(Right, ByChar))],
    ~goal={|let v¦ariable = 1 in variable|},
  ),
  test(
    ~name=
      "Bug B2: Move(Left) after sel_r(1) from Inner(0) of 'in' returns to anchor",
    ~acts=
      mk({|let x = 1 i¦n x|}) @ sel_r(1) @ [Move(Local(Left, ByChar))],
    ~goal={|let x = 1 i¦n x|},
  ),
  /* Move toward the focus side should land at the focus column too. */
  test(
    ~name=
      "Bug B3: Move(Right) after sel_r(1) from Inner(0) of 'in' lands at right of 'in'",
    ~acts=
      mk({|let x = 1 i¦n x|}) @ sel_r(1) @ [Move(Local(Right, ByChar))],
    ~goal={|let x = 1 in¦ x|},
  ),
  test(
    ~name=
      "Bug B4: Move(Right) after sel_r(1) from Outer-left of 'let' lands at l|e",
    ~acts=
      mk({|¦let x = 1 in x|}) @ sel_r(1) @ [Move(Local(Right, ByChar))],
    ~goal={|l¦et x = 1 in x|},
  ),
  /* Bug C: multi-piece char selection collapses to empty when focus's
   * entry_idx coincidentally matches anchor_caret's Inner index, even
   * though anchor lives in a different piece. Fixed by adding the
   * [_single] guard to the Outer-branch crossover_at_edge.
   *
   * Setup uses `+` for grammaticality (juxtaposition isn't application
   * in Hazel). */
  test(
    ~name=
      "Bug C1: shrink one char into multi-piece selection keeps selection non-empty",
    ~acts=mk({|x + hello + h¦ello|}) @ sel_l(9) @ sel_r(1),
    ~goal={|x + h¦ello + h§ello|},
  ),
  test(
    ~name=
      "Bug C2: shrink into 'let' from multi-piece selection keeps selection",
    ~acts=mk({|let x = f¦un y -> y in x|}) @ sel_l(9) @ sel_r(1),
    ~goal={|l¦et x = f§un y -> y in x|},
  ),
  /* Bug A coverage across more delimiters. */
  test(
    ~name="Bug A5: shift+right from Inner(0) of 'fun' selects 1 char (u)",
    ~acts=mk({|f¦un x -> x|}) @ sel_r(1),
    ~goal={|f§u¦n x -> x|},
  ),
  test(
    ~name="Bug A6: shift+right from Inner(0) of 'then' selects 1 char (h)",
    ~acts=mk({|if x t¦hen y else z|}) @ sel_r(1),
    ~goal={|if x t§h¦en y else z|},
  ),
  test(
    ~name="Bug A7: shift+right from Inner(1) of 'then' selects 1 char (e)",
    ~acts=mk({|if x th¦en y else z|}) @ sel_r(1),
    ~goal={|if x th§e¦n y else z|},
  ),
  test(
    ~name="Bug A8: shift+right from Inner(0) of 'else' selects 1 char (l)",
    ~acts=mk({|if x then y e¦lse z|}) @ sel_r(1),
    ~goal={|if x then y e§l¦se z|},
  ),
  test(
    ~name="Bug A9: shift+right from Inner(1) of 'else' selects 1 char (s)",
    ~acts=mk({|if x then y el¦se z|}) @ sel_r(1),
    ~goal={|if x then y el§s¦e z|},
  ),
  /* Control: Inner(max_idx) is unaffected by Bug A (n == max_idx
   * already lands at Outer, coincidentally selecting 1 char). */
  test(
    ~name="Control: shift+right from Inner(max) of 'then' selects 1 char (n)",
    ~acts=mk({|if x the¦n y else z|}) @ sel_r(1),
    ~goal={|if x the§n¦ y else z|},
  ),
  /* Bug B coverage across monotiles and multi-shard delims. */
  test(
    ~name=
      "Bug B5: Move(Right) after multi-char grow from Inner(2) lands at Inner(5)",
    ~acts=mk({|var¦iable + 1|}) @ sel_r(3) @ [Move(Local(Right, ByChar))],
    ~goal={|variab¦le + 1|},
  ),
  test(
    ~name=
      "Bug B6: Move(Left) after multi-char grow_left from Inner(2) lands at Inner(0)",
    ~acts=mk({|var¦iable + 1|}) @ sel_l(2) @ [Move(Local(Left, ByChar))],
    ~goal={|v¦ariable + 1|},
  ),
  /* Break-to-anchor (plain arrow opposite focus) — regression guard. */
  test(
    ~name=
      "Control: Move(Left) after sel_r(1) from Inner(2) of 'variable' returns to anchor",
    ~acts=mk({|var¦iable + 1|}) @ sel_r(1) @ [Move(Local(Left, ByChar))],
    ~goal={|var¦iable + 1|},
  ),
  test(
    ~name=
      "Bug B7: Move(Right) after sel_r(2) from Outer-left of 'let' lands at l e|t",
    ~acts=
      mk({|¦let x = 1 in x|}) @ sel_r(2) @ [Move(Local(Right, ByChar))],
    ~goal={|le¦t x = 1 in x|},
  ),
  /* Bug C control: when anchor's Inner index doesn't match entry_idx
   * (here anchor=Inner(1), entry_idx=0), no spurious collapse. */
  test(
    ~name=
      "Control C3: shrink when anchor Inner != entry_idx does not collapse",
    ~acts=mk({|x + hello + he¦llo|}) @ sel_l(10) @ sel_r(1),
    ~goal={|x + h¦ello + he§llo|},
  ),
  /* Round-trip invariants. */
  test(
    ~name=
      "Round-trip: grow_r 3, shrink_l 3 from Inner of multi-shard returns to start",
    ~acts=mk({|f¦un x -> x|}) @ sel_r(3) @ sel_l(3),
    ~goal={|f¦un x -> x|},
  ),
  test(
    ~name=
      "Round-trip: grow_l 3, shrink_r 3 from Inner of multi-shard returns to start",
    ~acts=mk({|if x the¦n y else z|}) @ sel_l(3) @ sel_r(3),
    ~goal={|if x the¦n y else z|},
  ),
];

/* Asserts caret rendering AND empty backpack — the latter catches
 * regressions where a fix lands the caret at the right column by
 * leaving incomplete tile shards floating as siblings (visible to the
 * user as phantom backpack contents). */
let test_caret_and_backpack = (~name, ~acts, ~goal): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = acts |> perform(Zipper.init());
      let actual = printer(z);
      check(testable(Fmt.string, String.equal), "caret", goal, actual);
      let bp = Zipper.local_missing_shards(z);
      check(
        Alcotest.int,
        "backpack empty (labels: "
        ++ String.concat(
             ~sep=",",
             List.map(~f=t => String.concat(Tile.label(t)), bp),
           )
        ++ ")",
        0,
        List.length(bp),
      );
    },
  );

/* Bare Shift+Arrow in the editor uses BySmart by default
 * (selection_chunkiness=false); option+shift uses ByChar. Both paths
 * should produce empty backpacks after a break. */
let sel_smart_r_bp = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Right, BySmart))));
let sel_smart_l_bp = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Left, BySmart))));
let multi_delim_backpack_tests = [
  test_caret_and_backpack(
    ~name="Backpack ByChar: Inner(1) of 'then' + sel_l(1) + Move(Right)",
    ~acts=
      mk({|if x th¦en y else z|})
      @ sel_l(1)
      @ [Move(Local(Right, ByChar))],
    ~goal={|if x th¦en y else z|},
  ),
  test_caret_and_backpack(
    ~name=
      "Backpack BySmart: Inner(1) of 'then' + sel_smart_l(1) + Move(Right)",
    ~acts=
      mk({|if x th¦en y else z|})
      @ sel_smart_l_bp(1)
      @ [Move(Local(Right, ByChar))],
    ~goal={|if x th¦en y else z|},
  ),
  test_caret_and_backpack(
    ~name="Backpack ByChar: Inner(2) of 'then' + sel_r(1) + Move(Left)",
    ~acts=
      mk({|if x the¦n y else z|}) @ sel_r(1) @ [Move(Local(Left, ByChar))],
    ~goal={|if x the¦n y else z|},
  ),
  test_caret_and_backpack(
    ~name="Backpack BySmart: Inner(2) of 'then' + sel_smart_r(1) + Move(Left)",
    ~acts=
      mk({|if x the¦n y else z|})
      @ sel_smart_r_bp(1)
      @ [Move(Local(Left, ByChar))],
    ~goal={|if x the¦n y else z|},
  ),
  /* From the post-break state, a further plain Right should move 1 col. */
  test_caret_and_backpack(
    ~name="Backpack ByChar: after sel_r(1)+Left, plain Right moves 1 char",
    ~acts=
      mk({|if x the¦n y else z|})
      @ sel_r(1)
      @ [Move(Local(Left, ByChar))]
      @ [Move(Local(Right, ByChar))],
    ~goal={|if x then¦ y else z|},
  ),
  test_caret_and_backpack(
    ~name=
      "Backpack BySmart: after sel_smart_r(1)+Left, plain Right moves 1 char",
    ~acts=
      mk({|if x the¦n y else z|})
      @ sel_smart_r_bp(1)
      @ [Move(Local(Left, ByChar))]
      @ [Move(Local(Right, ByChar))],
    ~goal={|if x then¦ y else z|},
  ),
  /* Shift+right + shift+left at Inner(max_idx) — exercises the Outer-
   * branch crossover_at_edge path in shrink_by_char. */
  test_caret_and_backpack(
    ~name="Backpack ByChar shrink: Inner(2) of 'then' + sel_r(1) + sel_l(1)",
    ~acts=mk({|if x the¦n y else z|}) @ sel_r(1) @ sel_l(1),
    ~goal={|if x the¦n y else z|},
  ),
  test_caret_and_backpack(
    ~name=
      "Backpack BySmart shrink: Inner(2) of 'then' + sel_smart_r(1) + sel_smart_l(1)",
    ~acts=
      mk({|if x the¦n y else z|}) @ sel_smart_r_bp(1) @ sel_smart_l_bp(1),
    ~goal={|if x the¦n y else z|},
  ),
  /* Same pattern for "else". */
  test_caret_and_backpack(
    ~name="Backpack ByChar shrink: Inner(2) of 'else' + sel_r(1) + sel_l(1)",
    ~acts=mk({|if x then y els¦e z|}) @ sel_r(1) @ sel_l(1),
    ~goal={|if x then y els¦e z|},
  ),
  test_caret_and_backpack(
    ~name=
      "Backpack BySmart shrink: Inner(2) of 'else' + sel_smart_r(1) + sel_smart_l(1)",
    ~acts=
      mk({|if x then y els¦e z|}) @ sel_smart_r_bp(1) @ sel_smart_l_bp(1),
    ~goal={|if x then y els¦e z|},
  ),
  /* Symmetric Inner(0) case (entry_idx=0 path of crossover_at_edge). */
  test_caret_and_backpack(
    ~name="Backpack ByChar shrink: Inner(0) of 'then' + sel_l(1) + sel_r(1)",
    ~acts=mk({|if x t¦hen y else z|}) @ sel_l(1) @ sel_r(1),
    ~goal={|if x t¦hen y else z|},
  ),
];

/* Helper: cut-paste round-trip test. Selects the range, copies the
 * selected text, cuts, pastes the copied text back, and checks:
 * 1. Text matches expected goal
 * 2. Backpack is empty
 * 3. No incomplete tiles in siblings
 * If ~goal is not provided, the original text (without markers) is used,
 * i.e. we expect a perfect round-trip. */
let test_cut_paste =
    (~name, ~init: string, ~goal: option(string)=?, ()): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = mk_zipper(init);
      /* Get the selected text (what would go to clipboard) */
      let full = Printer.of_segment(~holes=convex_char, z.selection.content);
      let clipboard = Zipper.trim_selected_text(z, full);
      /* Cut then paste */
      let z = perform(z, [Cut, Paste(clipboard)]);
      let actual = printer(z);
      /* Compute expected: original text without selection markers */
      let expected =
        switch (goal) {
        | Some(g) => g
        | None =>
          /* Strip § and replace ¦ position: after paste, focus is where
           * the pasted text ends, which is at the original focus position */
          let chars = Token.to_list(init);
          let clean =
            chars
            |> List.filter(~f=c => !String.equal(c, selection_char))
            |> Token.of_list;
          clean;
        };
      let bp = Zipper.local_missing_shards(z);
      let inc =
        Segment.incomplete_tiles(snd(z.relatives.siblings))
        @ Segment.incomplete_tiles(fst(z.relatives.siblings));
      check(testable(Fmt.string, String.equal), "text", expected, actual);
      check(
        Alcotest.int,
        "backpack empty (labels: "
        ++ String.concat(
             ~sep="; ",
             List.map(
               ~f=(t: Tile.t) => String.concat(~sep=",", Tile.label(t)),
               bp,
             ),
           )
        ++ ")",
        0,
        List.length(bp),
      );
      check(
        Alcotest.int,
        "no incomplete tiles (labels: "
        ++ String.concat(
             ~sep="; ",
             List.map(
               ~f=(t: Tile.t) => String.concat(~sep=",", Tile.label(t)),
               inc,
             ),
           )
        ++ ")",
        0,
        List.length(inc),
      );
    },
  );

/* Helper: test for char-level selections. Selects the range, performs the
 * action over it, and checks the resulting text. */
let test_char_selection =
    (~action: Action.t, ~name, ~init: string, ~goal: string): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = mk_zipper(init);
      let z = perform(z, [action]);
      let actual = printer(z);
      check(testable(Fmt.string, String.equal), name, goal, actual);
    },
  );

let test_destruct_char =
  test_char_selection(~action=Destruct(Local(Left, ByChar)));

/* Types a character over the selection. */
let test_insert_char = (~insert: string) =>
  test_char_selection(~action=Insert(insert));

/* Q. Cross-boundary cut-paste tests */
let cross_boundary_tests = [
  /* --- Within single delimiter of multi-shard tiles --- */
  test_cut_paste(
    ~name="Cut-paste partial 'let' keyword",
    ~init={|§le¦t x = 1 in x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste partial 'in' keyword",
    ~init={|let x = 1 §i¦n x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste partial 'fun' keyword",
    ~init={|§fu¦n x -> x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste partial '->' keyword",
    ~init={|fun x §-¦> x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste partial 'if' keyword",
    ~init={|§i¦f true then 1 else 2|},
    (),
  ),
  /* TODO: if/then/else 3-shard tile: cutting partial "then" sends
   * "if" and "else" shards to backpack; rescan after paste doesn't
   * look in backpack, so they stay orphaned. */
  /* test_cut_paste(
       ~name="Cut-paste partial 'then' keyword",
       ~init={|if true §the¦n 1 else 2|},
       (),
     ), */
  test_cut_paste(
    ~name="Cut-paste partial 'else' keyword",
    ~init={|if true then 1 §el¦se 2|},
    (),
  ),
  /* --- Across delimiter boundaries (same form) --- */
  test_cut_paste(
    ~name="Cut-paste across let= boundary",
    ~init={|le§t x =¦ 1 in x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste across =...in boundary",
    ~init={|let x =§ 1 i¦n x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste across fun-> boundary",
    ~init={|fu§n x -¦> x|},
    (),
  ),
  /* TODO: if/then/else 3-shard backpack issue: cutting across
   * if..then or then..else sends orphaned shards to backpack;
   * rescan after paste doesn't look in backpack. */
  /* test_cut_paste(
       ~name="Cut-paste across if..then boundary",
       ~init={|i§f true the¦n 1 else 2|},
       (),
     ), */
  /* TODO: same if/then/else 3-shard backpack issue */
  /* test_cut_paste(
       ~name="Cut-paste across then..else boundary",
       ~init={|if true the§n 1 el¦se 2|},
       (),
     ), */
  /* --- Across = delimiter into expression (pattern + body) --- */
  test_cut_paste(
    ~name="Cut-paste spanning = delimiter in let",
    ~init={|let §comparison = (0¦ == 0) in comparison|},
    (),
  ),
  /* More thorough version: also check that the = is structurally
   * part of the let form (not a standalone operator) by verifying
   * the full zipped segment has no incomplete tiles */
  test_case(
    "Cut-paste spanning = in let: structural integrity",
    `Quick,
    () => {
      let z = mk_zipper({|let §comparison = (0¦ == 0) in comparison|});
      let full = Printer.of_segment(~holes=convex_char, z.selection.content);
      let clipboard = Zipper.trim_selected_text(z, full);
      let z = perform(z, [Cut, Paste(clipboard)]);
      /* Zip the whole thing and check for incomplete tiles anywhere */
      let seg = Zipper.unselect_and_zip(z);
      let inc = Segment.incomplete_tiles(seg);
      check(
        Alcotest.int,
        "no incomplete tiles in full segment (labels: "
        ++ String.concat(
             ~sep="; ",
             List.map(
               ~f=(t: Tile.t) => String.concat(~sep=",", Tile.label(t)),
               inc,
             ),
           )
        ++ ")",
        0,
        List.length(inc),
      );
    },
  ),
  /* --- Across sort boundaries (pattern <-> type <-> exp) --- */
  test_cut_paste(
    ~name="Cut-paste crossing pattern into expression (let body)",
    ~init={|let §x = 1¦ in x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste crossing expression into pattern (fun)",
    ~init={|fun §x -> x¦|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste from type annotation into expression",
    ~init={|let x : §Int = 1¦ in x|},
    (),
  ),
  /* --- String delimiter edge cases --- */
  test_destruct_char(
    ~name="Delete selection including opening string quote",
    ~init={|§"he¦llo"|},
    ~goal={|"¦llo"|},
  ),
  test_destruct_char(
    ~name="Delete selection including closing string quote",
    ~init={|"hel§lo"¦|},
    ~goal={|"hel¦"|},
  ),
  test_destruct_char(
    ~name="Delete selection including both string quotes",
    ~init={|§"hello"¦|},
    ~goal={|¦?|},
  ),
  /* --- Comment delimiter edge cases --- */
  test_destruct_char(
    ~name="Delete selection including opening comment hash",
    ~init={|§#(he¦llo)#1|},
    ~goal={|¦llo)#1|},
  ),
  test_destruct_char(
    ~name="Delete selection including closing comment hash",
    ~init={|#(hel§lo)#¦1|},
    ~goal={|?#(hel¦1|},
  ),
  /* --- Only quotes are restored around a partial selection (#2984). --- */
  test_destruct_char(
    ~name="Delete selection leaving a comment takes its closing hash",
    ~init={|1 #(a§bc)# + 2¦|},
    ~goal={|1 #(a¦|},
  ),
  test_destruct_char(
    ~name="Delete selection entering a comment takes its opening hash",
    ~init={|§1 + #(ab¦c)# 2|},
    ~goal={|¦c)# 2|},
  ),
  test_destruct_char(
    ~name="Delete selection leaving a string keeps its closing quote",
    ~init={|"a§bc" ++ "d"¦|},
    ~goal={|"a"¦|},
  ),
  test_destruct_char(
    ~name="Delete selection entering a string keeps its opening quote",
    ~init={|§"a" ++ "bc¦d"|},
    ~goal={|¦"d"|},
  ),
  test_destruct_char(
    ~name="Delete selection spanning two strings keeps both outer quotes",
    ~init={|"a§b" ++ "c¦d"|},
    ~goal={|"a"¦~"d"|},
  ),
  test_destruct_char(
    ~name=
      "Delete selection from just inside a string into another keeps both outer quotes",
    ~init={|"§ab" ++ "¦cd"|},
    ~goal={|""¦~"cd"|},
  ),
  test_destruct_char(
    ~name=
      "Delete selection from comment into string restores the opening quote",
    ~init={|1 #(a§b)# ++ "c¦d"|},
    ~goal={|1 #(a¦"d"|},
  ),
  test_destruct_char(
    ~name=
      "Delete selection from string into comment restores the closing quote",
    ~init={|"a§b" ++ #(c¦d)#|},
    ~goal={|"a"¦~d)#|},
  ),
  test_destruct_char(
    ~name="Delete selection of only an opening quote leaves the string intact",
    ~init={|§"¦ab"|},
    ~goal={|"¦ab"|},
  ),
  test_destruct_char(
    ~name="Delete selection of only a closing quote leaves the string intact",
    ~init={|"ab§"¦|},
    ~goal={|"ab¦"|},
  ),
  test_insert_char(
    ~name="Insert over selection leaving a string keeps its closing quote",
    ~init={|"a§bc" ++ "d"¦|},
    ~insert="X",
    ~goal={|"a"~X¦|},
  ),
  test_insert_char(
    ~name="Insert over selection leaving a comment takes its closing hash",
    ~init={|1 #(a§bc)# + 2¦|},
    ~insert="X",
    ~goal={|1 #(aX¦|},
  ),
  test_case(
    "Leading combining marks on delimiters in partial selections",
    `Quick,
    () => {
      let ins = s => Action.Insert(s);
      let left = Action.Move(Local(Left, ByChar));
      let check_case = (~name, ~acts, ~from_col, ~to_col, ~expected) => {
        let z = perform(Zipper.init(), acts);
        let z_sel =
          perform(
            z,
            [
              Action.Select(
                PointToPoint((
                  Point.mk(~row=0, ~col=from_col),
                  Point.mk(~row=0, ~col=to_col),
                )),
              ),
            ],
          );
        let z' = perform(z_sel, [Action.Destruct(Local(Left, ByChar))]);
        check(
          testable(Fmt.string, String.equal),
          name,
          expected,
          printer(z'),
        );
      };
      check_case(
        ~name="multi-piece string",
        ~acts=[
          ins("1"),
          ins(" "),
          ins("+"),
          ins("+"),
          ins(" "),
          ins("\""),
          ins("a"),
          ins("b"),
          left,
          left,
          ins("\xCC\x81"),
        ],
        ~from_col=0,
        ~to_col=7,
        ~expected={|¦"b"|},
      );
      check_case(
        ~name="multi-piece comment",
        ~acts=[
          ins("1"),
          ins(" "),
          ins("+"),
          ins(" "),
          ins("#"),
          ins("a"),
          ins("b"),
          ins("#"),
          left,
          left,
          left,
          ins("\xCC\x81"),
        ],
        ~from_col=0,
        ~to_col=6,
        ~expected={|¦b#|},
      );
      check_case(
        ~name="multi-piece quoted label",
        ~acts=[
          ins("("),
          ins("1"),
          ins(","),
          ins(" "),
          ins("`"),
          ins("a"),
          ins("b"),
          left,
          left,
          ins("\xCC\x81"),
        ],
        ~from_col=1,
        ~to_col=6,
        ~expected={|(¦`b`|},
      );
      check_case(
        ~name="single-piece string",
        ~acts=[
          ins("\""),
          ins("a"),
          ins("b"),
          left,
          left,
          ins("\xCC\x81"),
        ],
        ~from_col=0,
        ~to_col=2,
        ~expected={|"¦b"|},
      );
    },
  ),
  /* --- Delete within comment (both delimiters intact) --- */
  test_destruct_char(
    ~name="Delete char selection within comment (text)",
    ~init={|#(he§ll¦o)#|},
    ~goal={|#(he¦o)#?|},
  ),
  test_case(
    "Delete within comment preserves Secondary piece type",
    `Quick,
    () => {
      let z = mk_zipper({|#(he§ll¦o)#|});
      let z = perform(z, [Destruct(Local(Left, ByChar))]);
      let seg = Zipper.unselect_and_zip(z);
      let has_comment =
        List.exists(
          ~f=
            (p: Piece.t) =>
              switch (p) {
              | Secondary(s) => Secondary.is_comment(s)
              | _ => false
              },
          seg,
        );
      check(Alcotest.bool, "comment piece exists", true, has_comment);
    },
  ),
  test_case(
    "Delete within comment in expr context preserves Secondary",
    `Quick,
    () => {
      let z = mk_zipper({|1 + #(he§ll¦o)# + 2|});
      let z = perform(z, [Destruct(Local(Left, ByChar))]);
      let seg = Zipper.unselect_and_zip(z);
      let has_comment =
        List.exists(
          ~f=
            (p: Piece.t) =>
              switch (p) {
              | Secondary(s) => Secondary.is_comment(s)
              | _ => false
              },
          seg,
        );
      check(Alcotest.bool, "comment piece exists", true, has_comment);
    },
  ),
  test_case(
    "Cut within comment preserves Secondary piece type",
    `Quick,
    () => {
      let z = mk_zipper({|#(he§ll¦o)#|});
      let z = perform(z, [Cut]);
      let seg = Zipper.unselect_and_zip(z);
      let has_comment =
        List.exists(
          ~f=
            (p: Piece.t) =>
              switch (p) {
              | Secondary(s) => Secondary.is_comment(s)
              | _ => false
              },
          seg,
        );
      check(Alcotest.bool, "comment piece exists", true, has_comment);
    },
  ),
  /* --- Token merging after paste --- */
  test_cut_paste(
    ~name="Cut-paste middle of identifier",
    ~init={|let §abc¦def = 1 in abcdef|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste middle of number",
    ~init={|§12¦345 + 1|},
    (),
  ),
  /* --- Selections spanning whitespace + delimiters --- */
  test_cut_paste(
    ~name="Cut-paste space + delimiter",
    ~init={|let x§ =¦ 1 in x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste across multiple delimiters of let",
    ~init={|le§t x = 1 i¦n x|},
    (),
  ),
  /* --- Nested forms --- */
  test_cut_paste(
    ~name="Cut-paste partial keyword in nested let",
    ~init={|let x = (§le¦t y = 1 in y) in x|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste across nested let boundary",
    ~init={|let x = (le§t y = 1 i¦n y) in x|},
    (),
  ),
  /* --- Parens and single-char delimiters --- */
  test_cut_paste(
    ~name="Cut-paste including open paren",
    ~init={|§(¦1 + 2)|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste including close paren",
    ~init={|(1 + 2§)¦|},
    (),
  ),
  test_cut_paste(
    ~name="Cut-paste across matching parens",
    ~init={|§(1 + 2)¦|},
    (),
  ),
];

/* Regression tests for an infinite loop in `do_towards_point`.
 *
 * Prior bug: after a char-level `Select.to_point` left the caret at
 * `Inner(n)`, a subsequent `Move.Point` called `pre_unselect` which
 * preserved `Inner(n)`. If the post-unselect right neighbor had
 * `nhbr_max_idx = None` (grout, projector, single-char token, or
 * empty), `by_char_right` would fall to the default arm and
 * increment `char` forever without popping. Column advanced by 1
 * per step so the no-progress guard never fired; row never changed
 * so `(Under, *)` kept recursing. Browser hung.
 *
 * These tests wrap the action sequence in a try/catch: before the
 * fix, `do_towards_point` raises via its iteration guard; after the
 * fix, the moves terminate (regardless of final printed text). */
let test_terminates = (~name, ~acts): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let ran =
        try({
          let _ = acts |> perform(Zipper.init());
          true;
        }) {
        | Failure(msg)
            when
              StringUtil.match(
                StringUtil.regexp("do_towards_point: exceeded"),
                msg,
              ) =>
          false
        };
      check(Alcotest.bool, "terminated without loop", true, ran);
    },
  );

/* Helpers for smart-mode selection tests. Smart mode: char-granular
 * while inside the starting token, whole-piece-granular beyond. */
let sel_smart_r = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Right, BySmart))));

let sel_smart_l = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Select(Resize(Local(Left, BySmart))));

let smart_selection_tests = [
  /* A. Inside starting token: char-granular (Inner anchor preserved). */
  test(
    ~name="smart: 1 char right from inner caret",
    ~acts=mk({|he¦llo|}) @ sel_smart_r(1),
    ~goal={|he§l¦lo|},
  ),
  test(
    ~name="smart: 2 chars right from inner caret",
    ~acts=mk({|he¦llo|}) @ sel_smart_r(2),
    ~goal={|he§ll¦o|},
  ),
  /* B. Reaching / crossing the starting token's right edge. Reaching
   * the edge via a char step leaves the selection as a partial char
   * selection (anchor preserved at original position). Round-up only
   * fires once the selection extends *past* the edge into a new piece. */
  test(
    ~name="smart: char step to starting token's right edge is still partial",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(3),
    ~goal={|let he§llo¦ = 1 in hello|},
  ),
  test(
    ~name=
      "smart: extending past the edge rounds up to whole token + next piece",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(4),
    ~goal={|let §hello ¦= 1 in hello|},
  ),
  test(
    ~name="smart: extends by further whole pieces",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(5),
    ~goal={|let §hello =¦ 1 in hello|},
  ),
  /* C. From Outer anchor: char-by-char through token, then extends. No
   * separate round-up state — anchor is already Outer. */
  test(
    ~name="smart: 1 step right from Outer enters char-by-char",
    ~acts=mk({|¦hello|}) @ sel_smart_r(1),
    ~goal={|§h¦ello|},
  ),
  test(
    ~name="smart: several chars right from Outer",
    ~acts=mk({|¦hello|}) @ sel_smart_r(3),
    ~goal={|§hel¦lo|},
  ),
  test(
    ~name="smart: reaches edge from Outer — whole token selected",
    ~acts=mk({|let ¦hello = 1 in hello|}) @ sel_smart_r(5),
    ~goal={|let §hello¦ = 1 in hello|},
  ),
  test(
    ~name="smart: from Outer extends past token to next piece",
    ~acts=mk({|let ¦hello = 1 in hello|}) @ sel_smart_r(6),
    ~goal={|let §hello ¦= 1 in hello|},
  ),
  /* D. Shrinking */
  test(
    ~name="smart: shrink from token-phase pops whole piece",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(5) @ sel_smart_l(1),
    ~goal={|let §hello ¦= 1 in hello|},
  ),
  test(
    ~name="smart: shrink back to single-piece restores original anchor",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(5) @ sel_smart_l(2),
    ~goal={|let he§llo¦ = 1 in hello|},
  ),
  test(
    ~name="smart: char-shrink continues with restored anchor",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(5) @ sel_smart_l(3),
    ~goal={|let he§ll¦o = 1 in hello|},
  ),
  test(
    ~name="smart: full grow+shrink round-trips through round-up",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(5) @ sel_smart_l(5),
    ~goal={|let he¦llo = 1 in hello|},
  ),
  test(
    ~name="smart: intra-token grow/shrink round-trips to start",
    ~acts=mk({|he¦llo|}) @ sel_smart_r(2) @ sel_smart_l(2),
    ~goal={|he¦llo|},
  ),
  test(
    ~name="smart: shrinking by token to a single piece restores the anchor",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(5) @ sel_l_token(2),
    ~goal={|let he§llo¦ = 1 in hello|},
  ),
  test(
    ~name="smart: shrinking by token past the starting point keeps it",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(5) @ sel_l_token(3),
    ~goal={|let ¦he§llo = 1 in hello|},
  ),
  test(
    ~name="smart: shrinking by token within a let keeps its start rounded",
    ~acts=
      mk({|l¦et x = 1 in x|})
      @ sel_smart_r(3)
      @ sel_r_token(8)
      @ sel_l_token(1),
    ~goal={|§let x = 1 in¦ x|},
  ),
  test(
    ~name="smart: shrinking a form selected whole removes its last delimiter",
    ~acts=mk({|¦let x = 1 in x|}) @ sel_r_token(9) @ sel_smart_l(1),
    ~goal={|§let x = 1 ¦in x|},
  ),
  test_case(
    "smart: shrinking after spacing removes the last selected space",
    `Quick,
    () => {
      let spaced = (init, grow) =>
        perform(mk_zipper(init), grow @ [Format(Spacing)]);
      let right = spaced("f(he¦llo )", sel_smart_r(4));
      let left = spaced("f( hel¦lo)", sel_smart_l(4));
      let shrink = (z, steps) => printer(perform(z, steps));
      check(string, "right", "f(§hello¦)", printer(right));
      check(string, "left", "f(¦hello§)", printer(left));
      check(
        string,
        "by token left",
        "f(¦hello)",
        shrink(right, sel_l_token(1)),
      );
      check(
        string,
        "by token right",
        "f(hello¦)",
        shrink(left, sel_r_token(1)),
      );
      check(string, "by char left", "f(§he¦llo)", shrink(right, sel_l(3)));
      check(string, "by char right", "f(hel¦lo§)", shrink(left, sel_r(3)));
    },
  ),
  /* Switching ends keeps the range shown, which rounding has widened */
  test(
    ~name="smart: toggling focus keeps a rounded selection's range",
    ~acts=
      mk({|let he¦llo = 1 in hello|})
      @ sel_smart_r(4)
      @ [Select(ToggleFocus)],
    ~goal={|let ¦hello §= 1 in hello|},
  ),
  test(
    ~name="smart: setting the focus side keeps a rounded selection's range",
    ~acts=
      mk({|let he¦llo = 1 in hello|})
      @ sel_smart_r(4)
      @ [Select(SetFocus(Left))],
    ~goal={|let ¦hello §= 1 in hello|},
  ),
  test(
    ~name="smart: toggling focus twice keeps a rounded selection's range",
    ~acts=
      mk({|let he¦llo = 1 in hello|})
      @ sel_smart_r(4)
      @ [Select(ToggleFocus), Select(ToggleFocus)],
    ~goal={|let §hello ¦= 1 in hello|},
  ),
  /* Moving off a selection goes to an end of the range shown */
  test(
    ~name="smart: moving left off a rounded selection goes to its shown start",
    ~acts=mk({|let he¦llo = 1 in hello|}) @ sel_smart_r(4) @ mv_l(1),
    ~goal={|let ¦hello = 1 in hello|},
  ),
  /* E. Left direction: symmetric. */
  test(
    ~name="smart: 1 char left from inner caret",
    ~acts=mk({|hel¦lo|}) @ sel_smart_l(1),
    ~goal={|he¦l§lo|},
  ),
  test(
    ~name=
      "smart: left char step to starting token's left edge is still partial",
    ~acts=mk({|let hel¦lo = 1 in hello|}) @ sel_smart_l(3),
    ~goal={|let ¦hel§lo = 1 in hello|},
  ),
  test(
    ~name="smart: left extending past rounds up and grabs prev piece",
    ~acts=mk({|let hel¦lo = 1 in hello|}) @ sel_smart_l(4),
    ~goal={|let¦ hello§ = 1 in hello|},
  ),
];

let move_after_char_select_tests = [
  test_terminates(
    ~name="Move.Point after char-level Select: cross linebreak",
    ~acts=
      mk({|¦hello
world|})
      @ [resize_point(~row=0, ~col=3, ())]
      @ [move_point(~row=1, ~col=0, ())],
  ),
  test_terminates(
    ~name="Move.Point after char-level Select: same row far col",
    ~acts=
      mk({|¦hello world|})
      @ [resize_point(~row=0, ~col=3, ())]
      @ [move_point(~row=0, ~col=11, ())],
  ),
  test_terminates(
    ~name="Move.Point after char-level Select ending in paren",
    ~acts=
      mk({|¦hello (1 + 2)|})
      @ [resize_point(~row=0, ~col=3, ())]
      @ [move_point(~row=0, ~col=12, ())],
  ),
  test_terminates(
    ~name="Move.Point down several rows after char-level Select (user repro)",
    ~acts=
      mk(
        {|¦let xs = [1, 2, 3] in
let f = fun x -> x + 1 in
let ys = [f(x) for x in xs] in
ys|},
      )
      @ [resize_point(~row=0, ~col=5, ())]
      @ [move_point(~row=3, ~col=2, ())],
  ),
];

/* Drag-back-to-anchor: confirms that `Select.to_point` collapses a
 * one-char selection to zero-width when the goal column equals the
 * anchor column. The bug is in the mousemove handler (which
 * suppresses Resize events at the down-loc column), not in the
 * selection engine — these tests should pass on this branch, showing
 * the engine already handles goal==anchor correctly. */
let drag_to_zero_width_tests = [
  test(
    ~name="drag right then back to anchor collapses to zero-width",
    ~acts=
      mk({|hel¦lo|})
      @ [resize_point(~row=0, ~col=4, ())]
      @ [resize_point(~row=0, ~col=3, ())],
    ~goal="hel¦lo",
  ),
  test(
    ~name="drag left then back to anchor collapses to zero-width",
    ~acts=
      mk({|hel¦lo|})
      @ [resize_point(~row=0, ~col=2, ())]
      @ [resize_point(~row=0, ~col=3, ())],
    ~goal="hel¦lo",
  ),
  test_with_settings(
    ~settings={
      ...default_settings,
      selection_chunkiness: true,
    },
    ~name="drag right then back to anchor (ByChar) collapses to zero-width",
    ~acts=
      mk({|hel¦lo|})
      @ [resize_point(~row=0, ~col=4, ())]
      @ [resize_point(~row=0, ~col=3, ())],
    ~goal="hel¦lo",
  ),
  test_with_settings(
    ~settings={
      ...default_settings,
      selection_chunkiness: true,
    },
    ~name="drag left then back to anchor (ByChar) collapses to zero-width",
    ~acts=
      mk({|hel¦lo|})
      @ [resize_point(~row=0, ~col=2, ())]
      @ [resize_point(~row=0, ~col=3, ())],
    ~goal="hel¦lo",
  ),
  /* Cross the anchor: drag right by one, then past the anchor to the
   * left by one. Engine should swing through zero-width and end up
   * with a one-char selection on the left, focus Left. Anchor stays
   * at the original click column (col 3, between the two l's). */
  test(
    ~name=
      "drag right then past anchor to the left ends at length-1 focus-left",
    ~acts=
      mk({|hel¦lo|})
      @ [resize_point(~row=0, ~col=4, ())]
      @ [resize_point(~row=0, ~col=2, ())],
    ~goal="he¦l§lo",
  ),
  /* Edge-case anchor at Inner(0) (right at the LEFT edge of a token):
   * drag left selects the first char, then dragging back to the right
   * past the anchor should select the next char with focus Right.
   * Prior bug: shrink_by_char collapsed in TWO local steps at token
   * edges — first to a trim-zero-width state with the token still in
   * selection, then to a truly-empty state. Fixed in shrink_by_char's
   * Outer branch by detecting when entering the edge would collide
   * with anchor_caret and unselecting directly. */
  test_with_settings(
    ~settings={
      ...default_settings,
      selection_chunkiness: true,
    },
    ~name=
      "Inner(0) anchor: drag left then past anchor to right ends at length-1 focus-right",
    ~acts=
      mk({|p¦artition|})
      @ [resize_point(~row=0, ~col=0, ())]
      @ [resize_point(~row=0, ~col=2, ())],
    ~goal="p§a¦rtition",
  ),
  /* Edge-case anchor at Inner(max_idx) (right at the RIGHT edge of a
   * token): drag right selects the last char, then dragging back to
   * the left past the anchor should select the previous char with
   * focus Left. */
  test_with_settings(
    ~settings={
      ...default_settings,
      selection_chunkiness: true,
    },
    ~name=
      "Inner(max) anchor: drag right then past anchor to left ends at length-1 focus-left",
    ~acts=
      mk({|partitio¦n|})
      @ [resize_point(~row=0, ~col=9, ())]
      @ [resize_point(~row=0, ~col=7, ())],
    ~goal="partiti¦o§n",
  ),
  /* Keyboard Shift+Arrow at a token edge anchor: same underlying
   * dual-step collapse exposed one step at a time. From caret
   * Inner(0) of partition, Shift+Left selects "p"; Shift+Right
   * should collapse to zero-width; Shift+Right again should grow
   * one char right with focus Right.
   *
   * Prior bug: collapse took two Shift+Rights (one to trim-zero-
   * width with selection still containing the token, one to fully
   * unselect), so a total of THREE Shift+Rights were needed. */
  test(
    ~name=
      "Inner(0): Shift+L then 2x Shift+R (BySmart) ends at length-1 focus-right",
    ~acts=
      mk({|p¦artition|})
      @ [Action.Select(Resize(Local(Left, BySmart)))]
      @ [Action.Select(Resize(Local(Right, BySmart)))]
      @ [Action.Select(Resize(Local(Right, BySmart)))],
    ~goal="p§a¦rtition",
  ),
  test(
    ~name=
      "Inner(0): Shift+L then 2x Shift+R (ByChar) ends at length-1 focus-right",
    ~acts=
      mk({|p¦artition|})
      @ [Action.Select(Resize(Local(Left, ByChar)))]
      @ [Action.Select(Resize(Local(Right, ByChar)))]
      @ [Action.Select(Resize(Local(Right, ByChar)))],
    ~goal="p§a¦rtition",
  ),
  test(
    ~name=
      "Inner(max): Shift+R then 2x Shift+L (BySmart) ends at length-1 focus-left",
    ~acts=
      mk({|partitio¦n|})
      @ [Action.Select(Resize(Local(Right, BySmart)))]
      @ [Action.Select(Resize(Local(Left, BySmart)))]
      @ [Action.Select(Resize(Local(Left, BySmart)))],
    ~goal="partiti¦o§n",
  ),
  test(
    ~name=
      "Inner(max): Shift+R then 2x Shift+L (ByChar) ends at length-1 focus-left",
    ~acts=
      mk({|partitio¦n|})
      @ [Action.Select(Resize(Local(Right, ByChar)))]
      @ [Action.Select(Resize(Local(Left, ByChar)))]
      @ [Action.Select(Resize(Local(Left, ByChar)))],
    ~goal="partiti¦o§n",
  ),
  /* Per-action chunkiness override on Resize(Point) — used by
   * mouse drag when a modifier (Alt on Mac, Ctrl on PC) is held to
   * select the opposite of the settings default. */
  test(
    ~name="Resize(Point) Some(ByChar) overrides default smart chunkiness",
    ~acts=
      mk({|let he¦llo = 1 in hello|})
      @ [resize_point(~row=0, ~col=10, ~chunk=Some(ByChar), ())],
    ~goal="let he§llo ¦= 1 in hello",
  ),
  test_with_settings(
    ~settings={
      ...default_settings,
      selection_chunkiness: true,
    },
    ~name="Resize(Point) Some(BySmart) overrides default char chunkiness",
    ~acts=
      mk({|let he¦llo = 1 in hello|})
      @ [resize_point(~row=0, ~col=10, ~chunk=Some(BySmart), ())],
    ~goal="let §hello ¦= 1 in hello",
  ),
  /* Focus-side normalization on chunkiness switch.
   *
   * Setup: caret at start of `let aardvark = apple in aardvark`.
   * Step 1 (BySmart): drag to col 14 — selection grows by whole
   * pieces, ending with caret=Outer at the boundary after `=`.
   * Step 2 (ByChar): drag to col 16 (just past the space, into
   * `apple`) — caret advances to Inner(0) of `apple`. Selection
   * now ends mid-token.
   * Step 3 (BySmart): drag further right to col 22 (mid `in`).
   * Without the fix, the stale Inner(0) gets re-interpreted
   * against later focus pieces on each multi-piece smart step,
   * landing the caret at Inner(0) of `in` (between `i` and `n`).
   * With the fix, a smart step rounds the caret to Outer at entry,
   * and subsequent smart steps grow by whole pieces — the selection
   * extends through `in` to its right edge. */
  test(
    ~name=
      "Focus normalize: BySmart -> ByChar -> BySmart drag lands at whole-piece boundary",
    ~acts=
      mk({|¦let aardvark = apple in aardvark|})
      @ [resize_point(~row=0, ~col=14, ~chunk=Some(BySmart), ())]
      @ [resize_point(~row=0, ~col=16, ~chunk=Some(ByChar), ())]
      @ [resize_point(~row=0, ~col=22, ~chunk=Some(BySmart), ())],
    ~goal="§let aardvark = apple in¦ aardvark",
  ),
];

/* An incomplete `[1,2` (closing `]` still in the backpack) ending a line before
   `in` must mold as a ListLit, not degrade to a Tuple — the dump must not drop
   the `]` across the end-of-line linebreak. */
let def_kind = (src: string): string => {
  let z = mk(src) |> perform(Zipper.init());
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  switch (Language.IdTagged.term_of(term)) {
  | Let(_, def, _) =>
    switch (Language.IdTagged.term_of(def)) {
    | ListLit(_) => "ListLit"
    | Tuple(_) => "Tuple"
    | _ => "other"
    }
  | _ => "not-a-let"
  };
};

let incomplete_list_dump_tests = [
  test_case(
    "Incomplete list before `in`+linebreak molds ListLit not Tuple", `Quick, () =>
    check(string, "def kind", "ListLit", def_kind({|let a = [1,2¦ in
b|}))
  ),
  test_case(
    "Type-annotated incomplete list molds ListLit (as in reported program)",
    `Quick,
    () =>
    check(
      string,
      "def kind",
      "ListLit",
      def_kind({|let a:[Int] = [1,2¦   in
a|}),
    )
  ),
  test_case(
    "Already-multiline incomplete list still closes before `in`", `Quick, () =>
    check(string, "def kind", "ListLit", def_kind({|let a = [1,
2¦ in
b|}))
  ),
];

/* Backspacing inside a token whose piece has a left sibling: the
 * replacement must land on the caret's right for Inner(n) to still
 * refer to it. */
let inner_destruct_tests = [
  test(
    ~name="Backspace inside string with left sibling",
    ~acts=mk({|1 + "aa"¦|}) @ mv_l(1) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1 + "a¦"|},
  ),
  test(
    ~name="Backspace twice inside string with left sibling",
    ~acts=
      mk({|1 + "aa"¦|})
      @ mv_l(1)
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))],
    ~goal={|1 + "¦"|},
  ),
  test(
    ~name="Backspace inside identifier with left sibling",
    ~acts=mk({|1 + abc¦|}) @ mv_l(1) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1 + a¦c|},
  ),
  test(
    ~name="Delete forward inside string with left sibling",
    ~acts=mk({|1 + "aa"¦|}) @ mv_l(2) @ [Destruct(Local(Right, ByChar))],
    ~goal={|1 + "a¦"|},
  ),
  /* When the result is still a literal, the caret stays inside it,
     just past the wrapped text. */
  test_insert_char(
    ~name="Wrap part of a string in hashes without splitting the string",
    ~init={|"a§b¦c"|},
    ~insert="#",
    ~goal={|"a#(b)#¦c"|},
  ),
  test_insert_char(
    ~name="Wrap a backwards selection inside a quoted label",
    ~init={|type t = `a¦b§c` in 1|},
    ~insert="\"",
    ~goal={|type t = `a"b"¦c` in 1|},
  ),
  test(
    ~name="Keep typing inside a pasted comment after wrapping in backticks",
    ~acts=
      [Paste("1 #(abc)#")]
      @ mv_l(3)
      @ sel_l(1)
      @ [Insert("`"), Insert("!")],
    ~goal={|1 #(a`b`!¦c)#|},
  ),
  test_case(
    "Splitting a literal leaves each outside quote in place exactly once",
    `Quick,
    () => {
      let wrap = (input, quote, expected) => {
        let z = perform(mk_zipper(input), [Insert(quote)]);
        check(
          string,
          input,
          expected,
          Printer.of_zipper(~holes="", ~concave_holes="", z),
        );
      };
      wrap({|"a§b¦c"|}, "\"", {|"a"b"c"|});
      wrap({|`a¦b§c`|}, "`", {|`a`b`c`|});
    },
  ),
  /* A split across tokens wraps just the selected characters and leaves
     the caret outside the new literal. */
  test(
    ~name="Wrap char-level selection in quotes",
    ~acts=
      mk({|"aa" ++ "x"¦|})
      @ mv_l(4)
      @ [Select(Resize(Local(Left, ByChar))), Insert("\"")],
    ~goal={|"aa" +"+"~¦ "x"|},
  ),
  test(
    ~name="Delete after wrapping char-level selection in quotes",
    ~acts=
      mk({|"aa" ++ "x"¦|})
      @ mv_l(4)
      @ [
        Select(Resize(Local(Left, ByChar))),
        Insert("\""),
        Destruct(Local(Right, ByChar)),
      ],
    ~goal={|"aa" +"+"~¦"x"|},
  ),
  /* Only `c` is wrapped; `ab` and `d` survive on either side. The flanking
   * grout is how Hazel already grouts three adjacent operands — typing
   * `ab"c"d` from scratch produces the same shape. */
  test(
    ~name="Wrap char-level selection interior to a token in quotes",
    ~acts=mk({|abcd¦|}) @ mv_l(1) @ sel_l(1) @ [Insert("\"")],
    ~goal={|ab~"c"~¦d|},
  ),
  test(
    ~name="Wrap char-level selection spanning a token boundary in quotes",
    ~acts=mk({|abc ++ xyz¦|}) @ sel_l(5) @ [Insert("\"")],
    ~goal={|abc +"+ xyz"¦|},
  ),
  /* smart_rounded displays the anchor at its piece's outer edge, so the
   * whole starting token is what gets wrapped. */
  test(
    ~name="Wrap smart-rounded selection takes the whole starting token",
    ~acts=
      mk({|abc ++ xyz¦|})
      @ mv_l(1)
      @ [
        Select(Resize(Local(Left, BySmart))),
        Select(Resize(Local(Left, BySmart))),
        Select(Resize(Local(Left, BySmart))),
        Insert("\""),
      ],
    ~goal={|abc ++" xyz"¦|},
  ),
  /* Balanced wrapping likewise takes only the selected characters: the
   * unselected head and tail of the boundary tokens stay outside the new
   * tile, on opposite sides of it. The operator holes are how Hazel already
   * grouts a paren tile beside an operand — typing `(ab)cd` or `1 + 2(3)4`
   * from scratch grouts the same way. */
  test(
    ~name="Wrap char-level selection interior to a token in parens",
    ~acts=mk({|abcd¦|}) @ mv_l(1) @ sel_l(1) @ [Insert("(")],
    ~goal={|ab(§c¦)~d|},
  ),
  test(
    ~name="Wrap right-focused char-level selection in parens",
    ~acts=mk({|abcd¦|}) @ mv_l(3) @ sel_r(2) @ [Insert("(")],
    ~goal={|a(§bc¦)~d|},
  ),
  /* Partial `++` outside, its other half plus the whole of `xyz` inside. */
  test(
    ~name="Wrap char-level selection spanning a token boundary in parens",
    ~acts=mk({|abc ++ xyz¦|}) @ sel_l(5) @ [Insert("(")],
    ~goal={|abc +(?§+ xyz¦)|},
  ),
  /* Selection reaching a token edge has a remainder on one side only. */
  test(
    ~name="Wrap char-level selection ending on a token boundary in parens",
    ~acts=mk({|abcd¦|}) @ sel_l(2) @ [Insert("(")],
    ~goal={|ab(§cd¦)|},
  ),
  test(
    ~name="Wrap char-level selection starting on a token boundary in parens",
    ~acts=mk({|abcd¦|}) @ mv_l(2) @ sel_l(2) @ [Insert("(")],
    ~goal={|(§ab¦)~cd|},
  ),
  test(
    ~name="Wrap char-level selection interior to a token in brackets",
    ~acts=mk({|abcd¦|}) @ mv_l(1) @ sel_l(1) @ [Insert("[")],
    ~goal={|ab~[§c¦]~d|},
  ),
  test(
    ~name="Wrap char-level selection interior to a token in braces",
    ~acts=mk({|abcd¦|}) @ mv_l(1) @ sel_l(1) @ [Insert("{")],
    ~goal={|ab~{§c¦}~d|},
  ),
  test(
    ~name="Wrap char-level selection in parens inside a let",
    ~acts=mk({|let x = 12¦34 in x|}) @ sel_l(1) @ [Insert("(")],
    ~goal={|let x = 1(§2¦)~34 in x|},
  ),
  test(
    ~name="Edit after wrapping char-level selection in parens",
    ~acts=
      mk({|abcd¦|})
      @ mv_l(1)
      @ sel_l(1)
      @ [Insert("("), Unselect]
      @ string_to_ltr_actions("+1"),
    ~goal={|ab(c+1¦)~d|},
  ),
  /* smart_rounded reads the anchor as Outer, so the whole token is wrapped. */
  test(
    ~name="Wrap smart-rounded selection in parens takes the whole token",
    ~acts=
      mk({|abc ++ xyz¦|})
      @ mv_l(1)
      @ [
        Select(Resize(Local(Left, BySmart))),
        Select(Resize(Local(Left, BySmart))),
        Select(Resize(Local(Left, BySmart))),
        Insert("("),
      ],
    ~goal={|abc ++(§ xyz¦)|},
  ),
  /* The `=` has the rest of its let on both sides, joined around the
   * selection; it goes inside the parens like everything else selected. */
  test(
    ~name="Wrap a selection holding a middle delimiter of the form around it",
    ~acts=
      mk({|let ab¦ = (12, 34) in ab|}) @ sel_r_token(5) @ [Insert("(")],
    ~goal={|let ab(?§ = (12¦), 34) in ab|},
  ),
  /* Whole-piece selections are untouched by the split. */
  test(
    ~name="Wrap whole-token selection in parens beside an operand",
    /* Move past the extra caret stop between ab and cd. */
    ~acts=
      mk({|ab cd¦|})
      @ [Move(Start), Select(Resize(Local(Right, ByToken)))]
      @ [Insert("(")],
    ~goal={|(§ab¦) ~cd|},
  ),
  /* Splitting a string would strand its delimiters, so it wraps whole. */
  test(
    ~name="Wrap char-level selection inside a string wraps the whole string",
    ~acts=mk({|"abcd"¦|}) @ mv_l(2) @ sel_l(1) @ [Insert("(")],
    ~goal={|(§"abcd"¦)|},
  ),
];

/* A grapheme cluster is one Inner caret position but several bytes, so
 * editing beside one must stay in grapheme units throughout. */
let grapheme_tests = [
  /* Also pins that Intl.Segmenter is present: the code-point fallback in
     Unicode.graphemes would count 5 and 2 here. */
  test_case(
    "Multi-codepoint clusters count as one grapheme",
    `Quick,
    () => {
      check(int, "ZWJ family", 1, Token.length({|👨‍👩‍👧|}));
      check(int, "e + combining acute", 1, Token.length({|é|}));
      check(int, "emoji", 1, Token.length({|😀|}));
    },
  ),
  test(
    ~name="Insert after emoji in string",
    ~acts=mk({|"😀"¦|}) @ mv_l(1) @ [Insert("1")],
    ~goal={|"😀1¦"|},
  ),
  test(
    ~name="Insert then backspace after emoji in string",
    ~acts=
      mk({|"😀"¦|})
      @ mv_l(1)
      @ [Insert("1"), Destruct(Local(Left, ByChar))],
    ~goal={|"😀¦"|},
  ),
  test(
    ~name="Insert two then backspace twice after emoji in string",
    ~acts=
      mk({|"😀"¦|})
      @ mv_l(1)
      @ string_to_ltr_actions("11")
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))],
    ~goal={|"😀¦"|},
  ),
  test(
    ~name="Backspace the emoji itself",
    ~acts=mk({|"😀"¦|}) @ mv_l(1) @ [Destruct(Local(Left, ByChar))],
    ~goal={|"¦"|},
  ),
  test(
    ~name="Delete forward over emoji from start of string",
    ~acts=mk({|"😀"¦|}) @ mv_l(2) @ [Destruct(Local(Right, ByChar))],
    ~goal={|"¦"|},
  ),
  test(
    ~name="Insert before emoji in string",
    ~acts=mk({|"😀"¦|}) @ mv_l(2) @ [Insert("1")],
    ~goal={|"1¦😀"|},
  ),
  test(
    ~name="Insert then backspace before emoji in string",
    ~acts=
      mk({|"😀"¦|})
      @ mv_l(2)
      @ [Insert("1"), Destruct(Local(Left, ByChar))],
    ~goal={|"¦😀"|},
  ),
  test(
    ~name="Insert then backspace after mid-string emoji",
    ~acts=
      mk({|"a😀b"¦|})
      @ mv_l(2)
      @ [Insert("1"), Destruct(Local(Left, ByChar))],
    ~goal={|"a😀¦b"|},
  ),
  test(
    ~name="Backspace mid-string emoji",
    ~acts=mk({|"a😀b"¦|}) @ mv_l(2) @ [Destruct(Local(Left, ByChar))],
    ~goal={|"a¦b"|},
  ),
  test(
    ~name="Move by char across emoji round trip",
    ~acts=mk({|"a😀b"¦|}) @ mv_l(3) @ mv_r(1),
    ~goal={|"a😀¦b"|},
  ),
  test(
    ~name="Insert then backspace after emoji, string with left sibling",
    ~acts=
      mk({|1 + "😀"¦|})
      @ mv_l(1)
      @ [Insert("1"), Destruct(Local(Left, ByChar))],
    ~goal={|1 + "😀¦"|},
  ),
  test(
    ~name="Insert two then backspace twice after emoji, left sibling",
    ~acts=
      mk({|1 + "😀"¦|})
      @ mv_l(1)
      @ string_to_ltr_actions("11")
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))],
    ~goal={|1 + "😀¦"|},
  ),
  test(
    ~name="Backspace the emoji itself, string with left sibling",
    ~acts=mk({|1 + "a😀"¦|}) @ mv_l(1) @ [Destruct(Local(Left, ByChar))],
    ~goal={|1 + "a¦"|},
  ),
  test(
    ~name="Insert two then backspace twice after combining-mark grapheme",
    ~acts=
      mk({|"é"¦|})
      @ mv_l(1)
      @ string_to_ltr_actions("11")
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))],
    ~goal={|"é¦"|},
  ),
  test(
    ~name="Insert two then backspace twice after ZWJ emoji",
    ~acts=
      mk({|"👨‍👩‍👧"¦|})
      @ mv_l(1)
      @ string_to_ltr_actions("11")
      @ [Destruct(Local(Left, ByChar)), Destruct(Local(Left, ByChar))],
    ~goal={|"👨‍👩‍👧¦"|},
  ),
  /* Outside string literals. Wide clusters used to be measured as one column
   * everywhere but inside a string, so the caret drifted left of where it was
   * drawn on any row containing one. */
  test(
    ~name="Insert emoji into a comment",
    ~acts=mk({|#(he¦llo)#|}) @ [Insert({|😀|})],
    ~goal={|#(he😀¦llo)#?|},
  ),
  test(
    ~name="Insert after emoji in a comment",
    ~acts=mk({|#(he😀¦llo)#|}) @ [Insert("X")],
    ~goal={|#(he😀X¦llo)#?|},
  ),
  test(
    ~name="Backspace an emoji in a comment",
    ~acts=mk({|#(he😀¦llo)#|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|#(he¦llo)#?|},
  ),
  test(
    ~name="Move by char across emoji in a comment",
    ~acts=mk({|#(a😀b)#¦|}) @ mv_l(4) @ mv_r(1),
    ~goal={|#(a😀¦b)#?|},
  ),
  test(
    ~name="Insert after CJK in a comment",
    ~acts=mk({|#(日本¦語)#|}) @ [Insert("X")],
    ~goal={|#(日本X¦語)#?|},
  ),
  test(
    ~name="Caret after a comment containing an emoji",
    ~acts=mk({|#(😀)# 1 + ¦2|}),
    ~goal={|#(😀)# 1 + ¦2|},
  ),
  test(
    ~name="Insert emoji into an identifier",
    ~acts=mk({|ab¦c|}) @ [Insert({|😀|})],
    ~goal={|ab😀¦c|},
  ),
  test_case(
    "Unicode identifiers are a single tile",
    `Quick,
    () => {
      /* Names take Unicode letters, digits, marks and emoji, so none of these
       * split. Pinned because the printed text gives no hint of tile count. */
      let tiles = acts => {
        let z = acts |> perform(Zipper.init());
        Zipper.unselect_and_zip(~erase_buffer=true, z)
        |> List.filter_map(~f=(p: Piece.t) =>
             switch (p) {
             | Tile(t) => Some(String.concat(Tile.label(t)))
             | _ => None
             }
           );
      };
      check(
        list(string),
        "emoji inside a name",
        [{|ab😀c|}],
        tiles(mk({|ab¦c|}) @ [Insert({|😀|})]),
      );
      check(
        list(string),
        "accented name",
        [{|café|}],
        tiles(mk({|café¦|})),
      );
      check(list(string), "CJK name", [{|日本語|}], tiles(mk({|日本語¦|})));
      check(
        list(string),
        "name led by an emoji",
        [{|😀x|}],
        tiles(mk({|😀x¦|})),
      );
      /* Decomposed: e + U+0301, one grapheme, still one name. */
      check(
        list(string),
        "decomposed accent stays in the name",
        ["cafe\xcc\x81"],
        tiles(mk("cafe\xcc\x81\xc2\xa6")),
      );
      check(
        list(string),
        "operator next to a Unicode name still splits",
        [{|café|}, "+", "1"],
        tiles(mk({|café+1¦|})),
      );
    },
  ),
  test(
    ~name="Backspace removes one grapheme from a Unicode name",
    ~acts=mk({|café¦|}) @ [Destruct(Local(Left, ByChar))],
    ~goal={|caf¦|},
  ),
  test_case(
    "Wide clusters outside strings are measured as two columns",
    `Quick,
    () => {
      let cols = (init: string) => {
        let z = mk(init) |> perform(Zipper.init());
        let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
        let m =
          Measured.of_segment(
            seg,
            ProjectorCore.Shape.Map.empty,
            Id.Map.empty,
          );
        (
          Zipper.Caret.point(m, z).col,
          Measured.Rows.find(0, m.rows).max_col,
        );
      };
      /* `#a😀b#` is five clusters but six columns */
      check(pair(int, int), "comment", (8, 9), cols({|#(a😀b)#¦|}));
      check(pair(int, int), "cjk comment", (10, 11), cols({|#(日本語)#¦|}));
      check(pair(int, int), "string literal", (6, 6), cols({|"a😀b"¦|}));
    },
  ),
];

/* Prints only — for transient states where incomplete tiles are expected
 * (e.g. a fun awaiting its ->). */
let test_print = (~name, ~acts, ~goal): test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = acts |> perform(Zipper.init());
      check(
        testable(Fmt.string, String.equal),
        "printer output",
        goal,
        printer(z),
      );
    },
  );

/* A symbolic delimiter prefix in operator position holds a backup infix
 * mold (Form.symbolic_delim_prefixes) rather than molding prefix and
 * drawing junction grout: `fun x -` reads as a pending `->`, not as
 * unary minus applied to a missing operand. */
let pending_delim_tests = [
  test_print(
    ~name="Pat: minus after complete pattern holds infix pending ->",
    ~acts=mk({|fun x -¦|}),
    ~goal={|fun x -¦?|},
  ),
  test_print(
    ~name="Pat: minus completes to -> normally",
    ~acts=mk({|fun x -¦|}) @ string_to_ltr_actions("> x"),
    ~goal={|fun x -> x¦|},
  ),
  test_complete(
    ~name="Pat: negative literal pattern still molds prefix",
    ~acts=mk({|fun -5 -> p¦|}),
    ~goal={|fun -5 -> p¦|},
  ),
  test_print(
    ~name="Exp: infix minus unaffected",
    ~acts=mk({|1 - 2¦|}),
    ~goal={|1 - 2¦|},
  ),
  test_print(
    ~name="Exp: unary minus unaffected",
    ~acts=mk({|(-5)¦|}),
    ~goal={|(-5)¦|},
  ),
  test_print(
    ~name="Typ: minus pending arrow",
    ~acts=mk({|type T = Int -¦|}),
    ~goal={|type T = Int -¦?|},
  ),
  test_print(
    ~name="Rul: = after pattern holds infix pending =>",
    ~acts=mk({|case 1 | 1 =¦|}),
    ~goal={|case 1 | 1 =¦?|},
  ),
];

/* Consumers (token color, arms, probing, indentation) recognize a pending
 * delimiter by its backup mold, so a `-` or `=` carrying a real infix mold
 * must not read as one. */
let rec find_tile = (tok: string, seg: Segment.t): option(Tile.t) =>
  List.find_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) when Tile.has_label(t, [tok]) => Some(t)
    | Tile(t) => List.find_map(t.children, ~f=find_tile(tok))
    | Grout(_)
    | Secondary(_)
    | Projector(_) => None
    }
  );

let test_delim_prefix = (~name, ~acts, ~tok, ~expect): test_case(_) =>
  test_case(name, `Quick, () =>
    switch (find_tile(tok, acts |> perform(Zipper.init()) |> Zipper.zip)) {
    | None => Alcotest.fail("no tile with label " ++ tok)
    | Some(t) =>
      check(
        bool,
        "Piece.is_infix_delimiter_op_prefix",
        expect,
        Piece.is_infix_delimiter_op_prefix(Tile(t)),
      )
    }
  );

let delim_prefix_class_tests = [
  test_delim_prefix(
    ~name="Pat: minus pending -> is a delimiter prefix",
    ~acts=mk({|fun x -¦|}),
    ~tok="-",
    ~expect=true,
  ),
  test_delim_prefix(
    ~name="Exp: partial keyword is a delimiter prefix",
    ~acts=mk({|if x th¦|}),
    ~tok="th",
    ~expect=true,
  ),
  test_delim_prefix(
    ~name="Exp: infix minus is not a delimiter prefix",
    ~acts=mk({|1 - 2¦|}),
    ~tok="-",
    ~expect=false,
  ),
  test_delim_prefix(
    ~name="Exp: labeled tuple = is not a delimiter prefix",
    ~acts=mk({|(a=1)¦|}),
    ~tok="=",
    ~expect=false,
  ),
  test_delim_prefix(
    ~name="Pat: labeled tuple = is not a delimiter prefix",
    ~acts=mk({|fun (a=x) -> x¦|}),
    ~tok="=",
    ~expect=false,
  ),
];

/* A run of operator characters is one token only while it spells a prefix
 * of a grammar operator. Checked on token lists, since the printed text
 * can't show where `:,` breaks. */
let tokens_of = (z: Zipper.t): list(string) =>
  Reading.of_segment(
    ~print=Printer.of_segment(~holes="?"),
    Zipper.unselect_and_zip(z),
  ).
    tokens
  |> List.map(~f=(t: Reading.token) => t.word);

let test_tokens = (~name, ~acts, ~goal: list(string)): test_case(_) =>
  test_case(name, `Quick, () =>
    check(
      list(string),
      name,
      goal,
      acts |> perform(Zipper.init()) |> tokens_of,
    )
  );

/* Text parsing must split exactly as typing does, and print back
 * (`printed` marks the holes of incomplete text). */
let test_parse_tokens =
    (~printed=?, text: string, goal: list(string)): test_case(_) =>
  test_case("parse " ++ text, `Quick, () =>
    switch (Parser.to_zipper(~root=Exp, text)) {
    | None => Alcotest.fail("parse failed: " ++ text)
    | Some(z) =>
      check(list(string), "tokens", goal, tokens_of(z));
      check(
        string,
        "round-trip",
        Option.value(printed, ~default=text),
        Printer.of_zipper(~holes=convex_char, z),
      );
    }
  );

/* [perform] without statics, and building a term only of the last state, in a
 * full run: [perform] would take these laws several times as long */
let edit = (start: Zipper.t, acts: list(Action.t)): Zipper.t => {
  let z =
    List.fold(acts, ~init=start, ~f=(z, a) =>
      switch (
        Perform.go(
          ~settings=Language.CoreSettings.off,
          ~statics=CachedStatics.empty,
          ~syntax=CachedSyntax.init(z),
          a,
          {
            zipper: z,
            col_target: None,
          },
          ~root=Exp,
        )
      ) {
      | Ok(z) => z
      | Error(err) => Alcotest.fail(Action.Failure.show(err))
      }
    );
  if (!QuickAndSlow.is_quick_run) {
    ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp).term);
  };
  z;
};

/* The grammar's one-token symbol operators whose mold passes [is], with those
 * molds */
let symbol_operators = (is: Mold.t => bool): list((Token.t, Mold.t)) =>
  List.filter_map(Form.forms, ~f=((_, { label, mold, _ }: Form.def)) =>
    switch (label) {
    | [t] when is(mold) && Token.is_potential_operator(t) =>
      Some((t, mold))
    | _ => None
    }
  );

/* The signs that can begin an operand of this sort */
let signs = (sort: Sort.t): list(Token.t) =>
  symbol_operators(Mold.is_prefix_op)
  |> List.filter_map(~f=((t, { out, _ }: Mold.t)) =>
       Sort.equal(out, sort) ? Some(t) : None
     );

/* A place where a sign can follow a symbol: the text before the symbol, the
 * symbol, the sort of the operand after it, and the text from that operand on */
type sign_place = (string, Token.t, Sort.t, string);

/* Expressions, patterns and types: an operand, and the text before and after
 * a term of the sort that makes a whole program of it */
let program_sorts: list((Sort.t, string, string, string)) = [
  (Exp, "1", "", ""),
  (Pat, "1", "fun ", " -> 1"),
  (Typ, "A", "type T = ", " in 1"),
];

/* `1 op p 1`, for every binary operator of the grammar */
let after_binary_operator: list(sign_place) =
  List.concat_map(
    symbol_operators(Mold.is_infix_op),
    ~f=((op, { nibs: (_, r), out, _ }: Mold.t)) =>
    List.concat_map(program_sorts, ~f=((sort, left, before, after)) =>
      List.filter_map(program_sorts, ~f=((r_sort, right, _, _)) =>
        Sort.equal(sort, out) && Sort.equal(r_sort, r.sort)
          ? Some((before ++ left ++ " ", op, r.sort, right ++ after)) : None
      )
    )
  );

/* The other symbols after which an operand begins */
let after_other_symbol: list(sign_place) = [
  ("let x ", "=", Exp, "1 in x"),
  ("type T ", "=", Typ, "A in 1"),
  ("", "(", Exp, "1)"),
  ("fun ", "(", Pat, "1) -> 1"),
  ("type T = ", "(", Typ, "A) in 1"),
  ("", "[", Exp, "1]"),
  ("fun ", "[", Pat, "1] -> 1"),
  ("type T = ", "[", Typ, "A] in 1"),
  ("(1", ",", Exp, "1)"),
  ("fun (x", ",", Pat, "1) -> 1"),
  ("type T = (A", ",", Typ, "A) in 1"),
  ("1", ";", Exp, "1"),
  ("fun x ", ":", Typ, "A -> 1"),
  ("case 1 ", "|", Pat, "1 => 1 end"),
  ("type T = A ", "->", Typ, "A in 1"),
  ("fun x ", "->", Exp, "1"),
  ("case 1 | x ", "=>", Exp, "1 end"),
];

/* Whether the two spell a delimiter of the grammar or the start of one, as
 * `|` and `-` spell `|-` */
let spell_a_delimiter = (symbol: Token.t, sign: Token.t): bool =>
  List.exists(Form.delims, ~f=String.is_prefix(~prefix=symbol ++ sign));

/* The pieces but for space and comments, at every depth */
let rec without_secondary = (seg: Segment.t): Segment.t =>
  List.filter_map(seg, ~f=(piece: Piece.t) =>
    switch (piece) {
    | Secondary(_) => None
    | Tile(t) =>
      Some(
        Piece.Tile({
          ...t,
          children: List.map(t.children, ~f=without_secondary),
        }),
      )
    | Grout(_)
    | Projector(_) => Some(piece)
    }
  );

/* A sign typed right after a symbol gives the same program as with a space
 * between the two. */
let glued_sign_is_spaced_sign = (~glued: Zipper.t, ~spaced: Zipper.t): bool => {
  let pieces = z => without_secondary(Zipper.unselect_and_zip(z));
  let term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  EditingPrelude.equal_segment(pieces(glued), pieces(spaced))
  && Language.Equality.syntactic.exp(term(glued), term(spaced));
};

/* A comparison of two broken programs would show nothing */
let is_whole = (z: Zipper.t): bool =>
  !
    String.is_substring(
      Printer.of_zipper(~holes="⟨⟩", ~concave_holes="⟨⟩", z),
      ~substring="⟨⟩",
    );

/* Each place with each sign that its operand can begin with */
let with_signs = (places: list(sign_place)) =>
  List.concat_map(places, ~f=((before, symbol, sort, after)) =>
    List.map(signs(sort), ~f=sign => (before, symbol, sign, after))
  );

let glued_sign_test = {
  /* these surroundings are to be whole; `1 op p 1` is taken as it comes */
  let in_places = with_signs(after_other_symbol);
  let (excepted, cases) =
    with_signs(after_binary_operator)
    @ in_places
    |> List.dedup_and_sort(~compare=Poly.compare)
    |> List.partition_tf(~f=((_, symbol, sign, _)) =>
         spell_a_delimiter(symbol, sign)
       );
  /* reading both results whole takes time: a quick run takes one surrounding
     for each symbol and sign */
  let one_per_pair =
    List.dedup_and_sort(cases, ~compare=((_, s, p, _), (_, s', p', _)) =>
      Poly.compare((s, p), (s', p'))
    );
  let run = QuickAndSlow.is_quick_run ? one_per_pair : cases;
  let exceptions =
    excepted
    |> List.map(~f=((_, symbol, sign, _)) => symbol ++ sign)
    |> Token.sort_uniq;
  test_case(
    Printf.sprintf(
      "glued sign is spaced sign: %d of %d cases, and %d excepted as they spell a delimiter (%s)",
      List.length(run),
      List.length(cases),
      List.length(excepted),
      String.concat(~sep=" ", exceptions),
    ),
    `Quick,
    () => {
      /* many cases begin alike: type each beginning once */
      let beginnings = Hashtbl.create((module String));
      let typed = (beginning, rest) =>
        Hashtbl.find_or_add(beginnings, beginning, ~default=() =>
          edit(Zipper.init(), string_to_ltr_actions(beginning))
        )
        |> edit(_, string_to_ltr_actions(rest));
      check(
        list(string),
        "glued sign is spaced sign fails on",
        [],
        List.filter_map(
          run,
          ~f=((before, symbol, sign, after) as case) => {
            let glued = typed(before ++ symbol, sign ++ after);
            let spaced = typed(before ++ symbol, " " ++ sign ++ after);
            glued_sign_is_spaced_sign(~glued, ~spaced)
            && (
              !List.mem(in_places, case, ~equal=Poly.equal)
              || is_whole(spaced)
            )
              ? None : Some(before ++ symbol ++ sign ++ after);
          },
        ),
      );
    },
  );
};

let token_splitting_tests = [
  test_case(
    "After a closing quote or probe a pasted word joins its right neighbor",
    `Quick,
    () => {
      let was = parse_with_caret("¦x");
      List.iter(
        [
          ({|"a"y|}, [{|"a"|}, "yx"]),
          ({|"a"let|}, [{|"a"|}, "letx"]),
          ("`a`y", ["`a`", "yx"]),
          ("^^probe(1)y", ["1", "yx"]),
        ],
        ~f=((text, expected)) => {
          let z =
            Parser.to_zipper(~root=Exp, ~zipper_init=was, text)
            |> Option.value_exn;
          check(list(string), text, expected, tokens_of(z));
          check(
            list(string),
            "settled " ++ text,
            expected,
            tokens_of(Settle.go(~was, z, ~root=Exp)),
          );
        },
      );
    },
  ),
  glued_sign_test,
  /* annotating `f` in `map(f, xs)` */
  test_tokens(
    ~name=": typed before , stays two tokens",
    ~acts=mk("map(f¦, xs)") @ [Insert(":")],
    ~goal=["map", "(", "f", ":", ",", "xs", ")"],
  ),
  test_tokens(
    ~name=", typed after : stays two tokens",
    ~acts=string_to_ltr_actions("(f:,xs)"),
    ~goal=["(", "f", ":", ",", "xs", ")"],
  ),
  test_tokens(
    ~name="binary then unary minus",
    ~acts=string_to_ltr_actions("1--2"),
    ~goal=["1", "-", "-", "2"],
  ),
  test_tokens(
    ~name="plus then unary minus",
    ~acts=string_to_ltr_actions("x+-1"),
    ~goal=["x", "+", "-", "1"],
  ),
  test_tokens(
    ~name="let = then unary minus",
    ~acts=string_to_ltr_actions("let x =-1 in x"),
    ~goal=["let", "x", "=", "-", "1", "in", "x"],
  ),
  test_tokens(
    ~name="comma then unary minus",
    ~acts=string_to_ltr_actions("[1,-2]"),
    ~goal=["[", "1", ",", "-", "2", "]"],
  ),
  test_tokens(
    ~name="double not",
    ~acts=string_to_ltr_actions("!!true"),
    ~goal=["!", "!", "true"],
  ),
  test_tokens(
    ~name="an unknown operator stays one token",
    ~acts=string_to_ltr_actions("x:=y"),
    ~goal=["x", ":=", "y"],
  ),
  test_tokens(
    ~name="unknown runs stay one token",
    ~acts=string_to_ltr_actions("a===b<>c@@@d"),
    ~goal=["a", "===", "b", "<>", "c", "@@@", "d"],
  ),
  test_tokens(
    ~name="inserting into a run gives what typing it would",
    ~acts=mk("x ¦== y") @ [Insert("=")],
    ~goal=["x", "===", "y"],
  ),
  test_tokens(
    ~name="a character typed inside an operator joins the right part",
    ~acts=mk("x !¦= y") @ [Insert("!")],
    ~goal=["x", "!", "!=", "y"],
  ),
  test_tokens(
    ~name="cons still merges",
    ~acts=string_to_ltr_actions("x::xs"),
    ~goal=["x", "::", "xs"],
  ),
  test_tokens(
    ~name="arrow grows through its - prefix",
    ~acts=string_to_ltr_actions("fun x->x"),
    ~goal=["fun", "x", "->", "x"],
  ),
  test_tokens(
    ~name="pipeline grows through its | prefix",
    ~acts=string_to_ltr_actions("x|>f"),
    ~goal=["x", "|>", "f"],
  ),
  test_tokens(
    ~name="three-character float operator",
    ~acts=string_to_ltr_actions("x>=.y"),
    ~goal=["x", ">=.", "y"],
  ),
  test_tokens(
    ~name="= then the sum prefix +",
    ~acts=string_to_ltr_actions("type T =+A+B in T"),
    ~goal=["type", "T", "=", "+", "A", "+", "B", "in", "T"],
  ),
  test_tokens(
    ~name=": then the sum prefix +",
    ~acts=string_to_ltr_actions("x:+A"),
    ~goal=["x", ":", "+", "A"],
  ),
  test_tokens(
    ~name="-> then the sum prefix +",
    ~acts=string_to_ltr_actions("Int->+A"),
    ~goal=["Int", "->", "+", "A"],
  ),
  test_tokens(
    ~name="a comma, then the sum prefix +",
    ~acts=string_to_ltr_actions("(Int,+A)"),
    ~goal=["(", "Int", ",", "+", "A", ")"],
  ),
  test_tokens(
    ~name="++ and +. stay the operators they are",
    ~acts=string_to_ltr_actions("a++b+.c"),
    ~goal=["a", "++", "b", "+.", "c"],
  ),
  /* formerly a `>`-only special case */
  test_tokens(
    ~name="type application's > stays apart from a following @<",
    ~acts=string_to_ltr_actions("f@<A>@<B>"),
    ~goal=["f", "@<", "A", ">", "@<", "B", ">"],
  ),
  test_tokens(
    ~name="@< typed before > doesn't swallow it",
    ~acts=mk("id¦>5") @ [Insert("@"), Insert("<")],
    ~goal=["id", "@<", ">", "5"],
  ),
  test_tokens(
    ~name="operator stops at its longest spelling",
    ~acts=string_to_ltr_actions("x==-1"),
    ~goal=["x", "==", "-", "1"],
  ),
  test_tokens(
    ~name="- typed inside -> splits off, keeping ->",
    ~acts=mk("x -¦> y") @ [Insert("-")],
    ~goal=["x", "-", "->", "y"],
  ),
  test_tokens(
    ~name="= typed inside => makes ==>",
    ~acts=mk("x =¦> y") @ [Insert("=")],
    ~goal=["x", "==>", "y"],
  ),
  test_tokens(
    ~name="deleting the space between + and - keeps them apart",
    ~acts=mk("x + ¦-1") @ [Destruct(Local(Left, ByChar))],
    ~goal=["x", "+", "-", "1"],
  ),
  test_tokens(
    ~name="pasted : before , stays two tokens",
    ~acts=mk("map(f¦, xs)") @ [Paste(":")],
    ~goal=["map", "(", "f", ":", ",", "xs", ")"],
  ),
  test_tokens(
    ~name="pasted text splits as typed",
    ~acts=mk("¦") @ [Paste("x+-1")],
    ~goal=["x", "+", "-", "1"],
  ),
  test_parse_tokens(
    ~printed="(f:?,xs)",
    "(f:,xs)",
    ["(", "f", ":", ",", "xs", ")"],
  ),
  test_parse_tokens("1--2", ["1", "-", "-", "2"]),
  test_parse_tokens("x::xs|>f", ["x", "::", "xs", "|>", "f"]),
  test_parse_tokens("[1,-2]", ["[", "1", ",", "-", "2", "]"]),
  test_case(
    "every operator prefix is a token; other runs aren't",
    `Quick,
    () => {
      Form.delims
      |> List.filter(~f=Token.is_potential_operator)
      |> List.concat_map(~f=Token.prefixes)
      |> List.iter(~f=t => check(bool, t, true, Form.is_potential_token(t)));
      /* any single operator character is a token by itself */
      List.iter(["%", "~", "&", "\\", "≠"], ~f=t =>
        check(bool, t, true, Form.is_potential_token(t))
      );
      /* separators, a following `-`/`!`/`+`, and type application's
         brackets split a run */
      List.iter(
        [
          ":,",
          "+-",
          "=-",
          "=+",
          ":+",
          "+++",
          "--",
          "!!",
          ">==",
          ",,",
          ";;",
          ">@<",
          "@<>",
        ],
        ~f=t =>
        check(bool, t, false, Form.is_potential_token(t))
      );
      /* other unrecognized runs stay one (unknown) token */
      List.iter([":=", "===", "<>", "@@@", "->>", "%%"], ~f=t =>
        check(bool, t, true, Form.is_potential_token(t))
      );
    },
  ),
  /* The caret ends up just after the typed character (`?` and `~` mark
     the holes the split leaves) */
  test(
    ~name="caret after - typed inside -> (joins the right)",
    ~acts=mk("x -¦> y") @ [Insert("-")],
    ~goal={|x -?-¦> y|},
  ),
  test(
    ~name="caret after ! typed inside != (joins the right)",
    ~acts=mk("x !¦= y") @ [Insert("!")],
    ~goal={|x ~!?!¦= y|},
  ),
  test(
    ~name="< typed into @> joins the left; typing goes into the type",
    ~acts=mk("id@¦>5") @ [Insert("<"), Insert("A")],
    ~goal={|id@<A¦>~5|},
  ),
  test_tokens(
    ~name="type application's > stays apart from a following ==",
    ~acts=string_to_ltr_actions("map@<a>==1"),
    ~goal=["map", "@<", "a", ">", "==", "1"],
  ),
  /* Known leftover, pinned so a change to it is deliberate */
  test_tokens(
    ~name="leftover: |- before an operand reads as the turnstile",
    ~acts=string_to_ltr_actions("case x |-1"),
    ~goal=["case", "x", "|-", "1"],
  ),
];

/* Probe the term ending at the caret, edit it, and check what the probe is
 * on afterwards: ProbeText brackets that code as ⟦code⟧. */
let probe_survives = (name, ~start, ~edit, ~expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = mk(start) |> perform(Zipper.init());
      let z = perform(z, [Action.Probe(ToggleManual), ...edit]);
      check(
        testable(Fmt.string, String.equal),
        "probe text",
        expected ++ "     ≡ ∅",
        ProbeText.of_zipper(~probe_map=Language.Sample.Map.empty, z),
      );
    },
  );

/* The probes of a program and what they show once it is evaluated. */
let shown_probes = (~projector_to_segment=?, z: Zipper.t): string => {
  open Language;
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (info_map, elaborated) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax =
    CachedSyntax.mk(
      z,
      ~show_implicit_quantifiers=false,
      ~info_map,
      ~dyn_map=Id.Map.empty,
    );
  let z =
    ProbeFocus.editor_effects(
      ~is_edited=true,
      ~syntax,
      ~info_map,
      ~dynamics=Id.Map.empty,
      z,
    );
  let targets = Test_Evaluator_Prelude.targets_of_zipper(z, info_map);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  ProbeText.of_zipper(
    ~projector_to_segment?,
    ~probe_map=Sample.Map.finalize(EvaluatorState.get_probes(state)),
    z,
  );
};

let entry_probe = (name, ~start, ~edit, ~expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = perform(parse_zipper(start), edit);
      check(
        testable(Fmt.string, String.equal),
        "probe text",
        expected,
        shown_probes(z),
      );
    },
  );

/* A labeled entry is no term, so a probe at its `=` is on its value. */
let entry_probe_tests = {
  let probe = [Probe(ToggleManual)];
  [
    entry_probe(
      "Probe an entry of a tuple",
      ~start="(p¦=[8], q=2)",
      ~edit=probe,
      ~expected="(p=⟦[8]⟧, q=2)     ≡ [8]",
    ),
    entry_probe(
      "Probe the only entry of a tuple",
      ~start="(p¦=[8])",
      ~edit=probe,
      ~expected="(p=⟦[8]⟧)     ≡ [8]",
    ),
    entry_probe(
      "Probe a labeled argument, then add another",
      ~start="(fun x -> x)(p¦=[8])",
      ~edit=probe @ mv_r(4) @ [Paste(", q=2")],
      ~expected="(fun x -> x)(p=⟦[8]⟧, q=2)     ≡ [8]",
    ),
    entry_probe(
      "Probe a labeled argument of a partial application",
      ~start="(fun (p=x, q=y) -> x)(p¦=[8], q=_)(2)",
      ~edit=probe,
      ~expected="(fun (p=x, q=y) -> x)(p=⟦[8]⟧, q=_)(2)     ≡ [8]",
    ),
    entry_probe(
      "Probe an entry of a tuple pattern",
      ~start="let (p¦=x, q=y) = (p=[8], q=2) in x",
      ~edit=probe,
      ~expected="let (p=⟦x⟧, q=y) = (p=[8], q=2) in x     ≡ [8]",
    ),
    entry_probe(
      "Probe an entry with the caret inside its label",
      ~start="(p¦q=[8], r=2)",
      ~edit=probe,
      ~expected="(pq=⟦[8]⟧, r=2)     ≡ [8]",
    ),
    entry_probe(
      "Probe a projection with the caret after its label",
      ~start="(p=[8], q=2).p¦",
      ~edit=probe,
      ~expected="⟦(p=[8], q=2).p⟧     ≡ [8]",
    ),
    entry_probe(
      "Probe a selected sum, whose + no position indicates",
      ~start="§3+4¦",
      ~edit=probe,
      ~expected="⟦3+4⟧     ≡ 7",
    ),
    entry_probe(
      "Toggle an entry's probe off at its =",
      ~start="(p¦=[8], q=2)",
      ~edit=probe @ probe,
      ~expected="(p=[8], q=2)",
    ),
    entry_probe(
      "A saved probe on an entry",
      ~start="(^^probe(p=[8]), q=2)¦",
      ~edit=[],
      ~expected="(p=⟦[8]⟧, q=2)     ≡ [8]",
    ),
  ];
};

/* The type probe goes on the selected term, as the value probe does */
let type_probe_tests = {
  let check_probe = (start: string) => {
    let z = perform(parse_zipper(start), [Probe(ToggleStatics)]);
    let term_data = CachedSyntax.init(z).term_data;
    check(
      list(string),
      start,
      [
        String.filter(start, ~f=c =>
          Char.is_digit(c) || Char.equal(c, ' ') || Char.equal(c, '+')
        ),
      ],
      List.map(z.refractors.manuals, ~f=((id, _)) =>
        Printer.of_segment(
          ~holes="?",
          TermData.segment(id, term_data) |> Option.value_exn,
        )
      ),
    );
  };
  List.map(["§3+4¦", "§5 + 6¦", "7 ¦+ 8"], ~f=start =>
    test_case("Type probe on the sum in " ++ start, `Quick, () =>
      check_probe(start)
    )
  )
  @ [
    /* The second parse has the same text and other ids, so the first one's
     * statics do not fit it. No spaces: Segment.equal ignores the ids of
     * tiles, but not those of spaces. */
    test_case(
      "Type probes on two parses of one text",
      `Quick,
      () => {
        check_probe("§3+4¦");
        check_probe("§3+4¦");
      },
    ),
  ];
};

let backspace = Action.Destruct(Local(Left, ByChar));

let shard_merge_tests = [
  probe_survives(
    "Probe survives backspacing the argument of f(x) (#2410)",
    ~start="f(x)¦",
    ~edit=mv_l(1) @ [backspace],
    ~expected="⟦f()⟧",
  ),
  probe_survives(
    "Probe survives forward-deleting the argument",
    ~start="f(x)¦",
    ~edit=mv_l(2) @ [Action.Destruct(Local(Right, ByChar))],
    ~expected="⟦f()⟧",
  ),
  probe_survives(
    "Probe survives in a call written with a space",
    ~start="f (x)¦",
    ~edit=mv_l(1) @ [backspace],
    ~expected="⟦f ()⟧",
  ),
  probe_survives(
    "Probe survives deleting a selected tuple argument",
    ~start="f(x, y)¦",
    ~edit=mv_l(1) @ sel_l(4) @ [backspace],
    ~expected="⟦f()⟧",
  ),
  probe_survives(
    "Probe survives emptying a list literal",
    ~start="[x]¦",
    ~edit=mv_l(1) @ [backspace],
    ~expected="⟦[]⟧",
  ),
  probe_survives(
    "Probe survives emptying a constructor pattern",
    ~start="fun Some(x)¦ -> 1",
    ~edit=mv_l(1) @ [backspace],
    ~expected="fun ⟦Some()⟧ -> 1",
  ),
  /* The merged `ifthen` or `thenelse` must not take the id of the if-tile,
   * whose third delimiter is still there: reassembly would crash. */
  test(
    ~name="Deleting all between `if` and `then` merges without crashing",
    ~acts=mk("if x ¦then y else z") @ sel_l(3) @ [backspace],
    ~goal="if¦then~ y else z",
  ),
  test(
    ~name="Deleting all between `then` and `else` merges without crashing",
    ~acts=mk("if x then y ¦else z") @ sel_l(3) @ [backspace],
    ~goal="if x~ then¦else~ z",
  ),
];

/* Delete the opener before the caret and type it again. */
let retype = (opener: string): list(Action.t) => [
  Action.Destruct(Local(Left, ByToken)),
  ...string_to_ltr_actions(opener),
];

/* A retyped opener takes back the closer that waits for it, though another
 * delimiter is missing between the two or around them. */
let retype_opener_tests = [
  /* Read anew, these would be other forms where they stand, or none: `type`
     that of an expression, with an `in`, and `poly` just a word. The `type` is,
     as its `=` is a token by itself there, and waits for nobody. */
  test_reconnection(
    ~name="Retype a module's type past an unclosed paren",
    ~acts=
      mk("{ let x = (1);¦ type T = Int }")
      @ [backspace, backspace]
      @ mv_r(6)
      @ retype("type"),
    ~goal="{ let x = (1 ~type¦ T = Int }",
    ~missing=[")", "in"],
  ),
  test_reconnection(
    ~name="Retype a module's module past an unclosed paren",
    ~acts=
      mk("{ let x = (1);¦ module M = {} }")
      @ [backspace, backspace]
      @ mv_r(8)
      @ retype("module"),
    ~goal="{ let x = (1~ module¦ M = {} }",
    ~missing=[")", "in"],
  ),
  test_reconnection(
    ~name="Retype poly in a type missing its =",
    ~acts=
      mk("type T =¦ poly A -> A") @ [backspace] @ mv_r(6) @ retype("poly"),
    ~goal="type T ~ poly¦ A -> A",
    ~missing=["=", "in"],
  ),
  test_reconnection(
    ~name="Retype rec in a type missing its =",
    ~acts=
      mk("type T =¦ rec A -> A") @ [backspace] @ mv_r(5) @ retype("rec"),
    ~goal="type T ~ rec¦ A -> A",
    ~missing=["=", "in"],
  ),
  test_reconnection(
    ~name="Retype abs in a type missing its =",
    ~acts=
      mk("type T =¦ abs a -> a") @ [backspace] @ mv_r(5) @ retype("abs"),
    ~goal="type T ~ abs¦ a -> a",
    ~missing=["=", "in"],
  ),
  test_reconnection(
    ~name="Retype a rule's | past an unclosed paren, its case gone",
    ~acts=
      mk("case¦ 1 | a => (1 | b => 2 end")
      @ [Destruct(Local(Left, ByToken))]
      @ mv_r(14)
      @ retype("|"),
    ~goal=" 1 | a => (1 |¦ b => 2 end",
    ~missing=[")", "case"],
  ),
  /* A closer without its opener stands between the two. */
  test_reconnection(
    ~name="Retype a ( past an unopened ]",
    ~acts=mk("(¦1 + 2] + 3)") @ retype("("),
    ~goal="(¦1 + 2] + 3)",
    ~missing=["["],
  ),
  test_reconnection(
    ~name="Retype a [ past an unopened )",
    ~acts=mk("[¦1 + 2) + 3]") @ retype("["),
    ~goal="[¦1 + 2) + 3]",
    ~missing=["("],
  ),
  test_reconnection(
    ~name="Retype test past an unopened )",
    ~acts=mk("test¦ 1) end") @ retype("test"),
    ~goal="test¦ 1) end",
    ~missing=["("],
  ),
  test_reconnection(
    ~name="Retype if past an unopened )",
    ~acts=mk("if¦ a) then 1 else 2") @ retype("if"),
    ~goal="if¦ a) then 1 else 2",
    ~missing=["("],
  ),
  test_reconnection(
    ~name="Retype fun past an unopened )",
    ~acts=mk("fun¦ x) -> 1") @ retype("fun"),
    ~goal="fun¦ x) -> 1",
    ~missing=["("],
  ),
  test_reconnection(
    ~name="Retype case past an unopened )",
    ~acts=mk("case¦ x) | 1 => 1 end") @ retype("case"),
    ~goal="case¦ x) | 1 => 1 end",
    ~missing=["("],
  ),
  test_reconnection(
    ~name="Retype let past an unopened )",
    ~acts=mk("let¦ a) = 1 in a") @ retype("let"),
    ~goal="let¦ a) = 1 in a",
    ~missing=["("],
  ),
  test_reconnection(
    ~name="Retype if past an unopened ) between its then and else",
    ~acts=mk("let a = if¦ true then 1) else 2") @ retype("if"),
    ~goal="let a = if¦ true then 1) else 2",
    ~missing=["in", "("],
  ),
  /* And here an opener without its closer, in a `let` without its `in`. */
  test_reconnection(
    ~name="Retype a ( past an unclosed [",
    ~acts=
      mk("let a = (1 + [2) in¦ a")
      @ [Destruct(Local(Left, ByToken))]
      @ mv_l(8)
      @ retype("("),
    ~goal="let a = (¦1 + [2) ~ a",
    ~missing=["in", "]"],
  ),
  test_reconnection(
    ~name="Retype a ( past a let missing its in",
    ~acts=
      mk("let a = (let b = 1) in¦ a")
      @ [Destruct(Local(Left, ByToken))]
      @ mv_l(11)
      @ retype("("),
    ~goal="let a = (¦let b = 1) ~ a",
    ~missing=["in", "in"],
  ),
  /* The form is the same one as before, with its id and so its probe. */
  probe_survives(
    "Probe survives retyping a call's ( in a let being typed",
    ~start="let a = f(x)¦",
    ~edit=mv_l(2) @ retype("("),
    ~expected="let a = ⟦f(x)⟧",
  ),
  probe_survives(
    "Probe survives retyping a call's ( in a let whose in is gone",
    ~start="let a = f(x)¦ in a",
    ~edit=
      mv_r(3)
      @ [Action.Destruct(Local(Left, ByToken))]
      @ mv_l(3)
      @ retype("("),
    ~expected="let a = ⟦f(x)⟧ ⧖ a",
  ),
  probe_survives(
    "Probe survives retyping a list's [ in a let being typed",
    ~start="let a = [1, 2]¦",
    ~edit=mv_l(5) @ retype("["),
    ~expected="let a = ⟦[1, 2]⟧",
  ),
  probe_survives(
    "Probe survives retyping an if in a let being typed",
    ~start="let a = if¦ true then 1 else 2",
    ~edit=retype("if"),
    ~expected="let a = ⟦if true then 1 else 2⟧",
  ),
];

let fold = Action.Project(SetIndicated(Specific(Fold)));

let has_fold = (z: Zipper.t): bool =>
  List.exists(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Projector(pr) => Poly.equal(pr.kind, Fold)
        | Tile(_)
        | Grout(_)
        | Secondary(_) => false
        },
    Zipper.unselect_and_zip(z),
  );

/* End comes after the whole rendering, including wrappers. */
let check_printed_end = (~projector_to_segment=?, z) => {
  let text = Printer.of_zipper(~projector_to_segment?, z);
  check(
    string,
    "caret after rendered text",
    text ++ caret_char,
    Printer.of_zipper(~projector_to_segment?, ~caret=caret_char, z),
  );
};

/* Stripping markers from Printer.of_zipper equals the marker-free rendering. */
let stripping_markers_matches_unmarked =
    (
      ~holes,
      ~concave_holes,
      ~projector_to_segment,
      ~caret,
      ~selection_anchor,
      z,
    ) => {
  let plain =
    Printer.of_zipper(~holes, ~concave_holes, ~projector_to_segment, z);
  let marked =
    Printer.of_zipper(
      ~holes,
      ~concave_holes,
      ~projector_to_segment,
      ~caret?,
      ~selection_anchor?,
      z,
    );
  let stripped =
    marked
    |> String.substr_replace_all(~pattern=caret_char, ~with_="")
    |> String.substr_replace_all(~pattern=selection_char, ~with_="");
  String.equal(stripped, plain);
};

/* An inner-token marker sits at that token's grapheme offset, regardless of
   the hole strings or projector renderer. */
let inner_marker_sits_at_token_offset =
    (~holes, ~concave_holes, ~projector_to_segment, z: Zipper.t) => {
  let split_once = (marker, s) =>
    switch (StringUtil.plain_split(s, marker)) {
    | [before, after] => Some((before, after))
    | []
    | [_]
    | [_, _, _, ..._] => None
    };
  let check_piece_offset = (marker, rendered, piece, idx) =>
    switch (Piece.token_of(piece), split_once(marker, rendered)) {
    | (Some(tok), Some((before, after))) =>
      let (prefix, suffix) = Token.split_nth(tok, idx + 1);
      String.is_suffix(before, ~suffix=prefix)
      && String.is_prefix(after, ~prefix=suffix);
    | (None, _)
    | (_, None) => false
    };
  let caret_ok =
    switch (z.caret, z.selection.content) {
    | (Outer, _) => true
    | (Inner(idx), [_, ..._]) =>
      switch (Selection.focus_piece(z.selection)) {
      | None => false
      | Some(piece) =>
        let rendered =
          Printer.of_zipper(
            ~holes,
            ~concave_holes,
            ~projector_to_segment,
            ~caret=caret_char,
            z,
          );
        check_piece_offset(caret_char, rendered, piece, idx);
      }
    | (Inner(idx), []) =>
      switch (Zipper.generalized_neighbor(Right, z)) {
      | None => true
      | Some(piece) =>
        let rendered =
          Printer.of_zipper(
            ~holes,
            ~concave_holes,
            ~projector_to_segment,
            ~caret=caret_char,
            z,
          );
        let token_ok = check_piece_offset(caret_char, rendered, piece, idx);
        let outer_ok =
          if (List.is_empty(z.refractors.manuals)) {
            let outer_rendered =
              Printer.of_zipper(
                ~holes,
                ~concave_holes,
                ~projector_to_segment,
                ~caret=caret_char,
                {
                  ...z,
                  caret: Outer,
                },
              );
            switch (
              split_once(caret_char, outer_rendered),
              split_once(caret_char, rendered),
            ) {
            | (Some((outer_before, _)), Some((inner_before, _))) =>
              Token.length(inner_before) == Token.length(outer_before)
              + idx
              + 1
            | (None, _)
            | (_, None) => false
            };
          } else {
            true;
          };
        token_ok && outer_ok;
      }
    };
  let anchor_ok =
    switch (
      Selection.is_empty(z.selection)
        ? CaretBase.Outer : z.selection.anchor_caret,
      Selection.anchor_piece(z.selection),
    ) {
    | (Inner(idx), Some(piece)) when !z.selection.smart_rounded =>
      let rendered =
        Printer.of_zipper(
          ~holes,
          ~concave_holes,
          ~projector_to_segment,
          ~selection_anchor=selection_char,
          z,
        );
      check_piece_offset(selection_char, rendered, piece, idx);
    | (Outer, _)
    | (Inner(_), None)
    | (Inner(_), Some(_)) => true
    };
  caret_ok && anchor_ok;
};

let number_after_grout = spaces =>
  Zipper.unzip(
    ~direction=Left,
    [
      Piece.Grout(Grout.mk(~spaces, Convex)),
      Piece.mk_tile((Tok("234"), Exp), []),
    ],
  );

let printer_marker_law = {
  open QCheck.Gen;
  let base_zippers = [
    parse_zipper("1¦ + 234"),
    parse_zipper("let abc = 123 + ¦ in 456"),
    parse_zipper("1 + §234¦"),
    parse_zipper("let x = 1 in\n234 + ¦567"),
    perform(parse_zipper("1¦ + 234"), [Probe(ToggleManual), Move(End)]),
    perform(parse_zipper("1 + §2¦ + 345"), [fold, Move(End)]),
    perform(
      parse_zipper("1 + §2¦"),
      [fold, Select(All), fold, Move(End)],
    ),
    number_after_grout(0),
    number_after_grout(2),
    Zipper.unzip(
      ~direction=Left,
      [
        Piece.mk_tile((Tok("12"), Exp), []),
        Piece.mk_grout(Concave),
        Piece.mk_tile((Tok("345"), Exp), []),
      ],
    ),
  ];
  let step =
    oneof_list([
      Action.Move(Local(Left, ByChar)),
      Move(Local(Right, ByChar)),
      Move(Local(Left, ByToken)),
      Move(Local(Right, ByToken)),
      Select(Resize(Local(Left, ByChar))),
      Select(Resize(Local(Right, ByChar))),
      Select(Resize(Local(Left, ByToken))),
      Select(Resize(Local(Right, ByToken))),
      Unselect,
    ]);
  let hole_str = oneof_list(["", " ", "?", "~", "⟨⟩", "  ", "<hole>"]);
  let renderers =
    oneof_list([
      ("invoke", Triggers.projector_to_invoke),
      ("unwrap", pr => Piece.unparenthesize(pr.ProjectorCore.syntax)),
      ("empty", _ => []),
    ]);
  let marker_modes =
    oneof_list([
      ("caret", Some(caret_char), None),
      ("anchor", None, Some(selection_char)),
      ("both", Some(caret_char), Some(selection_char)),
    ]);
  let gen = {
    let* base = oneof_list(base_zippers);
    let* acts = list_size(int_range(0, 8), step);
    let* holes = hole_str;
    let* concave_holes = hole_str;
    let* renderer = renderers;
    let+ markers = marker_modes;
    let z =
      List.fold(acts, ~init=base, ~f=(z, a) =>
        switch (perform_one(a, z)) {
        | Ok(z) => z
        | Error(_) => z
        }
      );
    (z, holes, concave_holes, renderer, markers);
  };
  let cases =
    QCheck.make(
      ~print=
        ((z, holes, concave_holes, (r_name, _), (m_name, _, _))) =>
          Printf.sprintf(
            "holes=%S concave=%S renderer=%s mode=%s zipper=%s",
            holes,
            concave_holes,
            r_name,
            m_name,
            printer(z),
          ),
      gen,
    );
  QuickAndSlow.law(
    ~quick=20,
    ~count=200,
    "Printer.of_zipper strips cleanly and places inner markers at token offsets",
    cases,
    (
      (
        z,
        holes,
        concave_holes,
        (_, projector_to_segment),
        (_, caret, selection_anchor),
      ),
    ) => {
    stripping_markers_matches_unmarked(
      ~holes,
      ~concave_holes,
      ~projector_to_segment,
      ~caret,
      ~selection_anchor,
      z,
    )
    && inner_marker_sits_at_token_offset(
         ~holes,
         ~concave_holes,
         ~projector_to_segment,
         z,
       )
  });
};

let fold_tests = [
  test_case(
    "End after a renderer returns another fold",
    `Quick,
    () => {
      let z =
        perform(
          parse_zipper("1 + §2¦"),
          [fold, Select(All), fold, Move(End)],
        );
      check_printed_end(
        ~projector_to_segment=pr => Piece.unparenthesize(pr.syntax),
        z,
      );
    },
  ),
  test_case(
    "End after a probe and a fold",
    `Quick,
    () => {
      let z =
        perform(
          parse_zipper("1¦ + 2"),
          [Probe(ToggleManual), Move(End), fold, Move(End)],
        );
      check_printed_end(z);
    },
  ),
  test_case(
    "Selection inside a token after a probe",
    `Quick,
    () => {
      let z =
        perform(
          parse_zipper("1¦ + 234"),
          [Probe(ToggleManual), Move(End)] @ mv_l(1) @ sel_l(1),
        );
      check(string, "inside", "^^probe(1) + 2¦3§4", printer(z));
    },
  ),
  test_case(
    "Inner caret after a grout matches printed hole width",
    `Quick,
    () => {
      let z_of = spaces =>
        perform(
          number_after_grout(spaces),
          [Move(Local(Right, ByToken)), Move(Local(Right, ByChar))],
        );
      check(
        string,
        "empty hole string",
        "2¦34",
        Printer.of_zipper(~holes="", ~caret=caret_char, z_of(0)),
      );
      check(
        string,
        "wide hole string",
        "⟨⟩2¦34",
        Printer.of_zipper(~holes="⟨⟩", ~caret=caret_char, z_of(0)),
      );
      check(
        string,
        "multi-space grout",
        "  2¦34",
        Printer.of_zipper(~caret=caret_char, z_of(2)),
      );
    },
  ),
  test_case(
    "Print the caret and selection around a fold",
    `Quick,
    () => {
      let z = perform(parse_zipper("1 + §2¦"), [fold, Move(End)]);
      check(
        string,
        "anchor only",
        "1 + ^^fold(2)§",
        Printer.of_zipper(
          ~selection_anchor=selection_char,
          perform(z, sel_l(1)),
        ),
      );
      check(
        string,
        "both boundaries of an empty rendering",
        "1 + ¦§",
        Printer.of_zipper(
          ~caret=caret_char,
          ~selection_anchor=selection_char,
          ~projector_to_segment=_ => [],
          perform(z, sel_l(1)),
        ),
      );
      check(string, "after", "1 + ^^fold(2)¦", printer(z));
      check(
        string,
        "selected",
        "1 + ¦^^fold(2)§",
        printer(perform(z, sel_l(1))),
      );
      check(
        string,
        "custom rendering",
        "1 + 2¦",
        Printer.of_zipper(
          ~caret=caret_char,
          ~projector_to_segment=pr => Piece.unparenthesize(pr.syntax),
          z,
        ),
      );
    },
  ),
  /* A projector stands for a whole term, and a header has no body for
     the `in` to take. */
  test_case(
    "A let header without its body doesn't fold",
    `Quick,
    () => {
      let z = parse_zipper("let x = 1 in\n§let y = 2 in¦\nx + y");
      check(
        bool,
        "fold refused",
        true,
        switch (perform_one(fold, z)) {
        | Error(Cant_project) => true
        | Ok(_)
        | Error(_) => false
        },
      );
    },
  ),
  test_case(
    "A selected tuple label doesn't fold",
    `Quick,
    () => {
      let z = parse_zipper("(§a¦=1, b=2)");
      check(
        bool,
        "fold refused",
        true,
        switch (perform_one(fold, z)) {
        | Error(Cant_project) => true
        | Ok(_)
        | Error(_) => false
        },
      );
    },
  ),
  test_case(
    "A whole selected term folds",
    `Quick,
    () => {
      let z = parse_zipper("let x = 1 in\nlet y = 2 in\n§x + y¦");
      check(bool, "folded", true, has_fold(perform(z, [fold])));
    },
  ),
  test_case(
    "The let at the caret folds",
    `Quick,
    () => {
      let z = parse_zipper("let x = 1 in\n¦let y = 2 in\nx + y");
      check(bool, "folded", true, has_fold(perform(z, [fold])));
    },
  ),
  test_case(
    "Only backspace right after a fold takes the fold away",
    `Quick,
    () => {
      let folded =
        perform(parse_zipper("§t¦ + 2"), [fold, Action.Move(End)]);
      let delete = Action.Destruct(Local(Right, ByChar));
      let left = Action.Select(Resize(Local(Left, ByChar)));
      let folds = (name, expected, acts) =>
        check(bool, name, expected, has_fold(perform(folded, acts)));
      let selected = [left, left, left, left];
      folds("cut from its edge", true, selected @ [Cut]);
      check(
        string,
        "only the cut text is gone",
        "^^fold(t)",
        Printer.of_segment(
          Zipper.unselect_and_zip(perform(folded, selected @ [Cut])),
        ),
      );
      folds("delete a selection from its edge", true, selected @ [delete]);
      folds("delete at its edge", true, mv_l(4) @ [delete]);
      folds(
        "backspace at its edge",
        false,
        mv_l(4) @ [Destruct(Local(Left, ByChar))],
      );
    },
  ),
  test_case(
    "Backspace inside the token after a fold deletes a character of it",
    `Quick,
    () => {
      let folded =
        perform(parse_zipper("§t¦&&u"), [fold, Action.Move(End)]);
      check(
        string,
        "the first & is gone",
        "^^fold(t)&u",
        Printer.of_segment(
          Zipper.unselect_and_zip(
            perform(folded, mv_l(2) @ [Destruct(Local(Left, ByChar))]),
          ),
        ),
      );
      /* The caret is in &&. Removing that token leaves an operator
         hole (printed as a space) between the intact fold and u. */
      check(
        string,
        "by word, both ampersands go and the fold stays closed",
        "^^fold(t) u",
        Printer.of_segment(
          Zipper.unselect_and_zip(
            perform(folded, mv_l(2) @ [Destruct(Local(Left, ByToken))]),
          ),
        ),
      );
    },
  ),
  test_case(
    "Cmd+Backspace deletes what is selected, or to the start of the line",
    `Quick,
    () => {
      let to_line_start = Action.Destruct(Line(Left));
      let after = (at, acts) =>
        Printer.of_segment(
          Zipper.unselect_and_zip(perform(parse_zipper(at), acts)),
        );
      /* A hole stands where the text was, and prints as a space. */
      check(
        string,
        "selected",
        "1 +   + 4",
        after("1 + §23¦ + 4", [to_line_start]),
      );
      check(
        string,
        "nothing selected",
        "  + 4",
        after("1 + 23¦ + 4", [to_line_start]),
      );
    },
  ),
  test_case(
    "Fold with a selection that ends inside a word, then type",
    `Quick,
    () => {
      let z = parse_zipper("let a§b¦x = 1 in 2");
      check(
        string,
        "typed after the fold",
        "let ^^fold(abx)+? = 1 in 2",
        Printer.of_segment(
          ~holes=convex_char,
          Zipper.unselect_and_zip(perform(z, [fold, Insert("+")])),
        ),
      );
    },
  ),
];
/* The parens a hole keeps for a postfix `(…)` take an id of their own,
   derived from the paren tile's, and carry that tile's incomplete mask
   under it: the term's ids stay distinct (statics keys its info by id),
   and a `)` not yet typed isn't printed. */
let hole_parens_tests = {
  let term_of = acts =>
    MakeTerm.from_zip_for_sem(perform(Zipper.init(), acts), ~root=Exp).term;
  let distinct_ids = text =>
    test_case(
      "Distinct ids: " ++ text,
      `Quick,
      () => {
        let ids = Test_Exp.ids_of_exp(term_of(mk(text ++ "¦")));
        check(
          int,
          "distinct ids",
          List.length(ids),
          List.length(List.dedup_and_sort(ids, ~compare=Id.compare)),
        );
      },
    );
  [
    distinct_ids("1:A(Int)"),
    distinct_ids("1:a(b)"),
    distinct_ids("x:a b(c"),
    test_case(
      "A `)` not yet typed isn't printed",
      `Quick,
      () => {
        let term =
          term_of(mk("x:a b(c)¦") @ [Destruct(Local(Left, ByChar))]);
        let printed =
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            term,
          )
          |> Printer.of_segment(~holes="?", ~refractors=[]);
        /* Parens printing adds come in pairs; `x:a b(c` has one open. */
        check(
          int,
          "unclosed parens in " ++ printed,
          1,
          String.count(printed, ~f=Char.equal('('))
          - String.count(printed, ~f=Char.equal(')')),
        );
      },
    ),
  ];
};

/* What the laws below are checked on: random steps, of any size and in any
 * direction, from a random place in one of a few programs */
module Selecting = {
  let by_char: list(Action.move) = [
    Local(Left, ByChar),
    Local(Right, ByChar),
    Local(Left, BySmart),
    Local(Right, BySmart),
    Vertical(Up, ByChar),
    Vertical(Down, ByChar),
    Point(Point.mk(~row=0, ~col=6), Some(ByChar)),
    Point(Point.mk(~row=1, ~col=1), Some(BySmart)),
  ];
  let by_token: list(Action.move) = [
    Local(Left, ByToken),
    Local(Right, ByToken),
    Vertical(Up, ByToken),
    Vertical(Down, ByToken),
    Point(Point.mk(~row=0, ~col=6), Some(ByToken)),
    Line(Left),
    Line(Right),
    Start,
    End,
  ];
  let extending: list(Action.select) =
    List.map(~f=move => Resize(move), by_char @ by_token);
  let switching_ends: list(Action.select) = [
    ToggleFocus,
    SetFocus(Left),
    SetFocus(Right),
  ];

  let programs =
    QCheck.oneof_list(
      ~print=Fn.id,
      [
        "foo hello",
        "f(fun ab -> ab)",
        "let ab = (12, 34) in\nab + cd",
        "if ab then # cd # ef\nelse [gh]",
        "(let ab = \"c d\" in ab",
      ],
    );

  let law = (name, steps, holds) =>
    QuickAndSlow.law(
      ~quick=6,
      ~count=200,
      name,
      QCheck.(
        triple(
          programs,
          int_bound(30),
          list_small(oneof_list(~print=show_select, steps)),
        )
      ),
      ((text, chars_after, steps)) => {
        let chars_after =
          min(chars_after, List.length(Token.to_list(text)));
        holds(perform(parse_text(text), mv_l(chars_after)), steps);
      },
    );

  /* Whatever the reason, a refused step leaves the zipper as it was */
  let step = (z: Zipper.t, step: Action.select): Zipper.t =>
    perform_one(Select(step), z) |> Result.ok |> Option.value(~default=z);

  /* A law of every selection, whatever steps made it */
  let law_of_selections = (name, holds) =>
    law(
      name,
      extending @ switching_ends,
      (z, steps) => {
        let z = List.fold_left(steps, ~init=z, ~f=step);
        Selection.is_empty(z.selection) || holds(z);
      },
    );
};

/* Law: extending a selection moves only its focus, so any run of extending
 * steps leaves the starting point where it was. */
let extending_keeps_start = {
  let start = (z: Zipper.t): Point.t =>
    Zipper.drag_anchor_point(CachedSyntax.init(z).measured, z);
  let rec holds = (z, steps) =>
    switch (steps) {
    | [] => true
    | [step, ...steps] =>
      let z' = Selecting.step(z, step);
      Point.equals(start(z), start(z')) && holds(z', steps);
    };
  Selecting.law(
    "Extending a selection never moves its starting point",
    Selecting.extending,
    holds,
  );
};

/* The projectors that can be put on the selection */
let projectors_offered = (z: Zipper.t): list(ProjectorCore.Kind.t) =>
  List.filter(
    [ProjectorCore.Kind.Fold, ...ProjectorCore.Kind.livelit_projectors],
    ~f=kind =>
    Result.is_ok(perform_one(Project(SetIndicated(Specific(kind))), z))
  );

let selection_laws = {
  let copied = copied_text;
  let ends = (z: Zipper.t): (Point.t, Point.t) => {
    let measured = CachedSyntax.init(z).measured;
    (
      Option.value_exn(Zipper.selection_anchor_point(measured, z)),
      Zipper.Caret.point(measured, z),
    );
  };
  /* The program before, in and after the range that is shown selected */
  let shown = (z: Zipper.t): (string, string, string) => {
    let split = (text, on) =>
      switch (StringUtil.plain_split(text, on)) {
      | [before, after] => (before, after)
      | _ => Alcotest.fail("Expected one " ++ on ++ " in: " ++ text)
      };
    let (first, last) =
      switch (z.selection.focus) {
      | Right => (selection_char, caret_char)
      | Left => (caret_char, selection_char)
      };
    let (before, rest) =
      z
      |> Printer.of_zipper(
           ~caret=caret_char,
           ~selection_anchor=selection_char,
         )
      |> split(_, first);
    let (selected, after) = split(rest, last);
    (before, selected, after);
  };
  /* Deleting can change the spaces and holes between what is left */
  let without_space = String.filter(~f=c => !Char.is_whitespace(c));
  /* Deleting part of a string or comment has to leave it closed, so it can
   * keep or add a delimiter */
  let ends_within_string_or_comment = ({ caret, selection, _ }: Zipper.t) =>
    List.exists(
      [
        (caret, Selection.focus_piece(selection)),
        (
          Selection.shown_anchor(selection),
          Selection.anchor_piece(selection),
        ),
      ],
      ~f=
        fun
        | (CaretBase.Inner(_), Some(p)) =>
          Option.exists(Piece.token_of(p), ~f=Token.is_string_or_comment)
        | (Inner(_), None)
        | (Outer, _) => false,
    );
  /* Steps rejoin only where they take a form apart, so check it all */
  let joined = (z: Zipper.t) =>
    Segment.equal(
      z.selection.content,
      Segment.reassemble(z.selection.content),
    )
    && Poly.equal(z.relatives, Relatives.reassemble(z.relatives));
  [
    extending_keeps_start,
    Selecting.law_of_selections("Selecting keeps every form joined", joined),
    /* A walk joins once, at its end, so its steps meet forms that are not
     * joined yet; one step at a time, they meet only joined ones */
    Selecting.law_of_selections("A long walk is many short ones", z =>
      List.for_all(
        [(Direction.Left, Start), (Right, End)],
        ~f=((d, extreme: Action.move)) => {
          let rec one_by_one = (z: Zipper.t): Zipper.t =>
            switch (perform_one(Select(Resize(Local(d, ByToken))), z)) {
            | Ok(z) => one_by_one(z)
            | Error(_) => z
            };
          let short: Zipper.t = one_by_one(z);
          let long: Zipper.t = Selecting.step(z, Resize(extreme));
          Selection.equal(short.selection, long.selection)
          && Poly.equal(short.relatives, long.relatives)
          && Poly.equal(short.caret, long.caret);
        },
      )
    ),
    /* So a walk can ask for them at every step without joining its forms */
    Selecting.law_of_selections(
      "The tokens next to the focus are those next to the caret it leaves", z =>
      switch (z.caret) {
      | Inner(_) => true
      | Outer =>
        Poly.equal(
          Zipper.generalized_neighbors(z),
          Zipper.generalized_neighbors(Zipper.unselect(z)),
        )
      }
    ),
    Selecting.law_of_selections("Switching ends keeps the selected text", z =>
      List.for_all(
        Selecting.switching_ends,
        ~f=step => {
          let z' = perform(z, [Select(step)]);
          let (anchor, focus) = ends(z);
          let expected =
            switch (step) {
            | SetFocus(d) => d
            | ToggleFocus => Direction.toggle(z.selection.focus)
            /* Selecting.switching_ends supplies only SetFocus and ToggleFocus.
               Add an expected direction here before extending that list. */
            | _ => assert(false)
            };
          let switched = !Direction.equal(z.selection.focus, expected);
          Direction.equal(expected, z'.selection.focus)
          && String.equal(copied(z), copied(z'))
          && Poly.equal(
               ends(z'),
               switched ? (focus, anchor) : (anchor, focus),
             );
        },
      )
    ),
    Selecting.law_of_selections(
      "Formatting keeps the text selected or selects nothing", z => {
      let z' = perform(z, [Format(Pretty)]);
      Selection.is_empty(z'.selection)
      || String.equal(without_space(copied(z)), without_space(copied(z')));
    }),
    Selecting.law_of_selections("Indenting keeps the text selected", z => {
      let z' = perform(z, [AdjustIndent(Right, Always)]);
      String.equal(without_space(copied(z)), without_space(copied(z')));
    }),
    Selecting.law_of_selections("Copying gives the text shown selected", z => {
      let (_, selected, _) = shown(z);
      String.equal(selected, copied(z));
    }),
    Selecting.law_of_selections("Deleting removes the text shown selected", z =>
      ends_within_string_or_comment(z)
      || {
        let (before, _, after) = shown(z);
        let deleted = perform(z, [Destruct(Local(Left, ByChar))]);
        String.equal(
          without_space(before ++ after),
          without_space(Printer.of_zipper(~holes="", deleted)),
        );
      }
    ),
    Selecting.law_of_selections(
      "What is offered and restored depends only on the range selected",
      z => {
        let (anchor, focus) = ends(z);
        let select = (anchor, focus) =>
          perform(
            z,
            [
              Move(Point(anchor, None)),
              Select(Resize(Point(focus, Some(ByChar)))),
            ],
          );
        let same_offered = z' =>
          List.equal(
            ProjectorCore.Kind.equal,
            projectors_offered(z),
            projectors_offered(z'),
          );
        let indented = z =>
          printer(perform(z, [AdjustIndent(Right, Always)]));
        let again = select(anchor, focus);
        same_offered(again)
        && same_offered(select(focus, anchor))
        && String.equal(indented(z), indented(again));
      },
    ),
  ];
};

/* A selection taking in all of a form is the same however it was made */
let selection_form_tests = {
  let offers = (name, acts, expected) =>
    test_case(name, `Quick, () =>
      check(
        bool,
        name,
        expected,
        List.mem(
          projectors_offered(perform(Zipper.init(), acts)),
          Fold,
          ~equal=ProjectorCore.Kind.equal,
        ),
      )
    );
  /* One of the lines is a comment already, though it is inside the form */
  let toggles_comments = (how, select) =>
    test(
      ~name="Comment every mixed line of a form selected " ++ how,
      ~acts=mk("¦let x =\n# c #\n1 in x") @ select @ [ToggleLineComment],
      ~goal="§# let x =\n#   # c #\n#   1 in x?¦",
    );
  [
    offers(
      "Fold is offered on a form selected by token",
      mk({|¦fun x -> x|}) @ sel_r_token(7),
      true,
    ),
    offers(
      "Fold is offered on a form selected by char, then by token",
      mk({|f¦un x -> x|}) @ sel_r(1) @ sel_r_token(7),
      true,
    ),
    offers(
      "Fold is offered on a form selected by char",
      mk({|¦fun x -> x|}) @ sel_r(10),
      true,
    ),
    offers(
      "Fold is offered on a form selected by smart steps",
      mk({|¦fun x -> x|}) @ sel_smart_r(9),
      true,
    ),
    offers(
      "Fold is not offered on part of a form",
      mk({|¦fun x -> x|}) @ sel_r_token(5),
      false,
    ),
    test_case(
      "Toggle marks every line of a mixed selection inside nested forms",
      `Quick,
      () => {
        let z = parse_zipper("§((1\n# c #\n))¦");
        let after = perform(z, [ToggleLineComment]);
        check(
          string,
          "mixed lines",
          "§# ((1\n# # c #\n# ))?¦",
          printer(after),
        );
      },
    ),
    toggles_comments("by token", sel_r_token(12)),
    toggles_comments("by smart steps", sel_smart_r(14)),
    test(
      ~name="Lines are toggled when the selection ends inside a token",
      ~acts=mk("let x = 1 in¦\nxyz") @ sel_r(3) @ [ToggleLineComment],
      ~goal="§# let x = 1 in\n# xyz?¦",
    ),
    test(
      ~name="Only its own line is toggled when it starts inside a first word",
      ~acts=mk("let x = 1 in\nxyz¦") @ sel_l(2) @ [ToggleLineComment],
      ~goal="let x = 1 in\n§# xyz?¦",
    ),
    test(
      ~name="Indenting keeps a form selected by char, then by token",
      ~acts=
        mk({|l¦et x = 1 in x|})
        @ sel_r(1)
        @ sel_r_token(9)
        @ [AdjustIndent(Right, Always)],
      ~goal={|  l§et x = 1 in¦ x|},
    ),
    test(
      ~name="Indenting keeps a form selected by char",
      ~acts=
        mk({|¦let x = 1 in x|}) @ sel_r(12) @ [AdjustIndent(Right, Always)],
      ~goal={|  §let x = 1 in¦ x|},
    ),
  ];
};

let tests = [
  ("Editing.TokenSplitting", token_splitting_tests),
  ("Editing.Fold", fold_tests @ printer_marker_law),
  ("Editing.PendingDelim", pending_delim_tests),
  ("Editing.DelimPrefixClass", delim_prefix_class_tests),
  ("Editing.DragToZeroWidth", drag_to_zero_width_tests),
  ("Editing.MoveAfterCharSelect", move_after_char_select_tests),
  ("Editing.SmartSelection", smart_selection_tests),
  ("Editing.Basic", basic_tests),
  ("Editing.Insertion", insertion_tests),
  ("Editing.Destruction", replacement_law @ destruct_tests),
  ("Editing.Format", format_tests),
  ("Editing.CaseIndent", case_indent_tests),
  ("Editing.NestedCase", nested_case_tests),
  ("Editing.CommaIndent", comma_indent_tests),
  ("Editing.InsertInMiddle", insert_in_middle_tests),
  ("Editing.Move", move_tests),
  ("Editing.Selection", selection_tests),
  ("Editing.Rescan", rescan_tests),
  ("Editing.Paste", paste_tests),
  ("Editing.Module", module_tests),
  ("Editing.SigAbstract", sig_abstract_tests),
  ("Editing.ShardTheft", shard_theft_tests),
  ("Editing.UnfinishedForm", unfinished_form_tests),
  ("Editing.SegmentCache", segment_cache_tests),
  ("Editing.RemoldSort", remold_sort_tests),
  ("Editing.LabelSort", label_sort_tests),
  ("Editing.ModuleObligation", module_obligation_tests),
  ("Editing.IncompleteChildSort", incomplete_child_sort_tests),
  ("Editing.WrapSelection", wrap_selection_tests),
  ("Editing.WrapCalculate", wrap_calculate_test),
  ("Editing.UnwrapQuote", unwrap_quote_tests),
  ("Editing.CommentToggle", comment_toggle_tests),
  ("Editing.CommentRemold", comment_remold_tests),
  ("Editing.CommentToggleExtra", comment_toggle_extra_tests),
  ("Editing.AncestorSort", ancestor_sort_tests),
  ("Editing.IncompleteListDump", incomplete_list_dump_tests),
  ("Editing.CrossBoundaryPaste", cross_boundary_paste_tests),
  ("Editing.CharSelection", char_selection_tests),
  ("Editing.SelectionForm", selection_form_tests),
  ("Editing.SelectionLaws", List.concat(selection_laws)),
  ("Editing.PasteOverSelection", paste_over_selection_tests),
  ("Editing.MultiDelimSelectionBugs", multi_delim_selection_bug_tests),
  ("Editing.MultiDelimBackpackBugs", multi_delim_backpack_tests),
  ("Editing.CrossBoundary", cross_boundary_tests),
  ("Editing.InnerDestruct", inner_destruct_tests),
  ("Editing.Grapheme", grapheme_tests),
  ("Editing.HoleParens", hole_parens_tests),
  ("Editing.EntryProbes", entry_probe_tests),
  ("Editing.TypeProbes", type_probe_tests),
  ("Editing.ShardMerge", shard_merge_tests),
  ("Editing.RetypeOpener", retype_opener_tests),
];
