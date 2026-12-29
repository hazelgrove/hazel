/* Independent tests prepared for #3565 on origin/finish/modules-solid.
   Covers EvalWorklist.pending_ids depth filtering, EvalResult one-shot result
   statics caching, and #3565's selection/caret formatting & indent regressions
   (150d12d302, 5fda4d3c24). Left out of test/haz3ltest.re until #3565 lands. */
open Alcotest;
open Haz3lcore;

/* Only the definitions and final expression outside the two functions
   should be pending. The same chain occurs at three different depths. */
let pending_excludes_function_bodies = () => {
  let chain = EditorWork.let_chain(4);
  let source =
    Printf.sprintf(
      "let f = fun x -> (%s) in let g = typfun a -> (%s) in %s",
      chain,
      chain,
      chain,
    );
  let st = EditorWork.statics(EditorWork.zipper_of(source));
  let ids = Language.EvalWorklist.pending_ids(st.info_map);
  check(
    int,
    "two functions, four definitions and the body",
    7,
    Util.Id.Map.length(ids),
  );
};

/* The result editor is checked when a result arrives, and is then kept until
   the next one does. */
let result_is_checked_once = () => {
  let settings = Language.CoreSettings.on;
  let calculate = (program, model) =>
    Web.EvalResult.Update.calculate(
      ~settings,
      ~queue_worker=None,
      ~is_edited=true,
      EditorWork.statics(~settings, EditorWork.zipper_of(program)),
      model,
    );
  let statics_of = (model: Web.EvalResult.Model.t) =>
    switch (model.display) {
    | Evaluation(Calculated(Some((_, editor)))) => editor.statics
    | Evaluation(Pending | Calculated(None))
    | Stepper(_) => fail("expected a displayed result")
    };
  let first = Web.EvalResult.Model.init |> calculate("1 + 2");
  let second = first |> calculate("3 + 4");
  check(
    bool,
    "the second result is checked",
    false,
    Language.Id.Map.is_empty(statics_of(second).info_map),
  );
  check(
    bool,
    "and kept",
    true,
    phys_equal(
      statics_of(second),
      statics_of(second |> calculate("3 + 4")),
    ),
  );
};

let inner_caret = (z: Zipper.t): option(int) =>
  switch (z.caret) {
  | Outer => None
  | Inner(idx) => Some(idx)
  };

/* 150d12d302: Changing leading spaces preserves the selected character of a
   delimiter, including its end in the middle of an unfinished form. */
let indent_delimiter = () => {
  let apply = (z, a) => Test_Editing.perform(z, [a]);
  let check_case = (source, keys, d) => {
    let z =
      List.fold(keys, ~init=Test_Editing.parse_zipper(source), ~f=apply);
    let print = Test_Editing.printer;
    check(bool, "a partial selection", true, Zipper.has_char_selection(z));
    let next = apply(z, Action.AdjustIndent(d, Always));
    check(
      string,
      "same selected character",
      (Util.Direction.equal(d, Right) ? "  " : "") ++ print(z),
      print(next),
    );
  };
  let start = [Action.Move(Start), Select(Resize(Local(Right, ByChar)))];
  let last = [
    Action.Select(Resize(Line(Right))),
    ApplyCompletion(All),
    Move(Local(Right, ByChar)),
    Select(Resize(Local(Left, ByChar))),
  ];
  check_case("let a =", last, Right);
  check_case("let a =", start, Left);
  check_case("if x then y else z", start, Right);
};

/* 5fda4d3c24: Format before an inner caret in a delimiter, and format a
   selection from a delimiter into a word. */
let format_inner_caret_in_delimiter = () =>
  List.iter(
    [
      ("test()e¦nd", "end"),
      ("let x = ()i¦n x", "in"),
      ("if ()t¦hen b else c", "then"),
    ],
    ~f=((marked, token)) => {
      let z = Test_Editing.parse_zipper(marked);
      List.iter(
        [Action.Format(Pretty), Format(Spacing)],
        ~f=format => {
          let after = Test_Editing.perform(z, [format]);
          check(
            option(string),
            marked,
            Some(token),
            Zipper.caret_token(after),
          );
          check(option(int), marked, Some(0), inner_caret(after));
        },
      );
    },
  );

let format_selection_from_delimiter = () =>
  List.iter(
    ["f§(a¦b)", "§(a¦b, c)", "f¦(a§b, c)", "§[a¦b, c]"],
    ~f=marked => {
      let z = Test_Editing.parse_zipper(marked);
      List.iter(
        [Action.Format(Pretty), Format(Spacing)],
        ~f=format => {
          let after = Test_Editing.perform(z, [format]);
          check(
            bool,
            marked ++ ": keeps non-empty selection",
            false,
            Selection.is_empty(after.selection),
          );
        },
      );
    },
  );

let tests = (
  "Prep3565",
  [
    test_case(
      "pending_ids excludes function bodies",
      `Quick,
      pending_excludes_function_bodies,
    ),
    test_case("result editor checked once", `Quick, result_is_checked_once),
    test_case(
      "indent a selection inside a delimiter (150d12d302)",
      `Quick,
      indent_delimiter,
    ),
    test_case(
      "format before an inner caret in a delimiter (5fda4d3c24)",
      `Quick,
      format_inner_caret_in_delimiter,
    ),
    test_case(
      "format a selection from a delimiter into a word (5fda4d3c24)",
      `Quick,
      format_selection_from_delimiter,
    ),
  ],
);
