/* The Line Numbers setting applies to every program cell, whichever mode
   renders it: cells show line numbers unless they opt out (as embedded
   snippets do), rather than each mode having to opt in. */

open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;

let globals = (~line_numbers) => {
  let settings = Web.Settings.Model.init;
  Web.Globals.Model.init(
    ~settings={
      ...settings,
      line_numbers,
    },
    (),
  );
};

let cell = (code: string): Web.CellEditor.Model.t =>
  Option.value_exn(Haz3lcore.Parser.to_zipper(~root=Exp, code))
  |> Haz3lcore.Editor.Model.mk(~root=Exp)
  |> Web.CellEditor.Model.mk
  |> Web.CellEditor.Update.calculate(
       ~settings=Web.Settings.Model.init.core,
       ~is_edited=true,
       ~stitch=x => x,
       ~queue_worker=None,
     );

let rec count_line_numbers = (node: H.t): int =>
  switch (node) {
  | Text(_)
  | Widget => 0
  | Element({ children, _ }) =>
    (H.has_class(node, ~cls="has-line-numbers") ? 1 : 0)
    + List.sum((module Int), children, ~f=count_line_numbers)
  };

let has_line_numbers = (node: H.t): bool => count_line_numbers(node) > 0;

let shown = (nodes: list(Virtual_dom.Vdom.Node.t)): bool =>
  List.exists(nodes, ~f=n => has_line_numbers(H.unsafe_convert_exn(n)));

let cell_view = (~line_numbers, ~lines=?, code) =>
  Web.CellEditor.View.view(
    ~globals=globals(~line_numbers),
    ~signal=_ => Ui_effect.Ignore,
    ~inject=_ => Ui_effect.Ignore,
    ~selected=None,
    ~lines?,
    cell(code),
  );

let cell_default = () => {
  check(
    bool,
    "a cell shows line numbers when the setting is on",
    true,
    shown([cell_view(~line_numbers=true, "1 + 2")]),
  );
  check(
    bool,
    "and not when it is off",
    false,
    shown([cell_view(~line_numbers=false, "1 + 2")]),
  );
  check(
    bool,
    "an embedded snippet can opt out",
    false,
    shown([cell_view(~line_numbers=true, ~lines=false, "1 + 2")]),
  );
};

/* Configuration renders its cell without passing ~lines at all. */
let configuration = () => {
  let configs =
    List.map(Web.ConfigurationMode.Model.all_of_config_type, ~f=ct =>
      (ct, cell("1 + 2"))
    );
  let view = line_numbers =>
    Web.ConfigurationMode.View.view(
      ~globals=globals(~line_numbers),
      ~signal=_ => Ui_effect.Ignore,
      ~inject=_ => Ui_effect.Ignore,
      ~selected=None,
      {
        current: 0,
        configs,
      },
    );
  check(bool, "Configuration shows line numbers", true, shown(view(true)));
  check(bool, "unless the setting is off", false, shown(view(false)));
};

/* A derivation's conclusion is a judgment in the tree, not a program, so it
   is the one cell that opts out; the other cells in the same exercise (the
   prelude and setup) still follow the setting. */
let rec concl_has_line_numbers = (node: H.t): bool =>
  switch (node) {
  | Text(_)
  | Widget => false
  | Element({ children, _ }) =>
    H.has_class(node, ~cls="deduction-concl")
      ? has_line_numbers(node)
      : List.exists(children, ~f=concl_has_line_numbers)
  };

let derivation_conclusion = () => {
  let spec = Web.DerivationExercise.blank_spec(~title="t", ~module_name="M");
  let model =
    Web.DerivationExerciseMode.Model.of_spec(
      ~settings=Web.Settings.Model.init.core,
      ~instructor_mode=false,
      spec,
    );
  let view =
    Web.DerivationExerciseMode.View.view(
      ~globals=globals(~line_numbers=true),
      ~signal=_ => Ui_effect.Ignore,
      ~inject=_ => Ui_effect.Ignore,
      ~inject_explainthis=_ => Ui_effect.Ignore,
      ~selection=None,
      model,
    );
  let nodes = List.map(view, ~f=H.unsafe_convert_exn);
  check(
    bool,
    "the exercise's other cells show line numbers",
    true,
    List.exists(nodes, ~f=has_line_numbers),
  );
  check(
    bool,
    "but the conclusion does not",
    false,
    List.exists(nodes, ~f=concl_has_line_numbers),
  );
};

/* Theorem exercises render three program cells (prelude, lemmas, theorem)
   without passing ~lines, plus result/proof editors inside the footer that
   use CodeEditable/CodeSelectable directly and must not show line numbers. */
let rec footer_has_line_numbers = (node: H.t): bool =>
  switch (node) {
  | Text(_)
  | Widget => false
  | Element({ children, _ }) =>
    H.has_class(node, ~cls="theorems")
    || H.has_class(node, ~cls="cell-result")
      ? has_line_numbers(node)
      : List.exists(children, ~f=footer_has_line_numbers)
  };

let rec has_class_in_tree = (cls: string, node: H.t): bool =>
  switch (node) {
  | Text(_)
  | Widget => false
  | Element({ children, _ }) =>
    H.has_class(node, ~cls)
    || List.exists(children, ~f=has_class_in_tree(cls))
  };

let theorem_exercise = () => {
  let base =
    Web.TheoremExercise.blank_spec(~title="t", ~module_name="M")
    |> Web.TheoremExerciseMode.Model.of_spec;
  let model: Web.TheoremExerciseMode.Model.t = {
    ...base,
    cells: {
      prelude: cell("let x = 1 in x"),
      lemmas: cell("1 + 2"),
      theorem: cell("theorem t = 1 == 1 in ()"),
    },
  };
  let render = line_numbers =>
    Web.TheoremExerciseMode.View.view(
      ~globals=globals(~line_numbers),
      ~take_focus=_ => Ui_effect.Ignore,
      ~inject=_ => Ui_effect.Ignore,
      ~inject_explainthis=_ => Ui_effect.Ignore,
      ~selection=None,
      model,
    )
    |> List.map(~f=H.unsafe_convert_exn);
  let on = render(true);
  let off = render(false);
  check(
    int,
    "all three program cells show line numbers when the setting is on",
    3,
    List.sum((module Int), on, ~f=count_line_numbers),
  );
  check(
    bool,
    "theorem proof footer is rendered",
    true,
    List.exists(on, ~f=has_class_in_tree("theorems")),
  );
  check(
    bool,
    "result and theorem proof footers do not show line numbers",
    false,
    List.exists(on, ~f=footer_has_line_numbers),
  );
  check(
    int,
    "no cells show line numbers when the setting is off",
    0,
    List.sum((module Int), off, ~f=count_line_numbers),
  );
};

/* ExplainThis embeds locked cells for fenced Hazel code blocks in markdown
   (mk_translation_doc) and for sidebar examples (example_view). Both opt out
   with ~lines=false because they are embedded snippets, not program cells. */
let explain_this_snippets = () => {
  let g = globals(~line_numbers=true);
  let (md_nodes, _) =
    Web.ExplainThis.mk_translation(
      ~globals=g,
      ~inject=_ => Ui_effect.Ignore,
      "```hazel\n1 + 2\n```",
    );
  let md_nodes = List.map(md_nodes, ~f=H.unsafe_convert_exn);
  check(
    bool,
    "fenced hazel markdown block renders a cell editor",
    true,
    List.exists(md_nodes, ~f=has_class_in_tree("code-editor")),
  );
  check(
    bool,
    "fenced hazel markdown block does not show line numbers",
    false,
    List.exists(md_nodes, ~f=has_line_numbers),
  );
  let exp = Option.value_exn(Haz3lcore.Parser.to_term("f(1)", ~root=Exp));
  let (info_map, _) =
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Language.Operators.default_mode)),
      exp,
    );
  let cursor = Util.Id.Map.find(info_map, Language.Exp.rep_id(exp));
  let sidebar =
    Web.ExplainThis.view(
      ~globals=g,
      ~inject=_ => Ui_effect.Ignore,
      ~explainThisModel=Web.ExplainThisModel.init,
      {
        cursor,
        indicated: None,
        deduction: None,
      },
    )
    |> H.unsafe_convert_exn;
  check(
    bool,
    "ExplainThis sidebar renders example cells",
    true,
    has_class_in_tree("example", sidebar),
  );
  check(
    bool,
    "ExplainThis sidebar examples do not show line numbers",
    false,
    has_line_numbers(sidebar),
  );
};

/* the numbers beside the lines of a program whose fold is three rows tall:
   the two rows it runs on into take none */
let numbers = (~caret=Haz3lcore.Move.to_start, ~relative, ()): list(string) => {
  let z =
    Haz3lcore.PersistentZipper.parse_text(
      ~source="line numbers",
      ~root=Exp,
      "let a = ^^fold(1) in\nlet b = 2 in\na",
    )
    |> Option.value_exn
    |> caret;
  let editor = Haz3lcore.Editor.Model.mk(~root=Exp, z);
  let shapes =
    Util.Id.Map.map(editor.syntax.projectors, ~f=_ =>
      Haz3lcore.ProjectorCore.Shape.{
        horizontal: 3,
        vertical: Block(3),
      }
    );
  check(int, "one fold", 1, Util.Id.Map.length(shapes));
  let measured =
    Haz3lcore.Measured.of_segment(
      Haz3lcore.Zipper.zip(z),
      shapes,
      Util.Id.Map.empty,
    );
  let model =
    Web.CodeWithStatics.Model.mk({
      ...editor,
      syntax: {
        ...editor.syntax,
        measured,
      },
    });
  Web.LineNumbers.View.view(model, relative, true)
  |> List.concat_map(~f=node =>
       Virtual_dom_test_helpers.Node_helpers.(
         select(unsafe_convert_exn(node), ~selector="span span")
         |> List.map(~f=n => String.strip(inner_text(n)))
       )
     );
};

let tests = (
  "LineNumbers",
  [
    test_case("cells show line numbers by default", `Quick, cell_default),
    test_case("Configuration honours the setting", `Quick, configuration),
    test_case(
      "Derivation conclusions opt out",
      `Quick,
      derivation_conclusion,
    ),
    test_case(
      "Theorem exercise cells honour the setting",
      `Quick,
      theorem_exercise,
    ),
    test_case("ExplainThis snippets opt out", `Quick, explain_this_snippets),
    test_case("absolute", `Quick, () =>
      check(
        list(string),
        "numbers",
        ["1", "", "", "2", "3", "4"],
        numbers(~relative=false, ()),
      )
    ),
    test_case("relative to the caret's line, which keeps its own", `Quick, () =>
      check(
        list(string),
        "numbers",
        ["1", "", "", "1", "2", "3"],
        numbers(~relative=true, ()),
      )
    ),
    test_case("relative to a caret below the fold", `Quick, () =>
      check(
        list(string),
        "numbers",
        ["3", "", "", "2", "1", "4"],
        numbers(~caret=Haz3lcore.Move.to_end, ~relative=true, ()),
      )
    ),
  ],
);
