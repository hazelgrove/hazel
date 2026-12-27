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

let html = List.map(~f=H.unsafe_convert_exn);

let select = (selector, nodes) =>
  List.concat_map(nodes, ~f=H.select(~selector));

let renders = (selector, nodes) => !List.is_empty(select(selector, nodes));

let count_line_numbers = nodes =>
  List.length(select(".has-line-numbers", nodes));

let shown = nodes => renders(".has-line-numbers", html(nodes));

let cell_view = (~line_numbers, ~lines=?, code) =>
  Web.CellEditor.View.view(
    ~mode=Editable,
    ~globals=globals(~line_numbers),
    ~signal=_ => Ui_effect.Ignore,
    ~inject=_ => Ui_effect.Ignore,
    ~selected=None,
    ~lines?,
    cell(code),
  );

let row_ends = () => {
  let has_ends = code =>
    renders(
      "[data-row-ends]",
      html([cell_view(~line_numbers=false, code)]),
    );
  check(bool, "plain code needs no line ends", false, has_ends("1 + 2"));
  check(
    bool,
    "projectors get the cell's line ends",
    true,
    has_ends("^^slider(42)"),
  );
};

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
      ~scratch_mode=false,
      ~globals=globals(~line_numbers=true),
      ~signal=_ => Ui_effect.Ignore,
      ~inject=_ => Ui_effect.Ignore,
      ~inject_explainthis=_ => Ui_effect.Ignore,
      ~selection=None,
      model,
    );
  let nodes = html(view);
  check(
    bool,
    "the exercise's other cells show line numbers",
    true,
    renders(".has-line-numbers", nodes),
  );
  check(
    bool,
    "the conclusion is rendered",
    true,
    renders(".deduction-concl", nodes),
  );
  check(
    bool,
    "but the conclusion does not",
    false,
    renders(".deduction-concl .has-line-numbers", nodes),
  );
};

/* Theorem exercises render three program cells (prelude, lemmas, theorem)
   without passing ~lines, plus result/proof editors inside the footer that
   use CodeEditable/CodeSelectable directly and must not show line numbers. */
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
    |> html;
  let on = render(true);
  let off = render(false);
  check(
    int,
    "all three program cells show line numbers when the setting is on",
    3,
    count_line_numbers(on),
  );
  check(
    bool,
    "theorem proof footer is rendered",
    true,
    renders(".theorems", on),
  );
  check(
    bool,
    "result footer is rendered",
    true,
    renders(".cell-result", on),
  );
  check(
    bool,
    "result and theorem proof footers do not show line numbers",
    false,
    renders(".theorems .has-line-numbers", on)
    || renders(".cell-result .has-line-numbers", on),
  );
  check(
    int,
    "no cells show line numbers when the setting is off",
    0,
    count_line_numbers(off),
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
  let md_nodes = html(md_nodes);
  check(
    bool,
    "fenced hazel markdown block renders a cell editor",
    true,
    renders(".code-editor", md_nodes),
  );
  check(
    bool,
    "fenced hazel markdown block does not show line numbers",
    false,
    renders(".has-line-numbers", md_nodes),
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
        deduction: None,
        indicated: None,
      },
    )
    |> List.return
    |> html;
  check(
    bool,
    "ExplainThis sidebar renders example cells",
    true,
    renders(".example", sidebar),
  );
  check(
    bool,
    "ExplainThis sidebar examples do not show line numbers",
    false,
    renders(".has-line-numbers", sidebar),
  );
};

/* the numbers beside the lines of a program whose fold is three rows tall:
   the two rows it runs on into take none */
let numbers = (~caret=Haz3lcore.Move.to_start, ~relative, ()): list(string) => {
  open Haz3lcore;
  let z =
    PersistentZipper.parse_text(
      ~source="line numbers",
      ~root=Exp,
      "let a = ^^fold(1) in\nlet b = 2 in\na",
    )
    |> Option.value_exn
    |> caret;
  let editor = Editor.Model.mk(~root=Exp, z);
  let shapes =
    Id.Map.map(editor.syntax.projectors, ~f=_ =>
      ProjectorCore.Shape.{
        horizontal: 3,
        vertical: Block(3),
      }
    );
  check(int, "one fold", 1, Id.Map.length(shapes));
  let measured = Measured.of_segment(Zipper.zip(z), shapes, Id.Map.empty);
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
    test_case("line ends for offside displays", `Quick, row_ends),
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
