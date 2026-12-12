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

let rec has_line_numbers = (node: H.t): bool =>
  switch (node) {
  | Text(_)
  | Widget => false
  | Element({children, _}) =>
    H.has_class(node, ~cls="has-line-numbers")
    || List.exists(children, ~f=has_line_numbers)
  };

/* Rendering an editor attaches the context menu's document listeners, and
   Node has no document: those listeners are not under test, so count them
   as attached already. */
Util.ContextMenuListener.listener_attached := true;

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
  | Element({children, _}) =>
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
  ],
);
