/* The space where line numbers would be belongs to a cell: an editor gets it
   (class with-gutter, cell.css) only when its view asks, as a cell's code and
   the read-only lines of results and steppers do. An editor inside something
   else, like the prover's small ones, does not ask. */

open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;

let gutter = (~line_numbers, ~selector=".code-editor.with-gutter", view) => {
  let settings = Web.Settings.Model.init;
  let globals =
    Web.Globals.Model.init(
      ~settings={
        ...settings,
        line_numbers,
      },
      (),
    );
  !List.is_empty(H.select(~selector, H.unsafe_convert_exn(view(globals))));
};

let cell =
  Haz3lcore.Zipper.init()
  |> Haz3lcore.Editor.Model.mk(~root=Exp)
  |> Web.CellEditor.Model.mk
  |> Web.CellEditor.Update.calculate(
       ~settings=Web.Settings.Model.init.core,
       ~is_edited=true,
       ~stitch=x => x,
       ~queue_worker=None,
     );

let cell_view = (globals: Web.Globals.Model.t) =>
  Web.CellEditor.View.view(
    ~globals,
    ~signal=_ => Ui_effect.Ignore,
    ~inject=_ => Ui_effect.Ignore,
    ~selected=None,
    ~lines=true,
    cell,
  );

let line_view = (globals: Web.Globals.Model.t) =>
  Web.CodeSelectable.View.view(
    ~globals,
    ~signal=_ => Ui_effect.Ignore,
    ~edit_mode=Web.EditMode.ReadOnly,
    ~dynamics=Language.Dynamics.Map.empty,
    cell.editor,
  );

let inline_view = (globals: Web.Globals.Model.t) =>
  Web.CodeEditable.View.view(
    ~globals,
    ~signal=_ => Ui_effect.Ignore,
    ~edit_mode=Web.EditMode.ReadOnly,
    ~dynamics=Language.Dynamics.Map.empty,
    cell.editor,
  );

/* The cell's own code, not the result line that the cell also holds */
let code = ".code-scroll > .code-editor.with-gutter";

let test = (name, ~line_numbers, ~selector=?, ~expected, view) =>
  test_case(name, `Quick, () =>
    check(bool, name, expected, gutter(~line_numbers, ~selector?, view))
  );

let tests = (
  "EditorGutter",
  [
    test(
      "a cell has it",
      ~line_numbers=false,
      ~selector=code,
      ~expected=true,
      cell_view,
    ),
    test(
      "line numbers take its place",
      ~line_numbers=true,
      ~selector=code,
      ~expected=false,
      cell_view,
    ),
    test(
      "results and stepper lines have it",
      ~line_numbers=false,
      ~expected=true,
      line_view,
    ),
    test(
      "an editor that does not ask has none",
      ~line_numbers=false,
      ~expected=false,
      inline_view,
    ),
  ],
);
