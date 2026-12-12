open Alcotest;
open Haz3lcore;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Checkboxes on adjacent slides are patched into one another by the vdom, so
   the DOM `checked` property survives from one slide's projector to the next
   unless every view sets it explicitly -- including to false. */

let checkbox_view = (b: bool): H.t => {
  let syntax =
    ProjectorInfo.utility.term_to_seg(
      ~inline=true,
      Exp(Atom(Bool(b)) |> Exp.fresh),
    );
  let info: ProjectorBase.info = {
    id: Id.invalid,
    syntax,
    statics: None,
    dynamics: None,
    elaborated: None,
    utility: ProjectorInfo.utility,
  };
  let model =
    switch (CheckboxProj.M.init(Exp(Atom(Bool(b)) |> Exp.fresh))) {
    | Some(m) => m
    | None => fail("a boolean literal is a checkbox")
    };
  let args: ProjectorBase.View.args(_, _) = {
    model,
    info,
    local: _ => Ui_effect.Ignore,
    parent: _ => Ui_effect.Ignore,
    view_seg:
      (~background as _=?, ~classes as _=?, ~text_only as _=?, _, _) =>
      failwith("checkbox embeds no syntax"),
    status: {
      kind: Checkbox,
      sort: Exp,
      indication: None,
      selected: false,
      error: false,
      warning: false,
    },
    core_settings: CoreSettings.off,
  };
  H.unsafe_convert_exn(CheckboxProj.M.view(args).inline);
};

let checked = (node: H.t): option(bool) =>
  switch (node) {
  | Element({bool_properties, _}) =>
    List.Assoc.find(bool_properties, ~equal=String.equal, "checked")
  | Text(_)
  | Widget => None
  };

let sets_checked = (b: bool, ()) =>
  check(
    option(bool),
    "the checked property is set explicitly",
    Some(b),
    checked(checkbox_view(b)),
  );

let tests = (
  "CheckboxProj",
  [
    test_case("checked sets the property", `Quick, sets_checked(true)),
    test_case("unchecked clears the property", `Quick, sets_checked(false)),
  ],
);
