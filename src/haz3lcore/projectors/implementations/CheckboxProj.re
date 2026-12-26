open Util;
open ProjectorBase;
open Virtual_dom.Vdom;

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = unit;

  let bool_of = (any: Language.Any.t): option(bool) =>
    switch (any) {
    | Exp({ term: Atom(Bool(b)), _ }) => Some(b)
    | _ => None
    };

  let init = (any: Language.Any.t, _: Base.segment) =>
    Option.map(bool_of(any), ~f=_ => ((), None));

  let get = (info: info): bool =>
    switch (
      info.syntax |> info.utility.seg_to_term |> Option.bind(~f=bool_of)
    ) {
    | Some(b) => b
    | None => failwith("Checkbox: Get: not boolean literal")
    };

  let toggle = (info): Base.segment =>
    switch (
      info.utility.lift_syntax(
        ~inline=true,
        fun
        | Exp({ term: Atom(Bool(b)), _ } as t) =>
          Exp({
            ...t,
            term: Atom(Bool(!b)),
          })
        | _ => failwith("Checkbox: Toggle: not boolean literal"),
        info.syntax,
      )
    ) {
    | Some(s) => s
    | None => failwith("Checkbox: Toggle: lift failed")
    };

  /* The element can differ from the last view without the virtual DOM knowing,
   * so a plain `checked` property, written only when it differs between two
   * views, can leave the box wrong. As `Attr.string_property("value", _)` does
   * for text inputs, use virtual_dom's SoftSetHook, which compares with the
   * element. */
  let checked = (b: bool): Attr.t =>
    Attr.property(
      "checked",
      Js_of_ocaml.Js.Unsafe.(
        meth_call(
          global,
          "SoftSetHook",
          [|inject(Js_of_ocaml.Js.bool(b))|],
        )
      ),
    );

  let focusable = Focusable.non;
  let elaborate_syntax = false;
  /* Draws no splices. */
  let splice_rows = (_, _, _) => Util.Id.Map.empty;
  /* Has no splices to give a context menu items for. */
  let context_actions = (_, _, ~splice as _) => [];
  let placeholder = (_, _, _) => ProjectorCore.Shape.inline(2);
  let update = (model, _, _) => model;
  let error = (_, _): option(ProjectorBase.error) => None;

  let view = ({ info, parent, _ }: View.args(model, action)) =>
    View.mk(
      Node.input(
        ~attrs=[
          Attr.create("type", "checkbox"),
          checked(get(info)),
          /* The box never toggles itself: it shows what the program says, also
           * in a cell that drops the edit, which the projector is not told.
           * The browser sends `click` for the mouse and for Space. */
          Attr.on_click(evt => {
            evt##preventDefault;
            parent(SetSyntax(toggle(info)));
          }),
        ],
        (),
      ),
    );
};
