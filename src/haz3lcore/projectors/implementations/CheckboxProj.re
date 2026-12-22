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

  let init = (any: Language.Any.t) => Option.map(bool_of(any), ~f=ignore);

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

  let focusable = Focusable.non;
  let elaborate_syntax = false;
  let placeholder = (_, _) => ProjectorCore.Shape.inline(2);
  let update = (model, _, _) => model;
  let error = (_, _): option(ProjectorBase.error) => None;

  let view = ({ info, parent, _ }: View.args(model, action)) =>
    View.mk(
      Node.input(
        ~attrs=[
          Attr.create("type", "checkbox"),
          /* Always set the DOM `checked` property, even when false: clicking
           * the checkbox sets the browser's dirty checkedness flag, so a
           * vdom patch that only omits the `checked` attribute (e.g. on undo)
           * leaves the old DOM state visible. */
          Attr.checked_prop(get(info)),
          Attr.on_input_js_of_ocaml((_, _) =>
            parent(SetSyntax(toggle(info)))
          ),
        ],
        (),
      ),
    );
};
