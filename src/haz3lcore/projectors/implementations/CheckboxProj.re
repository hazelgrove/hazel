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

  let toggle = (info): Language.Any.t =>
    switch (
      info.utility.lift_term(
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
  let dynamics = false;
  let elaborate_syntax = false;
  let placeholder = (_, _, _) => ProjectorCore.Shape.inline(2);
  let splice_rows = (_, _, _) => Id.Map.empty;
  let update = (model, _, _) => model;
  let error = (_, _): option(ProjectorBase.error) => None;
  let context_actions = (_, _, ~splice as _) => [];

  let view = ({ info, parent, _ }: View.args(model, action)) =>
    View.mk(
      Node.input(
        ~attrs=
          [
            Attr.create("type", "checkbox"),
            Attr.on_input_js_of_ocaml((_, _) =>
              parent(SetTerm(toggle(info), false))
            ),
          ]
          @ (info |> get ? [Attr.checked] : []),
        (),
      ),
    );
};
