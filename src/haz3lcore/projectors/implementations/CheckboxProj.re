open Util;
open ProjectorBase;
open Virtual_dom.Vdom;

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model = unit;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action = unit;

  let bool_of = (any: Language.Any.t): option(bool) =>
    switch (any) {
    | Exp({term: Atom(Bool(b)), _}) => Some(b)
    | _ => None
    };

  let init = (any: Language.Any.t) =>
    switch (bool_of(any)) {
    | Some(_) => Some()
    | None => None
    };

  let get = (info: info): bool =>
    switch (
      info.syntax |> info.utility.seg_to_term |> OptUtil.and_then(bool_of)
    ) {
    | Some(b) => b
    | None => failwith("Checkbox: Get: not boolean literal")
    };

  let toggle = (info): Base.segment =>
    switch (
      info.utility.lift_syntax(
        ~inline=true,
        fun
        | Exp({term: Atom(Bool(b)), _} as t) =>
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

  let view = ({info, parent, _}: View.args(model, action)) =>
    View.mk(
      Node.input(
        ~attrs=[
          Attr.create("type", "checkbox"),
          /* Always set, even when false: the vdom may reuse this
           * <input> for another checkbox (e.g. on an adjacent slide),
           * and an absent attribute would keep the old DOM state. */
          Attr.bool_property("checked", get(info)),
          Attr.on_input((_, _) => parent(SetSyntax(toggle(info)))),
        ],
        (),
      ),
    );
};
