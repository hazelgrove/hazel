open Util;
open ProjectorBase;
open Virtual_dom.Vdom;
open Node;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  [@default "⋱"]
  text: string,
  expanded: bool,
  always_render: bool,
};

let default: t = {
  text: "⋱",
  expanded: false,
  always_render: false,
};

let t_of_sexp = (sexp: Sexplib.Sexp.t): t =>
  switch (t_of_sexp(sexp)) {
  | exception _ => default
  | t => t
  };

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | Toggle;

  /* A label is part of its tuple entry or projection, not a term to fold */
  let init = (any: Language.Any.t) =>
    switch (any) {
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Drv(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Any(_) => Some(default)
    | Hyp(_)
    | Label(_) => None
    };

  let focusable = Focusable.non;
  let elaborate_syntax = false;

  let placeholder = (m, _) =>
    ProjectorCore.Shape.inline(Unicode.Width.columns_of_string(m.text));
  let update = (m, _, _) => {
    ...m,
    expanded: !m.expanded,
  };
  let error = (_, _): option(ProjectorBase.error) => None;

  let hover_view = (~by_checkbox, view_seg: View.seg, m, info: info) => {
    let seg = Segment.unparenthesize(info.syntax);
    let sort = Segment.sort_of(Segment.skel(seg), seg);
    div(
      ~attrs=[
        Attr.classes(
          ["hover-view"]
          @ (
            by_checkbox ? ["always-render"] : m.expanded ? [] : ["collapsed"]
          ),
        ),
      ],
      [
        view_seg(~background=true, sort, Segment.unparenthesize(info.syntax)),
      ],
    );
  };

  let view =
      (
        { model, info, local, view_seg, status, _ }: View.args(model, action),
      ) =>
    ProjectorBase.View.mk(
      if (model.always_render || status.read_only) {
        /* A checkbox of the browser's, which only the styles read: nothing of
           the program changes. A double click is for the folds that one edits;
           here its second click would take back the first. */
        let keep_on_second_click = evt => {
          if (Js_of_ocaml.Js.Unsafe.get(evt, "detail") == 2) {
            evt##preventDefault;
          };
          Effect.Ignore;
        };
        label(
          ~attrs=[
            Attr.on_click(keep_on_second_click),
            Attr.classes(["fold-always-render"]),
          ],
          [
            input(
              ~attrs=
                [
                  Attr.create("type", "checkbox"),
                  Attr.classes(["fold-toggle-checkbox"]),
                  Attr.create("style", "display: none;"),
                ]
                @ (
                  model.expanded && !model.always_render ? [Attr.checked] : []
                ),
              (),
            ),
            text(model.text),
            hover_view(~by_checkbox=true, view_seg, model, info),
          ],
        );
      } else {
        div(
          ~attrs=[
            Attr.on_double_click_js_of_ocaml(_ =>
              Option.is_some(status.indication)
                ? local(Toggle) : Ui_effect.Ignore
            ),
          ],
          [text(model.text)]
          @ (
            model.expanded
              ? [hover_view(~by_checkbox=false, view_seg, model, info)] : []
          ),
        );
      },
    );
};
