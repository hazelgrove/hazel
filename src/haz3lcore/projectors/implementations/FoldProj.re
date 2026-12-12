open Util;
open ProjectorBase;

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  [@default "⋱"]
  text: string,
  expanded: bool,
  always_render: bool,
  /* A folded value in an evaluation result, at this path into it (see
     ResultDisplay): the syntax is a stub, and a click asks the result view
     to unfold it rather than toggling `expanded`. */
  [@default None]
  unfold: option(list(string)),
};

let default: t = {
  text: "⋱",
  expanded: false,
  always_render: false,
  unfold: None,
};

let t_of_sexp = (sexp: Sexplib.Sexp.t): t =>
  switch (t_of_sexp(sexp)) {
  | exception _ => default
  | t => t
  };

[@deriving (show({with_path: false}), sexp, yojson)]
type fold = t;

open Virtual_dom.Vdom;
open Node;

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model = fold;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action =
    | Toggle;

  let init = _ => Some(default);

  let focusable = Focusable.non;
  let elaborate_syntax = false;

  let placeholder = (m, _) =>
    ProjectorCore.Shape.inline(Unicode.Width.columns_of_string(m.text));
  let update = (m, _, _) => {
    ...m,
    expanded: !m.expanded,
  };
  let error = (_, _): option(ProjectorBase.error) => None;

  let hover_view = (view_seg: View.seg, m, info: info) => {
    let seg = Segment.unparenthesize(info.syntax);
    let sort = Segment.sort_of(Segment.skel(seg), seg);
    div(
      ~attrs=[
        Attr.classes(
          ["hover-view"]
          @ (
            m.always_render
              ? ["always-render"] : m.expanded ? [] : ["collapsed"]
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
        {model, info, local, parent, view_seg, status, _}:
          View.args(model, action),
      ) =>
    ProjectorBase.View.mk(
      switch (model.unfold) {
      | Some(path) =>
        div(
          ~attrs=[
            Attr.classes(["fold-closure"]),
            Attr.title("Click to unfold"),
            Attr.on_click(_ => parent(UnfoldClosure(path))),
          ],
          [text(model.text)],
        )
      | None =>
        if (model.always_render) {
          /* Always render mode: Use checkbox hack for CSS-only toggle */
          let checkbox_id = "fold-toggle-" ++ Id.to_string(info.id);
          label(
            ~attrs=[
              Attr.create("for", checkbox_id),
              Attr.classes(["fold-always-render"]),
            ],
            [
              input(
                ~attrs=[
                  Attr.create("type", "checkbox"),
                  Attr.id(checkbox_id),
                  Attr.classes(["fold-toggle-checkbox"]),
                  Attr.create("style", "display: none;"),
                ],
                (),
              ),
              text(model.text),
              hover_view(view_seg, model, info),
            ],
          );
        } else {
          div(
            ~attrs=[
              Attr.on_double_click(_ =>
                Option.is_some(status.indication)
                  ? local(Toggle) : Ui_effect.Ignore
              ),
            ],
            [text(model.text)]
            @ (model.expanded ? [hover_view(view_seg, model, info)] : []),
          );
        }
      },
    );
};
