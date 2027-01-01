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
    | Label(_) => None
    };

  let focusable = Focusable.non;
  let elaborate_syntax = false;

  let placeholder = (m, _) =>
    ProjectorCore.Shape.inline(
      String.equal(m.text, default.text)
        ? 2 : Unicode.Width.columns_of_string(m.text),
    );
  let update = (m, _, _) => {
    ...m,
    expanded: !m.expanded,
  };
  let error = (_, _): option(ProjectorBase.error) => None;

  let hover_view = (view_seg: View.seg, m, info: info) => {
    let seg = Segment.unparenthesize(info.syntax);
    let sort =
      switch (Segment.skel(seg)) {
      | skel => Segment.sort_of(skel, seg)
      | exception _ => Sort.Exp
      };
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

  let rec seg_ids = (s: Base.segment): list(Id.t) =>
    List.concat_map(s, ~f=piece_ids)
  and piece_ids = (p: Base.piece): list(Id.t) =>
    switch (p) {
    | Tile(t) => [t.id, ...seg_ids(List.concat(t.children))]
    | Projector(pr) => [pr.id, ...piece_ids(pr.syntax)]
    | Grout(_)
    | Secondary(_) => []
    };

  let hidden_probes = (info: info): list(Node.t) =>
    switch (JointProbeMarks.folded^(seg_ids(info.syntax))) {
    | [] => []
    | [first, ..._] as ks =>
      let n = List.length(ks);
      [
        div(
          ~attrs=[
            Attr.classes(["fold-probes"]),
            Attr.title(
              Printf.sprintf(
                "%d unpinned probe%s folded away here; click to pin",
                n,
                n == 1 ? "" : "s",
              ),
            ),
            Attr.on_mouseenter(_ => {
              JointProbeMarks.hover^(Some(first));
              Effect.Ignore;
            }),
            Attr.on_mouseleave(_ => {
              JointProbeMarks.hover^(None);
              Effect.Ignore;
            }),
            Attr.on_pointerdown_js_of_ocaml(evt => {
              Js_of_ocaml.Dom.preventDefault(evt);
              Effect.Many([
                Effect.Stop_propagation,
                JointProbeMarks.pin^(first),
              ]);
            }),
          ],
          [text(n == 1 ? "" : Int.to_string(n))],
        ),
      ];
    };

  let view =
      (
        { model, info, local, view_seg, status, _ }: View.args(model, action),
      ) =>
    ProjectorBase.View.mk(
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
            Attr.on_double_click_js_of_ocaml(_ =>
              Option.is_some(status.indication)
                ? local(Toggle) : Ui_effect.Ignore
            ),
          ],
          [text(model.text)]
          @ (model.expanded ? [hover_view(view_seg, model, info)] : [])
          @ hidden_probes(info),
        );
      },
    );
};
