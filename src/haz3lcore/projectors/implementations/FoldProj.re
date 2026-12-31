open Util;
open ProjectorBase;
open Virtual_dom.Vdom;
open Node;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {text: string};

let default = { text: "⋱" };

/* Only the view consults these sets. Keep an open id while the page
   still has its fold, even outside the rows drawn by the editor. */
module Preview = {
  let opened = ref(Id.Set.empty);
  let retained = ref(Id.Set.empty);
  let is_open = id => Id.Set.mem(opened^, id);
  let toggle = id =>
    opened :=
      is_open(id)
        ? Core.Set.Tree.remove(~comparator=Id.Key.comparator, opened^, id)
        : Id.Set.add(opened^, id);
  let retain = id =>
    if (is_open(id)) {
      retained := Id.Set.add(retained^, id);
    };
  let finish_frame = () => {
    opened := retained^;
    retained := Id.Set.empty;
  };
};

let inline = (~nested, ~preview, id, model) => {
  let attrs = [Attr.class_("fold-label")];
  let sign = span(~attrs, [text(model.text)]);
  let children =
    if (Preview.is_open(id)) {
      let position =
        nested
          ? []
          : [
            Attr.class_("floating-fixed"),
            Attr.create("data-float-anchor-class", "projector"),
            Attr.create("data-float-local-left", "10"),
            Attr.create("style", "position: fixed; visibility: hidden;"),
          ];
      [
        sign,
        div(~attrs=[Attr.class_("hover-view"), ...position], [preview()]),
      ];
    } else {
      [sign];
    };
  nested
    ? span(
        ~key=Id.to_string(id),
        ~attrs=[
          Attr.class_("nested-fold"),
          Attr.create("data-fold", Id.to_string(id)),
        ],
        children,
      )
    : div(children);
};

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = unit;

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
  let update = (model, _, _) => model;
  let error = (_, _): option(ProjectorBase.error) => None;

  let view = ({ model, info, view_seg, _ }: View.args(model, action)) =>
    View.mk(
      inline(
        ~nested=false,
        ~preview=
          () => {
            let seg = info.syntax;
            view_seg(
              ~background=true,
              Segment.sort_of(Segment.skel(seg), seg),
              seg,
            );
          },
        info.id,
        model,
      ),
    );
};
