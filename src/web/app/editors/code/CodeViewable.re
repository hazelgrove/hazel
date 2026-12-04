open Util.WebUtil;
open Haz3lcore;

/* Read-only code viewer, no interaction and no statics. All four
   functions do the same thing but take differently-typed inputs. */

let view =
    (
      ~globals: Globals.t,
      ~measured,
      ~term_data,
      ~buffer_ids,
      ~shape_map,
      ~refractor_rows,
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      segment,
    )
    : Node.t => {
  let code =
    Code.view(
      ~measured,
      ~settings=globals.settings,
      ~shape_map,
      ~refractor_rows,
      ~font_metrics=globals.font_metrics,
      ~term_data,
      ~refine_sort,
      ~buffer_ids,
      segment,
    );
  div_c("code", [span_c("code-text", code)]);
};

let view_segment = (~globals: Globals.t, segment: Segment.t) => {
  let shape_map = ProjectorCore.Shape.Map.empty; // assume no projectors
  let refractor_rows = Id.Map.empty; //assume no refractors
  let term_data = TermData.empty; //assume no indication/selection decoratinos
  view(
    ~globals,
    ~measured=Measured.of_segment(segment, shape_map, refractor_rows),
    ~term_data,
    ~buffer_ids=[],
    ~shape_map,
    ~refractor_rows,
    segment,
  );
};

/* The `poly`s that implicit quantification inserts are hidden unless the
   "Implicit quantifiers" setting is on; then an outermost one is shown
   dimmed, apart from the type as written. */
let rec view_typ = (~globals: Globals.t, ~settings, typ: Language.Typ.t) => {
  let plain = typ =>
    typ |> TypToSegment.typ_to_segment(~settings) |> view_segment(~globals);
  if (!globals.settings.core.show_implicit_quantifiers) {
    typ |> Language.ImplicitQuantification.strip_typ |> plain;
  } else {
    switch (Language.ImplicitQuantification.split_implicit_poly(typ)) {
    | Some((names, body)) =>
      let binders = String.concat(~sep=", ", names);
      div_c(
        "implicit-poly",
        [
          Virtual_dom.Vdom.Node.span(
            ~attrs=[
              Virtual_dom.Vdom.Attr.class_("implicit-quantifier"),
              Virtual_dom.Vdom.Attr.title(
                "Implicitly quantified: "
                ++ binders
                ++ " appears in an annotation and nothing binds it",
              ),
            ],
            [Virtual_dom.Vdom.Node.text("poly " ++ binders ++ " ->")],
          ),
          view_typ(~globals, ~settings, body),
        ],
      );
    | None => plain(typ)
    };
  };
};

let view_any = (~globals: Globals.t, ~settings, any: Language.Any.t) =>
  any |> ExpToSegment.any_to_segment(~settings) |> view_segment(~globals);
