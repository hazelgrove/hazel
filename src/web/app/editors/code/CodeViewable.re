open Util.WebUtil;
open Haz3lcore;

/* Read-only code viewer, no interaction and no statics. All four
   functions do the same thing but take differently-typed inputs. */

let view =
    (
      ~extras=?,
      ~globals: Globals.t,
      ~measured,
      ~term_data,
      ~buffer_ids,
      ~shape_map,
      ~refractor_rows,
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~classes=(_: Id.t) => [],
      segment,
    )
    : Node.t => {
  let code =
    Code.view(
      ~extras?,
      ~measured,
      ~settings=globals.settings,
      ~shape_map,
      ~refractor_rows,
      ~font_metrics=globals.font_metrics,
      ~term_data,
      ~refine_sort,
      ~buffer_ids,
      ~classes,
      segment,
    );
  div_c("code", [span_c("code-text", code)]);
};

let view_segment =
    (
      ~extras=?,
      ~globals: Globals.t,
      ~classes=(_: Id.t) => [],
      segment: Segment.t,
    ) => {
  let shape_map = ProjectorCore.Shape.Map.empty; // assume no projectors
  let refractor_rows = Id.Map.empty; //assume no refractors
  let term_data = TermData.empty; //assume no indication/selection decoratinos
  view(
    ~extras?,
    ~globals,
    ~measured=Measured.of_segment(segment, shape_map, refractor_rows),
    ~term_data,
    ~buffer_ids=[],
    ~shape_map,
    ~refractor_rows,
    ~classes,
    segment,
  );
};

let view_typ =
    (
      ~globals: Globals.t,
      ~settings,
      ~classes=(_: Id.t) => [],
      typ: Language.Typ.t,
    ) =>
  typ
  |> TypToSegment.typ_to_segment(~settings)
  |> view_segment(~globals, ~classes);

let view_any =
    (
      ~globals: Globals.t,
      ~settings,
      ~classes=(_: Id.t) => [],
      any: Language.Any.t,
    ) =>
  any
  |> ExpToSegment.any_to_segment(~settings)
  |> view_segment(~globals, ~classes);
