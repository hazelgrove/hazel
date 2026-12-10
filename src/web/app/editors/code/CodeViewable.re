open Util.WebUtil;
open Haz3lcore;

/* Read-only code viewer, no interaction and no statics. All four
   functions do the same thing but take differently-typed inputs. */

/* Expressions inline, with the user's display settings. A read-only view
 * draws no projectors, so a folded function shows as its name rather than
 * as a fold, and tables print as code. */
let read_only_settings =
    (settings: Language.CoreSettings.t): ExpToSegment.Settings.t => {
  ...
    ExpToSegment.Settings.of_core(
      ~inline=true,
      ~fold_fn_bodies=settings.evaluation.show_fn_bodies ? `NoFold : `Text,
      settings,
    ),
  project_tables: false,
};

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
      segment,
    );
  div_c("code", [span_c("code-text", code)]);
};

let view_segment = (~extras=?, ~globals: Globals.t, segment: Segment.t) => {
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
    segment,
  );
};

let view_typ = (~globals: Globals.t, ~settings, typ: Language.Typ.t) =>
  typ |> TypToSegment.typ_to_segment(~settings) |> view_segment(~globals);

let view_any = (~globals: Globals.t, ~settings, any: Language.Any.t) =>
  any |> ExpToSegment.any_to_segment(~settings) |> view_segment(~globals);

let view_exp = (~globals: Globals.t, ~settings, exp: Language.Exp.t) =>
  exp |> ExpToSegment.exp_to_segment(~settings) |> view_segment(~globals);
