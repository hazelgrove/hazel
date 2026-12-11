open Haz3lcore;
open Util.WebUtil;

/* RefractorView handles the display of refractors (probes).
 *
 * Unlike projectors which replace syntax and have their own measurements,
 * refractors overlay on existing syntax. Their position is derived from
 * the underlying term's measurement (specifically the rightmost point).
 */

/* Refractor positioning: place at the right edge of the underlying term */
let measurement_of_term =
    (id: Id.t, term_data: TermData.t, measured: Measured.t)
    : option(Measured.measurement) =>
  switch (TermData.extreme_measures(id, term_data, measured)) {
  | None => None
  | Some((_l, r)) =>
    Some(
      Measured.{
        origin: r,
        last: r,
      },
    )
  };

/* Build refractor data from editor state.
 * This is analogous to ProjectorView.Model.mk but specialized for refractors.
 */
/* visible rows of a refractor: anchor rows extended down by drawer height
 * (Tab(n) in refractor_rows), so a partially-visible drawer isn't culled early */
let row_range =
    (
      ~refractor_rows: Id.Map.t(int),
      id: Id.t,
      measurement: Measured.measurement,
    )
    : (int, int) => {
  let drawer_rows =
    Id.Map.find(refractor_rows, id) |> Option.value(~default=0);
  (measurement.origin.row, measurement.last.row + drawer_rows);
};

let mk_data =
    (
      ~refractors: Zipper.Refractor.Map.t,
      ~syntax: CachedSyntax.t,
      ~indicated: option(Indicated.piece),
      ~statics: Language.Statics.Map.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~sample_focus: Language.Sample.Focus.t,
      ~editor_active: bool,
      ~visible: option(Globals.VisibleRows.t)=?,
      ~refractor_rows: Id.Map.t(int)=Id.Map.empty,
      (),
    )
    : list(ProjectorView.Model.projector_data) => {
  let {measured, term_data, selection_ids, _}: CachedSyntax.t = syntax;
  /* measure + cull BEFORE building per-refractor data: in All mode there are
   * hundreds of refractors but few on screen, so building all then discarding dominated cost */
  Id.Map.to_alist(refractors)
  |> List.filter_map(~f=((id, entry)) =>
       measurement_of_term(id, term_data, measured)
       |> Option.map(~f=measurement => (id, entry, measurement))
     )
  |> ProjectorView.filter_by_visibility(visible, _, ((id, _, measurement)) =>
       row_range(~refractor_rows, id, measurement)
     )
  |> List.map(~f=((id, entry, measurement)) => {
       let syntax_piece =
         Option.value(
           TermData.segment(id, term_data)
           |> Option.map(~f=Segment.unparenthesize)
           |> Option.map(~f=Segment.trim_secondary(Left))
           |> Option.map(~f=Segment.trim_secondary(Right))
           |> Option.map(~f=Segment.parenthesize),
           ~default=
             Base.Secondary({
               id: Id.invalid,
               content: Whitespace(""),
             }),
         );
       let p = Refractors.to_projector(syntax_piece, id, entry);
       let info =
         /* as the shapes were computed */
         ProjectorInfo.mk_info(
           ~show_implicit_quantifiers=syntax.shape_show_implicit_quantifiers,
           p,
           ~sample_focus,
           ~statics,
           ~dynamics,
           ~elaborated=None,
         );
       ProjectorView.Model.{
         p,
         info,
         measurement,
         offside_base:
           ProjectorView.Model.offside_base(
             ~offset=ProjectorView.offside_offset,
             measurement,
             measured,
           ),
         status:
           ProjectorView.Model.mk_status(
             p,
             ~sort=TermData.sort(id, term_data),
             ~editor_active,
             ~indicated,
             ~selection_ids,
             ~error=Option.exists(info.statics, ~f=Language.Info.is_error),
             ~warning=
               Option.exists(info.statics, ~f=Language.Info.is_warning),
             ~id,
           ),
         statics_map: statics,
         dynamics_map: dynamics,
         sample_focus,
         elaborated: None,
       };
     });
};

/* Render all refractors. Refractors skip the inline view (skip_inline=true)
 * because they overlay on existing syntax rather than replacing it.
 */
let all =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      font_metrics: FontMetrics.t,
      ~core_settings: Language.CoreSettings.t,
      ~visible: option(Globals.VisibleRows.t)=?,
      ~refractor_rows: Id.Map.t(int)=Id.Map.empty,
      refractor_data: list(ProjectorView.Model.projector_data),
      refractor_list: list(Id.t),
    ) => {
  /* usually a no-op (mk_data already culls); kept for callers without visibility info */
  let get_row_range = (d: ProjectorView.Model.projector_data) =>
    row_range(~refractor_rows, d.p.id, d.measurement);
  let (base_views, overlay_views) =
    refractor_data
    |> ProjectorView.filter_by_visibility(visible, _, get_row_range)
    |> List.sort(~compare=ProjectorView.by_measurement)
    |> List.map(~f=data =>
         ProjectorView.split_views(
           inject,
           make_active,
           font_metrics,
           ~core_settings,
           ~skip_inline=true,
           data,
           refractor_list,
         )
       )
    |> List.unzip;
  let overlay_views = List.filter_map(~f=Fn.id, overlay_views);
  [
    div_c(
      "refractors",
      [div_c("base", base_views), div_c("overlays", overlay_views)],
    ),
  ];
};
