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
      ~tail=None,
      ~owner,
      ~refractors: Zipper.Refractor.Map.t,
      ~syntax: CachedSyntax.t,
      ~indicated: option(Indicated.piece),
      ~statics: PageStatics.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~sample_focus: Language.Sample.Focus.t,
      ~editor_active: bool,
      ~read_only: bool,
      ~visible: option(Globals.VisibleRows.t)=?,
      ~refractor_rows: Id.Map.t(int)=Id.Map.empty,
      (),
    )
    : list(ProjectorView.Model.projector_data) => {
  let { measured, term_data, selection_ids, _ }: CachedSyntax.t = syntax;
  /* measure + cull BEFORE building per-refractor data: in All mode there are
   * hundreds of refractors but few on screen, so building all then discarding dominated cost */
  Id.Map.to_alist(refractors)
  |> List.filter_map(~f=((id, entry: Refractors.entry)) =>
       (
         if (ProjectorInfo.is_program_value(~tail, id, entry.kind, entry.model)) {
           /* After any trailing lines. The code box already includes the
              extent of a display beyond its end (ScrollWidth). */
           let last =
             Util.Point.{
               row: max(0, Measured.total_rows(measured) - 1),
               col: 0,
             };
           Some(
             Measured.{
               origin: last,
               last,
             },
           );
         } else {
           measurement_of_term(id, term_data, measured);
         }
       )
       |> Option.map(~f=measurement => (id, entry, measurement))
     )
  |> ProjectorView.filter_by_visibility(visible, _, ((id, _, measurement)) =>
       Option.equal(Id.equal, tail, Some(id))
         ? (measurement.origin.row, Int.max_value)
         : row_range(
             ~refractor_rows,
             CachedSyntax.rows_key(id, term_data),
             measurement,
           )
     )
  |> List.map(~f=((id, entry, measurement)) => {
       let syntax_piece = CachedSyntax.refractor_syntax_piece(id, term_data);
       let p = Refractors.to_projector(syntax_piece, id, entry);
       let info =
         /* as the shapes were computed */
         ProjectorInfo.mk_info(
           ~tail,
           ~terms=syntax.terms,
           ~show_implicit_quantifiers=syntax.shape_show_implicit_quantifiers,
           p,
           ~sample_focus,
           ~statics,
           ~dynamics,
         );
       let decoration = PageStatics.display_info(Decoration, id, statics);
       ProjectorView.Model.{
         owner,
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
             ~read_only,
             ~indicated,
             ~selection_ids,
             ~error=Option.exists(decoration, ~f=Language.Info.is_error),
             ~warning=Option.exists(decoration, ~f=Language.Info.is_warning),
             ~id,
           ),
         statics_map: statics,
         dynamics_map: dynamics,
         sample_focus,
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
      ~drawer: Id.t => option(Node.t)=_ => None,
      ~proofs=[],
      ~measured,
      ~core_settings: Language.CoreSettings.t,
      refractor_data: list(ProjectorView.Model.projector_data),
      refractor_list: list(Id.t),
    ) => {
  /* A proof and an open probe can share a line. Only a probe with
     actual below content needs a column. The program value is always
     after the last line. */
  let proofs =
    List.filter_map(proofs, ~f=((id, node)) =>
      Measured.find_opt_by_id(id, measured)
      |> Option.map(~f=(m: Measured.measurement) =>
           (id, m.last, node, ref(false))
         )
    );
  let by_row =
    List.fold(
      proofs,
      ~init=Util.IntMap.empty,
      ~f=(map, (_, pt: Util.Point.t, _, shared)) =>
      Util.IntMap.add(pt.row, shared, map)
    );
  let share_with_proof = row =>
    switch (Util.IntMap.find_opt(row, by_row)) {
    | Some(shared) =>
      shared := true;
      true;
    | None => false
    };
  let (base_views, overlay_views) =
    refractor_data
    |> List.sort(~compare=ProjectorView.by_measurement)
    |> List.map(~f=data =>
         ProjectorView.split_views(
           inject,
           make_active,
           font_metrics,
           ~core_settings,
           ~drawer,
           ~share_with_proof,
           ~skip_inline=true,
           data,
           refractor_list,
         )
       )
    |> List.unzip;
  let proof_views =
    List.map(proofs, ~f=((id, last: Util.Point.t, node, shared)) =>
      Virtual_dom.Vdom.(
        Node.div(
          ~key="proof-" ++ Id.to_string(id),
          ~attrs=[
            Attr.classes(["projector", "proof"]),
            DecUtil.abs_style(
              Measured.{
                origin: last,
                last,
              },
              ~font_metrics,
            ),
          ],
          [
            ProjectorView.below_wrapper(
              font_metrics,
              last.col,
              ~program_value=false,
              ~shared=shared^,
              ~rows=None,
              node,
            ),
          ],
        )
      )
    );
  let overlay_views = List.filter_opt(overlay_views);
  [
    div_c(
      "refractors",
      [
        div_c("base", base_views @ proof_views),
        div_c("overlays", overlay_views),
      ],
    ),
  ];
};
