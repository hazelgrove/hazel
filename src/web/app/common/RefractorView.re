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
/* Keep a probe mounted until the last row of its drawer has left the
   viewport, including the space that a projector takes above it. */
let row_range =
    (
      ~measured,
      ~refractor_rows: Id.Map.t(int),
      ~proof_rows_by_row=Util.IntMap.empty,
      id: Id.t,
      measurement: Measured.measurement,
    )
    : (int, int) => {
  let own_rows = Id.Map.find(refractor_rows, id) |> Option.value(~default=0);
  let drawer_rows =
    if (own_rows == 0) {
      0;
    } else {
      let proof_rows =
        Util.IntMap.find_opt(measurement.last.row, proof_rows_by_row)
        |> Option.value(~default=0);
      max(own_rows, proof_rows);
    };
  let extra =
    drawer_rows == 0
      ? 0 : Measured.drawer_shift(measurement.last.row, measured);
  (measurement.origin.row, measurement.last.row + extra + drawer_rows);
};

let mk_data =
    (
      ~tail=None,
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
  let { measured, term_data, selection_ids, drawers, _ }: CachedSyntax.t = syntax;
  /* A short probe drawer sharing a row with a taller proof drawer must stay
     mounted across the proof's rows so `all` keeps both in shared-line. */
  let proof_rows_by_row =
    Id.Map.fold(
      drawers.proofs,
      ~init=Util.IntMap.empty,
      ~f=(~key as id, ~data as _, acc) =>
      switch (
        Id.Map.find(refractor_rows, id),
        Measured.find_opt_by_id(id, measured),
      ) {
      | (Some(rows), Some(m)) =>
        Util.IntMap.update(
          m.last.row,
          prev => Some(max(rows, Option.value(prev, ~default=0))),
          acc,
        )
      | (None, _)
      | (_, None) => acc
      }
    );
  /* measure + cull BEFORE building per-refractor data: in All mode there are
   * hundreds of refractors but few on screen, so building all then discarding dominated cost */
  Id.Map.to_alist(refractors)
  |> List.filter_map(~f=((id, entry: Refractors.entry)) => {
       let program_value =
         ProjectorInfo.is_program_value(~tail, id, entry.kind, entry.model);
       (
         if (program_value) {
           /* For culling, including when only the value is visible.
              The value itself follows the text in normal flow. */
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
       |> Option.map(~f=measurement =>
            (id, entry, measurement, program_value)
          );
     })
  |> Globals.VisibleRows.filter(
       visible, _, ((id, _, measurement, program_value)) =>
       program_value
         ? (measurement.origin.row, Int.max_value)
         : row_range(
             ~measured,
             ~refractor_rows,
             ~proof_rows_by_row,
             CachedSyntax.rows_key(id, term_data),
             measurement,
           )
     )
  |> List.map(~f=((id, entry, measurement, _)) => {
       let syntax_piece = CachedSyntax.refractor_syntax_piece(id, term_data);
       let p = Refractors.to_projector(syntax_piece, id, entry);
       let info =
         /* as the shapes were computed */
         ProjectorInfo.mk_info(
           ~tail,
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
      ~drawer,
      ~proofs,
      ~measured,
      ~globals: Globals.t,
      refractor_data: list(ProjectorView.Model.projector_data),
      refractor_list: list(Id.t),
    ) => {
  let font_metrics = globals.live.font_metrics;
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
  let shift = row => Measured.drawer_shift(row, measured);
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
           ~globals,
           ~drawer,
           ~below_line=row => (shift(row), share_with_proof(row)),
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
              ~shift=shift(last.row),
              ~shared=shared^,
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
