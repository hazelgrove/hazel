type t = {
  old: bool,
  segment: Segment.t,
  measured: Measured.t,
  selection_ids: list(Id.t),
  /* May differ from the term used for semantics: with shards missing,
   * that term is built from the canonically COMPLETED segment
   * (CanonicalCompletion.for_make_term), so ids may be present/absent
   * between the two views. */
  term_data: TermData.t,
  terms: TermMap.t,
  /* A list of projector IDs in the order they appear in the segment
   * (allows actions to refer to projectors by index) */
  projector_list: list(Id.t),
  /* Since the introduction of shape_map below, caching projectors
   * here is almost vesigial (currently used only for error deco) */
  projectors: Id.Map.t(Base.projector),
  /* The shape_map is used to leave space for projectors in the
   * underlying editor. In principle calculating this can involve
   * both static and dynamic information, so we cache this for perf */
  shape_map: ProjectorCore.Shape.Map.t,
  /* Rows reserved below a refractor's tile, e.g. an open probe drawer.
   * Nonzero entries only, so consumers may treat the map as "open
   * drawers" and iterate it wholesale (Move, RefractorShift). Measured
   * and Code.view must agree on these rows or decorations drift from
   * caret/text; both defer them to the linebreak after the tile.
   * Rebuilds with unchanged contents reuse the old map, so physical
   * identity doubles as a did-anything-change signal downstream. */
  refractor_rows: Id.Map.t(int),
  /* Refractor inputs last used to compute refractor_rows/shape_map;
   * compared by physical eq in `calculate` to skip the rebuild. */
  cached_manuals: Refractors.RefractorList.t,
  cached_ephemerals: Refractors.Map.t,
  /* the ⇓ probe's term: its drawer reserves no rows */
  cached_tail: option(Id.t),
  cached_stepping: option(Language.Sample.span_ref),
  cached_drawer_rows: Id.Map.t(int),
  /* the width drawers print at, which their rows depend on */
  cached_drawer_width: int,
  cached_proofs: Refractors.Map.t,
  /* Errors reported by projectors (e.g. "can't render as table") */
  projector_errors: Id.Map.t(ProjectorBase.error),
  missing_shards: list(Tile.t),
  /* Inputs last used to compute shape_map/projector_errors/measured.
   * Kept so `calculate` can detect when statics changed and refresh
   * shapes automatically — callers don't need to plumb that signal. */
  shape_info_map: Language.Statics.Map.t,
  shape_dyn_map: Language.Dynamics.Map.t,
  shape_elaborated: option(Language.Exp.t),
};

// should not be serializing
let sexp_of_t = _ => failwith("Editor.Meta.sexp_of_t");
let t_of_sexp = _ => failwith("Editor.Meta.t_of_sexp");
let yojson_of_t = _ => failwith("Editor.Meta.yojson_of_t");
let t_of_yojson = _ => failwith("Editor.Meta.t_of_yojson");

/* fallback Secondary covers ids with no resolvable segment yet
 * (early frames before MakeTerm has populated term_data). */
let refractor_syntax_piece = (id: Id.t, term_data: TermData.t): Base.piece =>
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

/* a probe's drawer rows go under its term's last line. Measured and the
   code view add a tile's rows at the linebreak after it, so they're keyed
   by the term's last top-level tile: the anchor (an infix operator, say)
   can sit lines above the term's end, where the drawer is drawn */
let rows_key = (~proof=false, id: Id.t, term_data: TermData.t): Id.t =>
  proof
    ? id
    : (
      switch (
        Option.bind(TermData.segment(id, term_data), ~f=seg =>
          Util.ListUtil.last_opt(Segment.tiles(seg))
        )
      ) {
      | Some(t) => t.id
      | None => id
      }
    );

/* every refractor by id: an ephemeral entry over a manual one, either
   over a proof */
let refractor_entries = (r: Refractors.t): Refractors.Map.t =>
  Id.Map.merge_skewed(
    r.manuals |> Id.Map.of_list,
    r.multis.ephemerals,
    ~combine=(~key as _, _, b) =>
    b
  )
  |> Id.Map.merge_skewed(_, r.proofs, ~combine=(~key as _, a, _) => a);

let mk_refractor_rows =
    (
      z: Zipper.t,
      term_data: TermData.t,
      info_map,
      dyn_map,
      ~elaborated: option(Language.Exp.t),
    )
    : Id.Map.t(int) => {
  let tail = z.refractors.tail_target;
  /* the ⇓ probe's drawer reserves no rows: it's drawn after the program's
     last line (RefractorView), past any trailing blank lines */
  let entries =
    refractor_entries(z.refractors)
    |> Id.Map.filteri(~f=(~key as id, ~data as e: Refractors.entry) =>
         !ProjectorInfo.is_program_value(~tail, id, e.kind, e.model)
       );
  /* proofs keep their theorem tile: their rows go under its own line */
  let rekey = rows =>
    Id.Map.fold(
      rows,
      ~init=Id.Map.empty,
      ~f=(~key as id, ~data as n, acc) => {
        let key =
          rows_key(
            ~proof=Id.Map.mem(z.refractors.proofs, id),
            id,
            term_data,
          );
        Id.Map.update(
          acc,
          key,
          ~f=
            fun
            | Some(m) => max(m, n)
            | None => n,
        );
      },
    );
  rekey @@
  Id.Map.filter_mapi(
    entries,
    ~f=(~key as id, ~data as entry: Refractors.entry) => {
      let syntax_piece = refractor_syntax_piece(id, term_data);
      let p = Refractors.to_projector(syntax_piece, id, entry);
      let info =
        ProjectorInfo.mk_info(
          p,
          ~sample_focus=z.refractors.sample_focus,
          ~statics=info_map,
          ~dynamics=dyn_map,
          ~elaborated,
          ~stepping=z.refractors.stepping,
          ~tail,
          ~drawer_rows=z.refractors.drawer_rows,
        );
      let (module P) = ProjectorInit.to_module(entry.kind);
      let shape = P.placeholder(entry.model, info);
      switch (shape.vertical) {
      | Inline
      | Block(0)
      | Tab(0) => None
      | Tab(n)
      | Block(n) => Some(n)
      };
    },
  );
};

let mk = (~info_map, ~dyn_map, ~elaborated=None, z): t => {
  let segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{term: _, terms, projectors, projector_list, term_data} =
    MakeTerm.go(segment);
  let (projector_shapes, projector_errors) =
    ProjectorInfo.ShapeMapSemantics.mk(
      projectors,
      z.refractors,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let refractor_rows =
    mk_refractor_rows(z, term_data, info_map, dyn_map, ~elaborated);
  let measured =
    Measured.of_program_segment(segment, projector_shapes, refractor_rows);
  {
    old: false,
    segment,
    term_data,
    measured,
    selection_ids: Selection.selection_ids(z.selection),
    terms,
    projectors,
    projector_list,
    shape_map: projector_shapes,
    refractor_rows,
    cached_manuals: z.refractors.manuals,
    cached_ephemerals: z.refractors.multis.ephemerals,
    cached_tail: z.refractors.tail_target,
    cached_stepping: z.refractors.stepping,
    cached_drawer_rows: z.refractors.drawer_rows,
    cached_drawer_width: ProbeProj.Settings.s^.drawer.width,
    cached_proofs: z.refractors.proofs,
    projector_errors,
    missing_shards: Segment.global_missing_shards(segment),
    shape_info_map: info_map,
    shape_dyn_map: dyn_map,
    shape_elaborated: elaborated,
  };
};

let init = (z: Zipper.t) =>
  mk(z, ~info_map=Id.Map.empty, ~dyn_map=Id.Map.empty);

let mark_old: t => t =
  old => {
    ...old,
    old: true,
  };

/* statics or refractor model changed but the segment didn't: reuse
 * segment/term_data, recompute only the shape-derived fields. */
let refresh_shapes =
    (z: Zipper.t, info_map, dyn_map, ~elaborated=None, old: t) => {
  let (shape_map, projector_errors) =
    ProjectorInfo.ShapeMapSemantics.mk(
      old.projectors,
      z.refractors,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let refractor_rows =
    mk_refractor_rows(z, old.term_data, info_map, dyn_map, ~elaborated);
  let refractor_rows =
    Id.Map.equal((==), refractor_rows, old.refractor_rows)
      ? old.refractor_rows : refractor_rows;
  let measured =
    Measured.of_program_segment(old.segment, shape_map, refractor_rows);
  {
    ...old,
    shape_map,
    refractor_rows,
    projector_errors,
    measured,
    cached_manuals: z.refractors.manuals,
    cached_ephemerals: z.refractors.multis.ephemerals,
    cached_tail: z.refractors.tail_target,
    cached_stepping: z.refractors.stepping,
    cached_drawer_rows: z.refractors.drawer_rows,
    cached_drawer_width: ProbeProj.Settings.s^.drawer.width,
    cached_proofs: z.refractors.proofs,
    shape_info_map: info_map,
    shape_dyn_map: dyn_map,
    shape_elaborated: elaborated,
  };
};

/* phys-eq on option(Exp.t): phys_equal(None, None) holds but Some(x) and
 * Some(y) never match (new box), so compare the inner Exp ref. */
let elaborated_phys_eq =
    (a: option(Language.Exp.t), b: option(Language.Exp.t)): bool =>
  switch (a, b) {
  | (None, None) => true
  | (Some(x), Some(y)) => phys_equal(x, y)
  | _ => false
  };

let calculate = (z: Zipper.t, info_map, dyn_map, ~elaborated=None, old: t) => {
  let refractor_inputs_changed =
    !phys_equal(z.refractors.manuals, old.cached_manuals)
    || !phys_equal(z.refractors.multis.ephemerals, old.cached_ephemerals)
    || !Poly.equal(z.refractors.tail_target, old.cached_tail)
    || !
         Option.equal(
           Language.Sample.equal_span_ref,
           z.refractors.stepping,
           old.cached_stepping,
         )
    || !phys_equal(z.refractors.drawer_rows, old.cached_drawer_rows)
    || ProbeProj.Settings.s^.drawer.width != old.cached_drawer_width
    || !phys_equal(z.refractors.proofs, old.cached_proofs);
  if (old.old) {
    mk(z, ~info_map, ~dyn_map, ~elaborated);
  } else if (!phys_equal(info_map, old.shape_info_map)
             || !phys_equal(dyn_map, old.shape_dyn_map)
             || !elaborated_phys_eq(elaborated, old.shape_elaborated)
             || refractor_inputs_changed) {
    refresh_shapes(z, info_map, dyn_map, ~elaborated, old);
  } else {
    let selection_ids = Selection.selection_ids(z.selection);
    List.equal(Id.equal, selection_ids, old.selection_ids)
      ? old
      : {
        ...old,
        selection_ids,
      };
  };
};
