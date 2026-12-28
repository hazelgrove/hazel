/* The probes placed, and those of auto-probe, each entry with its model. */
type models = (Refractors.RefractorList.t, Refractors.Map.t);
type sources = ProbeProj.sources(models);

let sources_of = (z: Zipper.t, info_map, dyn_map, ~elaborated): sources =>
  ProbeProj.sources(
    ~models=(z.refractors.manuals, z.refractors.multis.ephemerals),
    ~statics=info_map,
    ~dynamics=dyn_map,
    ~elaborated,
    ~focus=z.refractors.sample_focus,
  );

/* The list and the map are made anew at each action (ProbeFocus.editor_effects
 * filters them), but not an entry that stays as it is. */
let same_models = ((manuals, ephemerals): models, (manuals', ephemerals')) =>
  List.equal(
    ((id, entry), (id', entry')) =>
      Id.equal(id, id') && phys_equal(entry, entry'),
    manuals,
    manuals',
  )
  && Id.Map.equal(phys_equal, ephemerals, ephemerals');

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
  /* What refractor_rows, shape_map, projector_errors and measured were last
   * found from. `calculate` finds them anew when it differs, so callers don't
   * need to say what changed. */
  sources,
  /* Errors reported by projectors (e.g. "can't render as table") */
  projector_errors: Id.Map.t(ProjectorBase.error),
  missing_shards: list(Tile.t),
  /* the "Implicit quantifiers" setting the shapes were computed with:
   * probe values are elaborated terms, shown with or without the
   * quantifiers implicit quantification inserts */
  shape_show_implicit_quantifiers: bool,
};

// should not be serializing
let sexp_of_t = _ => failwith("Editor.Meta.sexp_of_t");
let t_of_sexp = _ => failwith("Editor.Meta.t_of_sexp");
let yojson_of_t = _ => failwith("Editor.Meta.yojson_of_t");
let t_of_yojson = _ => failwith("Editor.Meta.t_of_yojson");

/* The refractor's syntax in the storage wrapper that ProjectorInfo.mk_info
 * removes. The term keeps its own parens: unwrapping them as well would
 * leave a tuple (e.g. a card) as a bare comma sequence, which no renderer
 * can read back. The fallback Secondary covers ids with no resolvable
 * segment yet (early frames before MakeTerm has populated term_data). */
let refractor_syntax_piece = (id: Id.t, term_data: TermData.t): Base.piece =>
  Option.value(
    TermData.segment(id, term_data)
    |> Option.map(~f=Segment.trim_secondary(Left))
    |> Option.map(~f=Segment.trim_secondary(Right))
    |> Option.map(~f=Segment.parenthesize),
    ~default=
      Base.Secondary({
        id: Id.invalid,
        content: Whitespace(""),
      }),
  );

let mk_refractor_rows =
    (
      ~show_implicit_quantifiers: bool,
      z: Zipper.t,
      term_data: TermData.t,
      info_map,
      dyn_map,
      ~elaborated: option(Language.Exp.t),
    )
    : Id.Map.t(int) => {
  let entries =
    Id.Map.merge_skewed(
      z.refractors.manuals |> Id.Map.of_list,
      z.refractors.multis.ephemerals,
      ~combine=(~key as _, _, b) =>
      b
    );
  Id.Map.filter_mapi(
    entries,
    ~f=(~key as id, ~data as entry: Refractors.entry) => {
      let syntax_piece = refractor_syntax_piece(id, term_data);
      let p = Refractors.to_projector(syntax_piece, id, entry);
      let info =
        ProjectorInfo.mk_info(
          ~show_implicit_quantifiers,
          p,
          ~sample_focus=z.refractors.sample_focus,
          ~statics=info_map,
          ~dynamics=dyn_map,
          ~elaborated,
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

let mk_with =
    (
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated=None,
      ~refractor_rows=?,
      z,
    )
    : t => {
  let segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{ term: _, terms, projectors, projector_list, term_data } =
    MakeTerm.go(segment);
  let (projector_shapes, projector_errors) =
    ProjectorInfo.ShapeMapSemantics.mk(
      ~show_implicit_quantifiers,
      projectors,
      z.refractors,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let refractor_rows =
    switch (refractor_rows) {
    | Some(rows) => rows
    | None =>
      mk_refractor_rows(
        ~show_implicit_quantifiers,
        z,
        term_data,
        info_map,
        dyn_map,
        ~elaborated,
      )
    };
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
    sources: sources_of(z, info_map, dyn_map, ~elaborated),
    projector_errors,
    missing_shards: Segment.global_missing_shards(segment),
    shape_show_implicit_quantifiers: show_implicit_quantifiers,
  };
};

let mk =
    (~show_implicit_quantifiers, ~info_map, ~dyn_map, ~elaborated=None, z): t =>
  mk_with(~show_implicit_quantifiers, ~info_map, ~dyn_map, ~elaborated, z);

/* (no dynamics, so no probe values to show) */
let init = (z: Zipper.t) =>
  mk(
    z,
    ~show_implicit_quantifiers=false,
    ~info_map=Id.Map.empty,
    ~dyn_map=Id.Map.empty,
  );

let mark_old: t => t = old => {
  ...old,
  old: true,
};

/* The old list if it is equal, as for refractor_rows. */
let selection_ids = (z: Zipper.t, old: t): list(Id.t) => {
  let ids = Selection.selection_ids(z.selection);
  List.equal(Id.equal, ids, old.selection_ids) ? old.selection_ids : ids;
};

/* The sources changed but the segment didn't: reuse
 * segment/term_data, recompute only the shape-derived fields. */
let refresh_shapes =
    (
      ~show_implicit_quantifiers,
      z: Zipper.t,
      info_map,
      dyn_map,
      ~elaborated=None,
      old: t,
    ) => {
  let (shape_map, projector_errors) =
    ProjectorInfo.ShapeMapSemantics.mk(
      ~show_implicit_quantifiers,
      old.projectors,
      z.refractors,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let refractor_rows =
    mk_refractor_rows(
      ~show_implicit_quantifiers,
      z,
      old.term_data,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let refractor_rows =
    Id.Map.equal((==), refractor_rows, old.refractor_rows)
      ? old.refractor_rows : refractor_rows;
  /* the focus moves often, and seldom changes a shape */
  let measured =
    phys_equal(refractor_rows, old.refractor_rows)
    && Id.Map.equal(Poly.equal, shape_map, old.shape_map)
      ? old.measured
      : Measured.of_program_segment(old.segment, shape_map, refractor_rows);
  {
    ...old,
    selection_ids: selection_ids(z, old),
    shape_map,
    refractor_rows,
    projector_errors,
    measured,
    sources: sources_of(z, info_map, dyn_map, ~elaborated),
    shape_show_implicit_quantifiers: show_implicit_quantifiers,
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

let calculate =
    (
      ~show_implicit_quantifiers,
      z: Zipper.t,
      info_map,
      dyn_map,
      ~elaborated=None,
      old: t,
    ) => {
  let same =
    Bool.equal(show_implicit_quantifiers, old.shape_show_implicit_quantifiers)
    && ProbeProj.same_sources(
         ~same_models,
         ~any_open=!Id.Map.is_empty(old.refractor_rows),
         sources_of(z, info_map, dyn_map, ~elaborated),
         old.sources,
       );
  if (old.old) {
    /* Neither ProbeProj.M.placeholder nor TypeProj.M.placeholder reads
     * syntax/term_data, so refractor_rows is unchanged when sources match
     * (e.g. during debounced typing). */
    mk_with(
      z,
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated,
      ~refractor_rows=?same ? Some(old.refractor_rows) : None,
    );
  } else if (!same) {
    refresh_shapes(
      ~show_implicit_quantifiers,
      z,
      info_map,
      dyn_map,
      ~elaborated,
      old,
    );
  } else {
    let selection_ids = selection_ids(z, old);
    phys_equal(selection_ids, old.selection_ids)
      ? old
      : {
        ...old,
        selection_ids,
      };
  };
};
