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
  /* Errors reported by projectors (e.g. "can't render as table") */
  projector_errors: Id.Map.t(ProjectorBase.error),
  missing_shards: list(Tile.t),
  /* Inputs last used to compute shape_map/projector_errors/measured.
   * Kept so `calculate` can detect when statics changed and refresh
   * shapes automatically — callers don't need to plumb that signal. */
  shape_info_map: Language.Statics.Map.t,
  shape_dyn_map: Language.Dynamics.Map.t,
  shape_elaborated: option(Language.Exp.t),
  /* the "Implicit quantifiers" setting the shapes were computed with:
   * probe values are elaborated terms, shown with or without the
   * quantifiers implicit quantification inserts */
  shape_show_implicit_quantifiers: bool,
  /* Rebuilt on every Editor.calculate (ProbeFocus), so compared
   * structurally. Probe drawer rows follow the focused sample. */
  shape_sample_focus: Language.Sample.Focus.t,
  /* ProbeProj placeholders also read its global settings */
  shape_settings_version: int,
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

let mk =
    (~show_implicit_quantifiers, ~info_map, ~dyn_map, ~elaborated=None, z): t => {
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
    mk_refractor_rows(
      ~show_implicit_quantifiers,
      z,
      term_data,
      info_map,
      dyn_map,
      ~elaborated,
    );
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
    projector_errors,
    missing_shards: Segment.global_missing_shards(segment),
    shape_info_map: info_map,
    shape_dyn_map: dyn_map,
    shape_elaborated: elaborated,
    shape_show_implicit_quantifiers: show_implicit_quantifiers,
    shape_sample_focus: z.refractors.sample_focus,
    shape_settings_version: ProbeProj.Settings.version^,
  };
};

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

/* statics or refractor model changed but the segment didn't: reuse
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
    shape_info_map: info_map,
    shape_dyn_map: dyn_map,
    shape_elaborated: elaborated,
    shape_show_implicit_quantifiers: show_implicit_quantifiers,
    shape_sample_focus: z.refractors.sample_focus,
    shape_settings_version: ProbeProj.Settings.version^,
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

/* `old` is set only when the segment may have changed (edits, buffer
 * clears, syntax projector models); everything else the cache reads is
 * compared here. */
let calculate =
    (
      ~show_implicit_quantifiers,
      z: Zipper.t,
      info_map,
      dyn_map,
      ~elaborated=None,
      old: t,
    ) =>
  if (old.old) {
    mk(z, ~show_implicit_quantifiers, ~info_map, ~dyn_map, ~elaborated);
  } else {
    let shape_inputs_changed =
      !phys_equal(info_map, old.shape_info_map)
      || !
           Bool.equal(
             show_implicit_quantifiers,
             old.shape_show_implicit_quantifiers,
           )
      || !phys_equal(dyn_map, old.shape_dyn_map)
      || !elaborated_phys_eq(elaborated, old.shape_elaborated)
      || !phys_equal(z.refractors.manuals, old.cached_manuals)
      || !phys_equal(z.refractors.multis.ephemerals, old.cached_ephemerals)
      || !
           Language.Sample.Focus.equal(
             z.refractors.sample_focus,
             old.shape_sample_focus,
           )
      || ProbeProj.Settings.version^ != old.shape_settings_version;
    let syntax =
      shape_inputs_changed
        ? refresh_shapes(
            ~show_implicit_quantifiers,
            z,
            info_map,
            dyn_map,
            ~elaborated,
            old,
          )
        : old;
    let selection_ids = Selection.selection_ids(z.selection);
    List.equal(Id.equal, selection_ids, syntax.selection_ids)
      ? syntax
      : {
        ...syntax,
        selection_ids,
      };
  };
