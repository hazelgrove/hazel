open Util;
/* A proof belongs to its theorem tile. Steps belong to one sample of
   the entire term. A probe on a theorem can have both at once. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type content =
  | Steps(Language.Sample.span_ref)
  | Proofs(list(Id.t));
/* An observation belongs to one opening, not just the same term.
   The proof key also lets a resize go straight to its group. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type owner =
  | StepDrawer(Id.t)
  | ProofDrawer(Id.t, Id.t);
type drawer('a) = {
  owner,
  content: 'a,
  minimum: int,
  measured_rows: int,
};
type drawers = {
  steps: option(drawer(Language.Sample.span_ref)),
  proofs: Id.Map.t(drawer(list(Id.t))),
};
type t = {
  drawers,
  old: bool,
  segment: Segment.t,
  measured: Measured.t,
  selection_ids: list(Id.t),
  /* May differ from the term used for semantics: with shards missing,
   * that term is built from the canonically COMPLETED segment
   * (CanonicalCompletion.for_make_term), so ids may be present/absent
   * between the two views. */
  term_data: TermData.t,
  /* The source's last expression, even when its drawer is off. The
     cached_tail below is the probe last used to compute the layout. */
  last_expression: option(Id.t),
  terms: TermMap.t,
  semantic_terms: Lazy.t(TermMap.t),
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
  cached_tail: option(Id.t),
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

let rows_key = (id, term_data) =>
  Option.value_map(TermData.extreme_ids(id, term_data), ~default=id, ~f=snd);

/* Terms can end on the same tile: as on a line, the taller drawer counts. */
let reserve = (key, n, rows) =>
  Id.Map.update(rows, key, ~f=reserved =>
    Option.value_map(reserved, ~default=n, ~f=max(n))
  );

let mk_refractor_rows =
    (
      ~drawers,
      ~show_implicit_quantifiers: bool,
      z: Zipper.t,
      term_data: TermData.t,
      info_map,
      dyn_map,
      ~elaborated: option(Language.Exp.t),
    )
    : Id.Map.t(int) => {
  let entries = Refractors.entries(z.refractors);
  let height = d => max(d.minimum, d.measured_rows);
  let proofs =
    Id.Map.filter_mapi(drawers.proofs, ~f=(~key, ~data) =>
      Id.Map.mem(term_data, key) ? Some(height(data)) : None
    );
  Id.Map.fold(
    entries,
    ~init=proofs,
    ~f=(~key as id, ~data as entry: Refractors.entry, rows) => {
      let syntax_piece = refractor_syntax_piece(id, term_data);
      let p = Refractors.to_projector(syntax_piece, id, entry);
      let info =
        ProjectorInfo.mk_info(
          ~show_implicit_quantifiers,
          p,
          ~tail=z.refractors.tail_target,
          ~sample_focus=z.refractors.sample_focus,
          ~statics=info_map,
          ~dynamics=dyn_map,
          ~elaborated,
        );
      if (info.program_value) {
        rows;
      } else {
        let reserve = n => reserve(rows_key(id, term_data), n, rows);
        switch (drawers.steps) {
        | Some(d) when Id.equal(d.content.probe_id, id) =>
          reserve(height(d))
        | Some(_)
        | None =>
          let (module P) = ProjectorInit.to_module(entry.kind);
          let shape = P.placeholder(entry.model, info);
          switch (shape.vertical) {
          | Inline
          | Block(0)
          | Tab(0) => rows
          | Tab(n)
          | Block(n) => reserve(n)
          };
        };
      };
    },
  );
};

let empty_drawers = {
  steps: None,
  proofs: Id.Map.empty,
};
let build =
    (
      ~previous,
      ~drawers=empty_drawers,
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated=None,
      z,
    )
    : t => {
  let (measured_before, index_before) =
    switch (previous) {
    | Some(s) => (s.measured, s.term_data)
    | None => (Measured.empty, TermData.empty)
    };
  let segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{
    last_expression,
    term: _,
    terms,
    projectors,
    projector_list,
    term_data,
  } =
    MakeTerm.after(index_before, segment);
  let missing_shards = Segment.global_missing_shards(segment);
  /* A sample can come from a call whose closing parenthesis is implied.
     Share the evaluator's parse in that case, without running completion
     just to measure an editor or counting a suggestion as user code. */
  let semantic_terms =
    List.is_empty(missing_shards) && !Selection.is_buffer(z.selection)
      ? Lazy.from_val(terms)
      : (lazy(MakeTerm.from_zip_for_sem(z, ~root=Exp).terms));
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
      ~drawers,
      ~show_implicit_quantifiers,
      z,
      term_data,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let measured =
    Measured.of_program_segment(
      ~previous=measured_before,
      segment,
      projector_shapes,
      refractor_rows,
    );
  {
    drawers,
    old: false,
    segment,
    term_data,
    last_expression,
    measured,
    selection_ids: Selection.selection_ids(z.selection),
    terms,
    semantic_terms,
    projectors,
    projector_list,
    shape_map: projector_shapes,
    refractor_rows,
    cached_manuals: z.refractors.manuals,
    cached_tail: z.refractors.tail_target,
    cached_ephemerals: z.refractors.multis.ephemerals,
    projector_errors,
    missing_shards,
    shape_info_map: info_map,
    shape_dyn_map: dyn_map,
    shape_elaborated: elaborated,
    shape_show_implicit_quantifiers: show_implicit_quantifiers,
  };
};

let mk = build(~previous=None);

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

/* RefractorShift uses physical equality as its signal, in the slide
   and in each of its open panes. */
let keep_rows = (old, rows) =>
  Id.Map.equal((==), rows, old.refractor_rows) ? old.refractor_rows : rows;

/* statics or refractor model changed but the segment didn't: reuse
 * segment/term_data, recompute only the shape-derived fields. */
let refresh_shapes =
    (
      ~drawers_only=false,
      ~show_implicit_quantifiers,
      z: Zipper.t,
      info_map,
      dyn_map,
      ~elaborated=None,
      old: t,
    ) => {
  let (shape_map, projector_errors) =
    drawers_only
      ? (old.shape_map, old.projector_errors)
      : ProjectorInfo.ShapeMapSemantics.mk(
          ~show_implicit_quantifiers,
          old.projectors,
          z.refractors,
          info_map,
          dyn_map,
          ~elaborated,
        );
  let refractor_rows =
    mk_refractor_rows(
      ~drawers=old.drawers,
      ~show_implicit_quantifiers,
      z,
      old.term_data,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let refractor_rows = keep_rows(old, refractor_rows);
  let measured =
    Measured.of_program_segment(
      ~previous=old.measured,
      old.segment,
      shape_map,
      refractor_rows,
    );
  {
    ...old,
    shape_map,
    refractor_rows,
    projector_errors,
    measured,
    cached_manuals: z.refractors.manuals,
    cached_tail: z.refractors.tail_target,
    cached_ephemerals: z.refractors.multis.ephemerals,
    shape_info_map: info_map,
    shape_dyn_map: dyn_map,
    shape_elaborated: elaborated,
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
  let refractor_inputs_changed =
    !phys_equal(z.refractors.manuals, old.cached_manuals)
    || !Option.equal(Id.equal, z.refractors.tail_target, old.cached_tail)
    || !phys_equal(z.refractors.multis.ephemerals, old.cached_ephemerals);
  if (old.old) {
    build(
      ~previous=Some(old),
      ~drawers=old.drawers,
      z,
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated,
    );
  } else if (!phys_equal(info_map, old.shape_info_map)
             || !
                  Bool.equal(
                    show_implicit_quantifiers,
                    old.shape_show_implicit_quantifiers,
                  )
             || !phys_equal(dyn_map, old.shape_dyn_map)
             || !elaborated_phys_eq(elaborated, old.shape_elaborated)
             || refractor_inputs_changed) {
    refresh_shapes(
      ~show_implicit_quantifiers,
      z,
      info_map,
      dyn_map,
      ~elaborated,
      old,
    );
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

/* Keep each measurement only for the lifetime of the same drawer.
   In particular a proof on a probe measures separately from its steps. */
let live_drawers = (~edited=false, live, old) => {
  let keep = (prev, content, minimum, fresh) =>
    switch (prev) {
    | Some(d) when Poly.equal(d.content, content) => {
        ...d,
        /* Keep the last measurement while the edited page lays out.
           Reject any outstanding reports made before the edit. */
        owner: edited ? fresh() : d.owner,
        minimum,
      }
    | _ => {
        owner: fresh(),
        content,
        minimum,
        measured_rows: 0,
      }
    };
  List.fold(
    live,
    ~init={
      steps: None,
      proofs: Id.Map.empty,
    },
    ~f=(ds, (key, n)) =>
    switch (key) {
    | Steps(span) => {
        ...ds,
        steps: Some(keep(old.steps, span, n, () => StepDrawer(Id.mk()))),
      }
    | Proofs([id, ..._] as ids) => {
        ...ds,
        proofs:
          Id.Map.set(
            ds.proofs,
            ~key=id,
            ~data=
              keep(Id.Map.find(old.proofs, id), ids, n, () =>
                ProofDrawer(id, Id.mk())
              ),
          ),
      }
    | Proofs([]) => ds
    }
  );
};
let resize = (owner, n, ds) => {
  let set = d =>
    equal_owner(d.owner, owner)
      ? {
        ...d,
        measured_rows: n,
      }
      : d;
  switch (owner) {
  | StepDrawer(_) => {
      ...ds,
      steps: Option.map(ds.steps, ~f=set),
    }
  | ProofDrawer(id, _) => {
      ...ds,
      proofs: Id.Map.change(ds.proofs, id, ~f=Option.map(~f=set)),
    }
  };
};

/* A drawer resize changes neither the syntax nor any projector shape. */
let with_drawers = (z, drawers, s: t) =>
  Poly.equal(drawers.steps, s.drawers.steps)
  && Id.Map.equal(Poly.equal, drawers.proofs, s.drawers.proofs)
    ? s
    : refresh_shapes(
        ~drawers_only=true,
        ~show_implicit_quantifiers=s.shape_show_implicit_quantifiers,
        z,
        s.shape_info_map,
        s.shape_dyn_map,
        ~elaborated=s.shape_elaborated,
        {
          ...s,
          drawers,
        },
      );
