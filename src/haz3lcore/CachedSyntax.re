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

/* The probes placed, and those of auto-probe, each entry with its model. */
type models = (Refractors.RefractorList.t, Refractors.Map.t);
type sources = ProbeProj.sources(models);

let sources_of =
    (~show_implicit_quantifiers, z: Zipper.t, info_map, dyn_map, ~elaborated)
    : sources =>
  ProbeProj.sources(
    ~models=(z.refractors.manuals, z.refractors.multis.ephemerals),
    ~tail=z.refractors.tail_target,
    ~statics=info_map,
    ~dynamics=dyn_map,
    ~elaborated,
    ~show_implicit_quantifiers,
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
  /* By probe, the rows of its own drawer, 0 if it has none. The program value's
   * is not among them, as it has no rows in the code. */
  probe_rows: Id.Map.t(int),
  /* What probe_rows, shape_map, projector_errors and measured were last
   * found from. `calculate` finds them anew when it differs, so callers don't
   * need to say what changed. */
  sources,
  /* Errors reported by projectors (e.g. "can't render as table") */
  projector_errors: Id.Map.t(ProjectorBase.error),
  missing_shards: list(Tile.t),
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

let refractor_entries = (r: Refractors.t) =>
  Id.Map.merge_skewed(
    Id.Map.of_list(r.manuals),
    r.multis.ephemerals,
    ~combine=(~key as _, _, b) =>
    b
  );

let rows_key = (id, term_data) =>
  Option.value_map(TermData.extreme_ids(id, term_data), ~default=id, ~f=snd);

/* Terms can end on the same tile: as on a line, the taller drawer counts. */
let reserve = (key, n, rows) =>
  Id.Map.update(rows, key, ~f=reserved =>
    Option.value_map(reserved, ~default=n, ~f=max(n))
  );

let mk_probe_rows =
    (
      ~show_implicit_quantifiers: bool,
      z: Zipper.t,
      term_data: TermData.t,
      info_map,
      dyn_map,
      ~elaborated: option(Language.Exp.t),
    )
    : Id.Map.t(int) =>
  Id.Map.filter_mapi(
    refractor_entries(z.refractors),
    ~f=(~key as id, ~data as entry: Refractors.entry) => {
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
        None;
      } else {
        let (module P) = ProjectorInit.to_module(entry.kind);
        switch (P.placeholder(entry.model, info).vertical) {
        | Inline => Some(0)
        | Tab(n)
        | Block(n) => Some(n)
        };
      };
    },
  );

let mk_refractor_rows =
    (~drawers, ~probe_rows, term_data: TermData.t): Id.Map.t(int) => {
  let height = d => max(d.minimum, d.measured_rows);
  let proofs =
    Id.Map.filter_mapi(drawers.proofs, ~f=(~key, ~data) =>
      Id.Map.mem(term_data, key) ? Some(height(data)) : None
    );
  Id.Map.fold(
    probe_rows,
    ~init=proofs,
    ~f=(~key as id, ~data as n, rows) => {
      let n =
        switch (drawers.steps) {
        | Some(d) when Id.equal(d.content.probe_id, id) => height(d)
        | Some(_)
        | None => n
        };
      n == 0 ? rows : reserve(rows_key(id, term_data), n, rows);
    },
  );
};

let empty_drawers = {
  steps: None,
  proofs: Id.Map.empty,
};
let mk_with =
    (
      ~drawers=empty_drawers,
      ~probe_rows=?,
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated=None,
      z,
    )
    : t => {
  let segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{
    last_expression,
    terms,
    projectors,
    projector_list,
    term_data,
    _,
  } =
    MakeTerm.for_syntax(segment);
  let (projector_shapes, projector_errors) =
    ProjectorInfo.ShapeMapSemantics.mk(
      ~show_implicit_quantifiers,
      projectors,
      z.refractors,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let probe_rows =
    switch (probe_rows) {
    | Some(rows) => rows
    | None =>
      mk_probe_rows(
        ~show_implicit_quantifiers,
        z,
        term_data,
        info_map,
        dyn_map,
        ~elaborated,
      )
    };
  let refractor_rows = mk_refractor_rows(~drawers, ~probe_rows, term_data);
  let measured =
    Measured.of_program_segment(segment, projector_shapes, refractor_rows);
  {
    drawers,
    old: false,
    segment,
    term_data,
    last_expression,
    measured,
    selection_ids: Selection.selection_ids(z.selection),
    terms,
    projectors,
    projector_list,
    shape_map: projector_shapes,
    refractor_rows,
    probe_rows,
    sources:
      sources_of(
        ~show_implicit_quantifiers,
        z,
        info_map,
        dyn_map,
        ~elaborated,
      ),
    projector_errors,
    missing_shards: Segment.global_missing_shards(segment),
  };
};

let mk = mk_with(~probe_rows=?None);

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
  let probe_rows =
    mk_probe_rows(
      ~show_implicit_quantifiers,
      z,
      old.term_data,
      info_map,
      dyn_map,
      ~elaborated,
    );
  let refractor_rows =
    mk_refractor_rows(~drawers=old.drawers, ~probe_rows, old.term_data);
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
    probe_rows,
    sources:
      sources_of(
        ~show_implicit_quantifiers,
        z,
        info_map,
        dyn_map,
        ~elaborated,
      ),
  };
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
    ProbeProj.same_sources(
      ~same_models,
      ~any_open=Id.Map.exists(old.probe_rows, ~f=n => n > 0),
      sources_of(
        ~show_implicit_quantifiers,
        z,
        info_map,
        dyn_map,
        ~elaborated,
      ),
      old.sources,
    );
  if (old.old) {
    /* No placeholder of a refractor reads its syntax, so the rows of probes
     * stay when the sources do (e.g. during debounced typing), though not
     * where they are. */
    mk_with(
      ~drawers=old.drawers,
      ~probe_rows=?same ? Some(old.probe_rows) : None,
      z,
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated,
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
let with_drawers = (z, drawers, s: t) => {
  let { statics, dynamics, elaborated, show_implicit_quantifiers, _ }: sources =
    s.sources;
  Poly.equal(drawers.steps, s.drawers.steps)
  && Id.Map.equal(Poly.equal, drawers.proofs, s.drawers.proofs)
    ? s
    : refresh_shapes(
        ~drawers_only=true,
        ~show_implicit_quantifiers,
        z,
        statics,
        dynamics,
        ~elaborated,
        {
          ...s,
          drawers,
        },
      );
};
