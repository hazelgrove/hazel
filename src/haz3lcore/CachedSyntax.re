open Util;
/* The probes placed, and those of auto-probe, each entry with its model. */
type models = (Refractors.RefractorList.t, Refractors.Map.t, option(Id.t));
type sources = ProbeProj.sources(models, PageStatics.t);

let sources_of = (z: Zipper.t, info_map, dyn_map): sources =>
  ProbeProj.sources(
    ~models=(
      z.refractors.manuals,
      z.refractors.multis.ephemerals,
      z.refractors.tail_target,
    ),
    ~statics=info_map,
    ~dynamics=dyn_map,
    ~focus=z.refractors.sample_focus,
  );

/* The list and the map are made anew at each action (ProbeFocus.editor_effects
 * filters them), but not an entry that stays as it is. */
let same_models =
    ((manuals, ephemerals, tail): models, (manuals', ephemerals', tail')) =>
  Option.equal(Id.equal, tail, tail')
  && List.equal(
       ((id, entry), (id', entry')) =>
         Id.equal(id, id') && phys_equal(entry, entry'),
       manuals,
       manuals',
     )
  && Id.Map.equal(phys_equal, ephemerals, ephemerals');

/* A proof belongs to its theorem tile. Steps belong to one sample of
   the entire term. A probe on a theorem can have both at once. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type content =
  | Steps(Language.Sample.span_ref)
  | Proofs(list(Id.t));
type drawer('a) = {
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
  root: Sort.t,
  /* An edit can already have zipped the exact program semantics needs. */
  zipped: (Relatives.t, Selection.t, Segment.t),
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
  shape_show_implicit_quantifiers: bool,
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

let mk_refractor_rows =
    (
      ~drawers,
      ~show_implicit_quantifiers: bool,
      z: Zipper.t,
      term_data: TermData.t,
      info_map,
      dyn_map,
    )
    : Id.Map.t(int) => {
  let entries = refractor_entries(z.refractors);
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

let measurements = (syntax: t) => (
  syntax.segment,
  syntax.shape_map,
  syntax.refractor_rows,
);

let build =
    (
      ~root,
      ~previous=?,
      ~segment=?,
      ~refractor_rows=?,
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      z: Zipper.t,
    )
    : t => {
  let segment =
    Option.value_or_thunk(segment, ~default=() => Zipper.unselect_and_zip(z));
  let (terms, term_data, projectors, projector_list) =
    MakeTerm.syntax_data(
      ~root,
      ~previous=?Option.map(previous, ~f=(s: t) => s.segment),
      segment,
    );
  let (projector_shapes, projector_errors) =
    ProjectorInfo.ShapeMapSemantics.mk(
      ~show_implicit_quantifiers,
      projectors,
      z.refractors,
      info_map,
      dyn_map,
    );
  let drawers =
    Option.value_map(
      previous,
      ~default={
        steps: None,
        proofs: Id.Map.empty,
      },
      ~f=(s: t) =>
      s.drawers
    );
  let refractor_rows =
    switch (refractor_rows) {
    | Some(rows) => rows
    | None =>
      mk_refractor_rows(
        ~drawers,
        ~show_implicit_quantifiers,
        z,
        term_data,
        info_map,
        dyn_map,
      )
    };
  let measured =
    Measured.program(
      ~root,
      ~previous=?Option.map(previous, ~f=measurements),
      segment,
      projector_shapes,
      refractor_rows,
    );
  {
    drawers,
    old: false,
    root,
    zipped: (z.relatives, z.selection, segment),
    segment,
    term_data,
    measured,
    selection_ids: Selection.selection_ids(z.selection),
    terms,
    projectors,
    projector_list,
    shape_map: projector_shapes,
    refractor_rows,
    sources: sources_of(z, info_map, dyn_map),
    projector_errors,
    missing_shards: Segment.global_missing_shards_incr(segment),
    shape_show_implicit_quantifiers: show_implicit_quantifiers,
  };
};

let mk = (~root, ~show_implicit_quantifiers, ~info_map, ~dyn_map, z) =>
  build(~root, ~show_implicit_quantifiers, ~info_map, ~dyn_map, z);

/* No dynamics, so there are no probe values to show. */
let init = (~root, z: Zipper.t) =>
  mk(
    ~root,
    z,
    ~show_implicit_quantifiers=false,
    ~info_map=PageStatics.empty,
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
      ~root,
      ~show_implicit_quantifiers,
      z: Zipper.t,
      info_map,
      dyn_map,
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
        );
  let refractor_rows =
    mk_refractor_rows(
      ~drawers=old.drawers,
      ~show_implicit_quantifiers,
      z,
      old.term_data,
      info_map,
      dyn_map,
    );
  let refractor_rows =
    Id.Map.equal((==), refractor_rows, old.refractor_rows)
      ? old.refractor_rows : refractor_rows;
  /* the focus moves often, and seldom changes a shape */
  let measured =
    phys_equal(refractor_rows, old.refractor_rows)
    && (drawers_only || Id.Map.equal(Poly.equal, shape_map, old.shape_map))
      ? old.measured
      : Measured.program(
          ~root,
          ~previous=measurements(old),
          old.segment,
          shape_map,
          refractor_rows,
        );
  {
    ...old,
    selection_ids: selection_ids(z, old),
    shape_map,
    refractor_rows,
    projector_errors,
    measured,
    shape_show_implicit_quantifiers: show_implicit_quantifiers,
    sources: sources_of(z, info_map, dyn_map),
  };
};

/* [z]'s program as semantics reads it (MakeTerm.semantic_source), as this
   syntax's own segment when that was zipped from [z]'s relatives and
   selection: None under an unparsed buffer,
   which semantics drops */
let semantic_source = (z: Zipper.t, s: t): option(Segment.t) => {
  let (relatives, selection, segment) = s.zipped;
  phys_equal(relatives, z.relatives)
  && phys_equal(selection, z.selection)
  && phys_equal(segment, s.segment)
  && !Poly.equal(z.selection.mode, Buffer(Unparsed))
    ? Some(s.segment) : None;
};

/* Missing shards already computed for [z]'s exact segment. */
let missing_shards_for = (z: Zipper.t, s: t): option(list(Tile.t)) => {
  let (relatives, selection, segment) = s.zipped;
  !s.old
  && phys_equal(relatives, z.relatives)
  && phys_equal(selection, z.selection)
  && phys_equal(segment, s.segment)
    ? Some(s.missing_shards) : None;
};

let calculate =
    (
      ~root,
      ~segment=?,
      ~show_implicit_quantifiers,
      z: Zipper.t,
      info_map,
      dyn_map,
      old: t,
    ) => {
  /* Keep the samples that sized the drawers alongside their last
     checked types, even if an interrupted run delivers no samples. */
  let dyn_map =
    PageStatics.pending(info_map) && Sort.equal(old.root, root)
      ? old.sources.dynamics : dyn_map;
  let same =
    Bool.equal(show_implicit_quantifiers, old.shape_show_implicit_quantifiers)
    && ProbeProj.same_sources(
         ~same_statics=PageStatics.same,
         ~same_models,
         ~any_open=!Id.Map.is_empty(old.refractor_rows),
         sources_of(z, info_map, dyn_map),
         old.sources,
       );
  let same_root = Sort.equal(old.root, root);
  let changed =
    if (!same_root || old.old) {
      let seg =
        Option.value_or_thunk(segment, ~default=() =>
          Zipper.unselect_and_zip(z)
        );
      !same_root || !Segment.ptr_eq(seg, old.segment) ? Some(seg) : None;
    } else {
      None;
    };
  switch (changed) {
  | Some(segment) =>
    /* An unchanged probe can now end on a different tile. Only the
       empty layout is independent of a change to the segment. */
    build(
      ~root,
      ~previous=?same_root ? Some(old) : None,
      ~segment,
      ~show_implicit_quantifiers,
      z,
      ~info_map,
      ~dyn_map,
      ~refractor_rows=?
        same_root && same && Id.Map.is_empty(old.refractor_rows)
          ? Some(old.refractor_rows) : None,
    )
  | None =>
    let (relatives, selection, segment) = old.zipped;
    let old =
      old.old
      || !phys_equal(relatives, z.relatives)
      || !phys_equal(selection, z.selection)
      || !phys_equal(segment, old.segment)
        ? {
          ...old,
          old: false,
          zipped: (z.relatives, z.selection, old.segment),
        }
        : old;
    if (!same) {
      refresh_shapes(
        ~root,
        ~show_implicit_quantifiers,
        z,
        info_map,
        dyn_map,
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
};

/* Keep each measurement only for the lifetime of the same drawer.
   In particular a proof on a probe measures separately from its steps. */
let live_drawers = (live, old) => {
  let keep = (prev, content, minimum) =>
    switch (prev) {
    | Some(d) when Poly.equal(d.content, content) => {
        ...d,
        minimum,
      }
    | _ => {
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
        steps: Some(keep(old.steps, span, n)),
      }
    | Proofs([id, ..._] as ids) => {
        ...ds,
        proofs:
          Id.Map.set(
            ds.proofs,
            ~key=id,
            ~data=keep(Id.Map.find(old.proofs, id), ids, n),
          ),
      }
    | Proofs([]) => ds
    }
  );
};
let resize = (key, n, ds) => {
  let set = (content, d) =>
    Poly.equal(content, d.content)
      ? {
        ...d,
        measured_rows: n,
      }
      : d;
  switch (key) {
  | Steps(span) => {
      ...ds,
      steps: Option.map(ds.steps, ~f=set(span)),
    }
  | Proofs([id, ..._] as ids) => {
      ...ds,
      proofs: Id.Map.change(ds.proofs, id, ~f=Option.map(~f=set(ids))),
    }
  | Proofs([]) => ds
  };
};
/* A drawer resize changes neither the syntax nor any projector shape. */
let with_drawers = (z, drawers, s: t) =>
  Poly.equal(drawers.steps, s.drawers.steps)
  && Id.Map.equal(Poly.equal, drawers.proofs, s.drawers.proofs)
    ? s
    : refresh_shapes(
        ~drawers_only=true,
        ~root=s.root,
        ~show_implicit_quantifiers=s.shape_show_implicit_quantifiers,
        z,
        s.sources.statics,
        s.sources.dynamics,
        {
          ...s,
          drawers,
        },
      );
