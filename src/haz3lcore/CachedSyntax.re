/* What a splice's sub-editor draws from: the splice's content, measured in
 * its own frame, and the projectors that frame draws. */
type splice = {
  segment: Segment.t,
  measured: Measured.t,
  projector_list: list(Id.t),
};

type t = {
  old: bool,
  segment: Segment.t,
  measured: Measured.t,
  /* Every splice in the segment, nested ones and those in projector syntax
   * too, by its id, so that a sub-editor can be handed its splice and work
   * from that alone. */
  splices: Id.Map.t(splice),
  /* Piece id to the id of the innermost splice whose frame positions it
   * (see mk_splice_frames); ids in the root frame are absent. */
  splice_frames: Id.Map.t(Id.t),
  /* Splice id to its host projector's id and the row of the splice in the
   * host's placeholder, from each projector's splice_rows: where the root
   * frame's decorations find a splice's content. */
  splice_layout: Id.Map.t((Id.t, int)),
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
};

// should not be serializing
let sexp_of_t = _ => failwith("Editor.Meta.sexp_of_t");
let t_of_sexp = _ => failwith("Editor.Meta.t_of_sexp");
let yojson_of_t = _ => failwith("Editor.Meta.yojson_of_t");
let t_of_yojson = _ => failwith("Editor.Meta.t_of_yojson");

let mk_splice_map =
    (segment: Segment.t, shape_map: ProjectorCore.Shape.Map.t)
    : Id.Map.t(splice) => {
  let entry = (s: Base.splice): splice => {
    segment: s.content,
    measured: Measured.of_segment(s.content, shape_map, Id.Map.empty),
    projector_list: Segment.frame_projector_ids(s.content),
  };
  Segment.splices(segment)
  |> List.fold(~init=Id.Map.empty, ~f=(acc, s: Base.splice) =>
       Id.Map.set(acc, ~key=s.id, ~data=entry(s))
     );
};

/* Each piece id inside a splice, to its innermost splice: the frame whose
 * measured map positions it. As in Measured, a projector's syntax is not
 * measured but for the splices in it, so its other pieces are in no frame.
 * Built once per segment, so that asking for an id's frame need not scan
 * every splice's measured map. */
let mk_splice_frames = (segment: Segment.t): Id.Map.t(Id.t) => {
  let add = (frame: option(Id.t), id: Id.t, acc) =>
    switch (frame) {
    | None => acc
    | Some(sid) => Id.Map.set(acc, ~key=id, ~data=sid)
    };
  let rec go = (frame, acc, seg: Segment.t) =>
    List.fold(seg, ~init=acc, ~f=piece(frame))
  and piece = (frame, acc, p: Base.piece) =>
    switch (p) {
    | Tile(t) =>
      List.fold(t.children, ~init=add(frame, t.id, acc), ~f=go(frame))
    | Grout(g) => add(frame, g.id, acc)
    | Secondary(w) => add(frame, w.id, acc)
    | Projector(pr) => in_projector(add(frame, pr.id, acc), pr.syntax)
    | Splice(s) => go(Some(s.id), acc, s.content)
    }
  and in_projector = (acc, seg: Segment.t) =>
    List.fold(seg, ~init=acc, ~f=(acc, p: Base.piece) =>
      switch (p) {
      | Splice(s) => go(Some(s.id), acc, s.content)
      | Projector(pr) => in_projector(acc, pr.syntax)
      | Tile(t) => List.fold(t.children, ~init=acc, ~f=in_projector)
      | Grout(_)
      | Secondary(_) => acc
      }
    );
  go(None, Id.Map.empty, segment);
};

/* The refractor's syntax in the storage wrapper that Refractors.to_projector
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
      /* A refractor holds no splices of its own. */
      let shape = P.placeholder(entry.model, info, _ => Util.Size.zero);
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

let make_segment =
    (
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated,
      z: Zipper.t,
      segment,
    )
    : t => {
  let MakeTerm.{ term: _, terms, projectors, projector_list, term_data } =
    MakeTerm.go(segment);
  let (projector_shapes, splice_layout, projector_errors) =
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
    splices: mk_splice_map(segment, projector_shapes),
    splice_frames: mk_splice_frames(segment),
    splice_layout,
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
  };
};

let mk =
    (~show_implicit_quantifiers, ~info_map, ~dyn_map, ~elaborated=None, z) =>
  make_segment(
    ~show_implicit_quantifiers,
    ~info_map,
    ~dyn_map,
    ~elaborated,
    z,
    Zipper.unselect_and_zip(z),
  );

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
  let (shape_map, splice_layout, projector_errors) =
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
  /* Recompute projector outputs even on a store-only change. Text layout
     depends only on the reserved space, which often stays identical. */
  let same_shapes = Id.Map.equal(Poly.equal, shape_map, old.shape_map);
  let measured =
    same_shapes && phys_equal(refractor_rows, old.refractor_rows)
      ? old.measured
      : Measured.of_program_segment(old.segment, shape_map, refractor_rows);
  {
    ...old,
    old: false,
    selection_ids: Selection.selection_ids(z.selection),
    shape_map: same_shapes ? old.shape_map : shape_map,
    refractor_rows,
    projector_errors,
    measured,
    splices:
      same_shapes ? old.splices : mk_splice_map(old.segment, shape_map),
    splice_layout,
    cached_manuals: z.refractors.manuals,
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
    || !phys_equal(z.refractors.multis.ephemerals, old.cached_ephemerals);
  /* Clearing an already empty completion buffer also marks syntax old.
     Compare the full visible segment, including piece ids and whitespace. */
  let segment = old.old ? Zipper.unselect_and_zip(z) : old.segment;
  if (old.old
      && !
           List.equal(
             (x, y) => phys_equal(x, y) || Poly.equal(x, y),
             segment,
             old.segment,
           )) {
    make_segment(
      ~show_implicit_quantifiers,
      ~info_map,
      ~dyn_map,
      ~elaborated,
      z,
      segment,
    );
  } else if (old.old
             || !phys_equal(info_map, old.shape_info_map)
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

let splice_opt = (id: Id.t, syntax: t): option(splice) =>
  Id.Map.find(syntax.splices, id);

/* The splice whose content holds the piece or term [id], if any. A
 * splice's inside is measured in its own frame, so a decoration of the
 * root frame must not place itself by such an id. */
let splice_containing_id = (id: Id.t, syntax: t): option((Id.t, splice)) => {
  open Util.OptUtil.Syntax;
  let* sid = Id.Map.find(syntax.splice_frames, id);
  let+ s = splice_opt(sid, syntax);
  (sid, s);
};

/* Whether the frame [frame] (None for the root editor, Some(sid) for splice
 * sid's sub-editor) owns the place of [id] on screen: an id inside a splice
 * has its place only in that splice's frame, so other frames draw nothing
 * anchored on it. */
let frame_owns_id = (frame: option(Id.t), id: Id.t, syntax: t): bool =>
  switch (frame, splice_containing_id(id, syntax)) {
  | (None, None) => true
  | (Some(frame_sid), Some((sid, _))) => Id.equal(frame_sid, sid)
  | (None, Some(_))
  | (Some(_), None) => false
  };

/* The row of the document on which a splice's content begins: its host
 * projector's row, plus the splice's row in the host's block, climbing
 * through the splices the host is in. An estimate on the grid: where in
 * the projector the splice is drawn, across, is not known here. */
let rec doc_row_of_splice = (sid: Id.t, syntax: t): option(int) => {
  open Util.OptUtil.Syntax;
  let* (host, offset) = Id.Map.find(syntax.splice_layout, sid);
  let+ host_row =
    switch (splice_containing_id(host, syntax)) {
    | Some((outer_sid, outer)) =>
      let* m = Measured.find_by_id(host, outer.measured);
      let+ outer_row = doc_row_of_splice(outer_sid, syntax);
      outer_row + m.origin.row;
    | None =>
      Option.map(
        Measured.find_by_id(host, syntax.measured),
        ~f=(m: Measured.measurement) =>
        m.origin.row
      )
    };
  host_row + offset;
};
