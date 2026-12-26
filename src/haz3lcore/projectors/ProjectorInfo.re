open Language;

/* Projector data which is dependent on semantics,
 * separated out for dependency reasons */

/* The settings every projector converts with, so two segments cannot end up
   with ids that came from different configurations. Only whether the
   quantifiers implicit quantification inserts are shown varies, with the
   "Implicit quantifiers" setting (probe values show elaborated terms). */
let seg_settings =
    (~inline: bool, ~show_implicit_quantifiers: bool): ExpToSegment.Settings.t => {
  ...ExpToSegment.Settings.of_core(~inline, CoreSettings.off),
  show_unknown_as_hole: false,
  use_literal_lexemes: false,
  hole_tiles: false,
  show_implicit_quantifiers,
  fold_fn_bodies: `NoFold,
  project_tables: false,
};

/* Code as text, parsed as an expression. */
let string_to_exp = (text: string): option(Exp.t) =>
  switch (FastParse.of_text(~root=Exp, String.strip(text))) {
  | None => None
  | Some(seg) =>
    switch (MakeTerm.for_projection(seg)) {
    | Some(Exp(e)) => Some(e)
    | Some(_)
    | None => None
    }
  };

SpliceStore.parse := string_to_exp;

/* Gather utility functions/values to be passed to the projector.
 * See ProjectorBase.utility definition for more information */
let mk_utility = (~show_implicit_quantifiers: bool): ProjectorBase.utility => {
  let seg_settings = seg_settings(~show_implicit_quantifiers);
  let seg_to_term = MakeTerm.for_projection;
  let term_to_seg = (inline, any) =>
    ExpToSegment.any_to_segment(~settings=seg_settings(~inline), any);
  /* The same for syntax that goes into the program. */
  let term_to_syntax = (inline, any) =>
    ExpToSegment.any_to_segment(
      ~settings={
        ...seg_settings(~inline),
        cut_types: false,
      },
      any,
    );
  let typ_to_seg = (inline, ctx, typ) =>
    TypToSegment.typ_to_segment_for_view(
      ~settings=seg_settings(~inline),
      ~ctx,
      typ,
    );
  let typ_to_seg_with_diff_ids = (inline, ctx, against, typ) =>
    TypToSegment.typ_to_segment_with_diff_ids(
      ~settings=seg_settings(~inline),
      ~ctx,
      ~against,
      typ,
    );
  let lift_syntax =
      (inline, fn: Any.t => Any.t, seg: Base.segment): option(Base.segment) => {
    switch (seg |> seg_to_term) {
    | None => None
    | Some(s) =>
      let result = s |> fn |> term_to_syntax(inline);
      /* When not inline (projector syntax rewrites like table operations),
         append a trailing newline so the expression doesn't extend to
         the edge of the screen, leaving room for probe values */
      if (!inline) {
        let newline: Base.piece =
          Secondary({
            content: Whitespace(Token.linebreak),
            id: Id.mk(),
          });
        Some(result @ [newline]);
      } else {
        Some(result);
      };
    };
  };
  let seg_to_string = Printer.of_segment(~holes="?");
  {
    show_implicit_quantifiers,
    exp_to_seg: (~inline, exp) => term_to_seg(inline, Exp(exp)),
    label_to_seg: (~inline, label) => term_to_seg(inline, Label(label)),
    typ_to_seg: (~inline, ~ctx, typ) => typ_to_seg(inline, ctx, typ),
    typ_to_seg_with_diff_ids: (~inline, ~ctx, ~against, typ) =>
      typ_to_seg_with_diff_ids(inline, ctx, against, typ),
    seg_to_term,
    lift_syntax: (~inline) => lift_syntax(inline),
    seg_to_string,
    string_to_exp,
  };
};

/* built once each: mk_info runs for every projector on every frame */
let utility_shown = mk_utility(~show_implicit_quantifiers=true);
let utility_hidden = mk_utility(~show_implicit_quantifiers=false);
/* The pinned span's step interval, when a sample resolves it. */
let pinned_interval =
    (~sample_focus: Sample.Focus.t, dynamics: Dynamics.Map.t)
    : option((int, int)) =>
  switch (sample_focus.pinned_span) {
  | None => None
  | Some(r) =>
    Dynamics.Map.lookup(r.probe_id, dynamics)
    |> Option.value(~default=[])
    |> List.find(~f=s => Sample.ref_matches(r, s))
    |> Option.map(~f=(s: Sample.t) => (s.step_start, s.step_end))
  };

let mk_info =
    (
      ~show_implicit_quantifiers: bool,
      p: Piece.projector,
      ~sample_focus: Sample.Focus.t,
      ~statics: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      ~elaborated: option(Exp.t),
    )
    : ProjectorBase.info => {
  id: p.id,
  syntax: p.syntax,
  statics: Statics.Map.lookup(p.id, statics),
  statics_at: id => Statics.Map.lookup(id, statics),
  dynamics:
    switch (Dynamics.Map.lookup(p.id, dynamics)) {
    | Some(samples) =>
      Some({
        samples,
        sample_focus,
        pinned_interval: pinned_interval(~sample_focus, dynamics),
      })
    | None => None
    },
  dynamics_at: id => Dynamics.Map.lookup(id, dynamics),
  elaborated: {
    let (module P) = ProjectorInit.to_module(p.kind);
    if (P.elaborate_syntax) {
      let seg = Segment.unparenthesize(p.syntax);
      let inner_id =
        try(Some(Segment.root_id(Segment.skel(seg), seg))) {
        | _ => None
        };
      Option.bind(inner_id, ~f=id =>
        Option.bind(elaborated, ~f=Exp.find_by_id(id))
      );
    } else {
      None;
    };
  },
  utility: show_implicit_quantifiers ? utility_shown : utility_hidden,
};

module ShapeMapSemantics = {
  let from_semantics =
      (
        ~show_implicit_quantifiers: bool,
        sample_focus: Language.Sample.Focus.t,
        statics: Statics.Map.t,
        dynamics: Dynamics.Map.t,
        ~elaborated: option(Exp.t),
        splice_size: ProjectorBase.View.splice_size,
        p: Base.projector,
      )
      : (ProjectorCore.Shape.t, Id.Map.t(int), option(ProjectorBase.error)) => {
    let (module P) = ProjectorInit.to_module(p.kind);
    let info =
      mk_info(
        ~show_implicit_quantifiers,
        p,
        ~sample_focus,
        ~statics,
        ~dynamics,
        ~elaborated,
      );
    (
      P.placeholder(p.model, info, splice_size),
      P.splice_rows(p.model, info, splice_size),
      P.error(p.model, info),
    );
  };

  /* Every projector id in a segment: in tile children, splice contents and
   * other projectors' syntax. */
  let rec projector_ids_in = (seg: Base.segment): list(Id.t) =>
    List.concat_map(seg, ~f=(p: Base.piece) =>
      switch (p) {
      | Projector(pr) => [pr.id, ...projector_ids_in(pr.syntax)]
      | Splice(s) => projector_ids_in(s.content)
      | Tile(t) => List.concat_map(t.children, ~f=projector_ids_in)
      | Grout(_)
      | Secondary(_) => []
      }
    );

  /* A projector's shape depends on its splices' sizes, which depend on the
   * shapes of the projectors in those splices: shapes are computed innermost
   * first, each projector's splices measured with the shapes so far. Also
   * each splice's host projector and row in it (see P.splice_rows). */
  let mk =
      (
        ~show_implicit_quantifiers: bool,
        proj_map: Id.Map.t(Base.projector),
        refractors: ZipperBase.Refractor.t,
        statics: Statics.Map.t,
        dynamics: Dynamics.Map.t,
        ~elaborated: option(Exp.t),
      )
      : (
          Id.Map.t(ProjectorCore.Shape.t),
          Id.Map.t((Id.t, int)),
          Id.Map.t(ProjectorBase.error),
        ) => {
    let contained =
      Id.Map.map(proj_map, ~f=(p: Base.projector) =>
        projector_ids_in(p.syntax)
      );
    let process_one = (id, p: Base.projector, (shapes, layouts, errors)) => {
      let splice_size = (sid: Id.t): Util.Size.t =>
        switch (
          List.find(Segment.direct_splices(p.syntax), ~f=(s: Base.splice) =>
            Id.equal(s.id, sid)
          )
        ) {
        | Some(s) => Measured.segment_bbox(~shape_map=shapes, s.content)
        | None => Util.Size.zero
        };
      let (shape, splice_rows, err) =
        from_semantics(
          ~show_implicit_quantifiers,
          refractors.sample_focus,
          statics,
          dynamics,
          ~elaborated,
          splice_size,
          p,
        );
      /* Every splice of the projector has an entry, at the top of its block
         unless splice_rows says otherwise, so its host can be found. */
      let layouts =
        List.fold(
          Segment.direct_splices(p.syntax),
          ~init=layouts,
          ~f=(acc, s: Base.splice) =>
          Id.Map.set(acc, ~key=s.id, ~data=(id, 0))
        );
      let layouts =
        Id.Map.fold(
          splice_rows, ~init=layouts, ~f=(~key as sid, ~data as row, acc) =>
          Id.Map.set(acc, ~key=sid, ~data=(id, row))
        );
      (
        Id.Map.set(shapes, ~key=id, ~data=shape),
        layouts,
        switch (err) {
        | Some(err) => Id.Map.set(errors, ~key=id, ~data=err)
        | None => errors
        },
      );
    };
    let rec process = (remaining, acc) =>
      if (Id.Map.is_empty(remaining)) {
        acc;
      } else {
        let (ready, blocked) =
          Id.Map.partitioni_tf(remaining, ~f=(~key as id, ~data as _) =>
            List.for_all(Id.Map.find_exn(contained, id), ~f=cid =>
              !Id.Map.mem(remaining, cid) || Id.equal(cid, id)
            )
          );
        /* Containment is acyclic, so some projector is always ready; this
         * only makes sure the loop ends. */
        let (ready, blocked) =
          Id.Map.is_empty(ready)
            ? (blocked, Id.Map.empty) : (ready, blocked);
        process(
          blocked,
          Id.Map.fold(ready, ~init=acc, ~f=(~key, ~data, acc) =>
            process_one(key, data, acc)
          ),
        );
      };
    process(proj_map, (Id.Map.empty, Id.Map.empty, Id.Map.empty));
  };
};
