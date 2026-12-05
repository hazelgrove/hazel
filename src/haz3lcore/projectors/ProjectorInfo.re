open Language;

/* Projector data which is dependent on semantics,
 * separated out for dependency reasons */

/* The settings every projector converts with, so two segments cannot end up
   with ids that came from different configurations. */
let seg_settings = (~inline: bool): ExpToSegment.Settings.t => {
  ...ExpToSegment.Settings.of_core(~inline, CoreSettings.off),
  show_unknown_as_hole: false,
  use_literal_lexemes: false,
  hole_tiles: false,
  fold_fn_bodies: `NoFold,
  project_tables: false,
};

/* Gather utility functions/values to be passed to the projector.
 * See ProjectorBase.utility definition for more information */
let utility: ProjectorBase.utility = {
  let seg_to_term = MakeTerm.for_projection;
  let term_to_seg = (inline, any) =>
    ExpToSegment.any_to_segment(~settings=seg_settings(~inline), any);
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
      let result = s |> fn |> term_to_seg(inline);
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
  /* NOTE: Setting indent to anything other than "" has serious
   * perf implications when there are lots of probes on the screen */
  let seg_to_string = Printer.of_segment(~holes="?", ~indent="");
  {
    term_to_seg: (~inline, any) => term_to_seg(inline, any),
    typ_to_seg_with_diff_ids: (~inline, ~ctx, ~against, typ) =>
      typ_to_seg_with_diff_ids(inline, ctx, against, typ),
    seg_to_term,
    lift_syntax: (~inline) => lift_syntax(inline),
    seg_to_string,
  };
};

let mk_info =
    (
      p: Piece.projector,
      ~sample_focus: Sample.Focus.t,
      ~statics: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      ~elaborated: option(Exp.t),
    )
    : ProjectorBase.info => {
  id: p.id,
  syntax: Piece.unparenthesize(p.syntax),
  statics: Statics.Map.lookup(p.id, statics),
  inference: {
    let rec provenance = (ty: Typ.t) =>
      switch (ty.term) {
      | Parens(inner)
      | Projector(_, inner) => provenance(inner)
      | Unknown(p) => Some(p)
      | _ => None
      };
    let solution =
      switch (Statics.Map.lookup(p.id, statics)) {
      | Some(InfoTyp({user_term, _})) =>
        Option.bind(provenance(user_term), ~f=prov =>
          Inference.SolutionMap.lookup_prov(
            prov,
            Inference.of_info_map(statics),
          )
        )
      | _ => None
      };
    Option.bind(
      solution,
      ~f=s => {
        let choices = lazy(Inference.Solution.all_types_from_solution(s));
        if (Inference.Solution.has_multiple_types(s)) {
          Some(ProjectorBase.Many(choices));
        } else {
          Option.map(
            ~f=ty => ProjectorBase.Single(ty),
            List.nth(Lazy.force(choices), 0),
          );
        };
      },
    );
  },
  dynamics:
    switch (Dynamics.Map.lookup(p.id, dynamics)) {
    | Some(samples) =>
      let pinned_interval =
        switch (sample_focus.pinned_span) {
        | None => None
        | Some(r) =>
          Dynamics.Map.lookup(r.probe_id, dynamics)
          |> Option.value(~default=[])
          |> List.find(~f=s => Sample.ref_matches(r, s))
          |> Option.map(~f=(s: Sample.t) => (s.step_start, s.step_end))
        };
      Some({
        samples,
        sample_focus,
        pinned_interval,
      });
    | None => None
    },
  elaborated: {
    let (module P) = ProjectorInit.to_module(p.kind);
    if (P.elaborate_syntax) {
      let seg = Piece.unparenthesize(p.syntax);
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
  utility,
};

module ShapeMapSemantics = {
  let from_semantics =
      (
        sample_focus: Language.Sample.Focus.t,
        statics: Statics.Map.t,
        dynamics: Dynamics.Map.t,
        ~elaborated: option(Exp.t),
        p: Base.projector,
      )
      : (ProjectorCore.Shape.t, option(ProjectorBase.error)) => {
    let (module P) = ProjectorInit.to_module(p.kind);
    let info = mk_info(p, ~sample_focus, ~statics, ~dynamics, ~elaborated);
    (P.placeholder(p.model, info), P.error(p.model, info));
  };

  let mk =
      (
        proj_map: Id.Map.t(Base.projector),
        refractors: ZipperBase.Refractor.t,
        statics: Statics.Map.t,
        dynamics: Dynamics.Map.t,
        ~elaborated: option(Exp.t),
      )
      : (Id.Map.t(ProjectorCore.Shape.t), Id.Map.t(ProjectorBase.error)) => {
    let both =
      Id.Map.map(
        from_semantics(
          refractors.sample_focus,
          statics,
          dynamics,
          ~elaborated,
        ),
        proj_map,
      );
    let shapes = Id.Map.map(((shape, _)) => shape, both);
    let errors = Id.Map.filter_map((_, (_, err)) => err, both);
    (shapes, errors);
  };
};
