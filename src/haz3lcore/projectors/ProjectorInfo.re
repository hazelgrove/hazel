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

/* Gather utility functions/values to be passed to the projector.
 * See ProjectorBase.utility definition for more information */
let utility_in =
    (~show_implicit_quantifiers: bool, ctx: Ctx.t): ProjectorBase.utility => {
  let inline_settings =
    seg_settings(~show_implicit_quantifiers, ~inline=true);
  let block_settings =
    seg_settings(~show_implicit_quantifiers, ~inline=false);
  let seg_settings = (~inline) => inline ? inline_settings : block_settings;
  let seg_to_term = MakeTerm.for_projection;
  let term_to_seg = (inline, any) =>
    ExpToSegment.any_to_segment(~settings=seg_settings(~inline), ~ctx, any);
  /* The same for syntax that goes into the program. */
  let term_to_syntax = (inline, any) =>
    ExpToSegment.any_to_segment(
      ~settings={
        ...seg_settings(~inline),
        cut_types: false,
      },
      ~ctx,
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
    type_scope: Ctx.type_scope(ctx),
    exp_to_seg: (~inline, exp) => term_to_seg(inline, Exp(exp)),
    printed_term:
      ExpToSegment.printed_term(~ctx, ~settings=seg_settings(~inline=true)),
    printed_to_seg: (~inline, exp) =>
      ExpToSegment.printed_to_segment(~settings=seg_settings(~inline), exp),
    label_to_seg: (~inline, label) => term_to_seg(inline, Label(label)),
    typ_to_seg: (~inline, ~ctx, typ) => typ_to_seg(inline, ctx, typ),
    typ_to_seg_with_diff_ids: (~inline, ~ctx, ~against, typ) =>
      typ_to_seg_with_diff_ids(inline, ctx, against, typ),
    seg_to_term,
    lift_syntax: (~inline) => lift_syntax(inline),
    seg_to_string,
  };
};

let utility_shown =
  utility_in(
    ~show_implicit_quantifiers=true,
    ExpToSegment.in_scope_everywhere,
  );
let utility_hidden =
  utility_in(
    ~show_implicit_quantifiers=false,
    ExpToSegment.in_scope_everywhere,
  );

/* the ⇓ toggle's probe: the probe on [tail] (Refractors.tail_target)
   while it keeps the bare model, as it does when a pin or step-into makes
   it manual. its drawer is drawn after the program's last line and
   reserves no rows */
let is_program_value =
    (
      ~tail: option(Id.t),
      id: Id.t,
      kind: ProjectorCore.Kind.t,
      model: string,
    )
    : bool =>
  Poly.equal(tail, Some(id))
  && Poly.equal(kind, Probe)
  && ProbeProj.is_bare(model);

let mk_info =
    (
      ~tail=None,
      ~show_implicit_quantifiers: bool,
      p: Piece.projector,
      ~sample_focus: Sample.Focus.t,
      ~statics: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      ~elaborated: option(Exp.t),
    )
    : ProjectorBase.info => {
  let info = Statics.Map.lookup(p.id, statics);
  {
    id: p.id,
    syntax: Piece.unparenthesize(p.syntax),
    statics: info,
    dynamics:
      Dynamics.Map.lookup(p.id, dynamics)
      |> Option.bind(~f=samples => {
           let shown = Shown.of_run(sample_focus, dynamics);
           Shown.line(p.id, shown)
           |> Option.map(~f=(line): Dynamics.Info.t =>
                {
                  samples,
                  line,
                  shown,
                }
              );
         }),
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
    program_value: is_program_value(~tail, p.id, p.kind, p.model),
    utility:
      switch (info) {
      | Some(info) =>
        utility_in(~show_implicit_quantifiers, Info.ctx_of(info))
      | None => show_implicit_quantifiers ? utility_shown : utility_hidden
      },
  };
};

module ShapeMapSemantics = {
  let from_semantics =
      (
        ~show_implicit_quantifiers: bool,
        sample_focus: Language.Sample.Focus.t,
        statics: Statics.Map.t,
        dynamics: Dynamics.Map.t,
        ~elaborated: option(Exp.t),
        p: Base.projector,
      )
      : (ProjectorCore.Shape.t, option(ProjectorBase.error)) => {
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
    (P.placeholder(p.model, info), P.error(p.model, info));
  };

  let mk =
      (
        ~show_implicit_quantifiers: bool,
        proj_map: Id.Map.t(Base.projector),
        refractors: ZipperBase.Refractor.t,
        statics: Statics.Map.t,
        dynamics: Dynamics.Map.t,
        ~elaborated: option(Exp.t),
      )
      : (Id.Map.t(ProjectorCore.Shape.t), Id.Map.t(ProjectorBase.error)) => {
    let both =
      Id.Map.map(
        proj_map,
        ~f=
          from_semantics(
            ~show_implicit_quantifiers,
            refractors.sample_focus,
            statics,
            dynamics,
            ~elaborated,
          ),
      );
    let shapes = Id.Map.map(both, ~f=((shape, _)) => shape);
    let errors = Id.Map.filter_map(both, ~f=((_, err)) => err);
    (shapes, errors);
  };
};
