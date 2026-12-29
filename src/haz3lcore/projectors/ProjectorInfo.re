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
    printed_term:
      ExpToSegment.printed_term(~settings=seg_settings(~inline=true)),
    printed_to_seg: (~inline, e) =>
      ExpToSegment.printed_to_segment(
        ~settings=seg_settings(~inline),
        Exp(e),
      ),
    label_to_seg: (~inline, label) => term_to_seg(inline, Label(label)),
    seg_to_term,
    lift_syntax: (~inline) => lift_syntax(inline),
    seg_to_string,
  };
};

/* built once each: mk_info runs for every projector on every frame */
let utility_shown = mk_utility(~show_implicit_quantifiers=true);
let utility_hidden = mk_utility(~show_implicit_quantifiers=false);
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
  syntax: Piece.unparenthesize(p.syntax),
  statics: Statics.Map.lookup(p.id, statics),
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
