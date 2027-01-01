open Util;
open Language;

/* The stepper a probe drawer shows for one sample: the probed expression,
   closed over the sample's values, stepped from there. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  span: Sample.span_ref,
  /* None until the sample is there with its function values, which a
     sample keeps only while its probe steps */
  exp: option(Exp.t),
  /* Inputs to substitution for this span. Avoid walking the captured
     values again on a selection, a step or a caret move. */
  source: option((Language.Exp.t, Language.Sample.Env.t)),
  stepper: StepperView.Model.t,
  /* the stepper took an action since it was last calculated */
  dirty: bool,
};

let init = (span: Sample.span_ref): t => {
  span,
  exp: None,
  source: None,
  stepper: StepperView.Model.init,
  dirty: false,
};

/* a selection or a panel toggle is not a step */
let rec steps = (a: StepperView.Update.t): bool =>
  switch (a) {
  | NextStep(a) => steps(a)
  | Resize(_)
  | EditorAction(_)
  | StepKindAction(_) => false
  | RemoveStep
  | StepForward(_)
  | AddInduction(_)
  | AddForall
  | AddAxiomStep(_)
  | AddAlgebriteStep(_) => true
  };

let targets = (stepping: option(Sample.span_ref), targets: Sample.targets) =>
  switch (stepping) {
  | None => targets
  | Some(s) =>
    Id.Map.change(
      targets,
      s.probe_id,
      ~f=
        Option.map(~f=(spec: Sample.capture_spec) =>
          {
            ...spec,
            full: true,
          }
        ),
    )
  };

let source =
    (
      ~info_map: Statics.Map.t,
      ~samples: Id.t => option(list(Sample.t)),
      span: Sample.span_ref,
    )
    : option((Exp.t, Sample.Env.t)) => {
  open OptUtil.Syntax;
  let* info = Statics.Map.lookup_exp(span.probe_id, info_map);
  let* samples = samples(span.probe_id);
  let+ sample = List.find(samples, ~f=Sample.ref_matches(span));
  (info.elab_term, sample.env);
};
let close = ((e, env)) => {
  open OptUtil.Syntax;
  let+ bindings =
    env
    |> List.map(~f=(en: Sample.Env.entry) =>
         switch (en.value) {
         | Val(d) => Some((en.binding.name, d))
         | Opaque => None
         }
       )
    |> Option.all;
  e |> Substitution.in_exp(Environment.of_list(bindings));
};
let closed_exp = (~info_map, ~samples, span) =>
  Option.bind(source(~info_map, ~samples, span), ~f=close);

let ctx =
  SemanticCtx.of_ctx_and_env(Builtins.ctx_init(None), Builtins.env_init);

/* the drawer's stepper, recalculated only when its sample, its settings
   or its own state changed; a new one redraws the probe views */
let calculate =
    (
      ~settings: Calc.t(CoreSettings.t),
      ~info_map: Statics.Map.t,
      ~samples: Id.t => option(list(Sample.t)),
      ~pending: bool,
      ~stepping: option(Sample.span_ref),
      prev: option(t),
    )
    : option(t) =>
  switch (stepping) {
  | None => None
  | Some(span) =>
    let ps =
      switch (prev) {
      | Some(ps)
          when
            phys_equal(ps.span, span) || Sample.equal_span_ref(ps.span, span) => ps
      | _ => init(span)
      };
    let source = source(~info_map, ~samples, span);
    let same_source =
      Option.equal(
        ((e, env), (old, values)) =>
          phys_equal(e, old) && phys_equal(env, values),
        source,
        ps.source,
      );
    let exp =
      switch (source) {
      | Some(_) when same_source => ps.exp
      | _ =>
        switch (Option.bind(source, ~f=close)) {
        | Some(_) as exp => exp
        /* A run under way may not have come to the sample yet. Once it is
           over without one, there is nothing to step. */
        | None => pending ? ps.exp : None
        }
      };
    let same_exp =
      switch (exp, ps.exp) {
      | (Some(a), Some(b)) => phys_equal(a, b) || Exp.fast_equal(a, b)
      | (None, None) => true
      | _ => false
      };
    let fresh =
      switch (prev) {
      | Some(p) => !phys_equal(p, ps)
      | None => true
      };
    if (!fresh && same_exp && !ps.dirty && !Calc.is_new(settings)) {
      same_source
        ? prev
        : Some({
            ...ps,
            source,
          });
    } else {
      switch (exp, ps.exp) {
      | (None, _) =>
        Some({
          ...ps,
          exp: None,
          source,
          dirty: false,
        })
      | (Some(e), old) =>
        let e =
          switch (old) {
          | Some(o) when same_exp => o
          | _ => e
          };
        Some({
          span,
          source,
          exp: Some(e),
          stepper:
            StepperView.Update.calculate(
              ~settings,
              ~ctx=OldValue(ctx),
              same_exp && !fresh ? OldValue(e) : NewValue(e),
              ps.stepper,
            ),
          dirty: false,
        });
      };
    };
  };

/* view state: not an edit to the program, not an undo step */
let update = (~settings, a: StepperView.Update.t, ps: t): Updated.t(t) => {
  open Updated;
  /* dirty: calculate redraws the drawer */
  let updated = {
    let* stepper = StepperView.Update.update(~settings, a, ps.stepper);
    {
      ...ps,
      stepper,
      dirty: true,
    };
  };
  {
    ...updated,
    is_edit: false,
    historic: false,
    recalculate: true,
    scroll: Never,
  };
};

/* the title bar's row, then the steps */
let rows = (~settings: CoreSettings.t, ps: t): int =>
  switch (ps.exp) {
  | None => 1
  | Some(_) => 1 + StepperView.rows(~settings, ps.stepper)
  };

/* The printer visits each segment, including the insides of projectors.
   Compact only the gaps between tokens. A string, quoted label or comment
   already carries its own text, including spaces and line breaks. */
let title = (seg: Haz3lcore.Segment.t): string => {
  open Haz3lcore;
  let gaps = (rs, pieces) => {
    let add = (piece: Piece.t, rest) =>
      switch (piece) {
      | Secondary({ id, content: Whitespace(_) })
      | Grout({ id, shape: Concave, _ }) =>
        if (List.hd(rest) |> Option.exists(~f=Piece.is_space)) {
          rest;
        } else {
          [Piece.Secondary(Secondary.mk_space(id)), ...rest];
        }
      | Secondary({ content: Comment(_), _ })
      | Grout({ shape: Convex, _ })
      | Tile(_)
      | Projector(_) => [piece, ...rest]
      };
    (rs, List.fold_right(pieces, ~init=[], ~f=add));
  };
  let s =
    Printer.of_segment(~holes="?", ~refractor_seg_to_seg=gaps, seg)
    |> String.strip;
  let cap = 240;
  if (String.length(s) <= cap) {
    s;
  } else {
    /* back off to a UTF-8 character boundary */
    let rec cut = i =>
      i > 0 && Char.to_int(s.[i]) land 0xC0 == 0x80 ? cut(i - 1) : i;
    String.sub(s, ~pos=0, ~len=cut(cap)) ++ {js|…|js};
  };
};

/* a title bar (what's stepped; undo, settings, history, close) over the
   stepper's trace */
let view =
    (
      ~globals: Globals.t,
      ~inject: StepperView.Update.t => Ui_effect.t(unit),
      ~selected: option(StepperView.Focus.t),
      ~take_focus: StepperView.Focus.t => Ui_effect.t(unit),
      ~close: Ui_effect.t(unit),
      ~stepped: string,
      ps: t,
    )
    : Virtual_dom.Vdom.Node.t => {
  open Virtual_dom.Vdom;
  open Node;
  let evaluation = globals.settings.core.evaluation;
  let set = s => globals.inject_global(Set(Evaluation(s)));
  let title_bar =
    Drawer.bar(
      ~label="Stepper",
      /* Literal line breaks still belong in the tooltip. Mark them on the
         single visible row just as the code can mark a line break. */
      ~name=StringUtil.replace(StringUtil.regexp("\r\n?|\n"), stepped, "⏎"),
      ~title=stepped,
      ~undo=Option.map(StepperView.Update.undo(ps.stepper), ~f=inject),
      [
        Widgets.button(~tooltip="Stepper settings", Icons.gear, _ =>
          set(ShowSettings)
        ),
        span(~attrs=[Attr.classes(["steps-bar-sep"])], []),
        div(
          ~attrs=[
            Attr.classes(["steps-bar-history"]),
            Attr.title("Keep every step (off: show only the current one)"),
            Attr.on_mousedown_js_of_ocaml(_ => set(ShowRecord)),
          ],
          [
            Widgets.toggle("", evaluation.stepper_history, _ =>
              Ui_effect.Ignore
            ),
            text("History"),
          ],
        ),
        span(~attrs=[Attr.classes(["steps-bar-sep"])], []),
        span(
          ~attrs=[
            Attr.classes(["steps-bar-close"]),
            Attr.title("Close the stepper"),
            Attr.on_click_js_of_ocaml(_ => close),
          ],
          [text("×")],
        ),
      ],
    );
  div(
    ~attrs=[Attr.classes(["probe-stepper-frame"])],
    [title_bar]
    @ (
      evaluation.show_settings
        ? SettingsModal.view(
            ~inject=u => globals.inject_global(Set(u)),
            evaluation,
          )
        : []
    )
    @ [
      WebUtil.div_c(
        "probe-stepper",
        StepperView.View.view(
          ~globals,
          ~signal=
            fun
            | HideStepper => close
            | MakeActive(f) => take_focus(f),
          ~inject,
          ~selected,
          ~is_toplevel=false,
          ps.stepper,
        ),
      ),
    ],
  );
};
