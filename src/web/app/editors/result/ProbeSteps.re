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
  stepper: StepperView.Model.t,
  /* the stepper took an action since it was last calculated */
  dirty: bool,
  /* the step the pointer last went to: its editor draws its selection,
     so a redex's first click shows before the second steps */
  [@default None]
  focus: option(StepperView.Focus.t),
};

let init = (span: Sample.span_ref): t => {
  span,
  exp: None,
  stepper: StepperView.Model.init,
  dirty: false,
  focus: None,
};

/* a selection or a panel toggle is not a step */
let rec steps = (a: StepperView.Update.t): bool =>
  switch (a) {
  | NextStep(a) => steps(a)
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

let closed_exp =
    (
      ~info_map: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      span: Sample.span_ref,
    )
    : option(Exp.t) => {
  open OptUtil.Syntax;
  let* info = Statics.Map.lookup_exp(span.probe_id, info_map);
  let* samples = Dynamics.Map.lookup(span.probe_id, dynamics);
  let* sample = List.find(samples, ~f=Sample.ref_matches(span));
  let+ bindings =
    sample.env
    |> List.map(~f=(en: Sample.Env.entry) =>
         switch (en.value) {
         | Val(d) => Some((en.binding.name, d))
         | Opaque => None
         }
       )
    |> Option.all;
  info.elab_term |> Substitution.in_exp(Environment.of_list(bindings));
};

let ctx =
  SemanticCtx.of_ctx_and_env(Builtins.ctx_init(None), Builtins.env_init);

/* the drawer's stepper, recalculated only when its sample, its settings
   or its own state changed; a new one redraws the probe views */
let calculate =
    (
      ~settings: Calc.t(CoreSettings.t),
      ~info_map: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      ~stepping: option(Sample.span_ref),
      prev: option(t),
    )
    : option(t) =>
  switch (stepping) {
  | None => None
  | Some(span) =>
    let ps =
      switch (prev) {
      | Some(ps) when Sample.equal_span_ref(ps.span, span) => ps
      | _ => init(span)
      };
    /* a run in progress may lack the sample: keep the last one */
    let exp =
      switch (closed_exp(~info_map, ~dynamics, span)) {
      | Some(e) => Some(e)
      | None => ps.exp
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
      prev;
    } else {
      switch (exp, ps.exp) {
      | (None, _) =>
        Some({
          ...ps,
          dirty: false,
        })
      | (Some(e), old) =>
        let e =
          switch (old) {
          | Some(o) when same_exp => o
          | _ => e
          };
        Some({
          ...ps,
          span,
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
    /* the main editor's caret isn't what moved; a step taken or undone
       shows the newest step */
    scroll: steps(a) ? NewStep : Never,
  };
};

/* rows a stepper takes: one code block per step shown (just the current
   one unless history is on) */
let stepper_rows = (~settings: CoreSettings.t, s: StepperView.Model.t): int => {
  let rec go = (m: StepperBase.step_model) => {
    let here =
      switch (m.editor) {
      | _ when !StepperBase.Stepper.this_step_shown(~settings, m) => 0
      | Calc.Calculated(ed) =>
        Haz3lcore.Measured.total_rows(ed.editor.syntax.measured)
      | Calc.Pending => 1
      };
    here
    + (
      switch (m.next_step) {
      | Some(n) => go(n)
      | None => 0
      }
    );
  };
  max(1, go(s.root));
};

/* the title bar's row, then the steps */
let rows = (~settings: CoreSettings.t, ps: t): int =>
  switch (ps.exp) {
  | None => 1
  | Some(_) => 1 + stepper_rows(~settings, ps.stepper)
  };

/* what the title bar names: the stepped expression on one line, capped
   (the bar cuts it shorter with an ellipsis; the tooltip has this much) */
let one_line = (s: string): string => {
  let s =
    StringUtil.(
      replace(regexp("[ \n\t\r]+"), s, " ")
      |> replace(regexp("^ | $"), _, "")
    );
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

/* a stepping drawer's title bar: what it steps, then its controls, undo
   first (a proof drawer's too) */
let bar = (~classes=[], ~label, ~name, ~title=?, ~status=[], ~undo, controls) => {
  Virtual_dom.Vdom.(
    Node.div(
      ~attrs=[Attr.classes(classes @ ["steps-bar"])],
      [
        WebUtil.div_c(
          "steps-bar-name",
          [
            WebUtil.span_c("steps-bar-label", [Node.text(label)]),
            Node.span(
              ~attrs=[
                Attr.classes(["steps-bar-expr"]),
                ...Option.to_list(Option.map(title, ~f=Attr.title)),
              ],
              [Node.text(name)],
            ),
          ],
        ),
        ...status,
      ]
      @ [
        WebUtil.div_c(
          "steps-bar-controls",
          [
            Widgets.button_d(
              ~tooltip="Step back",
              Icons.undo,
              Option.value(undo, ~default=Ui_effect.Ignore),
              ~disabled=Option.is_none(undo),
            ),
            ...controls,
          ],
        ),
      ],
    )
  );
};

/* a title bar (what's stepped; undo, settings, history, close) over the
   stepper's trace */
let view =
    (
      ~globals: Globals.t,
      ~inject: StepperView.Update.t => Ui_effect.t(unit),
      ~focus: option(StepperView.Focus.t) => Ui_effect.t(unit),
      ~close: Ui_effect.t(unit),
      ~stepped: string,
      ps: t,
    )
    : option(Virtual_dom.Vdom.Node.t) =>
  switch (ps.exp) {
  | None => None
  | Some(_) =>
    open Virtual_dom.Vdom;
    open Node;
    let evaluation = globals.settings.core.evaluation;
    let set = s => globals.inject_global(Set(Evaluation(s)));
    let title_bar =
      bar(
        ~label="Stepper",
        ~name=stepped,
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
    Some(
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
                | MakeActive(f) => focus(Some(f)),
              ~inject,
              ~selected=ps.focus,
              ~is_toplevel=false,
              ps.stepper,
            ),
          ),
        ],
      ),
    );
  };
