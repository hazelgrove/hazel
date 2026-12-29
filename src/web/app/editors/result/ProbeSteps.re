open Util;
open Language;

/* The stepper a probe drawer shows for one sample. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  span: Sample.span_ref,
  /* None until the sample is there with its function values, which a
     sample keeps only while its probe steps */
  exp: option(Exp.t),
  [@default None]
  unavailable: option(string),
  /* Kept in the stepper's environment so a failed predicate starts with
     f(2), even when the editor folds the definition of f. */
  [@default []]
  functions: list((string, Exp.t)),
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
  unavailable: None,
  functions: [],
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
  | _ => true
  };

type start =
  | Ready(Exp.t, list((string, Exp.t)), bool)
  | Unavailable(string);

let step_start =
    (
      ~info_map: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      span: Sample.span_ref,
    )
    : option(start) => {
  open OptUtil.Syntax;
  let* info = Statics.Map.lookup_exp(span.probe_id, info_map);
  let* samples = Dynamics.Map.lookup(span.probe_id, dynamics);
  let* sample = List.find(samples, ~f=Sample.ref_matches(span));
  let failed_predicate =
    List.exists(samples, ~f=(s: Sample.t) =>
      Sample.equal_origin(s.origin, FailedTest)
    );
  let rec is_function = (exp: Exp.t) =>
    switch (exp.term) {
    | Fun(_)
    | TypFun(_)
    | FixF(_)
    | BuiltinFun(_) => true
    | Asc(inner, _)
    | Parens(inner)
    | Closure(_, inner) => is_function(inner)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => false
    };
  let missing =
    List.find_map(sample.env, ~f=(en: Sample.Env.entry) =>
      switch (en.value) {
      | Opaque => Some(en.binding.name)
      | Val(_) => None
      }
    );
  switch (missing) {
  | Some(name) when Sample.equal_origin(sample.origin, FailedTest) =>
    Some(Unavailable(name))
  /* An ordinary probe can still receive a full sample. */
  | Some(_) => None
  | None =>
    let bindings =
      List.filter_map(sample.env, ~f=(en: Sample.Env.entry) =>
        switch (en.value) {
        | Val(d) => Some((en.binding.name, d))
        | Opaque => None
        }
      );
    let (functions, values) =
      List.partition_tf(bindings, ~f=((_, d)) =>
        failed_predicate && is_function(d)
      );
    Some(
      Ready(
        Substitution.in_exp(Environment.of_list(values), info.elab_term),
        functions,
        Sample.equal_origin(sample.origin, FailedTest),
      ),
    );
  };
};

let ctx =
  SemanticCtx.of_ctx_and_env(Builtins.ctx_init(None), Builtins.env_init);

/* Seed the same history as taking the first offered step each time.
   Only accept a reconstruction that reaches the recorded false result.
   Keep manual stepping available if the budget runs out. */
let failure_history = (~settings, ctx, exp) => {
  let env = SemanticCtx.get_env(ctx);
  let rec build = (remaining, e: Exp.t): option(StepperBase.persistent_step) =>
    switch (e.term) {
    | Atom(Bool(false)) =>
      Some(StepperBase.Stepper.persist(StepperBase.init_step))
    | _ when remaining == 0 => None
    | _ =>
      switch (EvaluatorStep.get_status(~settings, e, env)) {
      | AvailableSteps([]) => None
      | AutoStep(step)
      | AvailableSteps([step, ..._]) =>
        open OptUtil.Syntax;
        let* next = EvaluatorStep.take_step(step);
        let* rest = build(remaining - 1, next);
        Some(
          StepperBase.{
            step_kind: SingleStep(EvaluatorStep.persist(step)),
            next_step: Some(rest),
          },
        );
      }
    };
  switch (build(100, exp)) {
  | Some(root) => StepperView.Model.unpersist({ root: root })
  | None => StepperView.Model.init
  };
};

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
    let (ps, exp, functions, failed) =
      switch (step_start(~info_map, ~dynamics, span)) {
      | Some(Ready(e, fs, failed)) => (
          Option.is_some(ps.unavailable) ? init(span) : ps,
          Some(e),
          fs,
          failed,
        )
      | Some(Unavailable(name)) =>
        let ps =
          Option.equal(String.equal, ps.unavailable, Some(name))
            ? ps
            : {
              ...init(span),
              unavailable: Some(name),
            };
        (ps, None, [], false);
      | None => (ps, ps.exp, ps.functions, false)
      };
    let same_functions =
      List.equal(
        ((a, x), (b, y)) => String.equal(a, b) && Exp.fast_equal(x, y),
        functions,
        ps.functions,
      );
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
    if (!fresh
        && same_exp
        && same_functions
        && !ps.dirty
        && !Calc.is_new(settings)) {
      prev;
    } else {
      Haz3lcore.ProbeProj.Settings.redraw();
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
        let ctx =
          switch (functions, Statics.Map.lookup_exp(span.probe_id, info_map)) {
          | ([_, ..._], Some(info)) =>
            SemanticCtx.of_ctx_and_env(
              info.ctx,
              Environment.add_bindings(Builtins.env_init, functions),
            )
          | ([], _)
          | (_, None) => ctx
          };
        Some({
          ...ps,
          span,
          exp: Some(e),
          functions,
          stepper:
            StepperView.Update.calculate(
              ~settings,
              ~ctx=same_functions ? OldValue(ctx) : NewValue(ctx),
              /* Preserve names resolved by the sample context, including
                 cases where a local function shadows a builtin. */
              ~substitutions=
                List.fold_left(
                  functions, ~init=Builtins.env_init, ~f=(env, (name, _)) =>
                  Environment.extend(env, (name, Exp.fresh(Var(name))))
                ),
              same_exp && same_functions && !fresh
                ? OldValue(e) : NewValue(e),
              failed && (fresh || !same_exp || !same_functions)
                ? failure_history(
                    ~settings=Calc.get_value(settings),
                    ctx,
                    e,
                  )
                : ps.stepper,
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
        Haz3lcore.Measured.num_rows(ed.editor.syntax.measured)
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
  | None => Option.is_some(ps.unavailable) ? 2 : 1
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

let failed_run_picker =
    (~pick, selected: Sample.span_ref, samples: list(Sample.t)) => {
  Virtual_dom.Vdom.(
    Node.(
      let count = List.length(samples);
      switch (
        List.findi(samples, ~f=(_, s) => Sample.ref_matches(selected, s))
      ) {
      | Some((index, _)) when count > 1 => [
          select(
            ~attrs=[
              Attr.classes(["failed-test-run-picker"]),
              Attr.create("aria-label", "Recorded failed run"),
              Attr.string_property("value", string_of_int(index)),
              Attr.on_keydown(_ => Effect.Stop_propagation),
              Attr.on_change((_, value) =>
                Option.bind(int_of_string_opt(value), ~f=List.nth(samples))
                |> Option.value_map(~default=Ui_effect.Ignore, ~f=pick)
              ),
            ],
            List.mapi(samples, ~f=(i, _) =>
              Node.option(
                ~attrs=[
                  Attr.value(string_of_int(i)),
                  ...i == index ? [Attr.selected] : [],
                ],
                [
                  text(
                    count >= Sample.Map.max_failed_runs && i == count - 1
                      ? "Latest failure" : "Failure " ++ string_of_int(i + 1),
                  ),
                ],
              )
            ),
          ),
        ]
      | Some(_)
      | None => []
      }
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
      ~run_picker: list(Virtual_dom.Vdom.Node.t)=[],
      ~stepped: string,
      ps: t,
    )
    : option(Virtual_dom.Vdom.Node.t) =>
  switch (ps.unavailable, ps.exp) {
  | (Some(name), _) =>
    Virtual_dom.Vdom.(
      Some(
        WebUtil.div_c(
          "probe-stepper-frame",
          [
            bar(
              ~label="Replay unavailable",
              ~name=stepped,
              ~undo=None,
              run_picker
              @ [
                Node.button(
                  ~attrs=[
                    Attr.classes(["steps-bar-close"]),
                    Attr.title("Close the stepper"),
                    Attr.on_click(_ => close),
                  ],
                  [Node.text("×")],
                ),
              ],
            ),
            Node.text("The value of " ++ name ++ " was too large to record."),
          ],
        ),
      )
    )
  | (None, None) => None
  | (None, Some(_)) =>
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
        run_picker
        @ [
          Widgets.button(~tooltip="Stepper settings", Icons.gear, _ =>
            set(ShowSettings)
          ),
          span(~attrs=[Attr.classes(["steps-bar-sep"])], []),
          div(
            ~attrs=[
              Attr.classes(["steps-bar-history"]),
              Attr.title("Keep every step (off: show only the current one)"),
              Attr.on_mousedown(_ => set(ShowRecord)),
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
              Attr.on_click(_ => close),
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
