open Util;
open Language;

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    cached_elab_subst: Calc.saved(Exp.t),
    root: StepperBase.step_model,
  };

  let init = {
    cached_elab_subst: Calc.Pending,
    root: StepperBase.init_step,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {root: StepperBase.persistent_step};

  let persist = (model: t): persistent => {
    root: StepperBase.Stepper.persist(model.root),
  };

  let unpersist = (p: persistent): t => {
    {
      cached_elab_subst: Calc.Pending,
      root: StepperBase.Stepper.unpersist(p.root),
    };
  };

  let drop_caches = (model: t): t => {
    cached_elab_subst: Calc.Pending,
    root: StepperBase.Stepper.drop_caches(model.root),
  };

  let get_validity = (m: t) => StepperBase.Stepper.get_validity(m.root);
};

module Update = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = StepperBase.step_action;

  let update = (~settings, action, model: Model.t) => {
    open Updated;
    let* root = StepperBase.Stepper.update(~settings, action, model.root);
    {
      ...model,
      root,
    };
  };

  /* take back the last step shown, skipping hidden steps to the one before
     (what the panel's undo does for the current step) */
  let undo = (model: Model.t): option(t) => {
    let rec last_shown = (depth, m: StepperBase.step_model, found) =>
      switch (m.next_step) {
      | None => found
      | Some(n) =>
        last_shown(
          depth + 1,
          n,
          Poly.equal(m.hidden, Calc.Calculated(true)) ? found : Some(depth),
        )
      };
    let rec at = (depth, a: t) =>
      depth == 0 ? a : at(depth - 1, StepperBase.NextStep(a));
    last_shown(0, model.root, None)
    |> Option.map(~f=depth => at(depth, StepperBase.RemoveStep));
  };

  let calculate =
      (
        ~settings: Calc.t(CoreSettings.t),
        ~ctx: Calc.t(SemanticCtx.t),
        elab: Calc.t(Exp.t),
        ~ana=Calc.OldValue(Typ.fresh(Unknown(SynSwitch))),
        { cached_elab_subst, root }: Model.t,
      )
      : Model.t => {
    let elab_subst =
      cached_elab_subst
      |> {
        open Calc.Syntax;
        let.calc elab = elab;
        elab |> Substitution.in_exp(Builtins.env_init) |> Exp.replace_all_ids;
      };
    let (root, _, _) =
      StepperBase.Stepper.calculate(
        ~settings,
        ~ctx,
        ~exp=elab_subst,
        ~ana,
        root,
      );
    {
      cached_elab_subst: elab_subst |> Calc.save,
      root,
    };
  };
};

module Focus = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = StepperBase.step_focus;

  open Cursor;

  let get_cursor_info =
      (~inject, ~focus: t, model: Model.t): cursor(Update.t) => {
    let+ ci =
      StepperBase.Stepper.get_cursor_info(~inject, ~focus, model.root);
    ci;
  };
};

module View = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type event =
    | MakeActive(Focus.t)
    | HideStepper;

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Focus.t),
        ~is_toplevel=true,
        model: Model.t,
      ) => {
    let settings_modal =
      is_toplevel && globals.settings.core.evaluation.show_settings
        ? SettingsModal.view(
            ~inject=u => globals.inject_global(Set(u)),
            globals.settings.core.evaluation,
          )
        : [];
    settings_modal
    @ StepperBase.Stepper.view(
        ~globals,
        ~take_focus=f => signal(MakeActive(f)),
        ~hide_stepper=signal(HideStepper),
        ~inject=u => inject(u),
        ~is_toplevel,
        ~focus=selected,
        model.root,
      );
  };
};

/* rows a stepper takes: one code block per step shown (just the current
   one unless history is on) */
let rows = (~settings: CoreSettings.t, s: Model.t): int => {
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
