module F:
  (Stepper: StepInterface.STEPPER) =>
   {
    let target_box:
      (
        ~globals: Globals.t,
        ~inject: Stepper.action => Ui_effect.t(unit),
        ~take_focus: Stepper.focus => Ui_effect.t(unit),
        ~hide_stepper: Ui_effect.t(unit),
        ~focus: option(Stepper.focus),
        ~is_toplevel: bool,
        Stepper.model,
        Language.Exp.t,
        Language.Exp.t
      ) =>
      list(Util.WebUtil.Node.t);
  };
