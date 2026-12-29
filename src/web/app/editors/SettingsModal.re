open Virtual_dom.Vdom;
open Node;

let view =
    (
      ~inject: Settings.Update.t => Ui_effect.t(unit),
      settings: Language.CoreSettings.Evaluation.t,
    ) => {
  let close = _ => {
    Haz3lcore.FocusEffect.schedule_editor();
    inject(Evaluation(ShowSettings));
  };
  /* The modal is inside the code editor. Keep keys here, including
     after clicking a toggle, until the user dismisses it. */
  let modal =
    div(
      ~attrs=[
        Attr.class_("settings-modal"),
        Attr.tabindex(0),
        Attr.Always_focus_hook.attr(
          `Read_the_docs__this_hook_is_unpredictable,
        ),
        Attr.on_mousedown(e => {
          e##preventDefault;
          Effect.Ignore;
        }),
        Attr.on_keydown_js_of_ocaml(e => {
          e##stopPropagation;
          switch (Util.Key.mk(KeyDown, e).key) {
          | D("Escape") => close(e)
          | _ => Effect.Ignore
          };
        }),
      ],
    );
  let setting = (icon, name, current, action: Settings.Update.t) =>
    div(
      ~attrs=[Attr.class_("settings-toggle")],
      [
        Widgets.toggle(~tooltip=name, icon, current, _ => inject(action)),
        text(name),
      ],
    );
  [
    modal([
      div(
        ~attrs=[Attr.class_("settings-modal-top")],
        [Widgets.button(Icons.thin_x, close)],
      ),
      setting(
        "h",
        "show full step trace",
        settings.stepper_history,
        Evaluation(ShowRecord),
      ),
      setting(
        "π",
        "proof steps (experimental)",
        settings.enable_proof,
        Evaluation(EnableProof),
      ),
      setting(
        "|",
        "show case clauses",
        settings.show_case_clauses,
        Evaluation(ShowCaseClauses),
      ),
      setting(
        "⇨",
        "show case steps",
        settings.show_case_steps,
        Evaluation(ShowCaseSteps),
      ),
      setting(
        "λ",
        "show function bodies",
        settings.show_fn_bodies,
        Evaluation(ShowFnBodies),
      ),
      setting(
        "x",
        "show fixpoints",
        settings.show_fixpoints,
        Evaluation(ShowFixpoints),
      ),
      setting(
        ":",
        "show ascriptions",
        settings.show_ascriptions,
        Evaluation(ShowAscriptions),
      ),
      setting(
        "⇨",
        "show ascription steps",
        settings.show_ascription_steps,
        Evaluation(ShowAscriptionSteps),
      ),
      // Disabled until we have a way to print closures
      // setting(
      //   "🔍",
      //   "show lookup steps",
      //   settings.show_lookup_steps,
      //   Evaluation(ShowLookups),
      // ),
      setting(
        "⏯️",
        "show stepper filters",
        settings.show_stepper_filters,
        Evaluation(ShowFilters),
      ),
      setting(
        "🤫",
        "show hidden steps",
        settings.show_hidden_steps,
        Evaluation(ShowHiddenSteps),
      ),
    ]),
    div(
      ~attrs=[
        Attr.class_("modal-back"),
        Attr.on_mousedown_js_of_ocaml(close),
      ],
      [],
    ),
  ];
};
