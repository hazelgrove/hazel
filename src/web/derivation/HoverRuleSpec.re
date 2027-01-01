open Virtual_dom.Vdom;
open Language;

/* While the palette is open, reuse the deduction across page redraws.
   Building it creates editors for the deduction and runs statics. */
let memo:
  ref(option((Rule.t, FontMetrics.t, Settings.Model.t, bool, Node.t))) =
  ref(None);

let preview = (~globals: Globals.t, rule) => {
  switch (memo^) {
  | Some((r, fm, st, meta_down, node))
      when
        phys_equal(r, rule)
        && phys_equal(fm, globals.live.font_metrics)
        && phys_equal(st, globals.settings)
        && Bool.equal(meta_down, globals.live.meta_down) => node
  | _ =>
    let node =
      Node.div(
        ~key=Rule.show(rule),
        ~attrs=[
          Attr.class_("hover-rule-spec"),
          /* The page selection guard suppresses clicks after a drag. */
          Attr.on_click_js_of_ocaml(_ => {
            DerivationExerciseMode.NinjaKeys.focus_search();
            Effect.Ignore;
          }),
        ],
        DrvExplainThis.deduction_view(
          ~spec=RuleSpec.of_spec(rule),
          ~rule=Some(RuleImage.to_image(rule)),
          ~color_map=ColorSteps.empty,
          ~globals,
        ),
      );
    memo :=
      Some((
        rule,
        globals.live.font_metrics,
        globals.settings,
        globals.live.meta_down,
        node,
      ));
    node;
  };
};

let view = (~globals: Globals.t) =>
  switch (DerivationExerciseMode.NinjaKeys.active_rule()) {
  | Some(rule) => preview(~globals, rule)
  | None => Node.none
  };
