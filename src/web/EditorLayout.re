open Util;

/* All clients register for this paint together. AfterLayout puts the
   display in place before the sample follows, and follows before menus
   and the caret glide read their destinations. */
let after_display =
    (
      ~font_metrics,
      ~editor_key,
      ~cells,
      ~editor: Haz3lcore.Editor.t,
      ~reveal,
      ~restore,
      ~animate,
    ) => {
  ProbeStagger.update(~font_metrics);
  ScrollWidth.fit_code_boxes();
  RefractorShift.update(
    ~editor_key,
    ~font_metrics,
    ~syntax=editor.syntax,
    ~cells,
    editor.state.zipper,
  );
  if (reveal) {
    CaretReveal.reveal();
  };
  Option.iter(restore, ~f=top =>
    AfterLayout.scroll(() => JsUtil.set_main_scroll_top(top), ())
  );
  /* Step-into can request focus. Moving a focused node during a
     reorder can also drop focus, even when it is still selected. */
  ignore(Haz3lcore.FocusEffect.execute());
  Haz3lcore.FocusEffect.keep_focus();
  JsUtil.setup_focus_bar_scroll_compensation();
  SampleAnchor.consume();
  OpenMenu.close_undrawn();
  FloatingElement.setup_scroll_listener();
  FloatingElement.update_all();
  if (animate) {
    Animation.go();
  };
};
