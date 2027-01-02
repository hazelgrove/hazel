module SlideScroll: {
  type t;
  let create: unit => t;
  /* Returns true when scroll-to-caret should be suppressed in favor of the
     restored slide scroll offset. */
  let on_slide_change:
    (
      t,
      ~read_scroll: unit => float,
      ~navigate: bool,
      option(int),
      option(int)
    ) =>
    bool;
  let scroll_action:
    (
      t,
      ~editor_key: string,
      ~set_scroll: float => unit,
      ~reveal_caret: Util.JsUtil.reveal => unit,
      option(Util.JsUtil.reveal)
    ) =>
    option(unit => unit);
};

/* Called once after the display is patched. Position reads wait for
   AfterLayout, including on frames with no edit. */
let after_display:
  (
    ~font_metrics: FontMetrics.t,
    ~editor_key: string,
    ~cells: list(Haz3lcore.Id.Map.t(int)),
    ~editor: Haz3lcore.Editor.t,
    ~reveal: option(Util.JsUtil.reveal),
    ~restore: option(unit => unit),
    ~animate: bool,
    ~follow_rows: Util.AfterLayout.read
  ) =>
  unit;
