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

/* Register once, then pass the row height and the displayed editor key after
   each render. */
let follow_caret_on_resize:
  (~restoring: unit => bool, ~row_height: float, string) => unit;
