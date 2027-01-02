let selected_cursor:
  Page.Model.t => (string, Cursor.cursor(Editors.Update.t));

/* One tracker per page. Record each edit and observe the active cursor
   after the DOM patch, including the display that ends a statics delay. */
let track_cursor:
  unit =>
  (
    Page.Model.t => unit,
    (Page.Model.t, ~editor_key: string, Cursor.cursor(Editors.Update.t)) =>
    unit,
  );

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
