/* One tracker per page. Observe the active cursor after the DOM patch. */
let track_cursor:
  (
    unit,
    ~last_edit: option((string, option(Haz3lcore.Editor.t))),
    ~pending: bool,
    ~editor_key: string,
    Cursor.cursor('a)
  ) =>
  unit;

/* Called once after the display is patched. Position reads wait for
   AfterLayout, including on frames with no edit. */
let after_display:
  (
    ~font_metrics: FontMetrics.t,
    ~editor_key: string,
    ~cells: list(Haz3lcore.Id.Map.t(int)),
    ~editor: Haz3lcore.Editor.t,
    ~reveal: bool,
    ~restore: option(unit => unit),
    ~animate: bool,
    ~follow_rows: Util.AfterLayout.read
  ) =>
  unit;
