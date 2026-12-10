let prev: ref(option((string, Haz3lcore.Id.Map.t(int))));
let scroll_main_by: float => unit;
let above_locus_delta_rows:
  (
    ~prev: Haz3lcore.Id.Map.t(int),
    ~curr: Haz3lcore.Id.Map.t(int),
    ~measured: Haz3lcore.Measured.t,
    ~caret_row: int
  ) =>
  int;
let update:
  (
    ~editor_key: string,
    ~font_metrics: FontMetrics.t,
    ~refractor_rows: Haz3lcore.Id.Map.t(int),
    ~measured: Haz3lcore.Measured.t,
    Haz3lcore.Zipper.t
  ) =>
  unit;
