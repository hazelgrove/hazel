type key = (
  Haz3lcore.Measured.t,
  Haz3lcore.Id.Map.t(int),
  int,
  Language.Sample.Focus.t,
  FontMetrics.t,
  int,
  option(Globals.VisibleRows.t),
);
let last_key: ref(option(key));
let update:
  (
    ~measured: Haz3lcore.Measured.t,
    ~refractor_rows: Haz3lcore.Id.Map.t(int),
    ~sample_focus: Language.Sample.Focus.t,
    ~font_metrics: FontMetrics.t,
    ~visible_rows: option(Globals.VisibleRows.t)
  ) =>
  unit;
