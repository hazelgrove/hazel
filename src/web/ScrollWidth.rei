type key = (
  Haz3lcore.Measured.t,
  Haz3lcore.Id.Map.t(int),
  int,
  Language.Sample.Focus.t,
  FontMetrics.t,
  option(Globals.VisibleRows.t),
);
let update:
  (
    ~measured: Haz3lcore.Measured.t,
    ~refractor_rows: Haz3lcore.Id.Map.t(int),
    ~sample_focus: Language.Sample.Focus.t,
    ~font_metrics: FontMetrics.t,
    ~visible_rows: option(Globals.VisibleRows.t)
  ) =>
  unit;

/* Fit every cell's code box to the probes drawn in it. Call after each
   render, once the probe displays are in place (ProbeStagger). */
let fit_code_boxes: unit => unit;
