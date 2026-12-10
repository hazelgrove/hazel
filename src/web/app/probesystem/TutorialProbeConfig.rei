type initial = {
  autoprobe: option(Haz3lcore.AutoProbe.t),
  samples: Language.Sample.Window.mode,
  colors: Haz3lcore.ProbeProj.Settings.sample_base,
};
type t = {
  flags: list(ProbeControls.feature),
  new_flags: list(ProbeControls.feature),
  initial,
};
let lesson:
  (
    ~flags: list(ProbeControls.feature),
    ~new_flags: list(ProbeControls.feature)=?,
    ~autoprobe: option(Haz3lcore.AutoProbe.t)=?,
    ~samples: Language.Sample.Window.mode=?,
    ~colors: Haz3lcore.ProbeProj.Settings.sample_base=?,
    unit
  ) =>
  t;
let placement: list(ProbeControls.feature);
let environment: list(ProbeControls.feature);
let empty_samples: list(ProbeControls.feature);
let samples: list(ProbeControls.feature);
let focus: list(ProbeControls.feature);
let automatic: list(ProbeControls.feature);
let bigger_values: list(ProbeControls.feature);
let pinning: list(ProbeControls.feature);
let stepping: list(ProbeControls.feature);
let printing: list(ProbeControls.feature);
let of_slide: string => t;
