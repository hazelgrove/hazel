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
let of_slide: string => t;
