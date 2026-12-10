let apply:
  (
    ~set_autoprobe: Haz3lcore.AutoProbe.t => unit,
    TutorialProbeConfig.initial
  ) =>
  unit;
let last_applied: ref(option(string));
let previous: ref(option(TutorialProbeConfig.initial));
let maybe_apply_on_change:
  (
    ~autoprobe: Haz3lcore.AutoProbe.t,
    ~set_autoprobe: Haz3lcore.AutoProbe.t => unit,
    option(Tutorial.p('a))
  ) =>
  unit;
