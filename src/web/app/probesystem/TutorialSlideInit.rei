let maybe_apply_on_change:
  (
    ~autoprobe: Haz3lcore.AutoProbe.t,
    ~set_autoprobe: Haz3lcore.AutoProbe.t => unit,
    option(Tutorial.p('a))
  ) =>
  unit;
