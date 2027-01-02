/* Replaces the choice that leaving the Probes lessons will restore; does
   nothing outside them. */
let set_user_autoprobe: Haz3lcore.AutoProbe.t => unit;
/* `autoprobe` is the user's own choice, saved when a Probes lesson replaces it. */
let maybe_apply_on_change:
  (
    ~autoprobe: Haz3lcore.AutoProbe.t,
    ~set_autoprobe: Haz3lcore.AutoProbe.t => unit,
    option(Tutorial.p('a))
  ) =>
  unit;
