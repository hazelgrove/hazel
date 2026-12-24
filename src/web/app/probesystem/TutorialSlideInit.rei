/* The user's own auto-probe choice, given the current mode: a Probes lesson
   replaces the mode until the user leaves the folder. */
let user_autoprobe:
  (~autoprobe: Haz3lcore.AutoProbe.t) => Haz3lcore.AutoProbe.t;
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
