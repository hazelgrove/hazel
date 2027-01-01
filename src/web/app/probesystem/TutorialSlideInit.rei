/* Apply the sample settings and return any automatic probe mode change
   for the page to include in the same navigation step. */
let maybe_apply_on_change:
  (~autoprobe: Haz3lcore.AutoProbe.t, option(Tutorial.p('a))) =>
  option(Haz3lcore.AutoProbe.t);
