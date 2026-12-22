/* The rows of drawers whose content the web layer renders (a probe's stepper,
   a theorem's proof), by drawer id. They live in Refractors.drawer_rows. */

let shape: (Language.Id.Map.t(int), Language.Id.t) => Util.ProjectorShape.t;
/* Each counted drawer reserves the larger of the rows counted from its model
   and the rows it measured once rendered. */
let fit:
  (~counted: Language.Id.Map.t(int), ~measured: Language.Id.Map.t(int)) =>
  Language.Id.Map.t(int);
