/* Function shorthand shared by let expressions and module items. */

/* Desugar a function header into its binder and function expression.
   Other bindings are returned as written. */
let binding: (Pat.t, Exp.t) => (Pat.t, Exp.t);

/* The id of the `Fun` [binding] makes for an argument group. */
let fun_id: Pat.t => Id.t;

/* Give the written header's wrappers the analyzed binder's information. */
let add_binder_infos:
  (StaticsBase.Map.t, ~user_pat: Pat.t) => StaticsBase.Map.t;
