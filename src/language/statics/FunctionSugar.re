/* Function sugar, `let f(x) = e`, for statics: the terms are in SugaredLet, and
   the info map is here. */
include SugaredLet;

/* After statics has processed the binding, the info map is missing
   entries for ids that only exist in the shorthand's binder pattern --
   each `Ap` or `TypeParams` on the spine (`f(x)(y)` has an inner `f(x)` node the caret
   can rest on) and the optional outer `Asc(..., ret_ty)`. Populate those
   entries using the info already computed for the function name, since
   both sub-trees denote the same binder and share type and context with
   it. A binding written plainly needs nothing.

   We also copy the ana type into `ty` so that the cursor inspector
   shows the binder's type directly (e.g. `: Int -> Int`) rather than
   the unknown synthesized type of the uncharted Ap/Asc wrapper. Both
   wrappers are tagged `Pat(ApFunc)` ("Function definition") so the
   inspector renders them with the same clean "var-like" shape
   regardless of whether the user wrote a return-type annotation. */
let add_binder_infos =
    (m: StaticsBase.Map.t, ~user_pat: Pat.t, ~binder: Pat.t)
    : StaticsBase.Map.t => {
  /* desugar returns the original pattern when there was no header. */
  let info =
    phys_equal(user_pat, binder)
      ? None : StaticsBase.Map.lookup_pat(Pat.rep_id(binder), m);
  switch (info) {
  | None => m
  | Some(f_info) =>
    let binder_info: Info.pat = {
      ...f_info,
      cls: Cls.Pat(ApFunc),
      ty: f_info.ana,
      syn_ty: f_info.ana,
    };
    let add_for = (pat, m) =>
      StaticsBase.Map.add_info(
        IdTagged.ids(pat),
        Info.InfoPat({
          ...binder_info,
          user_term: pat,
          elab_term: pat,
        }),
        m,
      );
    let rec add_spine = (pat: Pat.t, m) =>
      switch (IdTagged.term_of(pat)) {
      | TypeParams(fn, _)
      | Ap(fn, _) => add_spine(fn, add_for(pat, m))
      | _ => m
      };
    switch (IdTagged.term_of(user_pat)) {
    | Asc(inner, _) =>
      let m = add_for(user_pat, m);
      add_spine(inner, m);
    | _ => add_spine(user_pat, m)
    };
  };
};
