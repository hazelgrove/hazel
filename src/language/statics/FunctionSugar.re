/* Function sugar, `let f(x) = e`, for statics: the terms are in SugaredLet, and
   the info map is here. */
include SugaredLet;

let sample_id = (id: Id.t, m: StaticsBase.Map.t): Id.t =>
  switch (StaticsBase.Map.lookup_pat(id, m)) {
  | Some({ user_term, _ }) =>
    switch (SugaredLet.detect(user_term)) {
    | Some((name, _, _)) => Pat.rep_id(name)
    | None => id
    }
  | None => id
  };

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
    (~probe_ids, ~user_pat: Pat.t, targets, m: StaticsBase.Map.t) => {
  switch (
    Option.bind(SugaredLet.detect(user_pat), ~f=((f_name, _, _)) =>
      StaticsBase.Map.lookup_pat(Pat.rep_id(f_name), m)
      |> Option.map(~f=f_info => (f_name, f_info))
    )
  ) {
  | None => (targets, m)
  | Some((f_name, f_info)) =>
    let f_id = Pat.rep_id(f_name);
    let binder_info: Info.pat = {
      ...f_info,
      /* The reserved spelling belongs to the name alone. */
      marks:
        List.filter(f_info.marks, ~f=m =>
          !Poly.equal(m, Mark.WildcardOutsidePattern)
        ),
      cls: Cls.Pat(ApFunc),
      ty: f_info.ana,
      syn_ty: f_info.ana,
    };
    /* A probe can be placed on a whole written header or any prefix.
       Record the function's name (which evaluation binds and samples) in
       probe_targets, in the same walk as the missing pattern info. */
    let add_for = (pat, (targets, m)) => {
      let id = Pat.rep_id(pat);
      let probe_targets =
        SubexpProbeTargets.add_self(
          ~is_probed=Id.Map.mem(probe_ids, id),
          ~captures=() => Pat.bindings(f_name),
          f_id,
          targets,
        );
      let m =
        StaticsBase.Map.add_info(
          IdTagged.ids(pat),
          Info.InfoPat({
            ...binder_info,
            user_term: pat,
            elab_term: pat,
            probe_targets,
          }),
          m,
        );
      (probe_targets, m);
    };
    let rec add_spine = (pat: Pat.t) =>
      switch (IdTagged.term_of(pat)) {
      | TypeParams(fn, _)
      | Ap(fn, _) => add_for(pat, add_spine(fn))
      | _ => (targets, m)
      };
    switch (IdTagged.term_of(user_pat)) {
    | Asc(inner, _) => add_for(user_pat, add_spine(inner))
    | _ => add_spine(user_pat)
    };
  };
};
