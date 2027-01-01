open Grammar;

/* Function sugar, `let f(x) = e`, for statics: the terms are in SugaredLet, and
   the info map is here. */
include SugaredLet;

let enclosing = (pat: Pat.t): list((Id.t, list(Id.t))) => {
  let rec go = (outer, pat: Pat.t) => {
    let here = Pat.rep_id(pat);
    let within = [here, ...outer];
    [
      (here, outer),
      ...switch (IdTagged.term_of(pat)) {
         | Asc(inner, _) => go(within, inner)
         | Ap(fn, written) => [
             (Pat.rep_id(argument(fn, written)), within),
             ...go(within, fn),
           ]
         | _ => []
         },
    ];
  };
  go([], pat);
};

let enclose = (~user_pat: Pat.t, m: StaticsBase.Map.t): StaticsBase.Map.t =>
  List.fold(enclosing(user_pat), ~init=m, ~f=(m, (id, outer)) =>
    switch (StaticsBase.Map.lookup_pat(id, m)) {
    | Some({ ancestors: [first, ...rest], _ } as info) =>
      let missing =
        List.filter(outer, ~f=a =>
          !Id.equal(a, first) && !List.mem(rest, a, ~equal=Id.equal)
        );
      StaticsBase.Map.add_info(
        IdTagged.ids(info.user_term),
        Info.InfoPat({
          ...info,
          ancestors: [first, ...missing] @ rest,
        }),
        m,
      );
    | _ => m
    }
  );

/* After statics has processed the desugared `Let`, the info map is
   missing entries for ids that only exist in the original binder
   pattern -- the `Ap(f, args)` wrapper and the optional outer
   `Asc(..., ret_ty)`. Populate those entries using the info already
   computed for the function name, since both sub-trees denote the
   same binder and share type and context with `f_name`.

   We also copy the ana type into `ty` so that the cursor inspector
   shows the binder's type directly (e.g. `: Int -> Int`) rather than
   the unknown synthesized type of the uncharted Ap/Asc wrapper. Both
   wrappers are tagged `Pat(ApFunc)` ("Function definition") so the
   inspector renders them with the same clean "var-like" shape
   regardless of whether the user wrote a return-type annotation. */
let add_binder_infos =
    (m: StaticsBase.Map.t, ~user_pat: Pat.t, ~f_name: Pat.t)
    : StaticsBase.Map.t => {
  let f_id = Pat.rep_id(f_name);
  switch (StaticsBase.Map.lookup_pat(f_id, m)) {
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
    /* Every Ap on the spine is part of the binder: `f(x)(y)` has an
       inner `f(x)` node the caret can rest on. */
    let rec add_spine = (pat, m) =>
      switch (IdTagged.term_of(pat)) {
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
