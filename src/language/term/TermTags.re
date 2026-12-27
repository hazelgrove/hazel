/* Like Grammar.map_any_annotation, but map_term also reaches the names in
   sums and lets us keep shared types shared. The caller chooses how long
   to remember a type. Apply [change] before descending, so builtins keep
   their numbering. */
module Exp = TermBase.Exp;
module Typ = TermBase.Typ;
module Pat = TermBase.Pat;

let map = (~types, change, map_term, root) => {
  let f = (continue, node) =>
    continue({
      ...node,
      Annotated.annotation: change(node.Annotated.annotation),
    });
  let f_typ = types(f);
  let drv = DrvGrammar.map_any_annotation(change);
  let f_any = (continue, any: TermBase.Any.t) =>
    switch (any) {
    | Drv(d) => Grammar.Drv(drv(d))
    /* The core sorts have their own callbacks. */
    | _ => continue(any)
    };
  let apply = (map_term, f_exp, f_pat, node) =>
    map_term(
      ~f_exp=?Some(f_exp),
      ~f_pat=?Some(f_pat),
      ~f_typ=?Some(f_typ),
      ~f_tpat=?Some(f),
      ~f_rul=?Some(f),
      ~f_mod=?Some(f),
      ~f_sig=?Some(f),
      ~f_mpat=?Some(f),
      ~f_label=?Some(f),
      ~f_eq=?Some(change),
      ~f_any=?Some(f_any),
      node,
    );
  /* map_term leaves derivations, cached constructor types and captured
     environments to the caller. An environment is the end of those that
     extend it, so go through each part of one once. */
  let envs = ObjectTable.create();
  let rec exp = e => apply(Exp.map_term, f_exp, f_pat, e)
  and typ = t => apply(Typ.map_term, f_exp, f_pat, t)
  and environment = env =>
    switch (env) {
    | Environment.Empty => env
    | E({ id, binding: (x, e), prev_env, cached_search_tree: _ }) =>
      ObjectTable.find_or_add(envs, env, () =>
        Environment.extend(~id, environment(prev_env), (x, exp(e)))
      )
    }
  and f_exp = (continue, e: Exp.t): Exp.t => {
    let e = f(continue, e);
    switch (e.term) {
    | Constructor(c, Some(Some(t))) => {
        ...e,
        term: Constructor(c, Some(Some(typ(t)))),
      }
    | DrvQuote(d, sort) => {
        ...e,
        term: DrvQuote(drv(d), sort),
      }
    | Closure(env, body) => {
        ...e,
        term: Closure(environment(env), body),
      }
    | FixF(p, body, Some(env)) => {
        ...e,
        term: FixF(p, body, Some(environment(env))),
      }
    /* All other fields were handled by continue. */
    | _ => e
    };
  }
  and f_pat = (continue, p: Pat.t): Pat.t => {
    let p = f(continue, p);
    switch (p.term) {
    | Constructor(c, Some(Some(t))) => {
        ...p,
        term: Constructor(c, Some(Some(typ(t)))),
      }
    /* All other fields were handled by continue. */
    | _ => p
    };
  };
  apply(map_term, f_exp, f_pat, root);
};
