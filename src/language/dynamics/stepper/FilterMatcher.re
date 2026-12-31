/* A type application still has a step, even if it will produce a
   constructor. Only the usual value wrappers are transparent here. */
let is_constructor_head = exp =>
  switch (Exp.strip_value_wrappers(exp).term) {
  | Constructor(_) => true
  | _ => false
  };

/* Variables remain non-values even when an environment binds them.
   Check compound values structurally, without evaluating their components. */
let rec is_filter_value = (env: Environment.t(Exp.t), exp: Exp.t): bool =>
  switch (exp.term) {
  | Filter(_, body)
  | Parens(body)
  | Projector(_, body)
  | Asc(body, _) => is_filter_value(env, body)
  | Closure(closure_env, body) => is_filter_value(closure_env, body)
  | Atom(_)
  | Fun(_)
  | TypFun(_)
  | FilterAction(_)
  | Wildcard(_)
  | LivelitName(_)
  | LabelLit(_)
  | Constructor(_)
  | BuiltinFun(_) => true
  | Tuple(entries) =>
    List.for_all(
      ~f=entry => is_filter_value(env, TupleEntry.value(entry)),
      entries,
    )
  | ListLit((elements, _)) =>
    List.for_all(~f=is_filter_value(env), elements)
  | Ap(_, head, argument) =>
    is_constructor_head(head) && is_filter_value(env, argument)
  | DeferredAp(head, arguments) =>
    is_filter_value(env, head)
    && List.for_all(
         ~f=
           entry =>
             switch (TupleEntry.value(entry).term) {
             | Deferral(_) => true
             /* Only a deferral denotes a slot. Every supplied argument must
                pass the recursive value check. */
             | _ => is_filter_value(env, TupleEntry.value(entry))
             },
         arguments,
       )
  | DrvQuote(_) =>
    /* Quoted derivations retain Hazel's administrative normalization check. */
    switch (ValueChecker.check_value(env, exp)) {
    | Value => true
    | Indet
    | Expr => false
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Dot(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | ModuleExp(_) => false
  | Module(items) =>
    /* An early binding can leave work inside an evaluated member. */
    Option.exists(Mod.value_bindings(items), ~f=bindings =>
      List.for_all(bindings, ~f=((_, def)) => is_filter_value(env, def))
    )
  };

let matches_exp = (~denv, d, ~fenv, f) => {
  Equality.(
    equality({
      ...semantic_settings,
      ignore_fixpoints: true,
      ignore_ascriptions: true,
      use_expr_wildcards: Some(is_filter_value),
      env1: Some(fenv),
      env2: Some(denv),
    })
  ).
    exp(
    f,
    d,
  );
};
