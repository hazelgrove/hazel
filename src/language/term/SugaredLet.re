open Grammar;

/* Function-definition syntactic sugar for `let` and `module` bindings.

   Hazel supports a user-facing shorthand for defining functions:

       let f(x: Int, y) = x + y

   is sugar for the explicit `Fun` form:

       let f = fun (x: Int, y) -> x + y

   An optional return-type annotation on the binder

       let f(x: Int, y): Ret = x + y

   desugars to an ascription on the body:

       let f = fun (x: Int, y) -> (x + y : Ret)

   and a curried binder, `let f(x: Int)(y: Int) = x + y`, gives one function
   per argument pattern. Module names go through MPat.to_pat first.
   Both kinds of definition work the same way inside a module.

   Each `@<a, b>` on the same spine adds one `TypFun` with both binders,
   in the order written.

   The surface parser produces `Let(Ap(Var(f), args), def, body)` (optionally
   wrapped in `Asc(_, ret_ty)`). Statics checks the desugared binding.
   Before elaboration, traversals that follow the
   binding structure of a `let` go through `desugar` (or `binder`) too:
   `f` is bound in the body, and the parameters in the definition. This file
   is below Pat and Exp so that all of them can; FunctionSugar has what statics
   adds. */

type value_parameter = {
  pattern: TermBase.Pat.t,
  site: Util.Id.t,
};

type parameter =
  | Values(value_parameter)
  | Types(TermBase.TPat.t);

let value_params_with_sites =
  List.filter_map(
    ~f=
      fun
      | Values(p) => Some(p)
      | Types(_) => None,
  );

let value_params = args =>
  List.map(value_params_with_sites(args), ~f=param => param.pattern);

/* Match a parameter spine headed by `Var(f)`.

   For the nullary form `f()`, the parser tags the empty tuple with
   `Id.nullary_ap_flag` so it can be distinguished from a 0-tuple
   literal. We replace that placeholder with a real deterministic id
   so each argument pattern is well-formed once it becomes a `Fun`
   parameter. */
let match_inner_binder =
    (pat: TermBase.Pat.t): option((TermBase.Pat.t, list(parameter))) => {
  let rec go = (pat, args) =>
    switch (IdTagged.term_of(pat)) {
    | Ap(fn, arg) =>
      /* The empty argument has no tile of its own. Its parentheses
         belong to the application on the binder. */
      let param =
        Id.is_nullary_ap_flag(IdTagged.ids(arg))
          ? {
            pattern:
              (Tuple([]): TermBase.Pat.term)
              |> IdTagged.fresh_deterministic(IdTagged.rep_id(fn)),
            site: IdTagged.rep_id(pat),
          }
          : {
            pattern: arg,
            site: IdTagged.rep_id(arg),
          };
      go(fn, [Values(param), ...args]);
    | TypeParams(fn, tp) => go(fn, [Types(tp), ...args])
    /* The name may carry an ascription. */
    | Var(_)
    | Asc({ term: Var(_), _ }, _) =>
      switch (args) {
      | [] => None
      | [_, ..._] => Some((pat, args))
      }
    | Asc(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Qualified(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | LabelLit(_)
    | Parens(_)
    | Projector(_) => None
    };
  go(pat, []);
};

/* Detect whether a let-binder has the form `f(args)…` or
   `f(args): Ret`, returning the function name pattern, argument
   pattern, and optional return-type annotation. */
let detect =
    (pat: TermBase.Pat.t)
    : option((TermBase.Pat.t, list(parameter), option(TermBase.Typ.t))) => {
  let (inner_pat, ret_ty) =
    switch (IdTagged.term_of(pat)) {
    | Asc(inner, ret_ty) => (inner, Some(ret_ty))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Qualified(_)
    | Constructor(_)
    | Cons(_)
    | Var(_)
    | Tuple(_)
    | LabelLit(_)
    | Parens(_)
    | Projector(_)
    | TypeParams(_)
    | Ap(_) => (pat, None)
    };
  match_inner_binder(inner_pat)
  |> Option.map(~f=((fn, args)) => (fn, args, ret_ty));
};

/* The name pattern of a let-binder: `f` for `f(args)...`, and otherwise the
   whole pattern. These are the names a `let` binds in its body; the
   parameters are bound in the definition only. */
let binder = (pat: TermBase.Pat.t): TermBase.Pat.t =>
  switch (detect(pat)) {
  | Some((f_name, _, _)) => f_name
  | None => pat
  };

/* The binder and definition of `let pat = def in ...` as written without the
   sugar. The `Fun` and (optional) `Asc` get fresh deterministic ids derived
   from adjacent surface ids, keeping the result stable across runs. */
let desugar =
    (pat: TermBase.Pat.t, def: TermBase.Exp.t)
    : (TermBase.Pat.t, TermBase.Exp.t) =>
  switch (detect(pat)) {
  | None => (pat, def)
  | Some((f_name, args, ret_ty)) =>
    let def_in_fun =
      switch (ret_ty) {
      | Some(ty) =>
        (Asc(def, ty): TermBase.Exp.term)
        |> IdTagged.fresh_deterministic(IdTagged.rep_id(ty))
      | None => def
      };
    let fun_exp =
      List.fold_right(
        args,
        ~f=
          (param, body) =>
            switch (param) {
            | Values({ pattern: p, _ }) =>
              (Fun(p, body, None, None): TermBase.Exp.term)
              |> IdTagged.fresh_deterministic(IdTagged.rep_id(p))
            | Types(tp) =>
              (TypFun(tp, body, None): TermBase.Exp.term)
              |> IdTagged.fresh_deterministic(IdTagged.rep_id(tp))
            },
        ~init=def_in_fun,
      );
    (f_name, fun_exp);
  };

/* Keep a module binding on the surface when a walk also has to see
   the scopes of its parameters. */
let desugar_module = (mp, def) => {
  let (p, body) = desugar(MPat.to_pat(mp), def);
  phys_equal(body, def)
    ? (mp, def) : (Option.value_exn(MPat.of_pat(p)), body);
};

/* In a module only the function name binds in later items. Its parameters
   bind in the definition, including the return annotation. */
let desugar_item = (item: TermBase.Mod.t): TermBase.Mod.t =>
  switch (item.term) {
  | ModLet(p, e) =>
    let (binder, def) = desugar(p, e);
    phys_equal(binder, p)
      ? item
      : {
        ...item,
        term: ModLet(binder, def),
      };
  | ModuleMod(mp, e) =>
    let (binder, def) = desugar_module(mp, e);
    phys_equal(binder, mp)
      ? item
      : {
        ...item,
        term: ModuleMod(binder, def),
      };
  | _ => item
  };
