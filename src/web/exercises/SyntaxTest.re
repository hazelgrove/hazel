open Language;
open Util;

/*
  These are the syntax test functions used for the syntax validation
  section of the exercises. The syntax tests are designed to
  ensure that the user implementation satisfies certain syntax properties
  e.g. tail recursive function or variable usage.
 */

[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_result = {
  results: list(bool),
  percentage: float,
};

/*
  The functions that a let gives to a name: those in the definition at the
  places of the name in the pattern. Example: for the expression
  "let (a,b) = (fun x -> x+1, 41) in" and name="a", [fun x -> x+1].
 */
let rec find_in_let = (name: string, upat: Pat.t, def: Exp.t): list(Exp.t) =>
  switch (upat.term, Exp.strip_value_wrappers(def).term) {
  | (Parens(up) | Projector(_, up) | Asc(up, _), _) =>
    find_in_let(name, up, def)
  | (_, Dot(tuple, label)) =>
    Option.value_map(
      Exp.dot_entry(tuple, label),
      ~default=[],
      ~f=find_in_let(name, upat),
    )
  | (Var(x), _) => String.equal(x, name) && Exp.is_fun(def) ? [def] : []
  | (
      Tuple([Labeled(_, { term: Label(lp), _ }, up)]),
      Tuple([Labeled(_, { term: Label(le), _ }, ue)]),
    )
      when String.equal(lp, le) =>
    find_in_let(name, up, ue)
  /* Statics lifts a definition without a one-entry tuple pattern's label into
     that tuple, so all of the definition goes to the entry. */
  | (Tuple([Labeled(_, { term: Label(_), _ }, up)]), _) =>
    find_in_let(name, up, def)
  | (Tuple(pl), Tuple(ul)) when List.length(pl) == List.length(ul) =>
    /* Pair the entries as statics does: by label, the rest in order. */
    TupleEntry.arrange(
      ~place=TupleEntry.term_claim,
      ~entry=TupleEntry.term_claim,
      pl,
      ul,
    )
    |> List.map2_exn(pl, ~f=(up, ue) =>
         find_in_let(name, TupleEntry.value(up), TupleEntry.value(ue))
       )
    |> List.concat
  | (
      Qualified(_) | TypeParams(_) | Tuple(_) | EmptyHole | Wild | Invalid(_) |
      MultiHole(_) |
      Atom(_) |
      LabelLit(_) |
      ListLit(_) |
      Constructor(_) |
      Cons(_) |
      Ap(_),
      _,
    ) =>
    []
  };

/*
 The patterns and definitions of the lets anywhere in uexp that bind the name
 and are function-shaped, written with `fun` where they use the sugar for
 functions. In any other let, the name in the definition is an outer one. (So
 it is for statics also where the let's type is not a function's, as in
 `let f : Int = fun x -> f(x)`, which counts as recursive here.)
 */
let find_lets = (name: string, uexp: Exp.t): list((Pat.t, Exp.t)) => {
  let found = ref([]);
  /* A capitalized module name parses as a constructor. Keep the distinction
     statics made in scope when we later examine the definition on its own. */
  let infos = lazy(fst(Statics.mk(CoreSettings.on, Ctx.empty, uexp)));
  let resolve = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Constructor(x, _) when String.equal(x, name) =>
      let info = Statics.Map.lookup_exp(Exp.rep_id(e), Lazy.force(infos));
      Option.exists(info, ~f=(i: Info.exp) => Cls.equal(i.cls, Exp(Var)))
        ? {
          ...e,
          term: Var(x),
        }
        : e;
    /* Only a constructor token can stand for a capitalized variable. */
    | _ => continue(e)
    };
  let add = (up, def) => {
    let (up, def) = SugaredLet.desugar(up, def);
    if (List.mem(Pat.bound_vars(up), name, ~equal=String.equal)
        && Option.is_some(Exp.get_num_of_defined_functions(up, def))) {
      let def = Token.is_ctr(name) ? Exp.map_term(~f_exp=resolve, def) : def;
      found := [(up, def), ...found^];
    };
  };
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Let(up, def, _) => add(up, def)
    | ModuleExp(mp, def, _) => add(MPat.to_pat(mp), def)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Parens(_)
    | Projector(_)
    | Module(_) => ()
    };
    continue(e);
  };
  let f_mod = (continue, item: Mod.t) => {
    switch (item.term) {
    | ModLet(up, def)
    | ModRenamed(_, up, def) => add(up, def)
    | ModuleMod(mp, def) => add(MPat.to_pat(mp), def)
    | ModVal(_)
    | ModExp(_)
    | ModType(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => ()
    };
    continue(item);
  };
  ignore(Exp.map_term(~f_exp, ~f_mod, uexp));
  found^;
};

/*
 Whether the name is free in uexp. Statics knows what each form binds. Its
 answers are kept for equal terms, so what is asked about here keeps its ids.
 */
let var_mention = (name: string, uexp: Exp.t): bool => {
  let (info_map, _) = Statics.mk(CoreSettings.on, Ctx.empty, uexp);
  Statics.Map.lookup_exp(Exp.rep_id(uexp), info_map)
  |> Option.bind(~f=(info: Info.exp) =>
       VarMap.lookup(info.co_ctx.uses, name)
     )
  |> Option.exists(~f=uses => {
       /* Statics checks a module call in a type path as an expression.
          The type ids distinguish those uses from ones in term syntax. */
       let type_ids = ref(Id.Set.empty);
       let f_typ = (continue, ty) => {
         type_ids := Id.Set.add(type_ids^, Typ.rep_id(ty));
         continue(ty);
       };
       ignore(Exp.map_term(~f_typ, uexp));
       List.exists(uses, ~f=(use: CoCtx.entry) =>
         !Id.Set.mem(type_ids^, use.id)
       );
     });
};

let is_var = (name: string, uexp: Exp.t): bool =>
  switch (Exp.strip_value_wrappers(uexp).term) {
  | Var(x) => String.equal(x, name)
  /* only the variable is asked for */
  | _ => false
  };

let hole = (uexp: Exp.t): Exp.t => {
  ...uexp,
  term: EmptyHole,
};

/*
 Finds whether variable name is applied on another expression, i.e.
 Ap(Var(name), u) occurs in uexp: where the name is free, or as a recursive
 call. It does if the name is still mentioned once its other uses are holes.
 */
let var_applied = (name: string, uexp: Exp.t): bool => {
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    /* The argument need not be searched: the name is free there only if it is
       free here. */
    | Ap(_, fn, _)
    | TypAp(fn, _)
    | DeferredAp(fn, _) when is_var(name, fn) => e
    /* A derivation uses its quoted names without calling them. */
    | DrvQuote(_) => hole(e)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Parens(_)
    | Projector(_)
    | Module(_)
    | ModuleExp(_) => is_var(name, e) ? hole(e) : continue(e)
    };
  let definitions = List.map(~f=snd, find_lets(name, uexp));
  List.exists([uexp, ...definitions], ~f=e =>
    var_mention(name, Exp.map_term(~f_exp, e))
  );
};

/*
 The recursive functions in uexp that are bound to the name
 */
let find_recursive = (name: string, uexp: Exp.t): list(Exp.t) =>
  find_lets(name, uexp)
  |> List.concat_map(~f=((up, def)) => find_in_let(name, up, def))
  |> List.filter(~f=var_mention(name));

/*
 Check whether some function bound to variable name is recursive. Others may
 not be: a helper can have the same name.
 */
let is_recursive = (name: string, uexp: Exp.t): bool =>
  !List.is_empty(find_recursive(name, uexp));

/*
 The expression with a hole for each use of the name in tail position
 */
let rec without_tail_uses = (name: string, uexp: Exp.t): Exp.t => {
  let go = without_tail_uses(name);
  let (term, rewrap) = Exp.unwrap(uexp);
  switch (term) {
  | Var(_) => is_var(name, uexp) ? hole(uexp) : uexp
  | Fun(p, body, t, n) => Fun(p, go(body), t, n) |> rewrap
  | TypFun(tp, body, n) => TypFun(tp, go(body), n) |> rewrap
  | FixF(p, body, env) => FixF(p, go(body), env) |> rewrap
  | Forall(p, body) => Forall(p, go(body)) |> rewrap
  | Let(p, def, body) => Let(p, def, go(body)) |> rewrap
  | Theorem(p, thm, body) => Theorem(p, thm, go(body)) |> rewrap
  | ModuleExp(mp, def, body) => ModuleExp(mp, def, go(body)) |> rewrap
  | TyAlias(tp, ty, body) => TyAlias(tp, ty, go(body)) |> rewrap
  | Use(ty, body) => Use(ty, go(body)) |> rewrap
  | Filter(f, body) => Filter(f, go(body)) |> rewrap
  | Closure(env, body) => Closure(env, go(body)) |> rewrap
  | Parens(e) => Parens(go(e)) |> rewrap
  | Projector(pr, e) => Projector(pr, go(e)) |> rewrap
  | Asc(e, ty) => Asc(go(e), ty) |> rewrap
  | TypAp(fn, ty) => TypAp(go(fn), ty) |> rewrap
  | Ap(dir, fn, arg) => Ap(dir, go(fn), arg) |> rewrap
  | DeferredAp(fn, args) => DeferredAp(go(fn), args) |> rewrap
  | Seq(e1, e2) => Seq(e1, go(e2)) |> rewrap
  | If(cond, e1, e2) => If(cond, go(e1), go(e2)) |> rewrap
  | Match(scrut, rules) =>
    Match(scrut, List.map(rules, ~f=((p, e)) => (p, go(e)))) |> rewrap
  /* Nothing in these is in tail position. */
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | LabelLit(_)
  | DrvQuote(_)
  | Constructor(_)
  | LivelitName(_)
  | BuiltinFun(_)
  | ListLit(_)
  | Tuple(_)
  | TupleExtension(_)
  | Dot(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Test(_)
  | HintedTest(_)
  | Module(_) => uexp
  };
};

/*
 Check if variable name is not mentioned anywhere outside of
 a tail position in uexp. Note that if the variable is not
 mentioned anywhere in the expression, the function returns true.
 */
let tail_check = (name: string, uexp: Exp.t): bool =>
  !var_mention(name, without_tail_uses(name, uexp));

/*
 Check whether some function bound to variable name is recursive, and all that
 are recursive are tail recursive.
 */
let is_tail_recursive = (name: string, uexp: Exp.t): bool => {
  let fns = find_recursive(name, uexp);
  !List.is_empty(fns) && List.for_all(fns, ~f=tail_check(name));
};

let check = (uexp: Exp.t, predicates: list(Exp.t => bool)): syntax_result => {
  let results = List.map(~f=pred => {uexp |> pred}, predicates);
  let length = List.length(predicates);
  let passing = List.count(results, ~f=Fn.id);

  {
    results,
    percentage:
      //vacuously passes if there are no tests
      length == 0 ? 1. : float_of_int(passing) /. float_of_int(length),
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type predicate =
  | VarApplied(string)
  | IsRecursive(string)
  | IsNotRecursive(string)
  | IsTailRecursive(string);

let predicate_fn = predicate => {
  switch (predicate) {
  | VarApplied(name) => var_applied(name)
  | IsRecursive(name) => is_recursive(name)
  | IsNotRecursive(name) => (uexp => !is_recursive(name, uexp))
  | IsTailRecursive(name) => is_tail_recursive(name)
  };
};
