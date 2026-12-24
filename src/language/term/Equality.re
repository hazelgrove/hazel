open Util;
open Poly;

module Exp = TermBase.Exp;
module Pat = TermBase.Pat;
module Typ = TermBase.Typ;
module TPat = TermBase.TPat;
module Rul = TermBase.Rul;
module Any = TermBase.Any;

/*
    ________  __  _____   __   ____________  __
   / __/ __ \/ / / / _ | / /  /  _/_  __/\ \/ /
  / _// /_/ / /_/ / __ |/ /___/ /  / /    \  /
 /___/\___\_\____/_/ |_/____/___/ /_/     /_/

                "Equality was a mistake" - Andrew Blinn, 2025

 This module aims to capture the many different versions of equality that we need in Hazel under
 one function with many parameters. It is rare that a simple (==) check will suffice, since two
 expressions with the same content could have different ids. We also often need to do things like:

     - ignore parantheses or other wrapping forms
     - not traverse big environments for performance reasons
     - have the equality check look up free variables in an environment

 At the bottom of this file, you will find convenience records which hopefully provide sensible
 defaults for most use cases: syntactic and semantic equality, and semantic equality ignoring
 ascriptions.
 */

/* Two quoted derivation terms are equal when they have the same forms and
   names, whatever their ids and whitespace. What only the printer shows
   ([IdTagged.annotation_entry]) is compared here, as [annotation_trace] does
   not look inside a quote. Not [Drv.Any.eq], which rule checking uses: it
   compares holes by id, and terms up to the names of bound variables. */
let drv_equal = (d1: Drv.Any.t, d2: Drv.Any.t): bool =>
  DrvGrammar.equal_any_t(
    (a, b) =>
      IdTagged.IdTag.(
        equal_annotation_entry(
          annotation_entry_of(a),
          annotation_entry_of(b),
        )
      ),
    d1,
    d2,
  );

type equality = {
  exp: (Exp.t, Exp.t) => bool,
  pat: (Pat.t, Pat.t) => bool,
  typ: (Typ.t, Typ.t) => bool,
  tpat: (TPat.t, TPat.t) => bool,
  rul: (Rul.t, Rul.t) => bool,
  mod_: (TermBase.Mod.t, TermBase.Mod.t) => bool,
  sig_: (TermBase.Sig.t, TermBase.Sig.t) => bool,
  mpat: (TermBase.MPat.t, TermBase.MPat.t) => bool,
  any: (Any.t, Any.t) => bool,
};

module Alphas = {
  type t('a) = list(('a, 'a));

  let singleton = (x, y) => [(x, y)];
  let empty: t(_) = [];

  type is_equiv =
    | Free
    | Equiv
    | NotEquiv;

  // Note[Matt]: Thomas told me to do this
  let rec are_alpha_equiv =
          (~equal: ('a, 'a) => bool, x: 'a, y: 'a, alphas: t('a)): is_equiv =>
    switch (alphas) {
    | [] => Free
    | [(a, b), ..._] when equal(a, x) => equal(b, y) ? Equiv : NotEquiv
    | [(_, b), ..._] when equal(b, y) => NotEquiv
    | [(_, _), ...rest] => are_alpha_equiv(~equal, x, y, rest)
    };

  /* Concatenate; `are_alpha_equiv` is first-match, so the left list wins on
     conflict. Call sites walking patterns left-to-right pass the later
     binders on the left, so later binders shadow earlier ones. */
  let combine: (t('a), t('a)) => t('a) = (@);

  /* The pairs for the same comparison with its sides exchanged. */
  let swap = (alphas: t('a)): t('a) =>
    List.map(alphas, ~f=((x, y)) => (y, x));

  /* Every binder is paired with a variable of the same name. */
  let is_literal = (~equal: ('a, 'a) => bool, alphas: t('a)): bool =>
    List.for_all(alphas, ~f=((x, y)) => equal(x, y));
};

type settings = {
  type_alpha: bool, // Alpha equivalence over type variables
  exp_alpha: bool, // Alpha equivalence over expression variables
  ignore_parens: bool,
  /* Unwrap term-level Projector wrappers. Historically bundled into
     ignore_parens; split out so differential tests can be strict on
     parens placement while still seeing through projectors (the menhir
     pipeline erases ^^triggers, so its terms never carry them). */
  ignore_projectors: bool,
  ignore_ascriptions: bool,
  ignore_dynamic_errors: bool,
  ignore_function_types: bool,
  ignore_constructor_types: bool,
  ignore_function_names: bool,
  ignore_explicit_unlabelling: bool, // TupLabel(ExplicitNonlabel, e) ≈ e
  closures_by_id: bool, /* Currently "false" option is not implemented.
                           compares closures by their IDs to save time
                           traversing through massive closures */
  ignore_filters: bool,
  ignore_unknown_provenance: bool, // Treats all holes as equal, including multiholes, emptyholes, invalid and synswitch
  use_expr_wildcards: option((Environment.t(Exp.t), Exp.t) => bool), // In order to turn this setting on, you must provide a function that decides whether something is a value (i.e. whether it matches $v)
  ignore_fixpoints: bool, // Hideously unsound, used to hide function steps in the stepper
  free_var_handler: option((Alphas.t(string), string, Exp.t) => bool), // Note[Matt]: to be used in MatchExp
  /* The following two options shouldn't really be `settings' but they're
     packaged with settings because they remain the same throughout a single
      equality check */
  env1: option(Environment.t(Exp.t)), // The environment to look up variables on the left in
  env2: option(Environment.t(Exp.t)) // The environment to look up variables on the right in
};

/* What a definition's form says about the names it is bound to. */
type def_shape =
  | Functions(int) // that many functions, which can call themselves
  | Module(list(TermBase.Mod.t))
  | Name(string) // whatever that name is bound to
  | Other;

/* [Exp] is built on this module, so this cannot use
   [Exp.get_num_of_functions], which it follows but for a function selected
   from a tuple literal, `(a=fun x -> x).a`. Looks through the wrappers that
   [settings] ignore, so that a definition has the same shape without them. */
let rec def_shape = (settings: settings, e: Exp.t): def_shape =>
  switch (e |> Annotated.term_of) {
  | Parens(e)
  | Projector(_, e) => def_shape(settings, e)
  | Asc(e, _) when settings.ignore_ascriptions => def_shape(settings, e)
  | DynamicErrorHole(e, _) when settings.ignore_dynamic_errors =>
    def_shape(settings, e)
  | Filter(_, e) when settings.ignore_filters => def_shape(settings, e)
  | Fun(_)
  | TypFun(_)
  | BuiltinFun(_) => Functions(1)
  | Asc(e, _)
  | TupLabel(_, e) => is_function(settings, e) ? Functions(1) : Other
  | Tuple(es) =>
    List.for_all(es, ~f=is_function(settings))
      ? Functions(List.length(es)) : Other
  | Module(items) => Module(items)
  | Var(x)
  | Constructor(x, _) => Name(x)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | Label(_)
  | ExplicitNonlabel
  | ListLit(_)
  | TupleExtension(_)
  | Dot(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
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
  | Match(_)
  | LivelitName(_)
  | ModuleExp(_) => Other
  }
and is_function = (settings, e: Exp.t): bool =>
  switch (def_shape(settings, e)) {
  | Functions(n) => n == 1
  | Module(_)
  | Name(_)
  | Other => false
  };

/* The variables in scope in two definitions, which bind [bound]. They can
   call themselves if each is as many functions as its pattern names (see
   [is_recursive] in Statics). */
let alphas_in_defs =
    (
      settings,
      ~bound: Alphas.t(string),
      alphas_exp: Alphas.t(string),
      def1: (Pat.t, Exp.t),
      def2: (Pat.t, Exp.t),
    )
    : Alphas.t(string) => {
  let is_recursive = ((p, e)) =>
    switch (FunctionPat.get_num_of_vars(p), def_shape(settings, e)) {
    | (Some(num_vars), Functions(n)) => n > 0 && n == num_vars
    | (None, _)
    | (_, Module(_) | Name(_) | Other) => false
    };
  is_recursive(def1) && is_recursive(def2)
    ? Alphas.combine(bound, alphas_exp) : alphas_exp;
};

let equality =
    (
      {
        type_alpha,
        exp_alpha,
        ignore_parens,
        ignore_projectors,
        ignore_ascriptions,
        ignore_dynamic_errors,
        ignore_function_types,
        ignore_constructor_types,
        ignore_function_names,
        ignore_explicit_unlabelling,
        closures_by_id,
        ignore_filters,
        ignore_unknown_provenance,
        use_expr_wildcards,
        ignore_fixpoints,
        free_var_handler,
        env1,
        env2,
      } as settings: settings,
    )
    : equality => {
  if (!closures_by_id) {
    failwith("full closure equality has not been implemented yet");
  } else {
    ();
  };

  let rec exp =
          (
            alphas_exp: Alphas.t(string),
            alphas_typ: Alphas.t(TyVar.t),
            e1: Exp.t,
            e2: Exp.t,
          ) => {
    let exp' = exp(alphas_exp, alphas_typ);
    let pat' = pat(alphas_exp, alphas_typ);
    let typ' = typ(alphas_exp, alphas_typ);
    let filter' = filter(alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    switch (e1 |> Annotated.term_of, e2 |> Annotated.term_of) {
    // Wrappers when ignored: unwrap. These cases must come first.
    | (DynamicErrorHole(x, _), _) when ignore_dynamic_errors => exp'(x, e2)
    | (_, DynamicErrorHole(x, _)) when ignore_dynamic_errors => exp'(e1, x)
    | (Parens(x), _) when ignore_parens => exp'(x, e2)
    | (_, Parens(x)) when ignore_parens => exp'(e1, x)
    | (Projector(_, x), _) when ignore_projectors => exp'(x, e2)
    | (_, Projector(_, x)) when ignore_projectors => exp'(e1, x)
    | (Asc(x, _), _) when ignore_ascriptions => exp'(x, e2)
    | (_, Asc(x, _)) when ignore_ascriptions => exp'(e1, x)
    | (Filter(_, x), _) when ignore_filters => exp'(x, e2)
    | (_, Filter(_, x)) when ignore_filters => exp'(e1, x)
    | (TupLabel({ term: ExplicitNonlabel, _ }, e1), _)
        when ignore_explicit_unlabelling =>
      exp'(e1, e2)
    | (_, TupLabel({ term: ExplicitNonlabel, _ }, e2))
        when ignore_explicit_unlabelling =>
      exp'(e1, e2)

    // Expression Wildcards:
    | (Constructor("$v", _), _) when Option.is_some(use_expr_wildcards) =>
      let check_value = Option.value_exn(use_expr_wildcards);
      check_value(Option.value(env2, ~default=Environment.empty), e2);
    | (EmptyHole, _) when Option.is_some(use_expr_wildcards) => true
    | (Constructor("$e", _), _) when Option.is_some(use_expr_wildcards) =>
      true

    /* These variable cases are quite complicated because they account for a lot of concerns.
        * 1. Alpha equivalence :  if either of the variables are bound, we need to check if they are alpha equivalent.
        * 2. Environment lookups:  if either of the variables are free but given in the environment we need to look them up.
        * 3. Free variable handler:  if the variable on the left is free, we give it to the free variable handler
        *    which is used by match_exp to handle matching variables.
     */
    | (Var(x), Var(y)) =>
      OptUtil.Syntax.(
        switch (Alphas.are_alpha_equiv(~equal=String.equal, x, y, alphas_exp)) {
        | Equiv => true
        | NotEquiv => false // At least one of the variables is bound, so ctx won't help.
        | Free =>
          // Both variables are free, so we first check ctxs, and then use the free_var_handler if provided.
          let lookup1 = {
            let* env1 = env1;
            let v = Environment.lookup(env1, x);
            switch (v) {
            | Some({ term: Var(v), _ }) when String.equal(v, x) => None
            | _ => v
            };
          };
          let lookup2 = {
            let* env2 = env2;
            let v = Environment.lookup(env2, y);
            switch (v) {
            | Some({ term: Var(v), _ }) when String.equal(v, y) => None
            | _ => v
            };
          };
          switch (lookup1, lookup2) {
          | (Some(v1), Some(v2)) => exp'(v1, v2)
          | (Some(v1), None) => exp'(v1, e2)
          | (None, Some(v2)) => exp'(e1, v2)
          | (None, None) =>
            switch (free_var_handler) {
            | Some(handler) => handler(alphas_exp, x, e2)
            | None => String.equal(x, y) // If no handler, just check if they are equal.
            }
          };
        }
      )
    | (Var(x), _) =>
      open OptUtil.Syntax;
      let lookup1 = {
        let* env1 = env1;
        Environment.lookup(env1, x);
      };
      switch (lookup1) {
      | Some(v1) => exp'(v1, e2)
      | None =>
        switch (free_var_handler) {
        | Some(handler) => handler(alphas_exp, x, e2)
        | None => false // If no handler, just check if they are equal.
        }
      };
    | (_, Var(y)) =>
      open OptUtil.Syntax;
      let lookup2 = {
        let* env2 = env2;
        Environment.lookup(env2, y);
      };
      Option.exists(lookup2, ~f=v2 => exp'(e1, v2));

    // Wrappers otherwise: compare.
    | (DynamicErrorHole(x, err1), DynamicErrorHole(y, err2)) =>
      InvalidOperationError.equal(err1, err2) && exp'(x, y)
    | (DynamicErrorHole(_), _) => false
    | (Parens(x), Parens(y)) => exp'(x, y)
    | (Parens(_), _) => false
    | (Projector(d1, x), Projector(d2, y)) =>
      Grammar.equal_projector_data(d1, d2) && exp'(x, y)
    | (Projector(_), _) => false
    | (Asc(x, t1), Asc(y, t2)) => typ'(t1, t2) && exp'(x, y)
    | (Asc(_), _) => false
    | (Filter(f1, x), Filter(f2, y)) => filter'(f1, f2) && exp'(x, y)
    | (Filter(_), _) => false

    // Forms with expression binders
    | (FixF(p1, e1, c1), FixF(p2, e2, c2)) =>
      switch (pat'(p1, p2)) {
      | Some(alphas_exp') =>
        exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e1, e2)
        && (
          closures_by_id
            ? Option.equal(Environment.id_equal, c1, c2)
            : Option.equal(
                failwith(
                  "full closure equality has not been implemented yet",
                ),
                c1,
                c2,
              )
        )
      | None => false
      }
    | (FixF(_, e, _), _) when ignore_fixpoints => exp'(e, e2)
    | (_, FixF(_, e, _)) when ignore_fixpoints => exp'(e1, e)
    | (FixF(_, _, _), _) => false
    | (Fun(p1, e1, t1, f1), Fun(p2, e2, t2, f2)) =>
      switch (pat'(p1, p2)) {
      | Some(alphas_exp') =>
        exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e1, e2)
        && (ignore_function_types || Option.equal(typ', t1, t2))
        && (ignore_function_names || f1 == f2)
      | None => false
      }
    | (Fun(_), _) => false
    | (Let(p1, e1, e2), Let(p2, e3, e4)) =>
      switch (FunctionPat.detect(p1), FunctionPat.detect(p2)) {
      | (Some(f1), Some(f2)) =>
        funlet(~exp_alpha, alphas_exp, alphas_typ, (f1, e1), (f2, e3))
        |> Option.exists(~f=name =>
             exp(Alphas.combine(name, alphas_exp), alphas_typ, e2, e4)
           )
      | (None, None) =>
        switch (pat'(p1, p2)) {
        | Some(alphas_exp') =>
          exp(
            alphas_in_defs(
              settings,
              ~bound=alphas_exp',
              alphas_exp,
              (p1, e1),
              (p2, e3),
            ),
            alphas_typ,
            e1,
            e3,
          )
          && exp(
               Alphas.combine(alphas_exp', alphas_exp),
               Alphas.combine(
                 module_types(alphas_exp, alphas_typ, alphas_exp', e1, e3),
                 alphas_typ,
               ),
               e2,
               e4,
             )
        | None => false
        }
      | (Some(_), None)
      | (None, Some(_)) => false
      }
    | (Let(_, _, _), _) => false
    | (Theorem(p1, e1, e2), Theorem(p2, e3, e4)) =>
      switch (pat'(p1, p2)) {
      | Some(alphas_exp') =>
        exp(alphas_exp, alphas_typ, e1, e3)
        && exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e2, e4)
      | None => false
      }
    | (Theorem(_, _, _), _) => false

    // Forms with type binders
    | (TypFun(tp1, e1, _), TypFun(tp2, e2, _)) =>
      switch (tpat(tp1, tp2)) {
      | Some(alphas_typ') =>
        exp(alphas_exp, Alphas.combine(alphas_typ', alphas_typ), e1, e2)
      | None => false
      }
    | (TypFun(_, _, _), _) => false
    | (TyAlias(tp1, t1, e1), TyAlias(tp2, t2, e2)) =>
      switch (tpat(tp1, tp2)) {
      | Some(alphas_typ') =>
        typ'(t1, t2)
        && exp(alphas_exp, Alphas.combine(alphas_typ', alphas_typ), e1, e2)
      | None => false
      }
    | (TyAlias(_, _, _), _) => false
    | (Forall(p1, e1), Forall(p2, e2)) =>
      switch (pat'(p1, p2)) {
      | Some(alphas_exp') =>
        exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e1, e2)
      | None => false
      }
    | (Forall(_, _), _) => false

    // Forms with environments. (Note fix also has an environment and is handled above.)
    | (Closure(env1, e1), Closure(env2, e2)) when closures_by_id =>
      Environment.id_equal(env1, env2) && exp'(e1, e2)
    | (Closure(_, _), Closure(_, _)) =>
      failwith("full closure equality has not been implemented yet")
    | (Closure(_), _) => false

    // Constructors: might ignore constructor types.
    | (Constructor(c1, _), Constructor(c2, _)) when ignore_constructor_types =>
      String.equal(c1, c2)
    | (Constructor(c1, Some(Some(ty1))), Constructor(c2, Some(Some(ty2)))) =>
      String.equal(c1, c2) && typ'(ty1, ty2)
    | (Constructor(c1, Some(None)), Constructor(c2, Some(None)))
    | (Constructor(c1, None), Constructor(c2, None)) =>
      String.equal(c1, c2)
    | (Constructor(_), _) => false

    // Holes: equal if provenance is ignored
    | (
        EmptyHole | MultiHole(_) | Invalid(_),
        EmptyHole | MultiHole(_) | Invalid(_),
      )
        when ignore_unknown_provenance =>
      true
    | (EmptyHole, EmptyHole) => true
    | (EmptyHole, _) => false
    | (MultiHole(xs1), MultiHole(xs2))
        when List.length(xs1) == List.length(xs2) =>
      List.equal(any', xs1, xs2)
    | (MultiHole(_), _) => false
    | (Invalid(s1), Invalid(s2)) => String.equal(s1, s2)
    | (Invalid(_), _) => false

    // Other forms: compare.
    | (Undefined, Undefined) => true
    | (Undefined, _) => false
    | (Deferral(pos1), Deferral(pos2)) => pos1 == pos2
    | (Deferral(_), _) => false
    | (Atom(c1), Atom(c2)) => Atom.equal(c1, c2)
    | (Atom(_), _) => false
    | (Label(l1), Label(l2)) => String.equal(l1, l2)
    | (Label(_), _) => false
    | (LivelitName(s1), LivelitName(s2)) => String.equal(s1, s2)
    | (LivelitName(_), _) => false
    | (Tuple(xs1), Tuple(xs2)) when List.length(xs1) == List.length(xs2) =>
      List.equal(exp', xs1, xs2)
    | (Tuple(_), _) => false
    | (ListLit(xs1), ListLit(xs2)) when List.length(xs1) == List.length(xs2) =>
      List.equal(exp', xs1, xs2)
    | (ListLit(_), _) => false
    | (Use(t1, e1), Use(t2, e2)) => typ'(t1, t2) && exp'(e1, e2)
    | (Use(_, _), _) => false
    | (Ap(d1, e11, e12), Ap(d2, e21, e22)) =>
      d1 == d2 && exp'(e11, e21) && exp'(e12, e22)
    | (Ap(_, _, _), _) => false
    | (TypAp(e1, t1), TypAp(e2, t2)) => exp'(e1, e2) && typ'(t1, t2)
    | (TypAp(_, _), _) => false
    | (DeferredAp(e1, es1), DeferredAp(e2, es2))
        when List.length(es1) == List.length(es2) =>
      exp'(e1, e2) && List.equal(exp', es1, es2)
    | (DeferredAp(_, _), _) => false
    | (If(e11, e12, e13), If(e21, e22, e23)) =>
      exp'(e11, e21) && exp'(e12, e22) && exp'(e13, e23)
    | (If(_, _, _), _) => false
    | (Seq(e1, e2), Seq(e3, e4)) => exp'(e1, e3) && exp'(e2, e4)
    | (Seq(_, _), _) => false
    | (Test(e1), Test(e2)) => exp'(e1, e2)
    | (Test(_), _) => false
    | (HintedTest(e1, e2), HintedTest(e3, e4)) =>
      exp'(e1, e3) && exp'(e2, e4)
    | (HintedTest(_, _), _) => false
    | (TupLabel(label1, d1'), TupLabel(label2, d2')) =>
      exp'(label1, label2) && exp'(d1', d2')
    | (TupLabel(_, _), _) => false
    | (ExplicitNonlabel, ExplicitNonlabel) => true
    | (ExplicitNonlabel, _) => false
    | (Dot(e11, e12), Dot(e21, e22)) => exp'(e11, e21) && exp'(e12, e22)
    | (Dot(_, _), _) => false
    | (TupleExtension(e1, e2), TupleExtension(e1', e2')) =>
      exp'(e1, e1') && exp'(e2, e2')
    | (TupleExtension(_), _) => false
    | (UnOp(op1, e1), UnOp(op2, e2)) => op1 == op2 && exp'(e1, e2)
    | (UnOp(_, _), _) => false
    | (BinOp(op1, e11, e12), BinOp(op2, e21, e22)) =>
      op1 == op2 && exp'(e11, e21) && exp'(e12, e22)
    | (BinOp(_, _, _), _) => false
    | (BuiltinFun(f1), BuiltinFun(f2)) => String.equal(f1, f2)
    | (BuiltinFun(_), _) => false
    | (Match(e1, rs1), Match(e2, rs2))
        when List.length(rs1) == List.length(rs2) =>
      let rec match_rules = (rs1, rs2) =>
        switch (rs1, rs2) {
        | ([], []) => true
        | ([(p1, e1), ...rest1], [(p2, e2), ...rest2]) =>
          switch (pat'(p1, p2)) {
          | Some(alphas_exp') =>
            exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e1, e2)
            && match_rules(rest1, rest2)
          | None => false
          }
        | _ => false
        };
      exp'(e1, e2) && match_rules(rs1, rs2);
    | (Match(_, _), _) => false
    | (Cons(e11, e12), Cons(e21, e22)) => exp'(e11, e21) && exp'(e12, e22)
    | (Cons(_, _), _) => false
    | (ListConcat(e11, e12), ListConcat(e21, e22)) =>
      exp'(e11, e21) && exp'(e12, e22)
    | (ListConcat(_, _), _) => false
    | (ProofObject(e1), ProofObject(e2)) => exp'(e1, e2)
    | (ProofObject(_), _) => false
    | (Module(items1), Module(items2)) =>
      mod_items(alphas_exp, alphas_typ, items1, items2)
    | (Module(_), _) => false
    | (ModuleExp(mp1, def1, body1), ModuleExp(mp2, def2, body2)) =>
      switch (mpat(alphas_exp, alphas_typ, mp1, mp2)) {
      | Some(alphas_exp') =>
        exp'(def1, def2)
        && exp(
             Alphas.combine(alphas_exp', alphas_exp),
             Alphas.combine(
               module_types(alphas_exp, alphas_typ, alphas_exp', def1, def2),
               alphas_typ,
             ),
             body1,
             body2,
           )
      | None => false
      }
    | (ModuleExp(_, _, _), _) => false
    | (DrvQuote(d1, s1), DrvQuote(d2, s2)) => s1 == s2 && drv_equal(d1, d2)
    | (DrvQuote(_, _), _) => false
    };
  }
  /* Ordinary ModLet and SigLet names become labels, so they compare literally:
     `pat` without alpha-renaming. Returns the names bound, each paired
     with itself. */
  and pat_names_equal =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        p1: Pat.t,
        p2: Pat.t,
      )
      : option(Alphas.t(string)) =>
    pat_with(~exp_alpha=false, alphas_exp, alphas_typ, p1, p2)
  /* Module items bind left to right (a module desugars to nested lets, see
     [ModuleHelpers.wrap_item]), so each item is compared under the names
     bound by the items before it. */
  and mod_items =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        items1: list(TermBase.Mod.t),
        items2: list(TermBase.Mod.t),
      )
      : bool =>
    switch (items1, items2) {
    | ([], []) => true
    | ([m1, ...rest1], [m2, ...rest2]) =>
      switch (mod_binds(alphas_exp, alphas_typ, m1, m2)) {
      | Some((bound_exp, bound_typ)) =>
        mod_items(
          Alphas.combine(bound_exp, alphas_exp),
          Alphas.combine(bound_typ, alphas_typ),
          rest1,
          rest2,
        )
      | None => false
      }
    | ([], [_, ..._])
    | ([_, ..._], []) => false
    }
  /* The type name that a module bound to [bound] adds, if both definitions
     have types. Equal definitions can differ in that: Statics looks for the
     types of `K` in `module N = K` among type names only, so an outer
     `type K` can give it some. Statics gives types only to a single name
     (see [ModuleHelpers.single_bound_var]). */
  and module_types =
      (
        alphas_exp,
        alphas_typ,
        bound: Alphas.t(string),
        def1: Exp.t,
        def2: Exp.t,
      )
      : Alphas.t(TyVar.t) =>
    switch (bound) {
    | [(x, y)]
        when
          has_types(alphas_exp, alphas_typ, def1)
          && has_types(
               Alphas.swap(alphas_exp),
               Alphas.swap(alphas_typ),
               def2,
             ) =>
      Alphas.singleton(TyVar.of_written(x), TyVar.of_written(y))
    | []
    | [_, ..._] => Alphas.empty
    }
  /* Whether a module defined as [def] has types, so that its name is also
     the name of a type. The names bound around it are on the left of the
     alphas. A name bound outside the terms compared is taken to have types,
     as nothing here says. */
  and has_types =
      (alphas_exp, alphas_typ: Alphas.t(TyVar.t), def: Exp.t): bool =>
    switch (def_shape(settings, def)) {
    | Module(items) => items_have_types(alphas_exp, alphas_typ, items)
    | Name(x) =>
      List.exists(alphas_typ, ~f=((y, _)) =>
        TyVar.equal(TyVar.of_written(x), y)
      )
      || !List.exists(alphas_exp, ~f=((y, _)) => String.equal(x, y))
    | Functions(_)
    | Other => false
    }
  /* See [ModuleHelpers.collect_type_exports]: a submodule's types count, but
     not those of a module bound by `let`. */
  and items_have_types =
      (alphas_exp, alphas_typ, items: list(TermBase.Mod.t)): bool =>
    switch (items) {
    | [] => false
    | [item, ...rest] =>
      /* An item compared with itself binds its names on the left too. */
      let rest_under = names =>
        items_have_types(
          Alphas.combine(
            Option.value(names, ~default=Alphas.empty),
            alphas_exp,
          ),
          alphas_typ,
          rest,
        );
      switch (item |> Annotated.term_of) {
      | ModType(_, _) => true
      | ModuleMod(mp, def) =>
        has_types(alphas_exp, alphas_typ, def)
        || rest_under(mpat(alphas_exp, alphas_typ, mp, mp))
      | ModLet(p, _) =>
        let p =
          switch (FunctionPat.detect(p)) {
          | Some((fn, _, _)) => fn
          | None => p
          };
        rest_under(pat_names_equal(alphas_exp, alphas_typ, p, p));
      | ModExp(_)
      | EmptyHole
      | Invalid(_)
      | MultiHole(_) => rest_under(None)
      };
    }
  /* Compare two functions defined with the shorthand (see [FunctionPat]).
     Returns their names, which is all the definitions bind. As in the `fun`s
     they are sugar for, each parameter, the return type and the body are
     under the function's own name and the parameters before them. */
  and funlet =
      (
        ~exp_alpha: bool,
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        ((fn1, args1, ret_ty1), e1),
        ((fn2, args2, ret_ty2), e2),
      )
      : option(Alphas.t(string)) =>
    pat_with(~exp_alpha, alphas_exp, alphas_typ, fn1, fn2)
    |> Option.filter(~f=name =>
         List.length(args1) == List.length(args2)
         && OptUtil.fold_left_opt(
              (alphas, (p1, p2)) =>
                pat(alphas, alphas_typ, p1, p2)
                |> Option.map(~f=Alphas.combine(_, alphas)),
              List.zip_exn(args1, args2),
              Alphas.combine(name, alphas_exp),
            )
         |> Option.exists(~f=alphas =>
              (
                ignore_ascriptions
                || Option.equal(typ(alphas, alphas_typ), ret_ty1, ret_ty2)
              )
              && exp(alphas, alphas_typ, e1, e2)
            )
       )
  and mod_ =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        m1: TermBase.Mod.t,
        m2: TermBase.Mod.t,
      )
      : bool =>
    mod_binds(alphas_exp, alphas_typ, m1, m2) |> Option.is_some
  /* Compare two module items. On success, returns the expression and type
     names they bind, for the items after them. Every name a module item
     binds becomes a label of the module (`M.x`, `M.T`, `M.N`), so binder
     names are compared literally, never up to alpha-renaming. */
  and mod_binds =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        m1: TermBase.Mod.t,
        m2: TermBase.Mod.t,
      )
      : option((Alphas.t(string), Alphas.t(TyVar.t))) => {
    let exp' = exp(alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    let nothing_bound = Some((Alphas.empty, Alphas.empty));
    switch (m1 |> Annotated.term_of, m2 |> Annotated.term_of) {
    | (EmptyHole, EmptyHole) => nothing_bound
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) when String.equal(s1, s2) => nothing_bound
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2))
        when
          List.length(xs1) == List.length(xs2)
          && List.for_all2_exn(xs1, xs2, ~f=any') => nothing_bound
    | (MultiHole(_), _) => None
    | (ModLet(p1, e1), ModLet(p2, e2)) =>
      switch (FunctionPat.detect(p1), FunctionPat.detect(p2)) {
      | (Some(f1), Some(f2)) =>
        funlet(~exp_alpha=false, alphas_exp, alphas_typ, (f1, e1), (f2, e2))
        |> Option.map(~f=name => (name, Alphas.empty))
      | (None, None) =>
        pat_names_equal(alphas_exp, alphas_typ, p1, p2)
        |> Option.filter(~f=bound =>
             exp(
               alphas_in_defs(
                 settings,
                 ~bound,
                 alphas_exp,
                 (p1, e1),
                 (p2, e2),
               ),
               alphas_typ,
               e1,
               e2,
             )
           )
        |> Option.map(~f=bound =>
             (bound, module_types(alphas_exp, alphas_typ, bound, e1, e2))
           )
      | (Some(_), None)
      | (None, Some(_)) => None
      }
    | (ModLet(_, _), _) => None
    | (ModType(tp1, t1), ModType(tp2, t2)) =>
      tpat(tp1, tp2)
      |> Option.filter(~f=Alphas.is_literal(~equal=TyVar.equal))
      |> Option.filter(~f=bound =>
           typ(alphas_exp, Alphas.combine(bound, alphas_typ), t1, t2)
         )
      |> Option.map(~f=bound => (Alphas.empty, bound))
    | (ModType(_, _), _) => None
    | (ModExp(e1), ModExp(e2)) when exp'(e1, e2) => nothing_bound
    | (ModExp(_), _) => None
    | (ModuleMod(mp1, e1), ModuleMod(mp2, e2)) when exp'(e1, e2) =>
      mpat(alphas_exp, alphas_typ, mp1, mp2)
      |> Option.filter(~f=Alphas.is_literal(~equal=String.equal))
      |> Option.map(~f=bound =>
           (bound, module_types(alphas_exp, alphas_typ, bound, e1, e2))
         )
    | (ModuleMod(_, _), _) => None
    };
  }
  and pat =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        p1: Pat.t,
        p2: Pat.t,
      )
      : option(Alphas.t(string)) =>
    pat_with(~exp_alpha, alphas_exp, alphas_typ, p1, p2)
  /* `pat`, with alpha-renaming of variables on or off. */
  and pat_with =
      (
        ~exp_alpha: bool,
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        p1: Pat.t,
        p2: Pat.t,
      )
      : option(Alphas.t(string)) => {
    let pat' = pat_with(~exp_alpha, alphas_exp, alphas_typ);
    let typ' = typ(alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    switch (p1 |> Annotated.term_of, p2 |> Annotated.term_of) {
    // Wrappers when ignored: unwrap.
    | (Parens(x), _) when ignore_parens => pat'(x, p2)
    | (_, Parens(x)) when ignore_parens => pat'(p1, x)
    | (Projector(_, x), _) when ignore_projectors => pat'(x, p2)
    | (_, Projector(_, x)) when ignore_projectors => pat'(p1, x)
    | (Asc(x, _), _) when ignore_ascriptions => pat'(x, p2)
    | (_, Asc(x, _)) when ignore_ascriptions => pat'(p1, x)
    | (TupLabel({ term: ExplicitNonlabel, _ }, x), _)
        when ignore_explicit_unlabelling =>
      pat'(x, p2)
    | (_, TupLabel({ term: ExplicitNonlabel, _ }, x))
        when ignore_explicit_unlabelling =>
      pat'(p1, x)

    // Wrappers otherwise: compare.
    | (Parens(x), Parens(y)) => pat'(x, y)
    | (Parens(_), _) => None
    | (Projector(d1, x), Projector(d2, y))
        when Grammar.equal_projector_data(d1, d2) =>
      pat'(x, y)
    | (Projector(_), _) => None
    | (Asc(x, t1), Asc(y, t2)) =>
      if (typ'(t1, t2)) {
        pat'(x, y);
      } else {
        None;
      }
    | (Asc(_), _) => None

    // Variables: special case depending on alpha equivalence.
    | (Var(x), Var(y)) when exp_alpha => Some(Alphas.singleton(x, y))
    | (Var(x), Var(y)) when String.equal(x, y) =>
      Some(Alphas.singleton(x, x))
    | (Var(_), _) => None

    // Constructors: might ignore constructor types.
    | (Constructor(c1, _), Constructor(c2, _))
        when ignore_constructor_types && String.equal(c1, c2) =>
      Some(Alphas.empty)
    | (Constructor(c1, Some(Some(ty1))), Constructor(c2, Some(Some(ty2))))
        when String.equal(c1, c2) && typ(alphas_exp, alphas_typ, ty1, ty2) =>
      Some(Alphas.empty)
    | (Constructor(c1, Some(None)), Constructor(c2, Some(None)))
    | (Constructor(c1, None), Constructor(c2, None))
        when String.equal(c1, c2) =>
      Some(Alphas.empty)
    | (Constructor(_, _), _) => None

    // Holes: equal if provenance is ignored
    | (
        EmptyHole | MultiHole(_) | Invalid(_),
        EmptyHole | MultiHole(_) | Invalid(_),
      )
        when ignore_unknown_provenance =>
      Some(Alphas.empty)
    | (EmptyHole, EmptyHole) => Some(Alphas.empty)
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) when String.equal(s1, s2) =>
      Some(Alphas.empty)
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2))
        when
          List.length(xs1) == List.length(xs2) && List.equal(any', xs1, xs2) =>
      Some(Alphas.empty)
    | (MultiHole(_), _) => None

    // Other forms
    | (Wild, Wild) => Some(Alphas.empty)
    | (Wild, _) => None
    | (Atom(c1), Atom(c2)) when Atom.equal(c1, c2) => Some(Alphas.empty)
    | (Atom(_), _) => None
    | (Label(l1), Label(l2)) when String.equal(l1, l2) => Some(Alphas.empty)
    | (Label(_), _) => None
    | (Tuple(xs1), Tuple(xs2)) when List.length(xs1) == List.length(xs2) =>
      OptUtil.fold_left_opt(
        (alphas, (x, y)) =>
          pat'(x, y) |> Option.map(~f=Alphas.combine(_, alphas)),
        List.zip_exn(xs1, xs2),
        Alphas.empty,
      )
    | (Tuple(_), _) => None
    | (ListLit(xs1), ListLit(xs2)) when List.length(xs1) == List.length(xs2) =>
      OptUtil.fold_left_opt(
        (alphas, (x, y)) =>
          pat'(x, y) |> Option.map(~f=Alphas.combine(_, alphas)),
        List.zip_exn(xs1, xs2),
        Alphas.empty,
      )
    | (ListLit(_), _) => None
    | (Cons(p1, p2), Cons(p3, p4)) =>
      open OptUtil.Syntax;
      let* alphas1 = pat'(p1, p3);
      let* alphas2 = pat'(p2, p4);
      Some(Alphas.combine(alphas2, alphas1));
    | (Cons(_, _), _) => None
    | (TupLabel(label1, d1'), TupLabel(label2, d2')) =>
      open OptUtil.Syntax;
      let* alphas1 = pat'(label1, label2);
      let* alphas2 = pat'(d1', d2');
      Some(Alphas.combine(alphas2, alphas1));
    | (TupLabel(_, _), _) => None
    | (ExplicitNonlabel, ExplicitNonlabel) => Some(Alphas.empty)
    | (ExplicitNonlabel, _) => None
    | (Ap(p1, p2), Ap(p3, p4)) =>
      open OptUtil.Syntax;
      /* The head should be a constructor. A name there binds nothing (see
         [Pat.bindings]), so it is compared literally. */
      let* _ = pat_with(~exp_alpha=false, alphas_exp, alphas_typ, p1, p3);
      pat'(p2, p4);
    | (Ap(_, _), _) => None
    };
  }
  and typ =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        t1: Typ.t,
        t2: Typ.t,
      )
      : bool => {
    // This function takes alphas_exp for the theorem keyword branches which have expressions in types.
    let any' = any(alphas_exp, alphas_typ);
    let exp' = exp(alphas_exp, alphas_typ);
    let typ' = typ(alphas_exp, alphas_typ);
    let tpat' = tpat;
    switch (t1 |> Annotated.term_of, t2 |> Annotated.term_of) {
    // Wrappers when ignored: unwrap.
    | (Parens(x), _) when ignore_parens => typ'(x, t2)
    | (_, Parens(x)) when ignore_parens => typ'(t1, x)
    | (Projector(_, x), _) when ignore_projectors => typ'(x, t2)
    | (_, Projector(_, x)) when ignore_projectors => typ'(t1, x)
    | (TupLabel({ term: ExplicitNonlabel, _ }, t1), _)
        when ignore_explicit_unlabelling =>
      typ'(t1, t2)
    | (_, TupLabel({ term: ExplicitNonlabel, _ }, t2))
        when ignore_explicit_unlabelling =>
      typ'(t1, t2)

    // Wrappers otherwise: compare.
    | (Parens(x), Parens(y)) => typ'(x, y)
    | (Parens(_), _) => false
    | (Projector(d1, x), Projector(d2, y)) => d1 == d2 && typ'(x, y)
    | (Projector(_), _) => false

    // Forms with type binders
    | (Rec(tp1, t1), Rec(tp2, t2)) =>
      switch (tpat'(tp1, tp2)) {
      | Some(alphas_typ') =>
        typ(alphas_exp, Alphas.combine(alphas_typ', alphas_typ), t1, t2)
      | None => false
      }
    | (Rec(_, _), _) => false
    | (Poly(tp1, t1), Poly(tp2, t2)) =>
      switch (tpat'(tp1, tp2)) {
      | Some(alphas_typ') =>
        typ(alphas_exp, Alphas.combine(alphas_typ', alphas_typ), t1, t2)
      | None => false
      }
    | (Poly(_, _), _) => false

    // Type variables: special case depending on alpha equivalence.
    | (Var(x), Var(y)) =>
      switch (Alphas.are_alpha_equiv(~equal=TyVar.equal, x, y, alphas_typ)) {
      | Equiv => true
      | Free => TyVar.equal(x, y)
      | NotEquiv => false
      }
    | (Var(_), _) => false

    // Holes: equal if provenance is ignored
    | (Unknown(_), Unknown(_)) when ignore_unknown_provenance => true
    | (Unknown(SynSwitch), Unknown(SynSwitch)) => true
    | (Unknown(SynSwitch), _) => false
    | (Unknown(Hole(Invalid(s1))), Unknown(Hole(Invalid(s2)))) =>
      String.equal(s1, s2)
    | (Unknown(Hole(Invalid(_))), _) => false
    | (Unknown(Hole(EmptyHole)), Unknown(Hole(EmptyHole))) => true
    | (Unknown(Hole(EmptyHole)), _) => false
    | (Unknown(Hole(MultiHole(xs1))), Unknown(Hole(MultiHole(xs2))))
        when List.length(xs1) == List.length(xs2) =>
      List.equal(any', xs1, xs2)
    | (Unknown(Hole(MultiHole(_))), _) => false
    | (Unknown(Internal), Unknown(Internal)) => true
    | (Unknown(Internal), _) => false

    // Other forms: compare.
    | (Atom(a1), Atom(a2)) => a1 == a2
    | (Atom(_), _) => false
    | (Label(l1), Label(l2)) => String.equal(l1, l2)
    | (Label(_), _) => false
    | (List(ty1), List(ty2)) => typ'(ty1, ty2)
    | (List(_), _) => false
    | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
      List.equal(typ', tys1, tys2)
    | (Prod(_), _) => false
    | (Arrow(t11, t12), Arrow(t21, t22)) =>
      typ'(t11, t21) && typ'(t12, t22)
    | (Arrow(_, _), _) => false
    | (Sum(variants1), Sum(variants2)) =>
      /* Does not normalize the types. */
      ConstructorMap.equal(typ', variants1, variants2)
    | (Sum(_), _) => false
    | (TupLabel(label1, t1'), TupLabel(label2, t2')) =>
      typ'(label1, label2) && typ'(t1', t2')
    | (TupLabel(_, _), _) => false
    | (ExplicitNonlabel, ExplicitNonlabel) => true
    | (ExplicitNonlabel, _) => false
    | (ProdProjection(t1, t2), ProdProjection(t1', t2')) =>
      typ'(t1, t1') && typ'(t2, t2')
    | (ProdProjection(_), _) => false
    | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
      typ'(t1, t1') && typ'(t2, t2')
    | (ProdExtension(_), _) => false
    | (ProofOf(e1), ProofOf(e2)) => exp'(e1, e2)
    | (ProofOf(_), _) => false
    | (Sig(items1), Sig(items2)) =>
      /* Statics and Typ.desugar_sig do not currently scope SigType or SigLet
         over later signature items, so compare each item under the enclosing
         alphas rather than threading binders across items. */
      List.length(items1) == List.length(items2)
      && List.for_all2_exn(items1, items2, ~f=sig_(alphas_exp, alphas_typ))
    | (Sig(_), _) => false
    | (DrvQuoteTy(s1), DrvQuoteTy(s2)) => s1 == s2
    | (DrvQuoteTy(_), _) => false
    };
  }
  and sig_ =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        s1: TermBase.Sig.t,
        s2: TermBase.Sig.t,
      )
      : bool => {
    let typ' = typ(alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    switch (s1 |> Annotated.term_of, s2 |> Annotated.term_of) {
    | (EmptyHole, EmptyHole) => true
    | (EmptyHole, _) => false
    | (Invalid(s1), Invalid(s2)) => String.equal(s1, s2)
    | (Invalid(_), _) => false
    | (MultiHole(xs1), MultiHole(xs2)) =>
      List.length(xs1) == List.length(xs2)
      && List.for_all2_exn(xs1, xs2, ~f=any')
    | (MultiHole(_), _) => false
    /* SigLet and SigType names become labels, so compare them literally. */
    | (SigLet(p1), SigLet(p2)) =>
      pat_names_equal(alphas_exp, alphas_typ, p1, p2) |> Option.is_some
    | (SigLet(_), _) => false
    | (SigType(tp1, t1), SigType(tp2, t2)) =>
      tpat(tp1, tp2)
      |> Option.exists(~f=Alphas.is_literal(~equal=TyVar.equal))
      && typ'(t1, t2)
    | (SigType(_, _), _) => false
    };
  }
  and mpat =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        mp1: TermBase.MPat.t,
        mp2: TermBase.MPat.t,
      )
      : option(Alphas.t(string)) => {
    let any' = any(alphas_exp, alphas_typ);
    switch (mp1 |> Annotated.term_of, mp2 |> Annotated.term_of) {
    | (EmptyHole, EmptyHole) => Some(Alphas.empty)
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) =>
      String.equal(s1, s2) ? Some(Alphas.empty) : None
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2)) =>
      List.length(xs1) == List.length(xs2)
      && List.for_all2_exn(xs1, xs2, ~f=any')
        ? Some(Alphas.empty) : None
    | (MultiHole(_), _) => None
    /* MPat.Var supports alpha-equivalence: module names are binders */
    | (Var(v1), Var(v2)) when exp_alpha => Some(Alphas.singleton(v1, v2))
    | (Var(v1), Var(v2)) when String.equal(v1, v2) =>
      Some(Alphas.singleton(v1, v1))
    | (Var(_), _) => None
    | (Asc(mp1, t1), Asc(mp2, t2)) =>
      switch (mpat(alphas_exp, alphas_typ, mp1, mp2)) {
      | Some(alphas) when typ(alphas_exp, alphas_typ, t1, t2) =>
        Some(alphas)
      | _ => None
      }
    | (Asc(_, _), _) => None
    };
  }
  and tpat = (tp1: TPat.t, tp2: TPat.t): option(Alphas.t(TyVar.t)) => {
    switch (tp1 |> Annotated.term_of, tp2 |> Annotated.term_of) {
    // Variables: special case depending on alpha equivalence.
    | (Var(x), Var(y)) when type_alpha => Some(Alphas.singleton(x, y))
    | (Var(x), Var(y)) when TyVar.equal(x, y) =>
      Some(Alphas.singleton(x, x))
    | (Var(_), _) => None

    // Holes: equal if provenance is ignored
    | (
        EmptyHole | MultiHole(_) | Invalid(_),
        EmptyHole | MultiHole(_) | Invalid(_),
      )
        when ignore_unknown_provenance =>
      Some(Alphas.empty)
    | (EmptyHole, EmptyHole) => Some(Alphas.empty)
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) when String.equal(s1, s2) =>
      Some(Alphas.empty)
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2))
        when
          List.length(xs1) == List.length(xs2)
          && List.equal((_, _) => true, xs1, xs2) =>
      Some(Alphas.empty)
    | (MultiHole(_), _) => None
    };
  }
  and rul =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        r1: Rul.t,
        r2: Rul.t,
      )
      : bool => {
    let pat' = pat(alphas_exp, alphas_typ);
    let exp' = exp(alphas_exp, alphas_typ);
    switch (r1 |> Annotated.term_of, r2 |> Annotated.term_of) {
    | (Rules(e1, rls1), Rules(e2, rls2))
        when List.length(rls1) == List.length(rls2) =>
      exp'(e1, e2)
      && List.for_all2_exn(rls1, rls2, ~f=((p1, e1), (p2, e2)) =>
           switch (pat'(p1, p2)) {
           | Some(alphas_exp') =>
             exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e1, e2)
           | None => false
           }
         )
    | (Rules(_, _), _) => false

    // Holes: equal if provenance is ignored
    | (MultiHole(_) | Invalid(_), MultiHole(_) | Invalid(_))
        when ignore_unknown_provenance =>
      true
    | (Invalid(s1), Invalid(s2)) => String.equal(s1, s2)
    | (Invalid(_), _) => false
    | (MultiHole(xs1), MultiHole(xs2))
        when
          List.length(xs1) == List.length(xs2)
          && List.equal((_, _) => true, xs1, xs2) =>
      true
    | (MultiHole(_), _) => false
    };
  }
  and filter =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        f1: TermBase.StepperFilterKind.t,
        f2: TermBase.StepperFilterKind.t,
      )
      : bool => {
    let exp' = exp(alphas_exp, alphas_typ);
    switch (f1, f2) {
    | (Filter({ pat: pat1, act: act1 }), Filter({ pat: pat2, act: act2 })) =>
      exp'(pat1, pat2) && act1 == act2
    | (Filter(_), _) => false
    | (Residue(_), Residue(_)) => f1 == f2
    | (Residue(_), _) => false
    };
  }
  and any =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        a1: Any.t,
        a2: Any.t,
      )
      : bool => {
    switch (a1, a2) {
    | (Exp(e1), Exp(e2)) => exp(alphas_exp, alphas_typ, e1, e2)
    | (Exp(_), _) => false
    | (Pat(p1), Pat(p2)) =>
      pat(alphas_exp, alphas_typ, p1, p2) |> Option.is_some
    | (Pat(_), _) => false
    | (Typ(t1), Typ(t2)) => typ(alphas_exp, alphas_typ, t1, t2)
    | (Typ(_), _) => false
    | (Rul(r1), Rul(r2)) => rul(alphas_exp, alphas_typ, r1, r2)
    | (Rul(_), _) => false
    | (TPat(tp1), TPat(tp2)) => tpat(tp1, tp2) |> Option.is_some
    | (TPat(_), _) => false
    | (Mod(m1), Mod(m2)) => mod_(alphas_exp, alphas_typ, m1, m2)
    | (Mod(_), _) => false
    | (Sig(s1), Sig(s2)) => sig_(alphas_exp, alphas_typ, s1, s2)
    | (Sig(_), _) => false
    | (MPat(mp1), MPat(mp2)) =>
      mpat(alphas_exp, alphas_typ, mp1, mp2) |> Option.is_some
    | (MPat(_), _) => false
    | (Any (), Any ()) => true
    | (Any (), _) => false
    | (Drv(d1), Drv(d2)) => drv_equal(d1, d2)
    | (Drv(_), _) => false
    };
  };

  {
    exp: exp(Alphas.empty, Alphas.empty),
    pat: (p1, p2) =>
      pat(Alphas.empty, Alphas.empty, p1, p2) |> Option.is_some,
    typ: typ(Alphas.empty, Alphas.empty),
    tpat: (tp1, tp2) => tpat(tp1, tp2) |> Option.is_some,
    rul: rul(Alphas.empty, Alphas.empty),
    mod_: (m1, m2) => mod_(Alphas.empty, Alphas.empty, m1, m2),
    sig_: (s1, s2) => sig_(Alphas.empty, Alphas.empty, s1, s2),
    mpat: (mp1, mp2) =>
      mpat(Alphas.empty, Alphas.empty, mp1, mp2) |> Option.is_some,
    any: any(Alphas.empty, Alphas.empty),
  };
};

// Useful defaults

let syntactic_settings = {
  type_alpha: false,
  exp_alpha: false,
  ignore_parens: false,
  ignore_projectors: false,
  ignore_dynamic_errors: false,
  ignore_ascriptions: false,
  ignore_function_types: false,
  ignore_constructor_types: false,
  ignore_function_names: false,
  ignore_explicit_unlabelling: false,
  closures_by_id: true,
  ignore_filters: false,
  ignore_unknown_provenance: false,
  use_expr_wildcards: None,
  ignore_fixpoints: false,
  free_var_handler: None,
  env1: None,
  env2: None,
};

let syntactic = equality(syntactic_settings);

let semantic_settings = {
  type_alpha: true,
  exp_alpha: true,
  ignore_parens: true,
  ignore_projectors: true,
  ignore_dynamic_errors: false,
  ignore_ascriptions: false,
  ignore_function_types: false,
  ignore_constructor_types: false,
  ignore_function_names: true,
  ignore_explicit_unlabelling: true,
  closures_by_id: true, // Ideally substitute all closures before using semantic equality
  ignore_filters: true,
  ignore_unknown_provenance: true,
  use_expr_wildcards: None,
  ignore_fixpoints: false,
  free_var_handler: None,
  env1: None,
  env2: None,
};

let semantic = equality(semantic_settings);

let ignoring_ascriptions =
  equality({
    ...semantic_settings,
    ignore_ascriptions: true,
  });

/* In-order trace of the display-significant annotation fields (lexemes and
   shard-provenance masks) across every IdTagged node of any term sort.
   Paired with structural equality (which guarantees aligned structure),
   comparing traces detects lexeme-only edits (e.g. @@ -> @@@) and
   tile-completion-only edits (e.g. typing `)` in `Water(5`, `[x`, `[Int`)
   for every sort. */
let annotation_trace = (any: Any.t): list(IdTagged.annotation_entry) => {
  let acc = ref([]);
  let f = (continue, t: IdTagged.t(_)) => {
    acc := [IdTagged.annotation_entry_of(t), ...acc^];
    continue(t);
  };
  let f_any = (continue, a: Any.t) =>
    switch (a) {
    | Drv(d) =>
      let _ =
        DrvTermBase.Any.map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, d);
      a;
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Any () => continue(a)
    };
  let _ =
    TermBase.Any.map_term(
      ~f_exp=f,
      ~f_pat=f,
      ~f_typ=f,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_mod=f,
      ~f_sig=f,
      ~f_mpat=f,
      ~f_any,
      any,
    );
  acc^;
};

/* Lift any Equality.equality record so every sort also compares
   display-significant annotations (lexemes and shard-provenance masks).
   Recompute/caching gates comparing terms must use an annotation-aware
   equality (e.g. `fast_equal_with_annotations`) rather than annotation-blind
   structural equality. */
let with_annotations = (eq: equality): equality => {
  let lift: 'a. ('a => Any.t, ('a, 'a) => bool, 'a, 'a) => bool =
      (wrap, cmp, a, b) =>
    IdTagged.with_annotation_trace(
      ~trace=x => annotation_trace(wrap(x)),
      ~eq=cmp,
      a,
      b,
    );
  {
    exp: lift(e => Exp(e), eq.exp),
    pat: lift(p => Pat(p), eq.pat),
    typ: lift(t => Typ(t), eq.typ),
    tpat: lift(tp => TPat(tp), eq.tpat),
    rul: lift(r => Rul(r), eq.rul),
    mod_: lift(m => Mod(m), eq.mod_),
    sig_: lift(s => Sig(s), eq.sig_),
    mpat: lift(mp => MPat(mp), eq.mpat),
    any: lift(Fn.id, eq.any),
  };
};

let syntactic_with_annotations = with_annotations(syntactic);
let semantic_with_annotations = with_annotations(semantic);
