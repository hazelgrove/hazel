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
   compares holes by id and renames [rec] binders. */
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
  /* What a sum type means: a map from constructors, whose entries have no
     order, and of several for one constructor only the first counts. Without
     this, all the entries as they are written. */
  sums_as_maps: bool,
  ignore_function_names: bool,
  ignore_explicit_unlabelling: bool, // an entry `_ = e` ≈ the entry `e`
  closures_by_id: bool, /* Currently "false" option is not implemented.
                           compares closures by their IDs to save time
                           traversing through massive closures */
  /* Closures and fixpoints are equal if their code is, whatever they close
     over: for a comparison of how terms look, since no environment prints */
  ignore_environments: bool,
  ignore_filters: bool,
  /* Terms of a different look are not equal: one with another lexeme, say
     (IdTagged.same_annotation_entry). Only for a comparison that ignores no
     wrapper: `with_annotations` serves the others, by copying both terms. */
  compare_annotations: bool,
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

let has_leading_plus = (t: Typ.t): bool =>
  switch (t.term) {
  | Sum(variants) =>
    ConstructorMap.has_leading_plus(~ids=t.annotation.ids, variants)
  /* airtight: a leading plus is a sum type's */
  | _ => false
  };

/* A comparison made, and its answer, under the first expression's id. The id
   only finds it: it answers for those two expressions themselves (phys_equal)
   and for no others. So an id that occurs twice in a program, or a comparison
   made of an older version of an expression, costs a comparison, and cannot
   give a wrong answer. */
type answers = Hashtbl.t(Id.t, (Exp.t, Exp.t, bool));

/* Whether the answer for two expressions is the same wherever they occur.
   Not with alpha-equivalence, where it depends on the binders around them, nor
   with a setting that asks something outside of the expressions. */
let is_context_free =
    (
      {
        type_alpha,
        exp_alpha,
        use_expr_wildcards,
        free_var_handler,
        env1,
        env2,
        /* These decide by the two expressions alone. */
        ignore_parens: _,
        ignore_projectors: _,
        ignore_ascriptions: _,
        ignore_dynamic_errors: _,
        ignore_function_types: _,
        ignore_constructor_types: _,
        sums_as_maps: _,
        ignore_function_names: _,
        ignore_explicit_unlabelling: _,
        closures_by_id: _,
        ignore_filters: _,
        ignore_unknown_provenance: _,
        ignore_fixpoints: _,
        ignore_environments: _,
        compare_annotations: _,
      }: settings,
    )
    : bool =>
  !type_alpha
  && !exp_alpha
  && Option.is_none(use_expr_wildcards)
  && Option.is_none(free_var_handler)
  && Option.is_none(env1)
  && Option.is_none(env2);

/* Given `answers`, each pair of expressions met on the way is looked up there
   first, and its answer kept there. Only for settings that are context free. */
let equality_keeping =
    (
      answers: option(answers),
      {
        type_alpha,
        exp_alpha,
        ignore_parens,
        ignore_projectors,
        ignore_ascriptions,
        ignore_dynamic_errors,
        ignore_function_types,
        ignore_constructor_types,
        sums_as_maps,
        ignore_function_names,
        ignore_explicit_unlabelling,
        closures_by_id,
        ignore_environments,
        ignore_filters,
        compare_annotations,
        ignore_unknown_provenance,
        use_expr_wildcards,
        ignore_fixpoints,
        free_var_handler,
        env1,
        env2,
      } as settings: settings,
    )
    : equality => {
  if (Option.is_some(answers) && !is_context_free(settings)) {
    failwith("Equality: these settings have no answers to keep");
  };
  if (!closures_by_id) {
    failwith("full closure equality has not been implemented yet");
  } else {
    ();
  };

  let differs: 'a. (IdTagged.t('a), IdTagged.t('a)) => bool = (x, y) =>
    compare_annotations && !IdTagged.same_annotation_entry(x, y);

  let rec exp =
          (
            alphas_exp: Alphas.t(string),
            alphas_typ: Alphas.t(TyVar.t),
            e1: Exp.t,
            e2: Exp.t,
          )
          : bool =>
    switch (answers) {
    | None => exp_forms(alphas_exp, alphas_typ, e1, e2)
    | Some(answers) =>
      if (phys_equal(e1, e2)) {
        true;
      } else {
        let id = IdTagged.rep_id(e1);
        switch (Hashtbl.find(answers, id)) {
        | Some((a, b, answer)) when phys_equal(a, e1) && phys_equal(b, e2) => answer
        | Some(_)
        | None =>
          let answer = exp_forms(alphas_exp, alphas_typ, e1, e2);
          Hashtbl.set(answers, ~key=id, ~data=(e1, e2, answer));
          answer;
        };
      }
    }
  and exp_forms =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        e1: Exp.t,
        e2: Exp.t,
      )
      : bool => {
    let exp' = exp(alphas_exp, alphas_typ);
    let pat' = pat(alphas_exp, alphas_typ);
    let typ' = typ(alphas_exp, alphas_typ);
    let filter' = filter(alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    let mod' = mod_(alphas_exp, alphas_typ);
    switch (e1 |> Annotated.term_of, e2 |> Annotated.term_of) {
    | _ when differs(e1, e2) => false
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
          ignore_environments
          || (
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
      /* Which names function sugar binds where shows once it is written with
         `fun`. Without alpha equivalence the two are told apart, and names
         are compared as they are, so where they are bound does not matter. */
      let desugar = (p, e) => exp_alpha ? SugaredLet.desugar(p, e) : (p, e);
      let (p1, e1) = desugar(p1, e1);
      let (p2, e3) = desugar(p2, e3);
      switch (pat'(p1, p2)) {
      | Some(alphas_exp') =>
        exp(alphas_exp, alphas_typ, e1, e3)
        && exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e2, e4)
      | None => false
      };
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
    | (TypFun(tp1, e1, f1), TypFun(tp2, e2, f2)) =>
      switch (tpat(tp1, tp2)) {
      | Some(alphas_typ') =>
        exp(alphas_exp, Alphas.combine(alphas_typ', alphas_typ), e1, e2)
        && (ignore_function_names || Option.equal(String.equal, f1, f2))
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
    | (Closure(_, e1), Closure(_, e2)) when ignore_environments =>
      exp'(e1, e2)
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
    | (LabelLit(l1), LabelLit(l2)) => String.equal(l1, l2)
    | (LabelLit(_), _) => false
    | (LivelitName(s1), LivelitName(s2)) => String.equal(s1, s2)
    | (LivelitName(_), _) => false
    | (Tuple(xs1), Tuple(xs2)) when List.length(xs1) == List.length(xs2) =>
      List.equal(tuple_entry(alphas_exp, alphas_typ, exp'), xs1, xs2)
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
      exp'(e1, e2)
      && List.equal(tuple_entry(alphas_exp, alphas_typ, exp'), es1, es2)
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
    | (Dot(e1, l1), Dot(e2, l2)) =>
      exp'(e1, e2) && label(alphas_exp, alphas_typ, l1, l2)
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
      List.length(items1) == List.length(items2)
      && List.for_all2_exn(items1, items2, ~f=mod')
    | (Module(_), _) => false
    | (ModuleExp(mp1, def1, body1), ModuleExp(mp2, def2, body2)) =>
      switch (mpat(alphas_exp, alphas_typ, mp1, mp2)) {
      | Some(alphas_exp') =>
        exp'(def1, def2)
        && exp(
             Alphas.combine(alphas_exp', alphas_exp),
             alphas_typ,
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
  /* ModLet and SigLet names become labels, so they compare literally:
     `pat` without alpha-renaming. */
  and pat_names_equal =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        p1: Pat.t,
        p2: Pat.t,
      )
      : bool =>
    Option.is_some(
      pat_with(~exp_alpha=false, alphas_exp, alphas_typ, p1, p2),
    )
  and mod_ =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        m1: TermBase.Mod.t,
        m2: TermBase.Mod.t,
      )
      : bool => {
    let exp' = exp(alphas_exp, alphas_typ);
    let typ' = typ(alphas_exp, alphas_typ);
    let tpat' = (tp1, tp2) => Option.is_some(tpat(tp1, tp2));
    let any' = any(alphas_exp, alphas_typ);
    let mpat' = (mp1, mp2) =>
      Option.is_some(mpat(alphas_exp, alphas_typ, mp1, mp2));
    switch (m1 |> Annotated.term_of, m2 |> Annotated.term_of) {
    | _ when differs(m1, m2) => false
    | (EmptyHole, EmptyHole) => true
    | (EmptyHole, _) => false
    | (Invalid(s1), Invalid(s2)) => String.equal(s1, s2)
    | (Invalid(_), _) => false
    | (MultiHole(xs1), MultiHole(xs2)) =>
      List.length(xs1) == List.length(xs2)
      && List.for_all2_exn(xs1, xs2, ~f=any')
    | (MultiHole(_), _) => false
    /* ModLet pattern names become labels (like labeled tuples),
       so compare literally, not with alpha-equiv. */
    | (ModLet(p1, e1), ModLet(p2, e2)) =>
      pat_names_equal(alphas_exp, alphas_typ, p1, p2) && exp'(e1, e2)
    | (ModLet(_, _), _) => false
    | (ModType(tp1, t1), ModType(tp2, t2)) =>
      tpat'(tp1, tp2) && typ'(t1, t2)
    | (ModType(_, _), _) => false
    | (ModExp(e1), ModExp(e2)) => exp'(e1, e2)
    | (ModExp(_), _) => false
    | (ModuleMod(mp1, e1), ModuleMod(mp2, e2)) =>
      mpat'(mp1, mp2) && exp'(e1, e2)
    | (ModuleMod(_, _), _) => false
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
    | _ when differs(p1, p2) => None
    // Wrappers when ignored: unwrap.
    | (Parens(x), _) when ignore_parens => pat'(x, p2)
    | (_, Parens(x)) when ignore_parens => pat'(p1, x)
    | (Projector(_, x), _) when ignore_projectors => pat'(x, p2)
    | (_, Projector(_, x)) when ignore_projectors => pat'(p1, x)
    | (Asc(x, _), _) when ignore_ascriptions => pat'(x, p2)
    | (_, Asc(x, _)) when ignore_ascriptions => pat'(p1, x)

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
    | (LabelLit(l1), LabelLit(l2)) when String.equal(l1, l2) =>
      Some(Alphas.empty)
    | (LabelLit(_), _) => None
    | (Tuple(xs1), Tuple(xs2)) when List.length(xs1) == List.length(xs2) =>
      OptUtil.fold_left_opt(
        (alphas, (x, y)) =>
          /* the values bind; the labels only have to agree */
          tuple_entry(alphas_exp, alphas_typ, (_, _) => true, x, y)
            ? pat'(TupleEntry.value(x), TupleEntry.value(y))
              |> Option.map(~f=Alphas.combine(_, alphas))
            : None,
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
    | (Ap(p1, p2), Ap(p3, p4)) =>
      open OptUtil.Syntax;
      let* alphas1 = pat'(p1, p3);
      let* alphas2 = pat'(p2, p4);
      /* Arg binders shadow head binders, so `x(x)` ≈ `x(x')` in the body. */
      Some(Alphas.combine(alphas2, alphas1));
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
    | _ when differs(t1, t2) => false
    // Wrappers when ignored: unwrap.
    | (Parens(x), _) when ignore_parens => typ'(x, t2)
    | (_, Parens(x)) when ignore_parens => typ'(t1, x)
    | (Projector(_, x), _) when ignore_projectors => typ'(x, t2)
    | (_, Projector(_, x)) when ignore_projectors => typ'(t1, x)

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
      List.equal(
        (ty1, ty2) =>
          TupleEntry.both_or_neither_open(ty1, ty2)
          && tuple_entry(alphas_exp, alphas_typ, typ', ty1, ty2),
        tys1,
        tys2,
      )
    | (Prod(_), _) => false
    | (Arrow(t11, t12), Arrow(t21, t22)) =>
      typ'(t11, t21) && typ'(t12, t22)
    | (Arrow(_, _), _) => false
    | (Sum(variants1), Sum(variants2)) =>
      /* Does not normalize the types. A leading plus is no part of what the
         type means, but it shows. */
      (
        !compare_annotations
        || Bool.equal(has_leading_plus(t1), has_leading_plus(t2))
      )
      && (
        sums_as_maps
          ? ConstructorMap.equal(typ', variants1, variants2)
          : ConstructorMap.equal_ordered(typ', variants1, variants2)
      )
    | (Sum(_), _) => false
    | (ProdProjection(t1, l1), ProdProjection(t2, l2)) =>
      typ'(t1, t2) && label(alphas_exp, alphas_typ, l1, l2)
    | (ProdProjection(_), _) => false
    | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
      typ'(t1, t1') && typ'(t2, t2')
    | (ProdExtension(_), _) => false
    | (ProofOf(e1), ProofOf(e2)) => exp'(e1, e2)
    | (ProofOf(_), _) => false
    | (Sig(items1), Sig(items2)) =>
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
    let tpat' = (tp1, tp2) => Option.is_some(tpat(tp1, tp2));
    let any' = any(alphas_exp, alphas_typ);
    switch (s1 |> Annotated.term_of, s2 |> Annotated.term_of) {
    | _ when differs(s1, s2) => false
    | (EmptyHole, EmptyHole) => true
    | (EmptyHole, _) => false
    | (Invalid(s1), Invalid(s2)) => String.equal(s1, s2)
    | (Invalid(_), _) => false
    | (MultiHole(xs1), MultiHole(xs2)) =>
      List.length(xs1) == List.length(xs2)
      && List.for_all2_exn(xs1, xs2, ~f=any')
    | (MultiHole(_), _) => false
    /* SigLet names become labels, like ModLet */
    | (SigLet(p1), SigLet(p2)) =>
      pat_names_equal(alphas_exp, alphas_typ, p1, p2)
    | (SigLet(_), _) => false
    | (SigType(tp1, t1), SigType(tp2, t2)) =>
      tpat'(tp1, tp2) && typ'(t1, t2)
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
    | _ when differs(mp1, mp2) => None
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
  /* With ignore_explicit_unlabelling, `_ = e` equals plain `e` */
  and tuple_entry
      :
          'e.
          (
            Alphas.t(string),
            Alphas.t(TyVar.t),
            ('e, 'e) => bool,
            Grammar.tuple_entry(IdTagged.IdTag.t, 'e),
            Grammar.tuple_entry(IdTagged.IdTag.t, 'e)
          ) =>
          bool
         =
      (alphas_exp, alphas_typ, value, entry1, entry2) => {
    let normalize =
      fun
      | Grammar.Labeled(_, { term: ExplicitNonlabel, _ }, v)
          when ignore_explicit_unlabelling =>
        Grammar.Unlabeled(v)
      | Labeled(
          _,
          {
            term:
              ExplicitNonlabel | Label(_) | Invalid(_) | EmptyHole |
              MultiHole(_),
            _,
          },
          _,
        ) as entry
      | Unlabeled(_) as entry => entry;
    switch (normalize(entry1), normalize(entry2)) {
    | (Labeled(_, l1, v1), Labeled(_, l2, v2)) =>
      label(alphas_exp, alphas_typ, l1, l2) && value(v1, v2)
    | (Labeled(_), _) => false
    | (Unlabeled(v1), Unlabeled(v2)) => value(v1, v2)
    | (Unlabeled(_), _) => false
    };
  }
  and label =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        l1: TermBase.Label.t,
        l2: TermBase.Label.t,
      )
      : bool => {
    switch (l1 |> Annotated.term_of, l2 |> Annotated.term_of) {
    | _ when differs(l1, l2) => false
    | (
        EmptyHole | Invalid(_) | MultiHole(_),
        EmptyHole | Invalid(_) | MultiHole(_),
      )
        when ignore_unknown_provenance =>
      true
    | (Label(s1), Label(s2)) => String.equal(s1, s2)
    | (Label(_), _) => false
    | (ExplicitNonlabel, ExplicitNonlabel) => true
    | (ExplicitNonlabel, _) => false
    | (EmptyHole, EmptyHole) => true
    | (EmptyHole, _) => false
    | (Invalid(s1), Invalid(s2)) => String.equal(s1, s2)
    | (Invalid(_), _) => false
    | (MultiHole(xs1), MultiHole(xs2)) =>
      List.length(xs1) == List.length(xs2)
      && List.for_all2_exn(xs1, xs2, ~f=any(alphas_exp, alphas_typ))
    | (MultiHole(_), _) => false
    };
  }
  and tpat = (tp1: TPat.t, tp2: TPat.t): option(Alphas.t(TyVar.t)) => {
    switch (tp1 |> Annotated.term_of, tp2 |> Annotated.term_of) {
    | _ when differs(tp1, tp2) => None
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
          && List.equal(any(Alphas.empty, Alphas.empty), xs1, xs2) =>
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
    | _ when differs(r1, r2) => false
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
        when List.length(xs1) == List.length(xs2) =>
      List.equal(any(alphas_exp, alphas_typ), xs1, xs2)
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
    | (Label(l1), Label(l2)) => label(alphas_exp, alphas_typ, l1, l2)
    | (Label(_), _) => false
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

let equality = (settings: settings): equality =>
  equality_keeping(None, settings);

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
  sums_as_maps: false,
  ignore_function_names: false,
  ignore_explicit_unlabelling: false,
  closures_by_id: true,
  ignore_environments: false,
  ignore_filters: false,
  compare_annotations: false,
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
  sums_as_maps: true,
  ignore_function_names: true,
  ignore_explicit_unlabelling: true,
  closures_by_id: true, // Ideally substitute all closures before using semantic equality
  ignore_environments: false,
  ignore_filters: true,
  compare_annotations: false,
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

type visit = {
  visit:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a),

};

/* Visits every IdTagged node of any term sort, in order. ~f_exp, if given, is
   for the expressions, and ~f_typ for the types. */
let visit_annotated =
    (~f_exp=?, ~f_typ=?, { visit }: visit, any: Any.t): unit => {
  let f_typ = Option.value(f_typ, ~default=visit);
  let f_any = (continue, a: Any.t) =>
    switch (a) {
    | Drv(d) =>
      let _ =
        DrvTermBase.Any.map_term(
          ~f_exp=visit,
          ~f_pat=visit,
          ~f_typ=visit,
          ~f_tpat=visit,
          d,
        );
      a;
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
    | Any () => continue(a)
    };
  let _ =
    TermBase.Any.map_term(
      ~f_exp=Option.value(f_exp, ~default=visit),
      ~f_pat=visit,
      ~f_typ,
      ~f_tpat=visit,
      ~f_rul=visit,
      ~f_mod=visit,
      ~f_sig=visit,
      ~f_mpat=visit,
      ~f_label=visit,
      ~f_any,
      any,
    );
  ();
};

let typ_annotation_entry = (t: Typ.t): IdTagged.annotation_entry =>
  IdTagged.annotation_entry_of(~leading_plus=has_leading_plus(t), t);

/* In-order trace of what printing reads of annotations
   (IdTagged.annotation_entry) across every IdTagged node of any term sort.
   Paired with structural equality (which guarantees aligned structure),
   comparing traces detects lexeme-only edits (e.g. @@ -> @@@) and
   tile-completion-only edits (e.g. typing `)` in `Water(5`, `[x`, `[Int`)
   for every sort. */
let annotation_trace = (any: Any.t): list(IdTagged.annotation_entry) => {
  let acc = ref([]);
  let visit = (continue, t) => {
    acc := [IdTagged.annotation_entry_of(t), ...acc^];
    continue(t);
  };
  let f_typ = (continue, t: Typ.t) => {
    acc := [typ_annotation_entry(t), ...acc^];
    continue(t);
  };
  visit_annotated(~f_typ, { visit: visit }, any);
  acc^;
};

/* Annotation traces for comparing many expressions that lie in one another. The
   trace of an expression has that of each expression inside it as a part, so
   one walk gives them all. */
module TraceParts = {
  type trace = array(IdTagged.annotation_entry);
  type part = {
    /* filled in when the walk is over */
    trace: ref(trace),
    start: int,
    length: int,
  };

  /* The parts found so far, found again as `answers` are. */
  type table = Hashtbl.t(Id.t, (Exp.t, part));

  let walk = (parts: table, e: Exp.t): part => {
    let trace = ref([||]);
    let entries = ref([]);
    let length = ref(0);
    let visit = (continue, t) => {
      entries := [IdTagged.annotation_entry_of(t), ...entries^];
      incr(length);
      continue(t);
    };
    let f_typ = (continue, t: Typ.t) => {
      entries := [typ_annotation_entry(t), ...entries^];
      incr(length);
      continue(t);
    };
    let f_exp = (continue, e: Exp.t): Exp.t => {
      let start = length^;
      let result = visit(continue, e);
      let part = {
        trace,
        start,
        length: length^ - start,
      };
      Hashtbl.set(parts, ~key=IdTagged.rep_id(e), ~data=(e, part));
      result;
    };
    visit_annotated(~f_exp, ~f_typ, { visit: visit }, Exp(e));
    trace := Array.of_list_rev(entries^);
    {
      trace,
      start: 0,
      length: length^,
    };
  };

  let of_exp = (parts: table, e: Exp.t): part =>
    switch (Hashtbl.find(parts, IdTagged.rep_id(e))) {
    | Some((e', part)) when phys_equal(e', e) => part
    | Some(_)
    | None => walk(parts, e)
    };

  /* That entries `from` to `until` (not included) of `left` equal those of
     `right`, which are `offset` further on. */
  type agreement = {
    left: ref(trace),
    right: ref(trace),
    offset: int,
    from: int,
    until: int,
  };

  /* Compares two parts, given the agreement last found: parts of parts
     compared before are not gone through again. */
  let equal = (known: ref(option(agreement)), a: part, b: part): bool => {
    let offset = b.start - a.start;
    let stop = a.start + a.length;
    let rec agree_until = i =>
      i < stop
      && IdTagged.IdTag.equal_annotation_entry(
           a.trace^[i],
           b.trace^[i + offset],
         )
        ? agree_until(i + 1) : i;
    a.length == b.length
    && {
      let (from, start) =
        switch (known^) {
        | Some({ left, right, offset: known_offset, from, until })
            when
              phys_equal(left, a.trace)
              && phys_equal(right, b.trace)
              && known_offset == offset
              && from <= a.start
              && a.start <= until => (
            from,
            until,
          )
        | Some(_)
        | None => (a.start, a.start)
        };
      let until = agree_until(start);
      known :=
        Some({
          left: a.trace,
          right: b.trace,
          offset,
          from,
          until,
        });
      until >= stop;
    };
  };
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

/* The same for expressions, by a function that keeps what it finds: comparing
   two expressions, and then parts of them with one another, compares each part
   once. It holds on to all it has compared, so make one for each batch of
   comparisons that overlap. The settings must be context free. */
let exp_with_annotations_remembering =
    (settings: settings): ((Exp.t, Exp.t) => bool) => {
  let table = () => Hashtbl.create((module Id.Key));
  let eq = equality_keeping(Some(table()), settings).exp;
  /* One for each side, as an expression and its older version share ids. */
  let (left, right) = (table(), table());
  let known = ref(None);
  (a, b) =>
    phys_equal(a, b)
    || eq(a, b)
    && TraceParts.(equal(known, of_exp(left, a), of_exp(right, b)));
};

let syntactic_with_annotations =
  equality({
    ...syntactic_settings,
    compare_annotations: true,
  });
let semantic_with_annotations = with_annotations(semantic);
