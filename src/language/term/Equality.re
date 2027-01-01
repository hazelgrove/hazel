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
   ([IdTagged.annotation_entry]) is compared here, as [same_annotations] does
   not look inside a quote. Not [Drv.Any.eq], which rule checking uses: it
   compares holes by id and renames [rec] binders. */
let drv_equal = (d1: Drv.Any.t, d2: Drv.Any.t): bool =>
  DrvGrammar.equal_any_t(
    (a, b) =>
      IdTagged.IdTag.(
        equal_annotation_entry(
          annotation_entry_of(~leading_plus=false, a),
          annotation_entry_of(~leading_plus=false, b),
        )
      ),
    d1,
    d2,
  );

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

/* The names that they quote are variables of the expression around. */
let drv_equal_under = (alphas, d1: Drv.Any.t, d2: Drv.Any.t): bool =>
  switch (alphas) {
  | [] => drv_equal(d1, d2)
  | [_, ..._] =>
    let same_name = (x, y) =>
      switch (Alphas.are_alpha_equiv(~equal=String.equal, x, y, alphas)) {
      | Equiv => true
      | NotEquiv => false
      | Free => String.equal(x, y)
      };
    let without_names = Drv.Any.map_quoted(_ => DrvTermBase.Name("$"));
    List.equal(
      same_name,
      Drv.Any.quoted_names(d1),
      Drv.Any.quoted_names(d2),
    )
    && drv_equal(without_names(d1), without_names(d2));
  };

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
  /* A list literal's element type, which only an elaborated or evaluated
     list carries. */
  ignore_list_types: bool,
  /* What a sum type means: a map from constructors, whose entries have no
     order, and of several for one constructor only the first counts. Without
     this, all the entries as they are written. */
  sums_as_maps: bool,
  ignore_function_names: bool,
  ignore_explicit_unlabelling: bool, // an entry `_ = e` ≈ the entry `e`
  /* Compare a type application with deferred slots (`T(String, _)`) as
     the type function it is (`abs d -> T(String, d)`; see
     `TypDeferral`). Only meaningful with [type_alpha]. */
  expand_deferred_type_args: bool,
  closures_by_id: bool, /* Currently "false" option is not implemented.
                           compares closures by their IDs to save time
                           traversing through massive closures */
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

/* The comparisons made so far, and their answers: for each term, those with it
   on the left. PhysMemo keeps them under the term itself, not its id, and an
   answer counts only for the very two terms compared. Terms do not change, so
   it stays right. It must also be the same wherever the two occur, which is so
   with `syntactic_with_annotations_settings`, the only ones used with a
   memory: with alpha-equivalence it would depend on the binders around them. */
type answers('a) = PhysMemo.t('a, ref(list(('a, bool))));

type memory = {
  exps: answers(Exp.t),
  typs: answers(Typ.t),
  suffixes: answers(list(TermBase.Mod.t)),
};

let answers_for = (answers: answers('a), a: 'a): ref(list(('a, bool))) =>
  PhysMemo.find_or_add(answers, a, ~compute=() => ref([]));

let recall = (answers: ref(list(('a, bool))), b: 'a): option(bool) =>
  List.find_map(answers^, ~f=((b', answer)) =>
    phys_equal(b', b) ? Some(answer) : None
  );

let note = (answers: ref(list(('a, bool))), b: 'a, answer: bool): bool => {
  answers := [(b, answer), ...answers^];
  answer;
};

/* Whether two types were written by the same names (`Age` and `Size` are shown,
   though both are `Int`), where [same] compares the types in a name. */
let same_names = (same: (Typ.t, Typ.t) => bool, t1: Typ.t, t2: Typ.t): bool =>
  switch (IdTagged.names(t1), IdTagged.names(t2)) {
  | (Names(xs), Names(ys)) =>
    List.equal(
      (a: IdTagged.IdTag.called, b: IdTagged.IdTag.called) =>
        same(a.name, b.name) && List.equal(same, a.args, b.args),
      xs,
      ys,
    )
  | (Disagree(xs), Disagree(ys)) => List.equal(same, xs, ys)
  | (Names(_), Disagree(_))
  | (Disagree(_), Names(_)) => false
  };

let has_leading_plus = (t: Typ.t): bool =>
  switch (Typ.written_term(t)) {
  | Sum(variants) =>
    ConstructorMap.has_leading_plus(~ids=Typ.ids(t), variants)
  /* airtight: a leading plus is a sum type's */
  | _ => false
  };

/* With `memory`, each pair of expressions, types or module tails is compared once. */
let equality_with =
    (
      ~evaluation=false,
      ~targets=Id.Map.empty,
      memory: option(memory),
      {
        type_alpha,
        exp_alpha,
        ignore_parens,
        ignore_projectors,
        ignore_ascriptions,
        ignore_dynamic_errors,
        ignore_function_types,
        ignore_constructor_types,
        ignore_list_types,
        sums_as_maps,
        ignore_function_names,
        ignore_explicit_unlabelling,
        expand_deferred_type_args,
        closures_by_id,
        ignore_filters,
        compare_annotations,
        ignore_unknown_provenance,
        use_expr_wildcards,
        ignore_fixpoints,
        free_var_handler,
        env1,
        env2,
      }: settings,
    )
    : equality => {
  if (!closures_by_id) {
    failwith("full closure equality has not been implemented yet");
  } else {
    ();
  };

  /* For each type, one it was found equal to, by the objects. A type that many
     casts and lists hold is one object at all of them (StaticsBase.embedded_typ),
     so two programs that hold it are compared in it once. */
  let found_equal: ObjectTable.t(Typ.t, Typ.t) = ObjectTable.create();
  /* `compare()`, which says whether two types are equal, unless they are one
     object or were found equal before. That must not depend on where they are:
     both expressions and module paths can refer to a term binder. */
  let independent = (alphas_exp, t) =>
    !TermBase.holds_other_terms(t)
    && (List.is_empty(alphas_exp) || !TypWalk.has_module_path(t));
  let equal_objects =
      (
        alphas_exp,
        alphas_typ: Alphas.t(TyVar.t),
        t1: Typ.t,
        t2: Typ.t,
        compare,
      ) =>
    if (List.for_all(alphas_typ, ~f=((x, y)) => TyVar.equal(x, y))
        && independent(alphas_exp, t1)) {
      phys_equal(t1, t2)
      || Option.exists(
           ObjectTable.find(found_equal, t1),
           ~f=phys_equal(t2),
         )
      || {
        let equal = compare();
        if (equal) {
          ObjectTable.set(found_equal, t1, t2);
        };
        equal;
      };
    } else {
      compare();
    };
  let differs: 'a. (IdTagged.t('a), IdTagged.t('a)) => bool = (x, y) =>
    compare_annotations && !IdTagged.same_annotation_entry(x, y);
  /* Probe all samples even a literal with no placed probe. A hit on
     its parent would replay the sample at the previous tile. Only
     compare sites the current evaluation actually samples, since
     lowering can give fresh ids to inserted terms on every check. */
  let sampling = !Id.Map.is_empty(targets);
  let moved_sample = (previous, current) =>
    sampling
    && !Id.equal(IdTagged.rep_id(previous), IdTagged.rep_id(current))
    && Id.Map.mem(targets, IdTagged.rep_id(current));
  let differently_called = (same: (Typ.t, Typ.t) => bool, t1: Typ.t, t2) =>
    compare_annotations && !same_names(same, t1, t2);

  /* Type labels cannot be renamed. Even a later one can shadow a
     renamed variable in an earlier equation. */
  let labels = (alphas, heads) =>
    type_alpha && !List.is_empty(alphas)
      ? List.map(TPat.alias_names(heads()), ~f=x => (x, x)) : Alphas.empty;

  /* As for module suffixes, each pair on the way to the last comparison
     has its answer. A nested operand starts its own list of pairs. */
  let rec exp = (alphas_exp, alphas_typ, e1, e2) => {
    let pending = ref([]);
    let equal = compare(pending, alphas_exp, alphas_typ, e1, e2);
    List.iter(pending^, ~f=((answers, e2)) =>
      ignore(note(answers, e2, equal))
    );
    equal;
  }
  and compare = (pending, alphas_exp, alphas_typ, e1, e2) =>
    switch (memory) {
    | None => exp_forms(pending, alphas_exp, alphas_typ, e1, e2)
    | Some(_) when phys_equal(e1, e2) => true
    | Some({ exps, _ }) =>
      let answers = answers_for(exps, e1);
      switch (recall(answers, e2)) {
      | Some(answer) => answer
      | None =>
        pending := [(answers, e2), ...pending^];
        exp_forms(pending, alphas_exp, alphas_typ, e1, e2);
      };
    }
  and exp_forms = (pending, alphas_exp, alphas_typ, e1: Exp.t, e2: Exp.t) => {
    let exp' = exp(alphas_exp, alphas_typ);
    let pat' = pat(alphas_exp, alphas_typ);
    let typ' = typ(alphas_exp, alphas_typ);
    let filter' = filter(alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    switch (e1 |> Annotated.term_of, e2 |> Annotated.term_of) {
    | _ when differs(e1, e2) || moved_sample(e1, e2) => false
    /* EvaluatorState records tests and theorems at their own tile,
       and call frames at the application and definition. Repasting the
       same text moves those observations. Comparing every id would also
       invalidate unchanged modules on the fresh ids in their lowering. */
    | (
        Test(_) | HintedTest(_) | Theorem(_) | Ap(_) | TypAp(_) | Fun(_) |
        TypFun(_),
        _,
      )
        when
          evaluation && !Id.equal(IdTagged.rep_id(e1), IdTagged.rep_id(e2)) =>
      false
    // Wrappers when ignored: unwrap. These cases must come first.
    | (DynamicErrorHole(x, _), _) when ignore_dynamic_errors =>
      compare(pending, alphas_exp, alphas_typ, x, e2)
    | (_, DynamicErrorHole(x, _)) when ignore_dynamic_errors =>
      compare(pending, alphas_exp, alphas_typ, e1, x)
    | (Parens(x), _) when ignore_parens =>
      compare(pending, alphas_exp, alphas_typ, x, e2)
    | (_, Parens(x)) when ignore_parens =>
      compare(pending, alphas_exp, alphas_typ, e1, x)
    | (Projector(_, x), _) when ignore_projectors =>
      compare(pending, alphas_exp, alphas_typ, x, e2)
    | (_, Projector(_, x)) when ignore_projectors =>
      compare(pending, alphas_exp, alphas_typ, e1, x)
    | (Asc(x, _), _) when ignore_ascriptions =>
      compare(pending, alphas_exp, alphas_typ, x, e2)
    | (_, Asc(x, _)) when ignore_ascriptions =>
      compare(pending, alphas_exp, alphas_typ, e1, x)
    | (Filter(_, x), _) when ignore_filters =>
      compare(pending, alphas_exp, alphas_typ, x, e2)
    | (_, Filter(_, x)) when ignore_filters =>
      compare(pending, alphas_exp, alphas_typ, e1, x)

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
      InvalidOperationError.equal(err1, err2)
      && compare(pending, alphas_exp, alphas_typ, x, y)
    | (DynamicErrorHole(_), _) => false
    | (Parens(x), Parens(y)) =>
      compare(pending, alphas_exp, alphas_typ, x, y)
    | (Parens(_), _) => false
    | (Projector(d1, x), Projector(d2, y)) =>
      Grammar.equal_projector_data(d1, d2)
      && compare(pending, alphas_exp, alphas_typ, x, y)
    | (Projector(_), _) => false
    | (Asc(x, t1), Asc(y, t2)) =>
      typ'(t1, t2) && compare(pending, alphas_exp, alphas_typ, x, y)
    | (Asc(_), _) => false
    | (Filter(f1, x), Filter(f2, y)) =>
      filter'(f1, f2) && compare(pending, alphas_exp, alphas_typ, x, y)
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
      /* Which names function sugar binds where shows once it is written with
         `fun`. Without alpha equivalence the two are told apart, and names
         are compared as they are, so where they are bound does not matter. */
      let desugar = (p, e) => exp_alpha ? SugaredLet.desugar(p, e) : (p, e);
      let (p1, e1) = desugar(p1, e1);
      let (p2, e3) = desugar(p2, e3);
      switch (pat'(p1, p2)) {
      | Some(alphas_exp') =>
        exp(alphas_exp, alphas_typ, e1, e3)
        && compare(
             pending,
             Alphas.combine(alphas_exp', alphas_exp),
             alphas_typ,
             e2,
             e4,
           )
      | None => false
      };
    | (Let(_, _, _), _) => false
    | (Theorem(h1, e1, e2), Theorem(h2, e3, e4)) =>
      hyp(alphas_exp, alphas_typ, h1, h2)
      && exp(alphas_exp, alphas_typ, e1, e3)
      && compare(pending, alphas_exp, alphas_typ, e2, e4)
    | (Theorem(_, _, _), _) => false

    // Forms with type binders
    | (TypFun(tp1, e1, f1), TypFun(tp2, e2, f2)) =>
      switch (tpat(~type_alpha, tp1, tp2)) {
      | Some(alphas_typ') =>
        exp(alphas_exp, Alphas.combine(alphas_typ', alphas_typ), e1, e2)
        && (ignore_function_names || Option.equal(String.equal, f1, f2))
      | None => false
      }
    | (TypFun(_, _, _), _) => false
    | (TyAlias(tp1, t1, e1), TyAlias(tp2, t2, e2)) =>
      switch (
        type_def(
          ~type_alpha,
          ~equal_to=TypWalk.visits(),
          alphas_exp,
          alphas_typ,
          (tp1, t1),
          (tp2, t2),
        )
      ) {
      | Some(alphas_typ') =>
        compare(
          pending,
          alphas_exp,
          Alphas.combine(alphas_typ', alphas_typ),
          e1,
          e2,
        )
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
    | (LabelLit(l1), LabelLit(l2)) => String.equal(l1, l2)
    | (LabelLit(_), _) => false
    | (LivelitName(s1), LivelitName(s2)) => String.equal(s1, s2)
    | (LivelitName(_), _) => false
    | (Tuple(xs1), Tuple(xs2)) when List.length(xs1) == List.length(xs2) =>
      List.equal(tuple_entry(alphas_exp, alphas_typ, exp'), xs1, xs2)
    | (Tuple(_), _) => false
    | (ListLit((xs1, t1)), ListLit((xs2, t2)))
        when List.length(xs1) == List.length(xs2) =>
      List.equal(exp', xs1, xs2) && (ignore_list_types || typ'(t1, t2))
    | (ListLit(_), _) => false
    | (Use(t1, e1), Use(t2, e2)) =>
      typ'(t1, t2) && compare(pending, alphas_exp, alphas_typ, e1, e2)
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
    | (Seq(e1, e2), Seq(e3, e4)) =>
      exp'(e1, e3) && compare(pending, alphas_exp, alphas_typ, e2, e4)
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
    | (Cons(e11, e12, t1), Cons(e21, e22, t2)) =>
      exp'(e11, e21)
      && exp'(e12, e22)
      && (ignore_list_types || typ'(t1, t2))
    | (Cons(_), _) => false
    | (ListConcat(e11, e12, t1), ListConcat(e21, e22, t2)) =>
      exp'(e11, e21)
      && exp'(e12, e22)
      && (ignore_list_types || typ'(t1, t2))
    | (ListConcat(_), _) => false
    | (Module(items1), Module(items2)) =>
      mod_items(alphas_exp, alphas_typ, items1, items2)
    | (Module(_), _) => false
    | (ModuleExp(mp1, def1, body1), ModuleExp(mp2, def2, body2)) =>
      let (mp1, def1) =
        exp_alpha ? SugaredLet.desugar_module(mp1, def1) : (mp1, def1);
      let (mp2, def2) =
        exp_alpha ? SugaredLet.desugar_module(mp2, def2) : (mp2, def2);
      switch (
        mpat(
          ~exp_alpha,
          ~equal_to=TypWalk.visits(),
          alphas_exp,
          alphas_typ,
          mp1,
          mp2,
        )
      ) {
      | Some(alphas_exp') =>
        exp'(def1, def2)
        && compare(
             pending,
             Alphas.combine(alphas_exp', alphas_exp),
             alphas_typ,
             body1,
             body2,
           )
      | None => false
      };
    | (ModuleExp(_, _, _), _) => false
    | (DrvQuote(d1, s1), DrvQuote(d2, s2)) =>
      s1 == s2 && drv_equal_under(alphas_exp, d1, d2)
    | (DrvQuote(_, _), _) => false
    };
  }
  /* A type definition `type T(a, b) = t`: [T] scopes over [t] and over what
     follows the definition, the parameters over [t] alone, where they shadow
     [T]. Gives what [T] is bound to when the two are equal.
     [type_alpha]: whether [T] may be renamed, as the parameters may whenever
     type variables may. */
  /* The head of a type declaration: `T` or `T(a, b)`. [type_alpha] governs
     whether `T` itself may be renamed; its parameters follow the enclosing
     [type_alpha] setting and are returned separately from `T` so callers
     can scope them to this declaration only. */
  and type_head =
      (~type_alpha as name_alpha: bool, tp1: TPat.t, tp2: TPat.t)
      : option((Alphas.t(TyVar.t), Alphas.t(TyVar.t))) =>
    switch (tp1 |> Annotated.term_of, tp2 |> Annotated.term_of) {
    | _ when differs(tp1, tp2) => None
    | (Parens(tp1), _) when ignore_parens =>
      type_head(~type_alpha=name_alpha, tp1, tp2)
    | (_, Parens(tp2)) when ignore_parens =>
      type_head(~type_alpha=name_alpha, tp1, tp2)
    | (Parens(tp1), Parens(tp2)) =>
      type_head(~type_alpha=name_alpha, tp1, tp2)
    | (Nonrec(a), Nonrec(b)) => type_head(~type_alpha=name_alpha, a, b)
    | (Param(name1, ps1), Param(name2, ps2)) =>
      open OptUtil.Syntax;
      let* name = tpat(~type_alpha=name_alpha, name1, name2);
      let+ params = tpats(~type_alpha, ps1, ps2);
      (name, params);
    /* Without a parameter list on both sides, the whole head is the name. */
    | (
        Nonrec(_) | Parens(_) | Param(_) | Var(_) | Tuple(_) | Invalid(_) |
        EmptyHole |
        MultiHole(_),
        _,
      ) =>
      tpat(~type_alpha=name_alpha, tp1, tp2)
      |> Option.map(~f=name => (name, Alphas.empty))
    }
  and type_def =
      (
        ~forward=Alphas.empty,
        ~type_alpha as name_alpha: bool,
        ~equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        (tp1: TPat.t, t1: Typ.t),
        (tp2: TPat.t, t2: Typ.t),
      )
      : option(Alphas.t(TyVar.t)) => {
    switch (type_head(~type_alpha=name_alpha, tp1, tp2)) {
    | Some((name, params)) =>
      let left = TPat.in_previous_scope(tp1, t1);
      let right = TPat.in_previous_scope(tp2, t2);
      let local = Alphas.combine(name, forward);
      /* A rename can turn a re-export into an ordinary alias. It still
         names the outer type only if no new local binder captures it.
         Parameters shadow those binders on both sides. */
      let captured = (side, body) =>
        List.exists(TypWalk.type_dependencies(body), ~f=x =>
          List.exists(local, ~f=b => TyVar.equal(side(b), x))
          && !List.exists(params, ~f=b => TyVar.equal(side(b), x))
        );
      let same_scope =
        switch (left, right) {
        | (true, false) => !captured(snd, t2)
        | (false, true) => !captured(fst, t1)
        | (true, true)
        | (false, false) => true
        };
      same_scope
      && typ_under(
           equal_to,
           left || right ? params : Alphas.combine(params, local),
           alphas_exp,
           alphas_typ,
           t1,
           t2,
         )
        ? Some(name) : None;
    | None => None
    };
  }
  /* The items of a module, type equations alone looking ahead. */
  and mod_items =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        items1: list(TermBase.Mod.t),
        items2: list(TermBase.Mod.t),
      )
      : bool => {
    /* The reevaluator compares the whole module, then each remaining
       suffix up to the first change. All the tails we pass through have
       the same answer, up to and including the item that differs. Keep
       the walk tail recursive, even for a long unchanged module. */
    let forward =
      labels(alphas_typ, () =>
        List.map(TermBase.module_equations(items1), ~f=fst)
      );
    let pending = ref([]);
    let rec compare = (alphas_exp, alphas_typ, xs, ys) =>
      switch (xs, ys) {
      | ([], []) => true
      | ([m1, ...rest1], [m2, ...rest2]) =>
        let known =
          switch (memory) {
          | None => None
          | Some(_) when phys_equal(xs, ys) => Some(true)
          | Some({ suffixes, _ }) =>
            let answers = answers_for(suffixes, xs);
            switch (recall(answers, ys)) {
            | Some(_) as known => known
            | None =>
              pending := [(answers, ys), ...pending^];
              None;
            };
          };
        switch (known) {
        | Some(answer) => answer
        | None =>
          switch (mod_item(~forward, alphas_exp, alphas_typ, m1, m2)) {
          | Some((alphas_exp, alphas_typ)) =>
            compare(alphas_exp, alphas_typ, rest1, rest2)
          | None => false
          }
        };
      | ([], [_, ..._])
      | ([_, ..._], []) => false
      };
    let equal = compare(alphas_exp, alphas_typ, items1, items2);
    List.iter(pending^, ~f=((answers, ys)) =>
      ignore(note(answers, ys, equal))
    );
    equal;
  }
  /* Two module items, and when they are equal the pairs in scope after them.
     The names an item binds are the module's labels as well as binders, so
     they compare literally, and are paired with themselves. */
  and mod_item =
      (
        ~forward=Alphas.empty,
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        m1: TermBase.Mod.t,
        m2: TermBase.Mod.t,
      )
      : option((Alphas.t(string), Alphas.t(TyVar.t))) => {
    let exp' = exp(alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    let binds_nothing = equal =>
      equal ? Some((alphas_exp, alphas_typ)) : None;
    let binds = (names: option(Alphas.t(string)), def1, def2) =>
      switch (names) {
      | Some(names) when exp'(def1, def2) =>
        Some((Alphas.combine(names, alphas_exp), alphas_typ))
      | Some(_)
      | None => None
      };
    let renamed = ((labels1, p1), (labels2, p2)) => {
      let label = (labels, x) =>
        Util.ListUtil.assoc_opt_by(String.equal, x, labels)
        |> Option.value(~default=x);
      pat(alphas_exp, alphas_typ, p1, p2)
      |> Option.filter(
           ~f=
             List.for_all(~f=((x1, x2)) =>
               String.equal(label(labels1, x1), label(labels2, x2))
             ),
         );
    };
    /* Compare the binder of a written item with the name of an evaluated
       one by the same pattern rules as two written binders. */
    let binds_literal = (p1, p2, e1, e2) =>
      binds(
        pat_with(
          ~exp_alpha=false,
          ~equal_to=TypWalk.visits(),
          alphas_exp,
          alphas_typ,
          p1,
          p2,
        ),
        e1,
        e2,
      );
    let term = (m: TermBase.Mod.t) =>
      (exp_alpha ? SugaredLet.desugar_item(m) : m).term;
    switch (term(m1), term(m2)) {
    | _ when differs(m1, m2) => None
    | (
        EmptyHole | MultiHole(_) | Invalid(_),
        EmptyHole | MultiHole(_) | Invalid(_),
      )
        when ignore_unknown_provenance =>
      binds_nothing(true)
    | (EmptyHole, EmptyHole) => binds_nothing(true)
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) => binds_nothing(String.equal(s1, s2))
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2)) =>
      binds_nothing(List.equal(any', xs1, xs2))
    | (MultiHole(_), _) => None
    | (ModLet(p1, e1), ModLet(p2, e2)) => binds_literal(p1, p2, e1, e2)
    | (ModVal(x, e1), ModLet(p, e2))
    | (ModLet(p, e1), ModVal(x, e2)) =>
      binds_literal(TempGrammar.Pat.var(x), p, e1, e2)
    | (ModVal(x, e1), ModuleMod(mp, e2))
    | (ModuleMod(mp, e1), ModVal(x, e2)) =>
      binds_literal(TempGrammar.Pat.var(x), MPat.to_pat(mp), e1, e2)
    | (ModVal(x1, e1), ModVal(x2, e2)) =>
      String.equal(x1, x2)
        ? binds(Some(Alphas.singleton(x1, x1)), e1, e2) : None
    /* A renamed binder compares as the member it is: under the same label. */
    | (ModRenamed(ls1, p1, e1), ModRenamed(ls2, p2, e2)) =>
      binds(renamed((ls1, p1), (ls2, p2)), e1, e2)
    | (ModRenamed(ls1, p1, e1), ModLet(p2, e2)) =>
      binds(renamed((ls1, p1), ([], p2)), e1, e2)
    | (ModLet(p1, e1), ModRenamed(ls2, p2, e2)) =>
      binds(renamed(([], p1), (ls2, p2)), e1, e2)
    | (ModRenamed(_, _, _), _) => None
    | (ModVal(_, _), _) => None
    | (ModLet(_, _), _) => None
    | (ModType(tp1, t1), ModType(tp2, t2)) =>
      type_def(
        ~forward,
        ~type_alpha=false,
        ~equal_to=TypWalk.visits(),
        alphas_exp,
        alphas_typ,
        (tp1, t1),
        (tp2, t2),
      )
      |> Option.map(~f=alphas_typ' =>
           (alphas_exp, Alphas.combine(alphas_typ', alphas_typ))
         )
    | (ModType(_, _), _) => None
    | (ModExp(e1), ModExp(e2)) => binds_nothing(exp'(e1, e2))
    | (ModExp(_), _) => None
    | (ModuleMod(mp1, e1), ModuleMod(mp2, e2)) =>
      binds(
        mpat(
          ~exp_alpha=false,
          ~equal_to=TypWalk.visits(),
          alphas_exp,
          alphas_typ,
          mp1,
          mp2,
        ),
        e1,
        e2,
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
    pat_with(
      ~exp_alpha,
      ~equal_to=TypWalk.visits(),
      alphas_exp,
      alphas_typ,
      p1,
      p2,
    )
  /* `pat`, with alpha-renaming of variables on or off. */
  and pat_with =
      (
        ~exp_alpha: bool,
        ~equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        p1: Pat.t,
        p2: Pat.t,
      )
      : option(Alphas.t(string)) => {
    let pat' = pat_with(~exp_alpha, ~equal_to, alphas_exp, alphas_typ);
    let typ' = typ_among(equal_to, alphas_exp, alphas_typ);
    let any' = any(alphas_exp, alphas_typ);
    switch (p1 |> Annotated.term_of, p2 |> Annotated.term_of) {
    | _ when differs(p1, p2) || moved_sample(p1, p2) => None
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
        when String.equal(c1, c2) && typ'(ty1, ty2) =>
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
    | (Qualified(m, l), Qualified(n, k))
        when any'(Exp(m), Exp(n)) && any'(Label(l), Label(k)) =>
      Some(Alphas.empty)
    | (Qualified(_), _) => None
    | (TypeParams(p, tp), TypeParams(q, tq))
        when any'(TPat(tp), TPat(tq)) =>
      pat'(p, q)
    | (TypeParams(_), _) => None
    | (Ap(p1, p2), Ap(p3, p4)) =>
      /* The head names a constructor and binds nothing (Pat.bindings), so
         two heads are equal by name; only the argument's binders may be
         renamed. */
      Option.is_some(
        pat_with(~exp_alpha=false, ~equal_to, alphas_exp, alphas_typ, p1, p3),
      )
        ? pat'(p2, p4) : None
    | (Ap(_, _), _) => None
    };
  }
  and typ = (alphas_exp, alphas_typ, t1, t2): bool =>
    typ_among(TypWalk.visits(), alphas_exp, alphas_typ, t1, t2)
  /* [equal_to]: what each object was found to be equal to, by TypWalk.visits. */
  and typ_among =
      (
        equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        t1: Typ.t,
        t2: Typ.t,
      )
      : bool =>
    switch (memory) {
    /* The memory answers for the very two types too, and for longer than one
       way through a type, so nothing is kept in [equal_to] beside it. */
    | Some({ typs, _ }) =>
      phys_equal(t1, t2)
      || {
        let answers = answers_for(typs, t1);
        switch (recall(answers, t2)) {
        | Some(answer) => answer
        | None =>
          note(
            answers,
            t2,
            typ_within(equal_to, alphas_exp, alphas_typ, t1, t2),
          )
        };
      }
    | None
        when TypWalk.is_long(equal_to) && !List.is_empty(TypWalk.parts(t1)) =>
      let table = TypWalk.table_for([t1, t2], equal_to);
      let equal_to_t1 =
        Option.value(ObjectTable.find(table, t1), ~default=[]);
      List.exists(equal_to_t1, ~f=phys_equal(t2))
      || typ_within(equal_to, alphas_exp, alphas_typ, t1, t2)
      && {
        ObjectTable.set(table, t1, [t2, ...equal_to_t1]);
        true;
      };
    | None => typ_within(equal_to, alphas_exp, alphas_typ, t1, t2)
    }
  /* For the scope of the names that are [bound] to each other. */
  and equal_under =
      (bound: Alphas.t(TyVar.t), equal_to: TypWalk.visits(list(Typ.t))) =>
    TypWalk.under(List.concat_map(bound, ~f=((x, y)) => [x, y]), equal_to)
  and typ_under = (equal_to, bound, alphas_exp, alphas_typ, t1, t2) =>
    typ_among(
      equal_under(bound, equal_to),
      alphas_exp,
      Alphas.combine(bound, alphas_typ),
      t1,
      t2,
    )
  and typ_within = (equal_to, alphas_exp, alphas_typ, t1, t2) => {
    /* A type hole can contain expressions. */
    let any' = any(alphas_exp, alphas_typ);
    let typ' = typ_among(equal_to, alphas_exp, alphas_typ);
    /* The name before a single dot is a value, even in a type. Use
       the correspondence of the expressions’ binders
       at the root only. Members are labels and type arguments are types. */
    /* Before name resolution a call is still a TypParamAp. Read
       just this receiver as a call. Its arguments pass through
       receiver again, except for @<...> and the type of a view. */
    let rec as_call = (p: Typ.t): Typ.t =>
      switch (Typ.written_term(p)) {
      | TypParamAp(f, arg) => Typ.with_term(p, Path(Call(f, arg)))
      | Parens(x) => Typ.with_term(p, Parens(as_call(x)))
      | Projector(data, x) => Typ.with_term(p, Projector(data, as_call(x)))
      | _ => p
      };
    let rec receiver = (p: Typ.t, q: Typ.t) =>
      switch (Typ.written_term(p), Typ.written_term(q)) {
      | (Parens(p), _) when ignore_parens => receiver(p, q)
      | (_, Parens(q)) when ignore_parens => receiver(p, q)
      | (Projector(_, p), _) when ignore_projectors => receiver(p, q)
      | (_, Projector(_, q)) when ignore_projectors => receiver(p, q)
      /* A syntactic comparison goes through typ', which also compares what is noted
         on the brackets themselves. */
      | (Parens(p), Parens(q)) when exp_alpha || type_alpha => receiver(p, q)
      | (Projector(d1, p), Projector(d2, q)) when exp_alpha || type_alpha =>
        d1 == d2 && receiver(p, q)
      | (Prod(xs), Prod(ys)) when exp_alpha || type_alpha =>
        List.equal(tuple_entry(alphas_exp, alphas_typ, receiver), xs, ys)
      | (TypTuple(xs), TypTuple(ys)) when exp_alpha || type_alpha =>
        List.equal(receiver, xs, ys)
      /* Any other receiver form is a name, nested call or non-tuple type. */
      | _ =>
        /* In syntactic comparisons both correspondences are identities.
           Do not rebuild the value correspondence for every path on
           every name of a type when checking for evaluation reuse. */
        if ((exp_alpha || type_alpha)
            && TypWalk.is_name(p)
            && TypWalk.is_name(q)) {
          let names =
            List.map(alphas_exp, ~f=((x, y)) =>
              (TyVar.of_written(x), TyVar.of_written(y))
            );
          typ_among(TypWalk.visits(), alphas_exp, names, p, q);
        } else {
          exp_alpha || type_alpha
            ? typ'(as_call(p), as_call(q)) : typ'(p, q);
        }
      };
    let under = (bound, t1, t2) =>
      typ_under(equal_to, bound, alphas_exp, alphas_typ, t1, t2);
    let tpat' = tpat(~type_alpha);
    let expanded = (ty: Typ.t): Typ.t =>
      Option.value(TypDeferral.expand_ap(ty), ~default=ty);
    switch (Typ.written_term(t1), Typ.written_term(t2)) {
    /* One object, with the same variables in scope for both. An expression in it
       can still differ from itself, by the environments. */
    | _
        when
          phys_equal(t1, t2)
          && List.is_empty(alphas_typ)
          && independent(alphas_exp, t1) =>
      true
    | _
        when
          differs(Grammar.written(t1), Grammar.written(t2))
          || differently_called(typ', t1, t2) =>
      false
    // Deferred type applications: compare the type functions they are.
    | (TypParamAp(_, a1), _)
        when expand_deferred_type_args && TypDeferral.has_deferral(a1) =>
      typ'(expanded(t1), t2)
    | (_, TypParamAp(_, a2))
        when expand_deferred_type_args && TypDeferral.has_deferral(a2) =>
      typ'(t1, expanded(t2))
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
      | Some(alphas_typ') => under(alphas_typ', t1, t2)
      | None => false
      }
    | (Rec(_, _), _) => false
    | (Poly(tp1, t1), Poly(tp2, t2)) =>
      switch (tpat'(tp1, tp2)) {
      | Some(alphas_typ') => under(alphas_typ', t1, t2)
      | None => false
      }
    | (Poly(_, _), _) => false
    | (TypAbs(tp1, t1), TypAbs(tp2, t2)) =>
      switch (tpat'(tp1, tp2)) {
      | Some(alphas_typ') => under(alphas_typ', t1, t2)
      | None => false
      }
    /* Two `TypAbs`es are paired just above, and types of unlike forms are never
       equal. */
    | (TypAbs(_, _), _) => false

    // Type variables: special case depending on alpha equivalence.
    | (Var(x), Var(y)) =>
      switch (Alphas.are_alpha_equiv(~equal=TyVar.equal, x, y, alphas_typ)) {
      | Equiv => true
      | Free => TyVar.equal(x, y)
      | NotEquiv => false
      }
    | (Var(_), _) => false
    | (TypeMember(m1), TypeMember(m2)) => Grammar.equal_member_ref(m1, m2)
    | (TypeMember(_), _) => false

    // Holes: equal if provenance is ignored
    | (Unknown(_), Unknown(_)) when ignore_unknown_provenance => true
    | (Unknown(Dynamic), Unknown(Dynamic)) => true
    | (Unknown(Dynamic), _) => false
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
    | (Unknown(Erased(a)), Unknown(Erased(b))) => typ'(a, b)
    | (Unknown(Erased(_)), _) => false
    | (Unknown(Internal), Unknown(Internal)) => true
    | (Unknown(Internal), _) => false

    // Other forms: compare.
    | (Atom(a1), Atom(a2)) => a1 == a2
    | (Atom(_), _) => false
    | (Label(l1), Label(l2)) => String.equal(l1, l2)
    | (Label(_), _) => false
    | (Deferral, Deferral) => true
    /* It has no other form to be equal to. */
    | (Deferral, _) => false
    | (List(ty1), List(ty2)) => typ'(ty1, ty2)
    | (List(_), _) => false
    | (TypParamAp(t11, t12), TypParamAp(t21, t22)) =>
      typ'(t11, t21) && typ'(t12, t22)
    /* Two applications are paired just above, and types of unlike forms are
       never equal. */
    | (TypParamAp(_, _), _) => false
    | (TypTuple(ts1), TypTuple(ts2))
        when List.length(ts1) == List.length(ts2) =>
      List.equal(typ', ts1, ts2)
    /* Only a tuple of the same width can be equal to a tuple. */
    | (TypTuple(_), _) => false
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
      /* Does not normalize the types. */
      let equal_entries =
        sums_as_maps ? ConstructorMap.equal : ConstructorMap.equal_ordered;
      equal_objects(alphas_exp, alphas_typ, t1, t2, () =>
        (
          !compare_annotations
          || Bool.equal(has_leading_plus(t1), has_leading_plus(t2))
        )
        && equal_entries(typ', variants1, variants2)
      );
    | (Sum(_), _) => false
    | (ProdProjection(t1, l1), ProdProjection(t2, l2)) =>
      typ'(t1, t2) && label(alphas_exp, alphas_typ, l1, l2)
    | (ProdProjection(_), _) => false
    | (Path(Select(p, k, l)), Path(Select(q, j, m))) =>
      Grammar.equal_selection(k, j)
      && receiver(p, q)
      && label(alphas_exp, alphas_typ, l, m)
    | (Path(Literal(a)), Path(Literal(b))) => Atom.equal(a, b)
    | (Path(Call(p, a)), Path(Call(q, b))) =>
      receiver(p, q) && receiver(a, b)
    | (Path(Instantiate(p, a)), Path(Instantiate(q, b)))
    | (Path(Narrow(p, a)), Path(Narrow(q, b))) =>
      receiver(p, q) && typ'(a, b)
    | (Path(Hidden(h)), Path(Hidden(k))) => TyVar.equal(h.name, k.name)
    | (Path(This), Path(This)) => true
    | (Path(_), _) => false
    | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
      typ'(t1, t1') && typ'(t2, t2')
    | (ProdExtension(_), _) => false
    | (Sig(Open(items1)), Sig(Open(items2))) =>
      let forward =
        labels(alphas_typ, () => TermBase.signature_heads(items1));
      sig_items(~forward, equal_to, alphas_exp, alphas_typ, items1, items2);
    | (Sig(Closed(items1)), Sig(Closed(items2))) =>
      sig_items(
        ~forward=Alphas.empty,
        equal_to,
        alphas_exp,
        alphas_typ,
        ClosedSig.items(items1),
        ClosedSig.items(items2),
      )
    | (Sig(_), _) => false
    | (DrvQuoteTy(s1), DrvQuoteTy(s2)) => s1 == s2
    | (DrvQuoteTy(_), _) => false
    };
  }
  /* The items of a signature, type equations alone looking ahead. */
  and sig_items =
      (
        ~forward,
        equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        items1: list(TermBase.Sig.t),
        items2: list(TermBase.Sig.t),
      )
      : bool =>
    switch (items1, items2) {
    | ([], []) => true
    | ([s1, ...items1], [s2, ...items2]) =>
      switch (sig_item(~forward, ~equal_to, alphas_exp, alphas_typ, s1, s2)) {
      | Some(bound) =>
        let alphas_exp =
          switch (Sig.declared_value(s1)) {
          | Some((x, _)) => [(x, x), ...alphas_exp]
          | None => alphas_exp
          };
        sig_items(
          ~forward,
          List.is_empty(bound) ? equal_to : equal_under(bound, equal_to),
          alphas_exp,
          Alphas.combine(bound, alphas_typ),
          items1,
          items2,
        );
      | None => false
      }
    | ([], [_, ..._])
    | ([_, ..._], []) => false
    }
  /* As [mod_item]. A value member keeps its label and can root a
     later module path. A row `(C(_), _)` is for two different forms, which are never equal; a
     new form is in no row until it has its own two. The names it binds to each
     other. */
  and sig_item =
      (
        ~forward=Alphas.empty,
        ~equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        s1: TermBase.Sig.t,
        s2: TermBase.Sig.t,
      )
      : option(Alphas.t(TyVar.t)) => {
    let any' = any(alphas_exp, alphas_typ);
    let binds_nothing = equal => equal ? Some(Alphas.empty) : None;
    switch (s1 |> Annotated.term_of, s2 |> Annotated.term_of) {
    | _ when differs(s1, s2) => None
    | (
        EmptyHole | MultiHole(_) | Invalid(_) | SigHole(_),
        EmptyHole | MultiHole(_) | Invalid(_) | SigHole(_),
      )
        when ignore_unknown_provenance =>
      binds_nothing(true)
    | (EmptyHole, EmptyHole) => binds_nothing(true)
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) => binds_nothing(String.equal(s1, s2))
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2)) =>
      binds_nothing(List.equal(any', xs1, xs2))
    | (MultiHole(_), _) => None
    | (SigHole(xs, a), SigHole(ys, b)) =>
      binds_nothing(
        List.equal(any', xs, ys)
        && typ_among(equal_to, alphas_exp, alphas_typ, a, b),
      )
    | (SigHole(_), _) => None
    | (SigLet(p1), SigLet(p2)) =>
      pat_with(~exp_alpha=false, ~equal_to, alphas_exp, alphas_typ, p1, p2)
      |> Option.is_some
      |> binds_nothing
    | (SigLet(_), _) => None
    | (SigType(tp1, None), SigType(tp2, None)) =>
      type_head(~type_alpha=false, tp1, tp2) |> Option.map(~f=fst)
    | (SigType(tp1, Some(t1)), SigType(tp2, Some(t2))) =>
      type_def(
        ~forward,
        ~type_alpha=false,
        ~equal_to,
        alphas_exp,
        alphas_typ,
        (tp1, t1),
        (tp2, t2),
      )
    | (SigType(_, _), _) => None
    | (SigModule(mp1), SigModule(mp2)) =>
      mpat(~exp_alpha=false, ~equal_to, alphas_exp, alphas_typ, mp1, mp2)
      |> Option.is_some
      |> binds_nothing
    | (SigModule(_), _) => None
    };
  }
  and mpat =
      (
        ~exp_alpha: bool,
        ~equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        mp1: TermBase.MPat.t,
        mp2: TermBase.MPat.t,
      )
      : option(Alphas.t(string)) => {
    let any' = any(alphas_exp, alphas_typ);
    switch (mp1 |> Annotated.term_of, mp2 |> Annotated.term_of) {
    | _ when differs(mp1, mp2) => None
    | (
        EmptyHole | MultiHole(_) | Invalid(_),
        EmptyHole | MultiHole(_) | Invalid(_),
      )
        when ignore_unknown_provenance =>
      Some(Alphas.empty)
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
    /* A module's name is a binder; with [exp_alpha] off, a member's label. */
    | (Var(v1), Var(v2)) when exp_alpha => Some(Alphas.singleton(v1, v2))
    | (Var(v1), Var(v2)) when String.equal(v1, v2) =>
      Some(Alphas.singleton(v1, v1))
    | (Var(_), _) => None
    | (Arguments(a, p), Arguments(b, q)) when any'(Pat(p), Pat(q)) =>
      mpat(~exp_alpha, ~equal_to, alphas_exp, alphas_typ, a, b)
    | (TypeParams(a, tp), TypeParams(b, tq))
        when any'(TPat(tp), TPat(tq)) =>
      mpat(~exp_alpha, ~equal_to, alphas_exp, alphas_typ, a, b)
    | (Arguments(_) | TypeParams(_), _) => None
    | (Asc(mp1, t1), Asc(mp2, t2)) =>
      switch (mpat(~exp_alpha, ~equal_to, alphas_exp, alphas_typ, mp1, mp2)) {
      | Some(alphas) when typ_among(equal_to, alphas_exp, alphas_typ, t1, t2) =>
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
  /* Fact names bind in the theorem namespace, which has no alpha renaming,
     so they compare by name. */
  and hyp =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        h1: TermBase.Hyp.t,
        h2: TermBase.Hyp.t,
      )
      : bool =>
    switch (h1 |> Annotated.term_of, h2 |> Annotated.term_of) {
    | _ when differs(h1, h2) => false
    // Holes: equal if provenance is ignored
    | (
        EmptyHole | MultiHole(_) | Invalid(_),
        EmptyHole | MultiHole(_) | Invalid(_),
      )
        when ignore_unknown_provenance =>
      true
    | (Invalid(i), Invalid(j)) => String.equal(i, j)
    | (Invalid(_), _) => false
    | (EmptyHole, EmptyHole) => true
    | (EmptyHole, _) => false
    | (MultiHole(ts), MultiHole(us)) =>
      List.equal(any(alphas_exp, alphas_typ), ts, us)
    | (MultiHole(_), _) => false
    | (Var(x1), Var(x2)) => String.equal(x1, x2)
    | (Var(_), _) => false
    }
  /* Binders side by side, later ones shadowing earlier ones. */
  and tpats =
      (~type_alpha: bool, tps1: list(TPat.t), tps2: list(TPat.t))
      : option(Alphas.t(TyVar.t)) =>
    List.length(tps1) == List.length(tps2)
      ? OptUtil.fold_left_opt(
          (alphas, (tp1, tp2)) =>
            tpat(~type_alpha, tp1, tp2)
            |> Option.map(~f=Alphas.combine(_, alphas)),
          List.zip_exn(tps1, tps2),
          Alphas.empty,
        )
      : None
  and tpat =
      (~type_alpha: bool, tp1: TPat.t, tp2: TPat.t)
      : option(Alphas.t(TyVar.t)) => {
    let tpat' = tpat(~type_alpha);
    switch (tp1 |> Annotated.term_of, tp2 |> Annotated.term_of) {
    | _ when differs(tp1, tp2) => None
    | (Parens(t1), _) when ignore_parens => tpat'(t1, tp2)
    | (_, Parens(t2)) when ignore_parens => tpat'(tp1, t2)
    | (Parens(t1), Parens(t2)) => tpat'(t1, t2)
    /* Parentheses that are not ignored match only parentheses. */
    | (Parens(_), _) => None

    // Variables: special case depending on alpha equivalence.
    | (Var(x), Var(y)) when type_alpha => Some(Alphas.singleton(x, y))
    | (Var(x), Var(y)) when TyVar.equal(x, y) =>
      Some(Alphas.singleton(x, x))
    | (Var(_), _) => None
    /* A head with parameters on its own, away from its definition
       ([type_def]), which is what scopes them. */
    | (Nonrec(a), Nonrec(b)) => tpat'(a, b)
    | (Nonrec(_), _) => None
    | (Param(h1, ps1), Param(h2, ps2)) =>
      open OptUtil.Syntax;
      let* head = tpat'(h1, h2);
      let+ params = tpats(~type_alpha, ps1, ps2);
      Alphas.combine(params, head);
    | (Param(_, _), _) => None

    | (Tuple(ts1), Tuple(ts2)) => tpats(~type_alpha, ts1, ts2)
    | (Tuple(_), _) => None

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
        when
          List.length(xs1) == List.length(xs2)
          && List.equal(any(alphas_exp, alphas_typ), xs1, xs2) =>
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
    | (TPat(tp1), TPat(tp2)) => tpat(~type_alpha, tp1, tp2) |> Option.is_some
    | (TPat(_), _) => false
    | (Mod(m1), Mod(m2)) =>
      mod_item(alphas_exp, alphas_typ, m1, m2) |> Option.is_some
    | (Mod(_), _) => false
    | (Sig(s1), Sig(s2)) =>
      sig_item(~equal_to=TypWalk.visits(), alphas_exp, alphas_typ, s1, s2)
      |> Option.is_some
    | (Sig(_), _) => false
    | (MPat(mp1), MPat(mp2)) =>
      mpat(
        ~exp_alpha,
        ~equal_to=TypWalk.visits(),
        alphas_exp,
        alphas_typ,
        mp1,
        mp2,
      )
      |> Option.is_some
    | (MPat(_), _) => false
    | (Label(l1), Label(l2)) => label(alphas_exp, alphas_typ, l1, l2)
    | (Label(_), _) => false
    | (Hyp(h1), Hyp(h2)) => hyp(alphas_exp, alphas_typ, h1, h2)
    | (Hyp(_), _) => false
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
    tpat: (tp1, tp2) => tpat(~type_alpha, tp1, tp2) |> Option.is_some,
    rul: rul(Alphas.empty, Alphas.empty),
    mod_: (m1, m2) =>
      mod_item(Alphas.empty, Alphas.empty, m1, m2) |> Option.is_some,
    sig_: (s1, s2) =>
      sig_item(~equal_to=TypWalk.visits(), Alphas.empty, Alphas.empty, s1, s2)
      |> Option.is_some,
    mpat: (mp1, mp2) =>
      mpat(
        ~exp_alpha,
        ~equal_to=TypWalk.visits(),
        Alphas.empty,
        Alphas.empty,
        mp1,
        mp2,
      )
      |> Option.is_some,
    any: any(Alphas.empty, Alphas.empty),
  };
};

let equality = (settings: settings): equality =>
  equality_with(None, settings);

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
  ignore_list_types: false,
  sums_as_maps: false,
  ignore_function_names: false,
  ignore_explicit_unlabelling: false,
  expand_deferred_type_args: false,
  closures_by_id: true,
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
  ignore_list_types: true,
  sums_as_maps: true,
  ignore_function_names: true,
  ignore_explicit_unlabelling: true,
  expand_deferred_type_args: true,
  closures_by_id: true, // Ideally substitute all closures before using semantic equality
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

let ignoring_ascriptions_settings = {
  ...semantic_settings,
  ignore_ascriptions: true,
};

let ignoring_ascriptions = equality(ignoring_ascriptions_settings);

/* Whether [ty] is made of types only (TypWalk.parts), and has no binder, label,
   signature item or expression, which have annotations of their own. */
let is_of_types = (ty: Typ.t): bool =>
  switch (Typ.written_term(ty)) {
  | Unknown(Hole(MultiHole(_)))
  | Path(_)
  | ProdProjection(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | Sig(_) => false
  | Prod(entries) =>
    List.for_all(
      entries,
      ~f=
        fun
        | Grammar.Unlabeled(_) => true
        | Labeled(_) => false,
    )
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | TypeMember(_)
  | Label(_)
  | Deferral
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Parens(_)
  | Projector(_)
  | TypParamAp(_)
  | TypTuple(_)
  | ProdExtension(_) => true
  };

/* The annotation of each node of [any], in order, down to the types in it, and
   these types; of a type, those of its own nodes and the types it is made of. */
let annotations_to_types =
    (any: Any.t): (IdTagged.annotation_trace, list(Typ.t)) => {
  let entries = ref(IdTagged.no_annotations);
  let types = ref([]);
  let f = (continue, t: IdTagged.t(_)) => {
    entries := IdTagged.trace_node(~leading_plus=false, entries^, t);
    continue(t);
  };
  let is_any = (ty: Typ.t) =>
    switch (any) {
    | Typ(whole) => phys_equal(whole, ty)
    | Exp(_)
    | Pat(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | Hyp(_)
    | MPat(_)
    | Label(_)
    | Drv(_)
    | Any () => false
    };
  let f_typ = (continue, ty: Typ.t) =>
    if (is_any(ty)) {
      entries :=
        IdTagged.trace_node(
          ~leading_plus=has_leading_plus(ty),
          entries^,
          Grammar.written(ty),
        );
      continue(ty);
    } else {
      types := [ty, ...types^];
      ty;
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
    | Hyp(_)
    | MPat(_)
    | Label(_)
    | Any () => continue(a)
    };
  /* A qualified constructor also shows the path and type arguments
     recorded in its result. They must survive an incremental edit. */
  let f_exp = (go, e: Exp.t) => {
    switch (e.term) {
    | Constructor(_, Some(Some(schema)))
        when IdTagged.IdTag.selected(e.annotation) =>
      types := [schema, ...types^]
    | _ => ()
    };
    f(go, e);
  };
  let _ =
    TermBase.Any.map_term(
      ~f_exp,
      ~f_pat=f,
      ~f_typ,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_mod=f,
      ~f_sig=f,
      ~f_mpat=f,
      ~f_hyp=f,
      ~f_label=f,
      ~f_any,
      any,
    );
  (entries^, types^);
};

/* Whether two terms that are equal are also shown alike: what only the printer
   sees of them ([IdTagged.annotation_entry]) is the same, and their types were
   written by the same names (`Age` and `Size` are shown, though both are
   `Int`). This tells an edit of a lexeme only (`@@` to `@@@`), one that only
   completes a tile (the `)` of `Water(5`, `[x`, `[Int`), and one from a name of
   a type to another. */
let same_annotations = (a: Any.t, b: Any.t): bool => {
  let same = TypWalk.visits();
  let rec go = (a: Any.t, b: Any.t) => {
    let (entries_a, types_a) = annotations_to_types(a);
    let (entries_b, types_b) = annotations_to_types(b);
    IdTagged.equal_annotation_trace(entries_a, entries_b)
    && List.equal(same_type, types_a, types_b);
  }
  and same_type = (a: Typ.t, b: Typ.t) =>
    phys_equal(a, b)
    || TypWalk.visit_pair(same, a, b, () =>
         same_names(same_in_name, a, b)
         && (
           /* The walk of [go] builds each node anew. Most types need none. */
           is_of_types(a) && is_of_types(b)
             ? IdTagged.same_annotation_entry(
                 Grammar.written(a),
                 Grammar.written(b),
               )
               && Bool.equal(has_leading_plus(a), has_leading_plus(b))
               && List.equal(same_type, TypWalk.parts(a), TypWalk.parts(b))
             : go(Typ(a), Typ(b))
         )
       )
  /* A type in a name can be one that the type itself has not, as in
     `Tag(Bool)` where `type Tag(a) = Int`. */
  and same_in_name = (a: Typ.t, b: Typ.t) =>
    phys_equal(a, b) || syntactic.typ(a, b) && same_type(a, b);
  switch (a, b) {
  | (Typ(a), Typ(b)) => same_type(a, b)
  /* Of two sorts, or of one that is no type. */
  | _ => go(a, b)
  };
};

/* Lift any Equality.equality record so that every sort also compares what only
   the printer shows ([same_annotations]).
   Recompute/caching gates comparing terms must use an annotation-aware
   equality (e.g. `fast_equal_with_annotations`) rather than annotation-blind
   structural equality. */
let with_annotations = (eq: equality): equality => {
  let lift: 'a. ('a => Any.t, ('a, 'a) => bool, 'a, 'a) => bool =
      (wrap, cmp, a, b) =>
    cmp(a, b) && same_annotations(wrap(a), wrap(b));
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

let syntactic_with_annotations_settings = {
  ...syntactic_settings,
  compare_annotations: true,
};
let syntactic_with_annotations =
  equality(syntactic_with_annotations_settings);
let memory = () =>
  Some({
    exps: PhysMemo.create(),
    typs: PhysMemo.create(),
    suffixes: PhysMemo.create(),
  });
[@for_tests]
let syntactic_with_annotations_remembering = (): equality =>
  equality_with(memory(), syntactic_with_annotations_settings);
let for_evaluation = (~remember, ~targets=?, ()): equality =>
  equality_with(
    ~evaluation=true,
    ~targets?,
    remember ? memory() : None,
    syntactic_with_annotations_settings,
  );
let semantic_with_annotations = with_annotations(semantic);
