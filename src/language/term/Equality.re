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

/* Whether every renaming in scope maps a name to itself, as when a term
   is compared with a copy of itself: then two identical subterms are
   equal. Under a real renaming (x to y) they may not be. */
let identity_alphas = (~equal: ('a, 'a) => bool, alphas: Alphas.t('a)): bool =>
  List.for_all(alphas, ~f=((a, b)) => equal(a, b));

/* ~hash_shortcut: two subterms built the same way, by their Merkle hashes
   (Util.ValueHash), are equal without being walked, and the answer for a
   pair of subterms is remembered, under identity renamings. A comparison
   of a term with a near-copy then visits only the paths to what changed,
   and asking again about any pair of subterms already compared is one
   lookup. For comparisons that are mostly of near-copies and repeat on
   subterms, like the eval worker's reuse check, which compares every
   node's elaboration with the cached one. Off when the settings carry
   environments, a free-variable handler or expression wildcards.
   Identical terms are equal under the walk too, since float literals
   compare by their bits with every NaN alike (FloatUtil.same), and
   ValueHash hashes numbers the same way, so 0.0 and -0.0 never share a
   hash. */
let equality =
    (
      ~hash_shortcut=false,
      ~annotations=false,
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
        expand_deferred_type_args,
        closures_by_id,
        ignore_filters,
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
  /* Identical terms are equal only when both sides are read alike: no
     environments to look free variables up in, no handler deciding them,
     and no wildcards (a matcher, not an equality). */
  let hash_shortcut =
    hash_shortcut
    && Option.is_none(env1)
    && Option.is_none(env2)
    && Option.is_none(free_var_handler)
    && Option.is_none(use_expr_wildcards);
  /* Without alpha-equivalence, renamings only ever pair a name with
     itself, so there is nothing to check. */
  let identity = (alphas_exp, alphas_typ) =>
    (!exp_alpha || identity_alphas(~equal=String.equal, alphas_exp))
    && (!type_alpha || identity_alphas(~equal=TyVar.equal, alphas_typ));
  let memo = hash_shortcut ? Some(Util.ValueHash.Pairs.create()) : None;
  /* ~annotations: two nodes are also equal only if their display
     annotations are (IdTagged.equal_display_annotations: the lexeme and the
     tile-completion masks), at every node of every sort, as
     Exp.fast_equal_with_annotations compares them, so a lexeme-only or
     completion-only edit tells them apart. Checked here, in the one walk and
     through its hash shortcut and memo, a comparison of two near-copies
     that differ only by ids costs one visit per node, instead of an
     annotation trace of each subterm every time it is asked about (the eval
     worker's reuse check asks about every enclosing let). */
  let lex = (a: IdTagged.t(_), b: IdTagged.t(_)): bool =>
    !annotations || IdTagged.equal_display_annotations(a, b);
  /* Unwrapping a wrapper on one side only pairs (e) with e. Under
     ~annotations they differ, as in the trace check
     (Exp.fast_equal_with_annotations): a closure's body keeps its
     parentheses, so reusing (x + 1) for x + 1 would leave them in the
     result. Same-kind wrappers are still unwrapped together. */
  let one_sided = !annotations;
  let shortcut = (walk, alphas_exp, alphas_typ, a, b): bool =>
    switch (memo) {
    | Some(memo) when identity(alphas_exp, alphas_typ) =>
      Util.ValueHash.same(a, b)
      || (
        switch (Util.ValueHash.Pairs.find(memo, a, b)) {
        | Some(r) => r
        | None =>
          let r = walk(alphas_exp, alphas_typ, a, b);
          Util.ValueHash.Pairs.add(memo, a, b, r);
          r;
        }
      )
    | Some(_)
    | None => walk(alphas_exp, alphas_typ, a, b)
    };

  let rec exp =
          (
            alphas_exp: Alphas.t(string),
            alphas_typ: Alphas.t(TyVar.t),
            e1: Exp.t,
            e2: Exp.t,
          ) =>
    shortcut(exp_lex, alphas_exp, alphas_typ, e1, e2)
  /* A node the walk is about to unwrap has its annotations checked by the
     unwrapping arm, not here: two wrappers of the same kind are unwrapped
     together and compared with each other (lex), so completing a `(` is
     seen; a wrapper on one side only is unwrapped only without
     ~annotations. Comparing here instead would pair a wrapped literal (a
     parenthesized 1, or a slider's 5) with the other side's wrapper, and
     every enclosing let would lose its reuse. These lists match the
     unwrapping arms at the top of each walk. */
  and unwraps_exp = (e: Exp.t): bool =>
    switch (e |> Annotated.term_of) {
    | DynamicErrorHole(_) => ignore_dynamic_errors
    | Parens(_) => ignore_parens
    | Projector(_) => ignore_projectors
    | Asc(_) => ignore_ascriptions
    | Filter(_) => ignore_filters
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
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
    | Closure(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => false
    }
  and exp_lex =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        e1: Exp.t,
        e2: Exp.t,
      ) =>
    (unwraps_exp(e1) || unwraps_exp(e2) || lex(e1, e2))
    && exp_walk(alphas_exp, alphas_typ, e1, e2)
  and exp_walk =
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
    /* Wrappers when ignored: unwrap, both sides together when they are
       the same wrapper (comparing their annotations), else one side (only
       without ~annotations). These cases must come first. */
    | (DynamicErrorHole(x, _), DynamicErrorHole(y, _))
        when ignore_dynamic_errors =>
      lex(e1, e2) && exp'(x, y)
    | (DynamicErrorHole(x, _), _) when ignore_dynamic_errors =>
      one_sided && exp'(x, e2)
    | (_, DynamicErrorHole(x, _)) when ignore_dynamic_errors =>
      one_sided && exp'(e1, x)
    | (Parens(x), Parens(y)) when ignore_parens => lex(e1, e2) && exp'(x, y)
    | (Parens(x), _) when ignore_parens => one_sided && exp'(x, e2)
    | (_, Parens(x)) when ignore_parens => one_sided && exp'(e1, x)
    | (Projector(_, x), Projector(_, y)) when ignore_projectors =>
      lex(e1, e2) && exp'(x, y)
    | (Projector(_, x), _) when ignore_projectors =>
      one_sided && exp'(x, e2)
    | (_, Projector(_, x)) when ignore_projectors =>
      one_sided && exp'(e1, x)
    | (Asc(x, _), Asc(y, _)) when ignore_ascriptions =>
      lex(e1, e2) && exp'(x, y)
    | (Asc(x, _), _) when ignore_ascriptions => one_sided && exp'(x, e2)
    | (_, Asc(x, _)) when ignore_ascriptions => one_sided && exp'(e1, x)
    | (Filter(_, x), Filter(_, y)) when ignore_filters =>
      lex(e1, e2) && exp'(x, y)
    | (Filter(_, x), _) when ignore_filters => one_sided && exp'(x, e2)
    | (_, Filter(_, x)) when ignore_filters => one_sided && exp'(e1, x)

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
    | (TypFun(tp1, e1, _), TypFun(tp2, e2, _)) =>
      switch (tpat(~type_alpha, tp1, tp2)) {
      | Some(alphas_typ') =>
        exp(alphas_exp, Alphas.combine(alphas_typ', alphas_typ), e1, e2)
      | None => false
      }
    | (TypFun(_, _, _), _) => false
    | (TyAlias(tp1, t1, e1), TyAlias(tp2, t2, e2)) =>
      switch (
        type_def(~type_alpha, alphas_exp, alphas_typ, (tp1, t1), (tp2, t2))
      ) {
      | Some(alphas_typ') => exp(alphas_exp, alphas_typ', e1, e2)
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
      mod_items(alphas_exp, alphas_typ, items1, items2)
    | (Module(_), _) => false
    | (ModuleExp(mp1, def1, body1), ModuleExp(mp2, def2, body2)) =>
      switch (mpat(~exp_alpha, alphas_exp, alphas_typ, mp1, mp2)) {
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
  /* A type definition `type T(a, b) = t`: [T] scopes over [t] and over what
     follows the definition, the parameters over [t] alone, where they shadow
     [T]. Gives the pairs in scope after it when the two are equal.
     [type_alpha]: whether [T] may be renamed, as the parameters may whenever
     type variables may. */
  and type_def =
      (
        ~type_alpha as name_alpha: bool,
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        (tp1: TPat.t, t1: Typ.t),
        (tp2: TPat.t, t2: Typ.t),
      )
      : option(Alphas.t(TyVar.t)) => {
    let rec head = (tp1: TPat.t, tp2: TPat.t) =>
      switch (tp1 |> Annotated.term_of, tp2 |> Annotated.term_of) {
      /* As in tpat: under ~annotations, a head's own nodes are compared
         too, and a wrapper is unwrapped on one side only without them. */
      | (Parens(x), Parens(y)) when ignore_parens =>
        lex(tp1, tp2) ? head(x, y) : None
      | (Parens(x), _) when ignore_parens => one_sided ? head(x, tp2) : None
      | (_, Parens(y)) when ignore_parens => one_sided ? head(tp1, y) : None
      | (Parens(x), Parens(y)) => lex(tp1, tp2) ? head(x, y) : None
      | (Param(name1, ps1), Param(name2, ps2)) when lex(tp1, tp2) =>
        open OptUtil.Syntax;
        let* name = tpat(~type_alpha=name_alpha, name1, name2);
        let+ params = tpats(~type_alpha, ps1, ps2);
        (name, params);
      /* Without a parameter list on both sides, the whole head is the name. */
      | (
          Parens(_) | Param(_) | Var(_) | Tuple(_) | Invalid(_) | EmptyHole |
          MultiHole(_),
          _,
        ) =>
        tpat(~type_alpha=name_alpha, tp1, tp2)
        |> Option.map(~f=name => (name, Alphas.empty))
      };
    switch (head(tp1, tp2)) {
    | Some((name, params)) =>
      let alphas_after = Alphas.combine(name, alphas_typ);
      typ(alphas_exp, Alphas.combine(params, alphas_after), t1, t2)
        ? Some(alphas_after) : None;
    | None => None
    };
  }
  /* The items of a module, each in the scope of those before it. */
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
    | ([m1, ...items1], [m2, ...items2]) =>
      switch (mod_item(alphas_exp, alphas_typ, m1, m2)) {
      | Some((alphas_exp, alphas_typ)) =>
        mod_items(alphas_exp, alphas_typ, items1, items2)
      | None => false
      }
    | ([], [_, ..._])
    | ([_, ..._], []) => false
    }
  /* Two module items, and when they are equal the pairs in scope after them.
     The names an item binds are the module's labels as well as binders, so
     they compare literally, and are paired with themselves. */
  and mod_item =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        m1: TermBase.Mod.t,
        m2: TermBase.Mod.t,
      )
      : option((Alphas.t(string), Alphas.t(TyVar.t))) =>
    lex(m1, m2) ? mod_item_walk(alphas_exp, alphas_typ, m1, m2) : None
  and mod_item_walk =
      (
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
    switch (m1 |> Annotated.term_of, m2 |> Annotated.term_of) {
    | (EmptyHole, EmptyHole) => binds_nothing(true)
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) => binds_nothing(String.equal(s1, s2))
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2)) =>
      binds_nothing(List.equal(any', xs1, xs2))
    | (MultiHole(_), _) => None
    | (ModLet(p1, e1), ModLet(p2, e2)) =>
      binds(
        pat_with(~exp_alpha=false, alphas_exp, alphas_typ, p1, p2),
        e1,
        e2,
      )
    | (ModLet(_, _), _) => None
    | (ModType(tp1, t1), ModType(tp2, t2)) =>
      type_def(
        ~type_alpha=false,
        alphas_exp,
        alphas_typ,
        (tp1, t1),
        (tp2, t2),
      )
      |> Option.map(~f=alphas_typ => (alphas_exp, alphas_typ))
    | (ModType(_, _), _) => None
    | (ModExp(e1), ModExp(e2)) => binds_nothing(exp'(e1, e2))
    | (ModExp(_), _) => None
    | (ModuleMod(mp1, e1), ModuleMod(mp2, e2)) =>
      binds(mpat(~exp_alpha=false, alphas_exp, alphas_typ, mp1, mp2), e1, e2)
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
  and unwraps_pat = (p: Pat.t): bool =>
    switch (p |> Annotated.term_of) {
    | Parens(_) => ignore_parens
    | Projector(_) => ignore_projectors
    | Asc(_) => ignore_ascriptions
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Var(_)
    | Tuple(_)
    | LabelLit(_)
    | Ap(_) => false
    }
  /* `pat`, with alpha-renaming of variables on or off. */
  and pat_with =
      (
        ~exp_alpha: bool,
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        p1: Pat.t,
        p2: Pat.t,
      )
      : option(Alphas.t(string)) =>
    unwraps_pat(p1) || unwraps_pat(p2) || lex(p1, p2)
      ? pat_walk(~exp_alpha, alphas_exp, alphas_typ, p1, p2) : None
  and pat_walk =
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
    /* Wrappers when ignored: unwrap, both sides together when they are
       the same wrapper (comparing their annotations), else one side (only
       without ~annotations). */
    | (Parens(x), Parens(y)) when ignore_parens =>
      lex(p1, p2) ? pat'(x, y) : None
    | (Parens(x), _) when ignore_parens => one_sided ? pat'(x, p2) : None
    | (_, Parens(x)) when ignore_parens => one_sided ? pat'(p1, x) : None
    | (Projector(_, x), Projector(_, y)) when ignore_projectors =>
      lex(p1, p2) ? pat'(x, y) : None
    | (Projector(_, x), _) when ignore_projectors =>
      one_sided ? pat'(x, p2) : None
    | (_, Projector(_, x)) when ignore_projectors =>
      one_sided ? pat'(p1, x) : None
    | (Asc(x, _), Asc(y, _)) when ignore_ascriptions =>
      lex(p1, p2) ? pat'(x, y) : None
    | (Asc(x, _), _) when ignore_ascriptions =>
      one_sided ? pat'(x, p2) : None
    | (_, Asc(x, _)) when ignore_ascriptions =>
      one_sided ? pat'(p1, x) : None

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
    shortcut(typ_lex(equal_to), alphas_exp, alphas_typ, t1, t2)
  and typ_lex =
      (
        equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        t1: Typ.t,
        t2: Typ.t,
      ) =>
    (unwraps_typ(t1) || unwraps_typ(t2) || lex(t1, t2))
    && typ_tabled(equal_to, alphas_exp, alphas_typ, t1, t2)
  and unwraps_typ = (t: Typ.t): bool =>
    switch (t |> Annotated.term_of) {
    | Parens(_) => ignore_parens
    | Projector(_) => ignore_projectors
    | TypParamAp(_, a) =>
      expand_deferred_type_args && TypDeferral.has_deferral(a)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | TypAbs(_)
    | TypTuple(_)
    | Deferral
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => false
    }
  /* [typ_among] past the hash shortcut and the annotations: the table of
     what each object was found equal to. */
  and typ_tabled =
      (
        equal_to: TypWalk.visits(list(Typ.t)),
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        t1: Typ.t,
        t2: Typ.t,
      )
      : bool =>
    if (TypWalk.is_long(equal_to) && !List.is_empty(TypWalk.parts(t1))) {
      let table = TypWalk.table_for([t1, t2], equal_to);
      let equal_to_t1 =
        Option.value(ObjectTable.find(table, t1), ~default=[]);
      List.exists(equal_to_t1, ~f=phys_equal(t2))
      || typ_within(equal_to, alphas_exp, alphas_typ, t1, t2)
      && {
        ObjectTable.set(table, t1, [t2, ...equal_to_t1]);
        true;
      };
    } else {
      typ_within(equal_to, alphas_exp, alphas_typ, t1, t2);
    }
  and typ_within = (equal_to, alphas_exp, alphas_typ, t1, t2) => {
    // This function takes alphas_exp for the theorem keyword branches which have expressions in types.
    let any' = any(alphas_exp, alphas_typ);
    let exp' = exp(alphas_exp, alphas_typ);
    let typ' = typ_among(equal_to, alphas_exp, alphas_typ);
    let under = (bound: Alphas.t(TyVar.t), t1, t2) => {
      let names = List.concat_map(bound, ~f=((x, y)) => [x, y]);
      typ_among(
        TypWalk.under(names, equal_to),
        alphas_exp,
        Alphas.combine(bound, alphas_typ),
        t1,
        t2,
      );
    };
    let tpat' = tpat(~type_alpha);
    let expanded = (ty: Typ.t): Typ.t =>
      Option.value(TypDeferral.expand_ap(ty), ~default=ty);
    switch (t1 |> Annotated.term_of, t2 |> Annotated.term_of) {
    // One object, with the same variables in scope for both.
    | _
        when
          phys_equal(t1, t2)
          && List.is_empty(alphas_exp)
          && List.is_empty(alphas_typ) =>
      true
    // Deferred type applications: compare the type functions they are.
    | (TypParamAp(_, a1), _)
        when expand_deferred_type_args && TypDeferral.has_deferral(a1) =>
      typ'(expanded(t1), t2)
    | (_, TypParamAp(_, a2))
        when expand_deferred_type_args && TypDeferral.has_deferral(a2) =>
      typ'(t1, expanded(t2))
    /* Wrappers when ignored: unwrap, both sides together when they are
       the same wrapper (comparing their annotations), else one side (only
       without ~annotations). */
    | (Parens(x), Parens(y)) when ignore_parens => lex(t1, t2) && typ'(x, y)
    | (Parens(x), _) when ignore_parens => one_sided && typ'(x, t2)
    | (_, Parens(x)) when ignore_parens => one_sided && typ'(t1, x)
    | (Projector(_, x), Projector(_, y)) when ignore_projectors =>
      lex(t1, t2) && typ'(x, y)
    | (Projector(_, x), _) when ignore_projectors =>
      one_sided && typ'(x, t2)
    | (_, Projector(_, x)) when ignore_projectors =>
      one_sided && typ'(t1, x)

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
    /* Sums: does not normalize the types. ConstructorMap.equal compares
       two sums as sets of variants and pairs only the first entry of each
       constructor, so in a sum that repeats one (malformed, as
       `A(Int) + A(Bool)`) it never compares the later payloads. Under
       ~annotations the entries are compared as written, in order and
       repeats included, as the annotation trace visits every payload: an
       edit inside the second `A`'s payload is seen. Entries equal in
       order are equal as sets too. */
    | (Sum(variants1), Sum(variants2)) when annotations =>
      ConstructorMap.equal_ordered(typ', variants1, variants2)
    | (Sum(variants1), Sum(variants2)) =>
      ConstructorMap.equal(typ', variants1, variants2)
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
      sig_items(alphas_exp, alphas_typ, items1, items2)
    | (Sig(_), _) => false
    | (DrvQuoteTy(s1), DrvQuoteTy(s2)) => s1 == s2
    | (DrvQuoteTy(_), _) => false
    };
  }
  /* The items of a signature, each in the scope of the types before it. */
  and sig_items =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        items1: list(TermBase.Sig.t),
        items2: list(TermBase.Sig.t),
      )
      : bool =>
    switch (items1, items2) {
    | ([], []) => true
    | ([s1, ...items1], [s2, ...items2]) =>
      switch (sig_item(alphas_exp, alphas_typ, s1, s2)) {
      | Some(alphas_typ) => sig_items(alphas_exp, alphas_typ, items1, items2)
      | None => false
      }
    | ([], [_, ..._])
    | ([_, ..._], []) => false
    }
  /* As [mod_item]; a `let` item binds nothing that a type can refer to. */
  and sig_item =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        s1: TermBase.Sig.t,
        s2: TermBase.Sig.t,
      )
      : option(Alphas.t(TyVar.t)) =>
    lex(s1, s2) ? sig_item_walk(alphas_exp, alphas_typ, s1, s2) : None
  and sig_item_walk =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        s1: TermBase.Sig.t,
        s2: TermBase.Sig.t,
      )
      : option(Alphas.t(TyVar.t)) => {
    let any' = any(alphas_exp, alphas_typ);
    let binds_nothing = equal => equal ? Some(alphas_typ) : None;
    switch (s1 |> Annotated.term_of, s2 |> Annotated.term_of) {
    | (EmptyHole, EmptyHole) => binds_nothing(true)
    | (EmptyHole, _) => None
    | (Invalid(s1), Invalid(s2)) => binds_nothing(String.equal(s1, s2))
    | (Invalid(_), _) => None
    | (MultiHole(xs1), MultiHole(xs2)) =>
      binds_nothing(List.equal(any', xs1, xs2))
    | (MultiHole(_), _) => None
    | (SigLet(p1), SigLet(p2)) =>
      pat_with(~exp_alpha=false, alphas_exp, alphas_typ, p1, p2)
      |> Option.is_some
      |> binds_nothing
    | (SigLet(_), _) => None
    | (SigType(tp1, t1), SigType(tp2, t2)) =>
      type_def(
        ~type_alpha=false,
        alphas_exp,
        alphas_typ,
        (tp1, t1),
        (tp2, t2),
      )
    | (SigType(_, _), _) => None
    };
  }
  and mpat =
      (
        ~exp_alpha: bool,
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        mp1: TermBase.MPat.t,
        mp2: TermBase.MPat.t,
      )
      : option(Alphas.t(string)) =>
    lex(mp1, mp2)
      ? mpat_walk(~exp_alpha, alphas_exp, alphas_typ, mp1, mp2) : None
  and mpat_walk =
      (
        ~exp_alpha: bool,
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
    /* A module's name is a binder; with [exp_alpha] off, a member's label. */
    | (Var(v1), Var(v2)) when exp_alpha => Some(Alphas.singleton(v1, v2))
    | (Var(v1), Var(v2)) when String.equal(v1, v2) =>
      Some(Alphas.singleton(v1, v1))
    | (Var(_), _) => None
    | (Asc(mp1, t1), Asc(mp2, t2)) =>
      switch (mpat(~exp_alpha, alphas_exp, alphas_typ, mp1, mp2)) {
      | Some(alphas) when typ(alphas_exp, alphas_typ, t1, t2) =>
        Some(alphas)
      | _ => None
      }
    | (Asc(_, _), _) => None
    };
  }
  /* With ignore_explicit_unlabelling, `_ = e` equals plain `e`, but not
     under ~annotations: as with a wrapper on one side only, the `_` would
     be left in what is reused, and the trace check sees its label on one
     side only. */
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
          when ignore_explicit_unlabelling && one_sided =>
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
  /* A label is a node of its own sort: annotation_trace visits it, so
     ~annotations compares its annotations too. */
  and label =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        l1: TermBase.Label.t,
        l2: TermBase.Label.t,
      )
      : bool =>
    lex(l1, l2) && label_walk(alphas_exp, alphas_typ, l1, l2)
  and label_walk =
      (
        alphas_exp: Alphas.t(string),
        alphas_typ: Alphas.t(TyVar.t),
        l1: TermBase.Label.t,
        l2: TermBase.Label.t,
      )
      : bool => {
    switch (l1 |> Annotated.term_of, l2 |> Annotated.term_of) {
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
      : option(Alphas.t(TyVar.t)) =>
    unwraps_tpat(tp1) || unwraps_tpat(tp2) || lex(tp1, tp2)
      ? tpat_walk(~type_alpha, tp1, tp2) : None
  and unwraps_tpat = (tp: TPat.t): bool =>
    switch (tp |> Annotated.term_of) {
    | Parens(_) => ignore_parens
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Var(_)
    | Param(_)
    | Tuple(_) => false
    }
  and tpat_walk =
      (~type_alpha: bool, tp1: TPat.t, tp2: TPat.t)
      : option(Alphas.t(TyVar.t)) => {
    let tpat' = tpat(~type_alpha);
    switch (tp1 |> Annotated.term_of, tp2 |> Annotated.term_of) {
    /* Wrappers when ignored: unwrap, both sides together when they are
       the same wrapper (comparing their annotations), else one side (only
       without ~annotations). */
    | (Parens(t1), Parens(t2)) when ignore_parens =>
      lex(tp1, tp2) ? tpat'(t1, t2) : None
    | (Parens(t1), _) when ignore_parens => one_sided ? tpat'(t1, tp2) : None
    | (_, Parens(t2)) when ignore_parens => one_sided ? tpat'(tp1, t2) : None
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
    /* A malformed type pattern's pieces are compared, not only counted:
       `type A B = ...` and `type A C = ...` differ. */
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
      : bool =>
    lex(r1, r2) && rul_walk(alphas_exp, alphas_typ, r1, r2)
  and rul_walk =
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
    /* As for type patterns: compare a malformed rule's pieces. */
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
      sig_item(alphas_exp, alphas_typ, s1, s2) |> Option.is_some
    | (Sig(_), _) => false
    | (MPat(mp1), MPat(mp2)) =>
      mpat(~exp_alpha, alphas_exp, alphas_typ, mp1, mp2) |> Option.is_some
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
    tpat: (tp1, tp2) => tpat(~type_alpha, tp1, tp2) |> Option.is_some,
    rul: rul(Alphas.empty, Alphas.empty),
    mod_: (m1, m2) =>
      mod_item(Alphas.empty, Alphas.empty, m1, m2) |> Option.is_some,
    sig_: (s1, s2) =>
      sig_item(Alphas.empty, Alphas.empty, s1, s2) |> Option.is_some,
    mpat: (mp1, mp2) =>
      mpat(~exp_alpha, Alphas.empty, Alphas.empty, mp1, mp2) |> Option.is_some,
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
  expand_deferred_type_args: false,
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
  expand_deferred_type_args: true,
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
    | Label(_)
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
      ~f_label=f,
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
