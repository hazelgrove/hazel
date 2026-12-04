open Util;
open OptUtil.Syntax;

[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Atom(Atom.cls)
  | DrvQuoteTy
  | Invalid
  | EmptyHole
  | MultiHole
  | SynSwitch
  | Internal
  | Arrow
  | Prod
  | TupLabel
  | Label
  | ExplicitNonlabel
  | Sum
  | List
  | Var
  | Constructor // Constructor does not exist on Typ.term it's being used here as a hack for the cursors inspector
  | Parens
  | Projector
  | Rec
  | Poly
  | TypAbs
  | TypParamAp
  | TypTuple
  | ProofOf
  | ProdProjection
  | ProdExtension
  | Sig;

include TermBase.Typ;

let term_of: t => term = IdTagged.term_of;
let unwrap: t => (term, term => t) = IdTagged.unwrap;
let rep_id: t => Id.t = IdTagged.rep_id;

let fresh: term => t = IdTagged.fresh;
let fresh_atom: Atom.cls => t = cls => fresh(Atom(cls));
/* fresh assigns a random id, whereas temp assigns Id.invalid, which
   is a lot faster, and since we so often make types and throw them away
   shortly after, it makes sense to use it. */
let temp: term => t =
  term => {
    term,
    annotation: IdTagged.IdTag.temp(),
  };

let all_ids_temp = {
  let f:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a)
   =
    (continue, exp) =>
      {
        term: exp.term,
        annotation: IdTagged.IdTag.temp(),
      }
      |> continue;
  map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f);
};

let (replace_temp, replace_temp_exp) = {
  let f:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a)
   =
    (continue, exp) => IdTagged.replace_temp(exp) |> continue;
  (
    map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f),
    TermBase.Exp.map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f),
  );
};

let hole = (tms: list(TermBase.Any.t)): TermBase.Typ.term =>
  switch (tms) {
  | [] => Unknown(Hole(EmptyHole))
  | [_, ..._] => Unknown(Hole(MultiHole(tms)))
  };

let cls_of_term: Grammar.typ_term('a) => cls =
  fun
  | Unknown(Hole(Invalid(_))) => Invalid
  | Unknown(Hole(EmptyHole)) => EmptyHole
  | Unknown(Hole(MultiHole(_))) => MultiHole
  | Unknown(SynSwitch) => SynSwitch
  | Unknown(Internal) => Internal
  | Atom(c) => Atom(c)
  | DrvQuoteTy(_) => DrvQuoteTy
  | List(_) => List
  | Arrow(_) => Arrow
  | Var(_) => Var
  | Prod(_) => Prod
  | TupLabel(_) => TupLabel
  | Label(_) => Label
  | ExplicitNonlabel => ExplicitNonlabel
  | Parens(_) => Parens
  | Projector(_) => Projector
  | Sum(_) => Sum
  | Rec(_) => Rec
  | Poly(_) => Poly
  | TypAbs(_) => TypAbs
  | TypParamAp(_) => TypParamAp
  | TypTuple(_) => TypTuple
  | ProofOf(_) => ProofOf
  | ProdProjection(_) => ProdProjection
  | ProdExtension(_) => ProdExtension
  | Sig(_) => Sig;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid type"
  | MultiHole => "Broken type"
  | EmptyHole => "Type hole"
  | SynSwitch => "Synthetic type"
  | Internal => "Internal type"
  | Atom(_) => "Base type"
  | DrvQuoteTy => "Derivation-Mode Quotation Type"
  | Var => "Type variable"
  | Constructor => "Sum constructor"
  | List => "List type"
  | Arrow => "Function type"
  | Prod => "Tuple type"
  | TupLabel => "Tuple item type"
  | Label => "Label"
  | ExplicitNonlabel => "Explicitly unlabeled tuple item type"
  | Sum => "Sum type"
  | Parens => "Parenthesized type"
  | Projector => "Projector type"
  | Rec => "Recursive type"
  | Poly => "Type quantifier"
  | TypAbs => "Type-level function"
  | TypParamAp => "Type parameter application"
  | TypTuple => "Type parameter argument tuple"
  | ProofOf => "Proof type"
  | ProdProjection => "Tuple projection"
  | ProdExtension => "Tuple extension"
  | Sig => "Signature type";

let rec is_arrow = (typ: t) => {
  switch (typ.term) {
  | Parens(typ)
  | Projector(_, typ)
  | TupLabel(_, typ) => is_arrow(typ)
  | Arrow(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Label(_)
  | ExplicitNonlabel
  | Prod(_)
  | Var(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Poly(_)
  | ProofOf(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };
};

let rec has_fun = (typ: t) =>
  switch (typ.term) {
  | Parens(typ)
  | Projector(_, typ)
  | TupLabel(_, typ)
  | ProdProjection(typ, _) => has_fun(typ)
  | Arrow(_)
  | Poly(_)
  | TypAbs(_)
  | ProofOf(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_) => false
  | TypParamAp(t1, t2) => has_fun(t1) || has_fun(t2)
  | TypTuple(ts) => List.exists(~f=has_fun, ts)
  | List(t) => has_fun(t)
  | Rec(_, t) => has_fun(t)
  | Sum(sm) =>
    List.exists(
      ~f=
        fun
        | ConstructorMap.Variant(_, _, Some(t)) => has_fun(t)
        | _ => false,
      sm,
    )
  | Prod(tys) => List.exists(~f=has_fun, tys)
  | ProdExtension(t1, t2) => has_fun(t1) || has_fun(t2)
  | Sig(_) => false
  };

let is_void = (typ: t) =>
  switch (typ.term) {
  | Sum(ctrs) => ConstructorMap.is_empty(ctrs)
  | Rec(_, {term: Sum(ctrs), _}) => ConstructorMap.is_empty(ctrs)
  | _ => false
  };

/* Functions below this point assume that types have been through the to_typ function above */

[@deriving (show({with_path: false}), sexp, yojson)]
type source = {
  id: Id.t,
  ty: t,
};

let add_source = (ids, tys) =>
  List.map2_exn(ids, tys, ~f=(id, ty) =>
    {
      id,
      ty,
    }
  );

/* Strip location information from a list of sources */
let of_source = List.map(~f=(source: source) => source.ty);

/* How type provenance information should be collated when
   meeting unknown types. This probably requires more thought,
   but right now TypeHole strictly predominates over Internal
   which strictly predominates over SynSwitch. */
let meet_type_provenance =
    (p1: TermBase.type_provenance, p2: TermBase.type_provenance)
    : TermBase.type_provenance =>
  switch (p1, p2) {
  | (Hole(h1), Hole(h2)) when Poly.equal(h1, h2) => Hole(h1)
  | (Hole(EmptyHole), Hole(EmptyHole) | SynSwitch)
  | (SynSwitch, Hole(EmptyHole)) => Hole(EmptyHole)
  | (SynSwitch, Internal)
  | (Internal, SynSwitch) => SynSwitch
  | (Internal | Hole(_), _)
  | (_, Hole(_)) => Internal
  | (SynSwitch, SynSwitch) => SynSwitch
  };

/* Parens and Projector are transparent: code that inspects the head or
   shape of a type without normalizing it must look through them. */
let rec strip_wrappers = (ty: t): t =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => strip_wrappers(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_) => ty
  };

let rec match_tup_optional_label = (ty: t) =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => match_tup_optional_label(ty)
  | TupLabel(label, t') =>
    switch (term_of(strip_wrappers(label))) {
    | Label(name) => Some((Some(name), t'))
    | Unknown(_) => Some((None, t'))
    | _ => None
    }
  | Unknown(_) => Some((None, ty))
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_) => None
  };
let match_tup_label = ty => {
  switch (match_tup_optional_label(ty)) {
  | Some((Some(name), t')) => Some((name, t'))
  | _ => None
  };
};

let rec free_vars = (~bound=[], ty: t): list(Var.t) =>
  switch (term_of(ty)) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel => []
  | Var(v) => List.mem(bound, v, ~equal=String.equal) ? [] : [v]
  | TypParamAp(t1, t2) => free_vars(~bound, t1) @ free_vars(~bound, t2)
  | TypTuple(ts) => List.concat_map(~f=free_vars(~bound), ts)
  | Parens(ty)
  | Projector(_, ty) => free_vars(~bound, ty)
  | List(ty) => free_vars(~bound, ty)
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => free_vars(~bound, t1) @ free_vars(~bound, t2)
  | Sum(sm) => ConstructorMap.free_variables(free_vars(~bound), sm)
  | Prod(tys) => List.concat_map(~f=free_vars(~bound), tys)
  | ProdProjection(t1, _) => free_vars(~bound, t1)
  | TupLabel(_, ty) => free_vars(~bound, ty)
  | Rec(x, ty)
  | Poly(x, ty)
  | TypAbs(x, ty) =>
    /* `x` may be a single binder or a `TPat.Tuple` with multiple
       binders; `tyvars_of` flattens both cases into the list of bound
       names. */
    free_vars(~bound=TPat.tyvars_of(x) @ bound, ty)
  | ProofOf(_) => []
  | Sig(_) => []
  };

let var_count = ref(0);
let fresh_var = (var_name: string) => {
  let x = var_count^;
  var_count := x + 1;
  var_name ++ "_α" ++ string_of_int(x);
};

/* Number of Unknown constructors in type AST */
let rec count_unknowns = (ty: t): int =>
  switch (ty.term) {
  | Unknown(_) => 1
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_) => 0
  | TypParamAp(t1, t2) => count_unknowns(t1) + count_unknowns(t2)
  | TypTuple(ts) =>
    List.fold_left(~f=(acc, ty) => acc + count_unknowns(ty), ~init=0, ts)
  | Arrow(t1, t2) => count_unknowns(t1) + count_unknowns(t2)
  | Prod(tys) =>
    List.fold_left(~f=(acc, ty) => acc + count_unknowns(ty), ~init=0, tys)
  | Sum(sm) =>
    List.fold_left(
      ~f=
        (acc, variant) =>
          switch (variant) {
          | ConstructorMap.BadEntry(_) => acc
          | Variant(_, _, ty) =>
            acc
            + Util.OptUtil.get(() => 0, Option.map(~f=count_unknowns, ty))
          },
      ~init=0,
      sm,
    )
  | Rec(_, ty) => count_unknowns(ty)
  | List(ty) => count_unknowns(ty)
  | Parens(ty)
  | Projector(_, ty) => count_unknowns(ty)
  | Poly(_, ty)
  | TypAbs(_, ty) => count_unknowns(ty)
  | ProofOf(_) => 0
  | ExplicitNonlabel
  | Label(_) => 0
  | TupLabel(_, ty) => count_unknowns(ty)
  | ProdProjection(ty1, _) => count_unknowns(ty1)
  | ProdExtension(ty1, ty2) => count_unknowns(ty1) + count_unknowns(ty2)
  | Sig(_) => 0
  };

let contains_unknown = (ty: t): bool => count_unknowns(ty) > 0;

/* Capture-avoiding substitution of `s` for `x` in `ty`.

   When recursing under a type binder `Poly(tp2, body)` or `Rec(tp2, body)`
   whose name occurs free in `s`, naive substitution would let occurrences of
   that name introduced by substituting `s` be captured by the binder. To
   avoid this, we alpha-rename the clashing binder to a fresh name (via
   `fresh_var`) before recursing. The inner subst used for renaming is itself
   capture-avoiding, so repeated collisions are handled naturally. */
let rec subst = (s: t, x: TPat.t, ty: t): t => {
  /* Rename a single binder to a fresh name in `body` if its name
     would capture a free variable of `s`. */
  let avoid_capture_one = (tp2: TPat.t, body: t): (TPat.t, t) =>
    switch (TPat.tyvar_of_utpat(tp2)) {
    | Some(name) when List.mem(free_vars(s), name, ~equal=String.equal) =>
      let fresh = fresh_var(name);
      let tp2': TPat.t = Var(fresh) |> TPat.fresh;
      let body' = subst(Var(fresh) |> temp, tp2, body);
      (tp2', body');
    | _ => (tp2, body)
    };
  /* For a binder that may be a `TPat.Tuple([…])`, alpha-rename each
     element binder in turn so none captures free variables of `s`. A
     non-tuple binder is treated as a singleton list. */
  let avoid_capture = (tp2: TPat.t, body: t): (TPat.t, t) =>
    switch (tp2.term) {
    | Tuple(tps) =>
      let (tps', body') =
        List.fold_left(
          ~f=
            ((acc, b), tp) => {
              let (tp', b') = avoid_capture_one(tp, b);
              (acc @ [tp'], b');
            },
          ~init=([], body),
          tps,
        );
      (
        {
          ...tp2,
          term: Tuple(tps'),
        },
        body',
      );
    | _ => avoid_capture_one(tp2, body)
    };
  /* `x` shadows the binder if it appears anywhere in the binder's
     flattened tyvars list. */
  let binder_shadows_x = (tp2: TPat.t): bool =>
    switch (TPat.tyvar_of_utpat(x)) {
    | Some(name) => List.mem(TPat.tyvars_of(tp2), name, ~equal=String.equal)
    | None => false
    };
  switch (TPat.tyvar_of_utpat(x)) {
  | Some(str) =>
    let (term, rewrap) = Annotated.unwrap(ty);
    switch (term) {
    | Atom(_) => ty
    | Label(name) => Grammar.Label(name) |> rewrap
    | ExplicitNonlabel => ExplicitNonlabel |> rewrap
    | Unknown(prov) => Unknown(prov) |> rewrap
    | Arrow(ty1, ty2) =>
      Arrow(subst(s, x, ty1), subst(s, x, ty2)) |> rewrap
    | TypParamAp(ty1, ty2) =>
      TypParamAp(subst(s, x, ty1), subst(s, x, ty2)) |> rewrap
    | TypTuple(ts) => TypTuple(List.map(~f=subst(s, x), ts)) |> rewrap
    | Prod(tys) => Prod(List.map(~f=subst(s, x), tys)) |> rewrap
    | TupLabel(label, ty) => TupLabel(label, subst(s, x, ty)) |> rewrap
    | Sum(sm) =>
      Sum(ConstructorMap.map(Option.map(~f=subst(s, x)), sm)) |> rewrap
    | Poly(tp2, ty) when binder_shadows_x(tp2) => Poly(tp2, ty) |> rewrap
    | Poly(tp2, ty) =>
      let (tp2', ty') = avoid_capture(tp2, ty);
      Poly(tp2', subst(s, x, ty')) |> rewrap;
    | TypAbs(tp2, ty) when binder_shadows_x(tp2) =>
      TypAbs(tp2, ty) |> rewrap
    | TypAbs(tp2, ty) =>
      let (tp2', ty') = avoid_capture(tp2, ty);
      TypAbs(tp2', subst(s, x, ty')) |> rewrap;
    | Rec(tp2, ty) when binder_shadows_x(tp2) => Rec(tp2, ty) |> rewrap
    | Rec(tp2, ty) =>
      let (tp2', ty') = avoid_capture(tp2, ty);
      Rec(tp2', subst(s, x, ty')) |> rewrap;
    | List(ty) => List(subst(s, x, ty)) |> rewrap
    | Var(y) => String.equal(str, y) ? s : Var(y) |> rewrap
    | Parens(ty) => Parens(subst(s, x, ty)) |> rewrap
    | Projector(data, ty) => Projector(data, subst(s, x, ty)) |> rewrap
    | ProdProjection(t1, t2) =>
      ProdProjection(subst(s, x, t1), subst(s, x, t2)) |> rewrap
    | ProdExtension(t1, t2) =>
      ProdExtension(subst(s, x, t1), subst(s, x, t2)) |> rewrap
    | ProofOf(e) => ProofOf(e) |> rewrap
    | Sig(_) => ty
    | DrvQuoteTy(_) => ty
    };
  | None => ty
  };
};

/* Substitute `args` for the corresponding `binders` of a multi-binder
   form (`TPat.binders_of`) in one step. The lists must have equal length;
   callers check the arity first. */
let subst_many = (args: list(t), binders: list(TPat.t), body: t): t => {
  let names = List.filter_map(~f=TPat.tyvar_of_utpat, binders);
  let subst_all = (binders, body) =>
    List.fold2_exn(args, binders, ~init=body, ~f=(body, arg, binder) =>
      subst(arg, binder, body)
    );
  /* Simultaneous: when an argument mentions one of the binders' names
     (`(typfun a, b -> …)@<b, Int>`), rename the binders apart first so that
     argument is not substituted into again. */
  if (List.exists(
        ~f=
          arg =>
            List.exists(
              ~f=x => List.mem(names, x, ~equal=String.equal),
              free_vars(arg),
            ),
        args,
      )) {
    let renamed =
      List.map(
        ~f=
          (b: TPat.t) =>
            switch (TPat.tyvar_of_utpat(b)) {
            | Some(x) => TPat.fresh(Var(fresh_var(x)))
            | None => b
            },
        binders,
      );
    let body =
      List.fold2_exn(binders, renamed, ~init=body, ~f=(body, b, b') =>
        switch (TPat.tyvar_of_utpat(b')) {
        | Some(x') => subst(Var(x') |> temp, b, body)
        | None => body
        }
      );
    subst_all(renamed, body);
  } else {
    subst_all(binders, body);
  };
};

/* A recursive type whose body, under any binders, parentheses, projectors
   and non-labels, is one of its own bound variables: `rec x -> x`,
   `rec x -> (x)`, `rec x -> rec y -> x`. It has no unrolling and stands for
   no type. Some(binder) when [ty] is one, with [binder] the binder its body
   refers to: the innermost of that name, so the inner one in
   `rec x -> rec x -> x`. */
let non_contractive = (ty: t): option(TPat.t) => {
  let rec go = (bound: list((string, TPat.t)), ty: t): option(TPat.t) =>
    switch (term_of(ty)) {
    | Parens(ty)
    | Projector(_, ty)
    | TupLabel({term: ExplicitNonlabel, _}, ty) => go(bound, ty)
    | Rec(tp, body) =>
      let named =
        TPat.tyvar_of_utpat(tp)
        |> Option.map(~f=x => (x, tp))
        |> Option.to_list;
      go(named @ bound, body);
    | Var(x) => List.Assoc.find(bound, x, ~equal=String.equal)
    /* a recursive family `rec L -> abs a -> L(…)` reaches its own
       binder through the type function and the application head */
    | TypAbs(tp, body) =>
      let shadowed = TPat.tyvars_of(tp);
      go(
        List.filter(
          ~f=((x, _)) => !List.mem(shadowed, x, ~equal=String.equal),
          bound,
        ),
        body,
      );
    | TypParamAp(fn, _) => go(bound, fn)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Poly(_)
    | TypTuple(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => None
    };
  go([], ty);
};

/* Unroll a recursive type until its head is not a Rec; None when it is
   non-contractive. */
let rec unroll = (ty: t): option(t) =>
  switch (term_of(ty)) {
  | Rec(_) when Option.is_some(non_contractive(ty)) => None
  | Rec(tp, body) =>
    let* body = unroll(body);
    let (_, rewrap) = unwrap(ty);
    switch (TPat.tyvar_of_utpat(tp)) {
    | None => Some(body)
    | Some(_) => Some(subst(Rec(tp, body) |> rewrap, tp, body))
    };
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_) => Some(ty)
  };

/* The binders of a type function's leading `abs`s and the body under
   them: `abs a, b -> body` gives ([[a, b]], body) and the curried
   `abs a -> abs b -> body` gives ([[a], [b]], body). */
let rec typabs_binders = (ty: t): (list(list(TPat.t)), t) =>
  switch (term_of(strip_wrappers(ty))) {
  | TypAbs(p, body) =>
    let (groups, body) = typabs_binders(body);
    ([TPat.binders_of(p), ...groups], body);
  | _ => ([], ty)
  };

/* Beta-reduce the type-level application `fn(arg)` when `fn` is a type
   function (looking through parens). A multi-binder `abs a, b -> body`
   takes a `TypTuple` of matching arity in one step; a single binder takes
   `arg` as is. A type hole applied to arguments (`?(Int)`) is a hole, as
   an applied expression hole `?(1)` is: a hole may stand for a type
   function of any kind. None when `fn` is not a type function or the
   arity does not match (an ill-kinded application, which statics marks,
   stays stuck). */
let rec beta = (fn: t, arg: t): option(t) =>
  switch (term_of(fn)) {
  | Parens(fn) => beta(fn, arg)
  | Unknown(_) => Some(fn)
  | TypAbs(p, body) =>
    switch (TPat.binders_of(p), term_of(arg)) {
    | ([_], TypTuple(_)) => None
    | ([_], _) => Some(subst(arg, p, body))
    | (binders, TypTuple(args))
        when List.length(binders) == List.length(args) =>
      Some(subst_many(args, binders, body))
    | _ => None
    }
  | _ => None
  };

/* One unfolding of a higher-kinded recursive family at an argument:
   `(rec L -> abs a -> body)(arg)` becomes `body[(rec L -> …)/L][arg/a]`.
   Exactly one step, so a non-uniformly recursive family (`L((Int, a))` in
   its own body) is never expanded further. None when `ty` is not such an
   application or the family is non-contractive. */
let unfold_family = (ty: t): option(t) =>
  switch (term_of(ty)) {
  | TypParamAp(fn, arg) =>
    switch (term_of(fn)) {
    | Rec(tp, body) when Option.is_none(non_contractive(fn)) =>
      beta(subst(fn, tp, body), arg)
    | _ => None
    }
  | _ => None
  };

/* Type Equality: This coincides with alpha equivalence for normalized types.
   Other types may be equivalent but this will not detect so if they are not normalized. */
let fast_equal = Equality.semantic.typ;
let equal = (t1: t, t2: t): bool => Equality.syntactic.typ(t1, t2);

let project_type = (tys: list(t), label: string): option(t) =>
  List.find_map(tys, ~f=ty =>
    switch (match_tup_label(ty)) {
    | Some((l, ty)) when String.equal(l, label) => Some(ty)
    | _ => None
    }
  );

let product_extension = (tys1: list(t), tys2: list(t)): term => {
  let get_lv = (t: t) => {
    switch (match_tup_label(t)) {
    | Some((l, t)) => (Some(l), t)
    | None => (None, t)
    };
  };

  let new_tys =
    LabeledTuple.extension(
      List.map(~f=get_lv, tys1),
      List.map(~f=get_lv, tys2),
    )
    |> List.map(~f=((l, ty)) =>
         switch (l) {
         | Some(l) => TupLabel(fresh(Label(l)), ty) |> temp
         | None => ty
         }
       );
  Prod(new_tys);
};

/**
 * Removes duplicate labels from a given list of types inside a tuple.
 *
 * For each label in the list of duplicate labels, keeps only the first occurrence,
 * replacing its type with Unknown(Internal), and removes all subsequent occurrences.
 *
 * @param duplicate_labels - The list of duplicate labels.
 * @param tys - The list of types to remove duplicates from.
 * @return A new list of types where, for each duplicate label, only the first occurrence
 *         is kept (with type Unknown(Internal)), and all subsequent occurrences are removed.
 */
let remove_duplicate_labels =
    (~duplicate_labels: list(LabeledTuple.label), tys: list(t)): list(t) => {
  let (_, rev_deduplicated) =
    List.fold_left(
      ~f=
        ((seen_duplicates, rev_deduplicated_types), ty) => {
          let tup_label = match_tup_label(ty);
          switch (tup_label) {
          | Some((l, _))
              when
                List.mem(duplicate_labels, l, ~equal=String.equal)
                && List.mem(seen_duplicates, l, ~equal=String.equal) => (
              seen_duplicates,
              rev_deduplicated_types,
            )
          | Some((l, _))
              when List.mem(duplicate_labels, l, ~equal=String.equal) => (
              [l, ...seen_duplicates],
              [
                TupLabel(Label(l) |> temp, Unknown(Internal) |> temp) |> temp,
                ...rev_deduplicated_types,
              ],
            )
          | Some(_) => (seen_duplicates, [ty, ...rev_deduplicated_types])
          | None => (seen_duplicates, [ty, ...rev_deduplicated_types])
          };
        },
      ~init=([], []),
      tys,
    );
  List.rev(rev_deduplicated);
};

let rec weak_head_normalize = (~rec_counter=0, ctx: Ctx.t, ty: t): t => {
  if (rec_counter > 1000) {
    failwith("weak_head_normalize exceeded 1000 recursive calls");
  };
  switch (term_of(ty)) {
  | Parens(t)
  | Projector(_, t) =>
    weak_head_normalize(~rec_counter=rec_counter + 1, ctx, t)
  | Var(x) =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(ty) => weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
    | None => ty
    }
  | TypParamAp(fn, arg) =>
    let (_, rewrap) = unwrap(ty);
    let fn = weak_head_normalize(~rec_counter=rec_counter + 1, ctx, fn);
    switch (beta(fn, arg)) {
    | Some(ty) => weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
    /* Stuck, or a recursive family at an argument: that is a normal form,
       peered into one step at a time by `unfold_family`. */
    | None => TypParamAp(fn, arg) |> rewrap
    };
  | TupLabel({term: ExplicitNonlabel, _}, ty) =>
    weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
  | ProdProjection(ty, label) =>
    let (_, rewrap) = unwrap(ty);

    let normalized_ty =
      weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty);

    (
      switch (normalized_ty.term, label.term) {
      | (Prod(tys), Label(l)) => project_type(tys, l)
      | _ => None // It would be better to do this via a more direct error recovery mechanism in statics
      }
    )
    |> Option.value(~default=Unknown(Internal) |> rewrap);
  | Prod(ts) =>
    let (_, rewrap) = unwrap(ty);
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(match_tup_label, ts);
    if (List.is_empty(duplicate_labels)) {
      ty;
    } else {
      let cleaned_ts = remove_duplicate_labels(~duplicate_labels, ts);
      Prod(cleaned_ts) |> rewrap;
    };
  | ProdExtension(t1, t2) =>
    let (_, rewrap) = unwrap(ty);

    let t1 = weak_head_normalize(~rec_counter=rec_counter + 1, ctx, t1);
    let t2 = weak_head_normalize(~rec_counter=rec_counter + 1, ctx, t2);
    switch (t1.term, t2.term) {
    | (Prod(tys1), Prod(tys2)) => product_extension(tys1, tys2) |> rewrap
    | _ =>
      // It would be better to do this via a more direct error recovery mechanism in statics
      Unknown(Internal) |> rewrap
    };
  | _ => ty
  };
};

/* The field a signature's `let` item declares: `let x : T` gives
   ("x", Some(T)) and `let x` gives ("x", None), looking through Parens and
   Projector on both the item and the bound variable. Other patterns
   declare no field. */
let sig_let_field = (pat: Pat.t): option((Var.t, option(t))) => {
  let var_of = (p: Pat.t): option(Var.t) =>
    switch (Pat.strip_wrappers(p).term) {
    | Var(name) => Some(name)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | ExplicitNonlabel
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | Ap(_)
    | Asc(_) => None
    };
  switch (Pat.strip_wrappers(pat).term) {
  | Var(name) => Some((name, None))
  | Asc(p, typ) => var_of(p) |> Option.map(~f=name => (name, Some(typ)))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Ap(_) => None
  };
};

/* ~expand restricts which alias names get expanded (default: all). Used
   by module lowering to expand only module-LOCAL aliases when a member
   type escapes its scope, keeping global/builtin aliases compact. */
let rec normalize = (~rec_counter=0, ~expand=_ => true, ctx: Ctx.t, ty: t): t => {
  if (rec_counter > 1000) {
    failwith("normalize exceeded 1000 recursive calls");
  };
  let normalize = normalize(~rec_counter=rec_counter + 1, ~expand);
  let (term, rewrap) = unwrap(ty);
  switch (term) {
  | Var(x) when expand(x) =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(ty) => normalize(ctx, ty)
    | None => ty
    }
  | Var(_) => ty
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | ExplicitNonlabel
  | Label(_) => ty
  | Parens(t)
  | Projector(_, t) => normalize(ctx, t)
  | List(t) => List(normalize(ctx, t)) |> rewrap
  | TypParamAp(t1, t2) =>
    /* With `expand` off for the callee's alias, `Option(Int)` stays
       compact; a recursive family's application is left as is. */
    let t1 = normalize(ctx, t1);
    let t2 = normalize(ctx, t2);
    switch (beta(t1, t2)) {
    | Some(ty) => normalize(ctx, ty)
    | None => TypParamAp(t1, t2) |> rewrap
    };
  | Arrow(t1, t2) =>
    Arrow(normalize(ctx, t1), normalize(ctx, t2)) |> rewrap
  | TypTuple(ts) => TypTuple(List.map(~f=normalize(ctx), ts)) |> rewrap
  | Prod(ts) =>
    let ts = List.map(~f=normalize(ctx), ts);
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(match_tup_label, ts);
    let ts =
      List.is_empty(duplicate_labels)
        ? ts : remove_duplicate_labels(~duplicate_labels, ts);
    Prod(ts) |> rewrap;
  | ProdProjection(_) => weak_head_normalize(ctx, ty) |> normalize(ctx)
  | ProdExtension(_) => weak_head_normalize(ctx, ty) |> normalize(ctx)
  | TupLabel({term: ExplicitNonlabel, _}, ty) => normalize(ctx, ty) // Drop ExplicitNonlabel in normalization
  | TupLabel(label, ty) =>
    TupLabel(normalize(ctx, label), normalize(ctx, ty)) |> rewrap
  | Sum(ts) =>
    Sum(ConstructorMap.map(Option.map(~f=normalize(ctx)), ts)) |> rewrap
  | Rec(tpat, ty) =>
    /* NOTE: Dummy tvar added has fake id but shouldn't matter
       as in current implementation Recs do not occur in the
       surface syntax, so we won't try to jump to them. */
    Rec(tpat, normalize(Ctx.extend_dummy_tvar(ctx, tpat), ty)) |> rewrap
  | Poly(name, ty) =>
    Poly(name, normalize(Ctx.extend_dummy_tvar(ctx, name), ty)) |> rewrap
  | TypAbs(name, ty) =>
    TypAbs(name, normalize(Ctx.extend_dummy_tvar(ctx, name), ty)) |> rewrap
  | ProofOf(_) => ty // Todo: should we normalize this?
  | Sig(items) =>
    /* Desugar signature to labeled tuple type:
       { let x : Int; let y : Bool } => (x=Int, y=Bool)
       Type aliases (SigType) don't contribute to the exported type. */
    let fields =
      items
      |> List.filter_map(~f=(item: Sig.t) =>
           switch (item.term) {
           | SigLet(pat) =>
             /* Extract name and type from pattern.
                let x : T => name="x", typ=T
                let x     => name="x", typ=Unknown */
             sig_let_field(pat)
             |> Option.map(~f=((name, typ)) =>
                  TupLabel(
                    Label(name) |> temp,
                    switch (typ) {
                    | Some(typ) => normalize(ctx, typ)
                    | None => Unknown(Internal) |> temp
                    },
                  )
                  |> temp
                )
           | SigType(_, _)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => None
           }
         );
    switch (fields) {
    | [] => Prod([]) |> rewrap
    | _ => normalize(ctx, Prod(fields) |> rewrap)
    };
  };
};

/* Targeted Sig desugaring: Only converts Sig nodes to Prod (labeled tuples),
   preserving Parens and everything else. Use this instead of normalize when
   you need to desugar Sig types without stripping Parens wrappers. */
let rec desugar_sig = (ctx: Ctx.t, ty: t): t => {
  let (term, rewrap) = unwrap(ty);
  switch (term) {
  | Sig(items) =>
    let fields =
      items
      |> List.filter_map(~f=(item: Sig.t) =>
           switch (item.term) {
           | SigLet(pat) =>
             sig_let_field(pat)
             |> Option.map(~f=((name, typ)) =>
                  TupLabel(
                    Label(name) |> temp,
                    switch (typ) {
                    | Some(typ) => desugar_sig(ctx, typ)
                    | None => Unknown(Internal) |> temp
                    },
                  )
                  |> temp
                )
           | SigType(_, _)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => None
           }
         );
    switch (fields) {
    | [] => Prod([]) |> rewrap
    | _ => Prod(fields) |> rewrap
    };
  | Parens(t) => Parens(desugar_sig(ctx, t)) |> rewrap
  | Projector(_, t) => desugar_sig(ctx, t)
  | Arrow(t1, t2) =>
    Arrow(desugar_sig(ctx, t1), desugar_sig(ctx, t2)) |> rewrap
  | TypParamAp(t1, t2) =>
    TypParamAp(desugar_sig(ctx, t1), desugar_sig(ctx, t2)) |> rewrap
  | Prod(ts) => Prod(List.map(~f=desugar_sig(ctx), ts)) |> rewrap
  | List(t) => List(desugar_sig(ctx, t)) |> rewrap
  | TypAbs(tp, t) => TypAbs(tp, desugar_sig(ctx, t)) |> rewrap
  | TupLabel(label, ty) =>
    TupLabel(desugar_sig(ctx, label), desugar_sig(ctx, ty)) |> rewrap
  | Sum(sm) =>
    Sum(ConstructorMap.map(Option.map(~f=desugar_sig(ctx)), sm)) |> rewrap
  | Rec(tpat, t) => Rec(tpat, desugar_sig(ctx, t)) |> rewrap
  | Poly(tpat, t) => Poly(tpat, desugar_sig(ctx, t)) |> rewrap
  | ProdProjection(t, label) =>
    ProdProjection(desugar_sig(ctx, t), label) |> rewrap
  | ProdExtension(t1, t2) =>
    ProdExtension(desugar_sig(ctx, t1), desugar_sig(ctx, t2)) |> rewrap
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | ExplicitNonlabel
  | Label(_)
  | ProofOf(_) => ty
  | TypTuple(ts) => TypTuple(List.map(~f=desugar_sig(ctx), ts)) |> rewrap
  };
};

/* Lattice meet on types. This was called 'join' in the 2019 Hazelnut live paper,
   but we're now calling it 'meet' to clarify that Unknown represents the top
   (least precise) element in the precision ordering: specific types dominate Unknown. */

/* [has_fun] with lazy alias resolution: resolves Var heads on demand
   instead of pre-normalizing the whole type. Rec binders shadow their
   name, so bound occurrences don't re-expand through the outer context. */
let has_fun_up_to_aliases = (ctx: Ctx.t, ty: t): bool => {
  let rec go = (~depth, ctx: Ctx.t, ty: t): bool =>
    depth > 256
      ? false
      : (
        switch (term_of(ty)) {
        | Parens(t)
        | Projector(_, t)
        | TupLabel(_, t)
        | ProdProjection(t, _) => go(~depth=depth + 1, ctx, t)
        | Arrow(_)
        | Poly(_)
        | TypAbs(_)
        | ProofOf(_) => true
        | Var(x) =>
          switch (Ctx.lookup_alias(ctx, x)) {
          | Some(t) => go(~depth=depth + 1, ctx, t)
          | None => false
          }
        | TypParamAp(fn, arg) =>
          switch (term_of(weak_head_normalize(ctx, ty))) {
          | TypParamAp(_) =>
            go(~depth=depth + 1, ctx, fn) || go(~depth=depth + 1, ctx, arg)
          | _ => go(~depth=depth + 1, ctx, weak_head_normalize(ctx, ty))
          }
        | TypTuple(tys) => List.exists(~f=go(~depth=depth + 1, ctx), tys)
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
        | Sig(_)
        | ExplicitNonlabel => false
        | List(t) => go(~depth=depth + 1, ctx, t)
        | Rec(tp, t) =>
          go(~depth=depth + 1, Ctx.extend_dummy_tvar(ctx, tp), t)
        | Sum(sm) =>
          List.exists(
            ~f=
              fun
              | ConstructorMap.Variant(_, _, Some(t)) =>
                go(~depth=depth + 1, ctx, t)
              | _ => false,
            sm,
          )
        | Prod(tys) => List.exists(~f=go(~depth=depth + 1, ctx), tys)
        | ProdExtension(t1, t2) =>
          go(~depth=depth + 1, ctx, t1) || go(~depth=depth + 1, ctx, t2)
        }
      );
  go(~depth=0, ctx, ty);
};

/* Equality up to alias expansion, WITHOUT deep normalization: the decision
   procedure for `fast_equal(normalize(ctx, a), normalize(ctx, b))` that
   expands alias heads lazily, only where the comparison actually reaches
   them (the OCaml/GHC discipline: peel one layer on demand; a compact
   alias meeting itself or its own expansion never unrolls the body).
   Heads are resolved with weak_head_normalize; Rec/Poly binders shadow
   their name via a dummy tvar exactly as normalize does.
   Two conservative divergences from the normalize-then-compare original,
   both returning false where it might have said true (callers use the
   result to decide ascription-wrapping/marks, where a false negative is
   safe): alpha-differing binders are not renamed, and comparisons deeper
   than the recursion cap report unequal rather than failing. */
let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool => {
  let rec go = (~depth, ctx: Ctx.t, a: t, b: t): bool =>
    if (depth > 256) {
      false;
    } else if (phys_equal(a, b) || fast_equal(a, b)) {
      true;
    } else {
      let go = go(~depth=depth + 1);
      let head = ty => {
        let ty = weak_head_normalize(ctx, ty);
        switch (term_of(ty)) {
        | Sig(_) => desugar_sig(ctx, ty)
        | _ => ty
        };
      };
      let a = head(a);
      let b = head(b);
      switch (term_of(a), term_of(b)) {
      | (Var(n1), Var(n2)) => String.equal(n1, n2) /* both unresolvable in ctx */
      | (List(x), List(y)) => go(ctx, x, y)
      | (Arrow(x1, y1), Arrow(x2, y2)) =>
        go(ctx, x1, x2) && go(ctx, y1, y2)
      | (Prod(xs), Prod(ys)) =>
        List.length(xs) == List.length(ys)
        && List.for_all2_exn(xs, ys, ~f=go(ctx))
      | (TupLabel(l1, x), TupLabel(l2, y)) =>
        fast_equal(l1, l2) && go(ctx, x, y)
      | (Sum(xs), Sum(ys)) => ConstructorMap.equal(go(ctx), xs, ys)
      | (Rec(tp1, x), Rec(tp2, y))
      | (Poly(tp1, x), Poly(tp2, y)) =>
        switch (TPat.tyvar_of_utpat(tp1), TPat.tyvar_of_utpat(tp2)) {
        | (Some(n1), Some(n2)) when String.equal(n1, n2) =>
          go(Ctx.extend_dummy_tvar(ctx, tp1), x, y)
        | _ => fast_equal(a, b)
        }
      /* Atoms, Unknowns, Labels, and anything alias-free: fast_equal
         already said false above, and heads are now alias-resolved, so
         differing constructors are genuinely unequal. */
      | _ => false
      };
    };
  go(~depth=0, ctx, a, b);
};

/* Whether a type alias [name] is recursive, given its definition [def]:
   Recursive(`rec name -> def`) when [def] mentions [name], and Plain, with
   [def] standing as written, otherwise. `type T = T` is Recursive, with the
   non-contractive `rec T -> T`. Only [def]'s own free variables are read,
   so a definition reaching [name] through another alias, as in
   `type y = x in type x = y`, is Plain. */
[@deriving show({with_path: false})]
type alias_def =
  | Plain
  | Recursive(t);

let recursive_def = (name: Var.t, def: t): alias_def =>
  List.exists(free_vars(def), ~f=String.equal(name))
    ? Recursive(Rec(TPat.fresh(Var(name)), def) |> temp) : Plain;

/* Structural canonicalization WITHOUT alias expansion: desugars Sig,
   computes tuple projections/extensions, dedups labels, strips wrapper
   noise — but leaves every alias compact. This is the right form for
   types EMBEDDED into elaborations (ascriptions, recorded elab_syn_ty):
   they only need to be resolvable in ctx, and expanding them is what
   made large-sum programs quadratically slow downstream. */
let canonicalize = (ctx: Ctx.t, ty: t): t =>
  normalize(~expand=_ => false, ctx, ty);

/* One binder to compare the bodies of two binding forms under, [body1]
   bound by [tp1] and [body2] by [tp2], with each body renamed to it. Its
   name must not be free in either form, or renaming would capture that
   free variable: the second binder, else the first, else a fresh name. */
let shared_binder =
    (tp1: TPat.t, body1: t, tp2: TPat.t, body2: t): (TPat.t, t, t) => {
  let free = (tp, body) =>
    lazy(free_vars(~bound=Option.to_list(TPat.tyvar_of_utpat(tp)), body));
  let (free1, free2) = (free(tp1, body1), free(tp2, body2));
  let free_in = (x, free) =>
    List.mem(Lazy.force(free), x, ~equal=String.equal);
  let rename = (x, tp, body) => subst(Var(x) |> temp, tp, body);
  switch (TPat.tyvar_of_utpat(tp1), TPat.tyvar_of_utpat(tp2)) {
  | (Some(x1), Some(x2)) when String.equal(x1, x2) => (tp1, body1, body2) /* no renaming needed */
  | (_, Some(x2)) when !free_in(x2, free1) => (
      tp2,
      rename(x2, tp1, body1),
      body2,
    )
  | (Some(x1), _) when !free_in(x1, free2) => (
      tp1,
      body1,
      rename(x1, tp2, body2),
    )
  | (Some(x), _)
  | (None, Some(x)) =>
    /* Source names may contain `_α`, so a generated name is checked. */
    let rec fresh = () => {
      let x' = fresh_var(x);
      free_in(x', free1) || free_in(x', free2) ? fresh() : x';
    };
    let fresh_name = fresh();
    let fresh_tp = Var(fresh_name) |> TPat.fresh;
    (
      fresh_tp,
      rename(fresh_name, tp1, body1),
      rename(fresh_name, tp2, body2),
    );
  | (None, None) => (tp2, body1, body2)
  };
};

/* [shared_binder] for binders that may bind several variables
   (`poly a, b -> …`), compared element-wise; None when the binder counts
   differ. A binder of holes only, as in the `poly ? -> ?` that a type
   application's callee is analyzed against, takes the other side's. */
let shared_binders =
    (tp1: TPat.t, body1: t, tp2: TPat.t, body2: t): option((TPat.t, t, t)) => {
  let holes = (tp: TPat.t) =>
    List.for_all(
      ~f=b => Option.is_none(TPat.tyvar_of_utpat(b)),
      TPat.binders_of(tp),
    );
  switch (TPat.binders_of(tp1), TPat.binders_of(tp2)) {
  | ([_], [_]) => Some(shared_binder(tp1, body1, tp2, body2))
  | _ when holes(tp1) => Some((tp2, body1, body2))
  | _ when holes(tp2) => Some((tp1, body1, body2))
  /* The same names in the same order: nothing to rename, and the first
     binder list is kept as it is (with its ids, which mark an implicit
     quantifier). */
  | (bs1, bs2)
      when
        List.equal(
          Option.equal(String.equal),
          List.map(~f=TPat.tyvar_of_utpat, bs1),
          List.map(~f=TPat.tyvar_of_utpat, bs2),
        )
        && List.for_all(bs1, ~f=b => Option.is_some(TPat.tyvar_of_utpat(b))) =>
    Some((tp1, body1, body2))
  | (bs1, bs2) when List.length(bs1) == List.length(bs2) =>
    /* All binders are renamed at once ([subst_many]): one at a time, a
       permuted list (`poly a, b` against `poly b, a`) would capture. Each
       position takes the second side's name, else the first's, as long
       as it is free in neither body and not already taken; otherwise a
       fresh name. */
    let names = bs => List.filter_map(~f=TPat.tyvar_of_utpat, bs);
    let free1 = lazy(free_vars(~bound=names(bs1), body1));
    let free2 = lazy(free_vars(~bound=names(bs2), body2));
    let mem = (x, xs) => List.mem(xs, x, ~equal=String.equal);
    let usable = (used, x) =>
      !mem(x, Lazy.force(free1))
      && !mem(x, Lazy.force(free2))
      && !mem(x, used);
    let (rev_targets, _) =
      List.fold2_exn(
        bs1,
        bs2,
        ~init=([], []),
        ~f=((rev_targets, used), b1, b2) => {
          let target =
            switch (TPat.tyvar_of_utpat(b2), TPat.tyvar_of_utpat(b1)) {
            | (Some(x), _) when usable(used, x) => Some(x)
            | (_, Some(x)) when usable(used, x) => Some(x)
            | (Some(x), _)
            | (None, Some(x)) =>
              let rec fresh = () => {
                let x' = fresh_var(x);
                usable(used, x') ? x' : fresh();
              };
              Some(fresh());
            | (None, None) => None
            };
          (
            [target, ...rev_targets],
            Option.value_map(target, ~default=used, ~f=x => [x, ...used]),
          );
        },
      );
    let targets = List.rev(rev_targets);
    let args =
      List.map(targets, ~f=target =>
        switch (target) {
        | Some(x) => Var(x) |> temp
        | None => Unknown(Internal) |> temp
        }
      );
    let binders =
      List.map2_exn(targets, bs2, ~f=(target, b2) =>
        switch (target) {
        | Some(x) => Var(x) |> TPat.fresh
        | None => b2
        }
      );
    Some((
      TPat.fresh(Tuple(binders)),
      subst_many(args, bs1, body1),
      subst_many(args, bs2, body2),
    ));
  | _ => None
  };
};

/* Bound on nested unfoldings of recursive families within one meet (see
   the family cases of [meet]). */
let max_family_unfoldings = 64;

/* [seen] holds the (recursive type, other type) pairs being met through an
   unrolling on the way here.

   Binding forms (`rec`, `poly`, `abs`) meet when their bodies do under
   a shared binder ([shared_binders]); a `poly ? -> …` binder of holes, the
   expected type of a type application's callee, matches a quantifier over
   any number of variables and takes its binders. A type application meets
   through beta reduction, and a recursive family at an argument through
   one unfolding at a time (see the family cases). */
let rec meet =
        (~seen: list((t, t))=[], ctx: Ctx.t, ty1: t, ty2: t): option(t) => {
  let meet' = meet(~seen, ctx);
  /* [ty_rec] against [ty] through [ty_rec]'s unrolling, which [meet_unrolled]
     meets in [ty_rec]'s position. A pair already in [seen] is consistent: the
     only way back to it is through heads that matched (Amadio and Cardelli),
     and the recursive type is its meet. The result is [ty_rec] itself when
     the meet is exactly its unrolling. */
  let through_unrolling =
      (
        ~unroll: t => option(t)=unroll,
        ty_rec: t,
        ty: t,
        meet_unrolled: (~seen: list((t, t)), t) => option(t),
      )
      : option(t) =>
    if (List.exists(seen, ~f=((r, o)) => equal(r, ty_rec) && equal(o, ty))) {
      Some(ty_rec);
    } else {
      let* ty_rec' = unroll(ty_rec);
      let+ ty_meet = meet_unrolled(~seen=[(ty_rec, ty), ...seen], ty_rec');
      equal(ty_rec', ty_meet) ? ty_rec : ty_meet;
    };
  switch (term_of(ty1), term_of(ty2)) {
  | (_, Parens(ty2))
  | (_, Projector(_, ty2)) => meet'(ty1, ty2)
  | (Parens(ty1), _)
  | (Projector(_, ty1), _) => meet'(ty1, ty2)
  | (TupLabel({term: ExplicitNonlabel, _}, ty1'), _) => meet'(ty1', ty2)
  | (_, TupLabel({term: ExplicitNonlabel, _}, ty2')) => meet'(ty1, ty2')
  | _ when Equality.syntactic.typ(ty1, ty2) => Some(ty1)
  | (Unknown(p1), Unknown(p2)) =>
    Some(Unknown(meet_type_provenance(p1, p2)) |> temp)
  | (Unknown(_), _) => Some(ty2)
  | (_, Unknown(_)) => Some(ty1)
  | (Var(n1), Var(n2)) =>
    if (String.equal(n1, n2)) {
      Some(ty1);
    } else {
      let ty1' = Ctx.lookup_alias(ctx, n1);
      let ty2' = Ctx.lookup_alias(ctx, n2);
      switch (ty1', ty2') {
      | (Some(ty1), Some(ty2)) => meet'(ty1, ty2)
      | (Some(ty1), None) => meet'(ty1, ty2)
      | (None, Some(ty2)) => meet'(ty1, ty2)
      | (None, None) => None
      };
    }
  | (Var(name), _) =>
    let* ty_name = Ctx.lookup_alias(ctx, name);
    let+ ty_meet = meet'(ty_name, ty2);
    equal(ty_name, ty_meet) ? ty1 : ty_meet;
  | (_, Var(name)) =>
    let* ty_name = Ctx.lookup_alias(ctx, name);
    let+ ty_meet = meet'(ty_name, ty1);
    equal(ty_name, ty_meet) ? ty2 : ty_meet;
  /* Note: Ordering of Unknown, Var, and Rec above is load-bearing! */
  | (ProdProjection(_), _) => meet'(weak_head_normalize(ctx, ty1), ty2)
  | (_, ProdProjection(_)) => meet'(ty1, weak_head_normalize(ctx, ty2))
  | (ProdExtension(_), _) => meet'(weak_head_normalize(ctx, ty1), ty2)
  | (_, ProdExtension(_)) => meet'(ty1, weak_head_normalize(ctx, ty2))
  /* A higher-kinded recursive family applied at an argument,
     `(rec L -> abs a -> body)(arg)`, is a normal form. One family is
     taken to be injective, so it meets itself by its arguments (unfolding
     both sides would never stop for a non-uniform family); against
     anything else it meets through one unfolding, like a `Rec`, with a
     depth bound for the same reason. */
  | (
      TypParamAp({term: Rec(_), _} as r1, a1),
      TypParamAp({term: Rec(_), _} as r2, a2),
    )
      when fast_equal(r1, r2) =>
    let+ a = meet'(a1, a2);
    TypParamAp(r1, a) |> temp;
  | (TypParamAp({term: Rec(_), _}, _), _)
  | (_, TypParamAp({term: Rec(_), _}, _))
      when List.length(seen) > max_family_unfoldings =>
    None
  | (TypParamAp({term: Rec(_), _}, _), _) =>
    through_unrolling(~unroll=unfold_family, ty1, ty2, (~seen, ty1') =>
      meet(~seen, ctx, ty1', ty2)
    )
  | (_, TypParamAp({term: Rec(_), _}, _)) =>
    through_unrolling(~unroll=unfold_family, ty2, ty1, (~seen, ty2') =>
      meet(~seen, ctx, ty1, ty2')
    )
  /* Any other application reduces by beta (`weak_head_normalize`), a
     hole applied to arguments to a hole; one that is stuck (its callee a
     type variable) meets only an application of the same shape. */
  | (TypParamAp(_), _)
  | (_, TypParamAp(_)) =>
    let ty1' = weak_head_normalize(ctx, ty1);
    let ty2' = weak_head_normalize(ctx, ty2);
    switch (term_of(ty1'), term_of(ty2')) {
    | (TypParamAp(f1, a1), TypParamAp(f2, a2))
        when equal(ty1', ty1) && equal(ty2', ty2) =>
      let* f = meet'(f1, f2);
      let+ a = meet'(a1, a2);
      TypParamAp(f, a) |> temp;
    | _ when equal(ty1', ty1) && equal(ty2', ty2) => None
    | _ => meet'(ty1', ty2')
    };
  | (TypTuple(ts1), TypTuple(ts2)) when List.length(ts1) == List.length(ts2) =>
    let* tys = ListUtil.map2_opt(meet', ts1, ts2);
    let+ tys = OptUtil.sequence(tys);
    TypTuple(tys) |> temp;
  | (TypTuple(_), _) => None
  | (Rec(tp1, body1), Rec(tp2, body2)) =>
    let (tp, body1, body2) = shared_binder(tp1, body1, tp2, body2);
    let+ ty_body = meet(~seen, Ctx.extend_dummy_tvar(ctx, tp), body1, body2);
    Rec(tp, ty_body) |> temp;
  /* A recursive type meets a structural one through its unrolling; a
     non-contractive type has no unrolling and meets nothing. */
  | (Rec(_), _) =>
    through_unrolling(ty1, ty2, (~seen, ty1') => meet(~seen, ctx, ty1', ty2))
  | (_, Rec(_)) =>
    through_unrolling(ty2, ty1, (~seen, ty2') => meet(~seen, ctx, ty1, ty2'))
  | (Poly(tp1, body1), Poly(tp2, body2)) =>
    let* (tp, body1, body2) = shared_binders(tp1, body1, tp2, body2);
    let+ ty_body = meet(~seen, Ctx.extend_dummy_tvar(ctx, tp), body1, body2);
    Poly(tp, ty_body) |> temp;
  | (TypAbs(tp1, body1), TypAbs(tp2, body2)) =>
    let* (tp, body1, body2) = shared_binders(tp1, body1, tp2, body2);
    let+ ty_body = meet(~seen, Ctx.extend_dummy_tvar(ctx, tp), body1, body2);
    TypAbs(tp, ty_body) |> temp;
  | (TypAbs(_), _) => None
  | (Poly(_), _) => None
  | (Atom(c1), Atom(c2)) when Atom.equal_cls(c1, c2) => Some(ty1)
  | (Atom(_), _) => None
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => Some(ty1)
  | (DrvQuoteTy(_), _) => None
  | (Label(name1), Label(name2))
      when LabeledTuple.equal_label(name1, name2) =>
    Some(ty1)
  | (Label(_), _) => None
  | (Arrow(ty1, ty2), Arrow(ty1', ty2')) =>
    let* ty1 = meet'(ty1, ty1');
    let+ ty2 = meet'(ty2, ty2');
    Arrow(ty1, ty2) |> temp;
  | (Arrow(_), _) => None
  | (TupLabel(lab1, ty1'), TupLabel(lab2, ty2')) =>
    let* lab = meet'(lab1, lab2);
    let+ ty = meet'(ty1', ty2');
    TupLabel(lab, ty) |> temp;
  | (TupLabel(_), _) => None
  | (Prod(tys1), Prod(tys2)) =>
    let tys1 =
      remove_duplicate_labels(
        ~duplicate_labels=
          LabeledTuple.get_duplicate_labels(match_tup_label, tys1),
        tys1,
      );
    let tys2 =
      remove_duplicate_labels(
        ~duplicate_labels=
          LabeledTuple.get_duplicate_labels(match_tup_label, tys2),
        tys2,
      );

    if (List.length(tys1) != List.length(tys2)) {
      None;
    } else {
      let* tys = ListUtil.map2_opt(meet', tys1, tys2);
      let+ tys = OptUtil.sequence(tys);
      Prod(tys) |> temp;
    };
  | (Prod(_), _) => None
  | (Sum(sm1), Sum(sm2)) =>
    let+ sm' = ConstructorMap.meet(equal, meet(~seen, ctx), sm1, sm2);
    Sum(sm') |> temp;
  | (Sum(_), _) => None
  | (List(ty1), List(ty2)) =>
    let+ ty = meet'(ty1, ty2);
    List(ty) |> temp;
  | (List(_), _) => None
  | (ProofOf(e1), ProofOf(e2)) =>
    Equality.semantic.exp(e1, e2) ? Some(ty1) : None
  | (ProofOf(_), _) => None
  // We would prefer for this to be a sort difference and never appear in a meet.
  // These get marked in statics but that does not remove them from the utyp's propagated on parents.
  | (ExplicitNonlabel, _) => None
  | (Sig(_), _) => None
  };
};

/* REQUIRES NORMALIZED TYPES
   Remove synswitches from t1 by matching against t2 */
let rec match_synswitch = (t1: t, t2: t) => {
  let (term1, rewrap1) = unwrap(t1);
  switch (term1, term_of(t2)) {
  | (Parens(t1), _) => Parens(match_synswitch(t1, t2)) |> rewrap1
  | (Projector(data, t1), _) =>
    Projector(data, match_synswitch(t1, t2)) |> rewrap1
  | (Unknown(SynSwitch), _) => t2
  // These cases can't have a synswitch inside
  | (Unknown(_), _)
  | (Atom(_), _)
  | (DrvQuoteTy(_), _)
  | (Label(_), _)
  | (ExplicitNonlabel, _)
  | (Var(_), _)
  | (Rec(_), _)
  | (TypAbs(_), _)
  | (ProofOf(_), _)
  | (ProdProjection(_), _)
  | (ProdExtension(_), _) => t1
  // These might
  | (List(ty1), List(ty2)) => List(match_synswitch(ty1, ty2)) |> rewrap1
  | (List(_), _) => t1
  | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
    TypParamAp(match_synswitch(t1a, t2a), match_synswitch(t1b, t2b))
    |> rewrap1
  | (TypParamAp(_), _) => t1
  | (TypTuple(ts1), TypTuple(ts2)) when List.length(ts1) == List.length(ts2) =>
    TypTuple(List.map2_exn(ts1, ts2, ~f=match_synswitch)) |> rewrap1
  | (TypTuple(_), _) => t1
  | (Arrow(ty1, ty2), Arrow(ty1', ty2')) =>
    Arrow(match_synswitch(ty1, ty1'), match_synswitch(ty2, ty2')) |> rewrap1
  | (Arrow(_), _) => t1
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    let tys = List.map2_exn(tys1, tys2, ~f=match_synswitch);
    Prod(tys) |> rewrap1;
  | (Prod(_), _) => t1
  | (TupLabel(label1, ty1), TupLabel(label2, ty2)) =>
    TupLabel(match_synswitch(label1, label2), match_synswitch(ty1, ty2))
    |> rewrap1
  | (TupLabel(_, _), _) => t1
  | (Sum(sm1), Sum(sm2)) =>
    let sm' =
      ConstructorMap.match_synswitch(match_synswitch, equal, sm1, sm2);
    Sum(sm') |> rewrap1;
  | (Sum(_), _) => t1
  // HACK[Matt]: The only possible poly is `Poly Syn -> Syn`
  | (Poly(_), Poly(_)) => t2
  | (Poly(_), _) => t1
  | (Sig(_), _) => t1
  };
};

let meet_all = (~empty: t, ctx: Ctx.t, ts: list(t)): option(t) =>
  List.fold_left(
    ~f=(acc, ty) => OptUtil.and_then(meet(ctx, ty), acc),
    ~init=Some(empty),
    ts,
  );

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  Option.is_some(meet(ctx, ty1, ty2));

/**
   * Determines if one type (`ty1`) is more precise than another type (`ty2`) within a given context (`ctx`).
   *
   * @return - `true` if `ty1` is more precise than `ty2`, otherwise `false`.
   */
let is_more_precise = (ctx: Ctx.t, ty1: t, ty2: t): bool => {
  let met = meet(ctx, ty1, ty2);
  switch (met) {
  | None => false
  | Some(met) => Equality.semantic.typ(met, ty1)
  };
};

let rec get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) => {
  let ty = weak_head_normalize(ctx, ty);
  switch (term_of(ty)) {
  | Parens(ty) => get_sum_constructors(ctx, ty)
  | Sum(sm) => Some(sm)
  /* A higher-kinded recursive family at an argument: one unfolding
     exposes its sum, whose payloads refer back to the family at their
     own (possibly different, for non-uniform recursion) arguments. */
  | TypParamAp({term: Rec(_), _}, _) =>
    let rec sum_of = (ty: t) =>
      switch (term_of(ty)) {
      | Parens(ty) => sum_of(ty)
      | Sum(sm) => Some(sm)
      | _ => None
      };
    Option.bind(unfold_family(ty), ~f=sum_of);
  | Rec(_) =>
    /* Unrolled so that the constructor types do not mention the rec
       parameter. */
    switch (unroll(ty)) {
    | None => None
    | Some(ty) =>
      switch (term_of(ty)) {
      | Sum(sm) => Some(sm)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | Prod(_)
      | ExplicitNonlabel
      | Label(_)
      | TupLabel(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_) => None
      }
    }
  | _ => None
  };
};

let rec is_syn = (ty: t): bool =>
  switch (ty |> term_of) {
  | TupLabel(_, x)
  | Parens(x)
  | Projector(_, x) => is_syn(x)
  | Unknown(SynSwitch) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | ExplicitNonlabel
  | Sig(_) => false
  };

let rec is_ana_atom = (ty: t) =>
  switch (ty |> term_of) {
  | TupLabel(_, x)
  | Parens(x)
  | Projector(_, x) => is_ana_atom(x)
  | Atom(a) => Some(a)
  | DrvQuoteTy(_)
  | Unknown(_)
  | ExplicitNonlabel
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sum(_)
  | Sig(_) => None
  };

let rec is_syn_plus = (ty: t): bool =>
  switch (ty |> term_of) {
  | TupLabel(_, x)
  | Parens(x)
  | Projector(_, x) => is_syn_plus(x)
  | Unknown(SynSwitch) => true
  | Arrow(t1, t2) => is_syn(t1) && is_syn_plus(t2)
  | Poly(_, t) => is_syn(t)
  | TypAbs(_, t) => is_syn(t)
  | ProofOf(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | ExplicitNonlabel
  | Label(_)
  | Var(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | List(_)
  | Prod(_)
  | Sum(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

let rec is_arrow_like = (ty: t): bool =>
  switch (term_of(ty)) {
  | Unknown(_) => true
  | Arrow(_, _) => true
  | Poly(_, t) => is_arrow_like(t)
  | Parens(t)
  | Projector(_, t) => is_arrow_like(t)
  | _ => false
  };

/* Does the type require parentheses when on the left of an arrow for printing? */
let rec needs_parens = (ty: t): bool =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => needs_parens(ty)
  | Unknown(_)
  | Atom(_)
  | ExplicitNonlabel
  | Label(_)
  | DrvQuoteTy(_)
  | List(_) /* is already wrapped in [] */
  | ProofOf(_)
  | Var(_) => false
  | ProdProjection(_, _)
  | ProdExtension(_, _)
  | TupLabel(_, _)
  | Rec(_, _)
  | Poly(_, _)
  | TypAbs(_, _)
  | TypParamAp(_, _)
  | TypTuple(_) /* TypTuple is the bare argument bundle in `T(a, b)`; if
                   it ever appears outside a TypParamAp position we wrap so
                   downstream readers don't conflate it with a tuple. */
  | Arrow(_, _)
  | Prod(_)
  | Sum(_) => true /* disambiguate between (A + B) -> C and A + (B -> C) */
  | Sig(_) => false /* already wrapped in {} */
  };

let rec pretty_print_tvar = (tv: TPat.t): string =>
  switch (IdTagged.term_of(tv)) {
  | Var(x) => x
  | Param(head, params) =>
    pretty_print_tvar(head)
    ++ "("
    ++ String.concat(~sep=", ", List.map(~f=pretty_print_tvar, params))
    ++ ")"
  | Tuple(tps) =>
    String.concat(~sep=", ", List.map(~f=pretty_print_tvar, tps))
  | Parens(inner) => "(" ++ pretty_print_tvar(inner) ++ ")"
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => "?"
  };

/* Essentially recreates web/view/Type.re's view_ty but with string output */
let rec pretty_print = (ty: t): string =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => pretty_print(ty)
  | Unknown(_) => "?"
  | Atom(Int) => "Int"
  | Atom(Float) => "Float"
  | Atom(Bool) => "Bool"
  | Atom(String) => "String"
  | DrvQuoteTy(d) => DrvSort.to_string(d)
  | Atom(Nat) => "Nat"
  | Atom(SInt) => "SInt"
  | Var(tvar) => tvar
  | TypAbs(tv, t) =>
    "abs " ++ pretty_print_tvar(tv) ++ " -> " ++ pretty_print(t)
  | TypParamAp(t1, t2) =>
    /* a single tuple argument keeps its own parens: `T((a, b))` */
    let arg =
      switch (term_of(t2)) {
      | Prod([_, _, ..._]) => "(" ++ pretty_print(t2) ++ ")"
      | _ => pretty_print(t2)
      };
    pretty_print(t1) ++ "(" ++ arg ++ ")";
  | TypTuple(ts) => String.concat(~sep=", ", List.map(~f=pretty_print, ts))
  | List(t) => "[" ++ pretty_print(t) ++ "]"
  | Arrow(t1, t2) => paren_pretty_print(t1) ++ " -> " ++ pretty_print(t2)
  | Sum(sm) =>
    switch (sm) {
    | [] => "+?"
    | [t0] => "+" ++ ctr_pretty_print(t0)
    | [t0, ...ts] =>
      List.fold_left(
        ~f=(acc, t) => acc ++ " + " ++ ctr_pretty_print(t),
        ~init=ctr_pretty_print(t0),
        ts,
      )
    }
  | Prod([]) => "()"
  | Prod([t0, ...ts]) =>
    "("
    ++ List.fold_left(
         ~f=(acc, t) => acc ++ ", " ++ pretty_print(t),
         ~init=pretty_print(t0),
         ts,
       )
    ++ ")"
  | ProdProjection(t, label) =>
    pretty_print(t) ++ "." ++ pretty_print(label)
  | ProdExtension(t, label) =>
    pretty_print(t) ++ " + " ++ pretty_print(label)
  | Label(name) => name
  | ExplicitNonlabel => "_"
  | TupLabel(label, t) => pretty_print(label) ++ "=" ++ pretty_print(t)
  | Rec(tv, t) =>
    "rec " ++ pretty_print_tvar(tv) ++ " -> " ++ pretty_print(t)
  | Poly(tv, t) =>
    "poly " ++ pretty_print_tvar(tv) ++ " -> " ++ pretty_print(t)
  | ProofOf(_e) => "yes <e> indeed"
  | Sig(items) =>
    let sig_item_str = (item: Sig.t) =>
      switch (item.term) {
      | SigLet(p) =>
        "let "
        ++ (
          switch (IdTagged.term_of(p)) {
          | Var(x) => x
          | Asc(p', t) =>
            (
              switch (IdTagged.term_of(p')) {
              | Var(x) => x
              | _ => "?"
              }
            )
            ++ " : "
            ++ pretty_print(t)
          | _ => "?"
          }
        )
      | SigType(tp, t) =>
        "type " ++ pretty_print_tvar(tp) ++ " = " ++ pretty_print(t)
      | EmptyHole => "?"
      | Invalid(s) => s
      | MultiHole(_) => "?"
      };
    "{ "
    ++ String.concat(~sep="; ", List.map(~f=sig_item_str, items))
    ++ " }";
  }
and ctr_pretty_print =
  fun
  | ConstructorMap.Variant(ctr, _, None) => ctr
  | ConstructorMap.Variant(ctr, _, Some(t)) =>
    ctr ++ "(" ++ pretty_print(t) ++ ")"
  | ConstructorMap.BadEntry(_) => "?"
and paren_pretty_print = typ =>
  if (needs_parens(typ)) {
    "(" ++ pretty_print(typ) ++ ")";
  } else {
    pretty_print(typ);
  };

/**
 * Converts a list of types (`tys`) into a product type.
 *
 * @param tys - A list of types to be combined into a product type.
 * @return A product type representing the combination of the input types
 */
let to_product = (tys: list(t)): t => TempGrammar.Typ.(prod(tys));

/* Every id in a type, including the variant_ann ids on Sum constructors. */
let all_ids = (ty: t): list(Id.t) => {
  let ids = ref([]);
  let _ =
    Grammar.map_typ_annotation(
      (t: IdTagged.IdTag.t) => {
        ids := t.ids @ ids^;
        t;
      },
      ty: t,
    );
  let rec collect_ann_ids = (ty: t) => {
    switch (term_of(ty)) {
    | Sum(variants) =>
      List.iter(
        ~f=
          fun
          | ConstructorMap.Variant(_, ann, opt) => {
              ids := ann.ids @ ids^;
              Option.iter(~f=collect_ann_ids, opt);
            }
          | BadEntry(t) => collect_ann_ids(t),
        variants,
      )
    | Arrow(t1, t2)
    | TupLabel(t1, t2)
    | ProdExtension(t1, t2)
    | ProdProjection(t1, t2)
    | TypParamAp(t1, t2) =>
      collect_ann_ids(t1);
      collect_ann_ids(t2);
    | List(t)
    | Parens(t)
    | Projector(_, t)
    | Rec(_, t)
    | Poly(_, t)
    | TypAbs(_, t) => collect_ann_ids(t)
    | Prod(ts)
    | TypTuple(ts) => List.iter(~f=collect_ann_ids, ts)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | ProofOf(_)
    | Sig(_) => ()
    };
  };
  collect_ann_ids(ty);
  ids^;
};

/* Every id in one constructor variant. */
let variant_all_ids = (v: ConstructorMap.variant(t)): list(Id.t) =>
  switch (v) {
  | Variant(_, ann, Some(t)) => ann.ids @ all_ids(t)
  | Variant(_, ann, None) => ann.ids
  | BadEntry(t) => all_ids(t)
  };

/* The ids of the nodes of [ty'] that [ty] does not account for -- what has
   to be marked to show how [ty'] differs. Ids in either type must be
   distinct, or the result names the wrong nodes.

   [expanded_aliases] names the aliases already expanded on the way here, so
   a cycle through the context (`type A = (B) in type B = (A)`) stops rather
   than expanding forever. Only the arms that see the same position again --
   alias expansion and the nodes that carry no meaning of their own -- thread
   it; descending into a component starts over. */
let rec diff =
        (
          ~ctx: option(Ctx.t)=?,
          ~expanded_aliases: list(string)=[],
          ty: t,
          ty': t,
        )
        : list(Id.t) => {
  let get_ids = () => all_ids(ty');
  let expand = name =>
    if (List.exists(expanded_aliases, ~f=String.equal(name))) {
      None;
    } else {
      ctx |> Option.map(~f=Ctx.lookup_alias(_, name)) |> Option.join;
    };
  switch (term_of(ty), term_of(ty')) {
  | (Parens(t1), _) => diff(~ctx?, ~expanded_aliases, t1, ty')
  | (_, Projector(_, t2)) => diff(~ctx?, ~expanded_aliases, ty, t2)
  | (Projector(_, t1), _) => diff(~ctx?, ~expanded_aliases, t1, ty')
  /* Parens carry no meaning of their own, so they take the verdict of the
     node they wrap: marked when that node is itself replaced, unmarked when
     it merely contains something that changed. `(Int, ?)` vs `(Int, String)`
     leaves the parens alone -- still the same tuple, one component differs --
     while `?` vs `(a=Int)` marks them, the tuple being wholly new. */
  | (_, Parens(t2)) =>
    let inner = diff(~ctx?, ~expanded_aliases, ty, t2);
    let wrapped_replaced =
      IdTagged.ids(t2)
      |> List.exists(~f=id => List.mem(inner, id, ~equal=Id.equal));
    wrapped_replaced ? IdTagged.ids(ty') @ inner : inner;
  /* Runtime knowing less than statics is not something runtime supplied:
     `?` on the right is unmarked whatever stands on the left. */
  | (_, Unknown(_)) => []
  | (Unknown(_), _) => get_ids()
  | (Atom(c1), Atom(c2)) when Atom.equal_cls(c1, c2) => []
  | (Atom(_), _) => get_ids()
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => []
  | (DrvQuoteTy(_), _) => get_ids()
  | (Label(l1), Label(l2)) when String.equal(l1, l2) => []
  | (Label(_), _) => get_ids()
  | (ExplicitNonlabel, ExplicitNonlabel) => []
  | (ExplicitNonlabel, _) => get_ids()
  | (Var(v1), Var(v2)) when String.equal(v1, v2) => []
  | (Var(name), _) =>
    switch (expand(name)) {
    | Some(expanded) =>
      diff(
        ~ctx?,
        ~expanded_aliases=[name, ...expanded_aliases],
        expanded,
        ty',
      )
    | None => get_ids()
    }
  /* An alias prints as one token carrying the Var node's own ids, so the
     expansion decides only WHETHER it differs; the ids returned are the
     Var's, and the verdict is all-or-nothing. */
  | (_, Var(name)) =>
    switch (expand(name)) {
    | Some(expanded) =>
      List.is_empty(
        diff(
          ~ctx?,
          ~expanded_aliases=[name, ...expanded_aliases],
          ty,
          expanded,
        ),
      )
        ? [] : get_ids()
    | None => get_ids()
    }
  | (Rec(tp1, t1), Rec(tp2, t2)) when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  | (Rec(_), _) => get_ids()
  | (Poly(tp1, t1), Poly(tp2, t2)) when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  | (Poly(_), _) => get_ids()
  | (TypAbs(tp1, t1), TypAbs(tp2, t2))
      when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  | (TypAbs(_), _) => get_ids()
  | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
    diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
  | (TypParamAp(_), _) => get_ids()
  | (TypTuple(tys1), TypTuple(tys2))
      when List.length(tys1) == List.length(tys2) =>
    List.map2_exn(tys1, tys2, ~f=diff(~ctx?)) |> List.concat
  | (TypTuple(_), _) => get_ids()
  | (ProofOf(e1), ProofOf(e2)) =>
    Equality.syntactic.exp(e1, e2) ? [] : get_ids()
  | (ProofOf(_), _) => get_ids()
  | (Arrow(t1a, t1b), Arrow(t2a, t2b)) =>
    diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
  | (Arrow(_), _) => get_ids()
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    List.map2_exn(tys1, tys2, ~f=diff(~ctx?)) |> List.concat
  | (Prod(_), _) => get_ids()
  | (TupLabel(l1, t1), TupLabel(l2, t2)) =>
    diff(~ctx?, l1, l2) @ diff(~ctx?, t1, t2)
  | (TupLabel(_, _), _) => get_ids()
  | (List(t1), List(t2)) => diff(~ctx?, t1, t2)
  | (List(_), _) => get_ids()
  | (ProdProjection(t1, t2), ProdProjection(t1', t2')) =>
    diff(~ctx?, t1, t1') @ diff(~ctx?, t2, t2')
  | (ProdProjection(_, _), _) => get_ids()
  | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
    diff(~ctx?, t1, t1') @ diff(~ctx?, t2, t2')
  | (ProdExtension(_, _), _) => get_ids()
  | (Sum(sm1), Sum(sm2)) =>
    let (inter, left, right) =
      ConstructorMap.venn_regions(
        ConstructorMap.same_constructor(fast_equal),
        sm1,
        sm2,
      );
    if (!List.is_empty(left)) {
      /* A constructor missing on the right makes the whole Sum different. */
      get_ids();
    } else {
      let matched_ids =
        List.concat_map(
          ~f=
            ((v1, v2)) =>
              switch (v1, v2) {
              | (
                  ConstructorMap.Variant(_, _, Some(t1)),
                  ConstructorMap.Variant(_, _, Some(t2)),
                ) =>
                diff(~ctx?, t1, t2)
              | (
                  ConstructorMap.Variant(_, _, None),
                  ConstructorMap.Variant(_, _, None),
                ) =>
                []
              | (ConstructorMap.BadEntry(t1), ConstructorMap.BadEntry(t2)) =>
                diff(~ctx?, t1, t2)
              | (_, v2) => variant_all_ids(v2)
              },
          inter,
        );
      let right_ids = List.concat_map(~f=variant_all_ids, right);
      matched_ids @ right_ids;
    };
  | (Sum(_), _) => get_ids()
  | (Sig(_), Sig(_)) when fast_equal(ty, ty') => []
  | (Sig(_), _) => get_ids()
  };
};
