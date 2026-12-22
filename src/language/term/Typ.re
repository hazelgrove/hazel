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
    annotation: IdTagged.IdTag.temp,
  };

let all_ids_temp = {
  let f:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a)
   =
    (continue, exp) =>
      {
        term: exp.term,
        annotation: IdTagged.IdTag.temp,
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
  | Projector(_)
  | Splice(_) => Projector
  | Sum(_) => Sum
  | Rec(_) => Rec
  | Poly(_) => Poly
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
  | ProofOf => "Proof type"
  | ProdProjection => "Tuple projection"
  | ProdExtension => "Tuple extension"
  | Sig => "Signature type";

let rec is_arrow = (typ: t) => {
  switch (typ.term) {
  | Parens(typ)
  | Projector(_, typ)
  | Splice(typ)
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
  | Sum(_)
  | Poly(_)
  | ProofOf(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };
};

let is_atom = (ty: t): bool =>
  switch (ty.term) {
  | Atom(_) => true
  | DrvQuoteTy(_)
  | ProofOf(_)
  | Parens(_)
  | Projector(_)
  | Splice(_)
  | TupLabel(_)
  | Arrow(_)
  | Unknown(_)
  | List(_)
  | Label(_)
  | ExplicitNonlabel
  | Prod(_)
  | Var(_)
  | Sum(_)
  | Poly(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

let rec has_fun = (typ: t) =>
  switch (typ.term) {
  | Parens(typ)
  | Projector(_, typ)
  | Splice(typ)
  | TupLabel(_, typ)
  | ProdProjection(typ, _) => has_fun(typ)
  | Arrow(_)
  | Poly(_)
  | ProofOf(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_) => false
  | List(t) => has_fun(t)
  | Rec(_, t) => has_fun(t)
  | Sum(sm) =>
    List.exists(
      fun
      | ConstructorMap.Variant(_, _, Some(t)) => has_fun(t)
      | _ => false,
      sm,
    )
  | Prod(tys) => List.exists(has_fun, tys)
  | ProdExtension(t1, t2) => has_fun(t1) || has_fun(t2)
  | Sig(items) =>
    List.exists(
      (m: Sig.member) =>
        switch (m) {
        | Val(_, ty) => has_fun(ty)
        | TypeManifest(_)
        | TypeAbstract(_) => false
        },
      Sig.members(items),
    )
  };

let rec is_poly = (typ: t) => {
  switch (typ.term) {
  | Parens(typ)
  | Projector(_, typ)
  | Splice(typ)
  | TupLabel(_, typ) => is_poly(typ)
  | Poly(_) => true
  | ProofOf(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Arrow(_)
  | List(_)
  | Label(_)
  | ExplicitNonlabel
  | Prod(_)
  | Var(_)
  | Sum(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };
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

let add_source =
  List.map2((id, ty) =>
    {
      id,
      ty,
    }
  );

/* Strip location information from a list of sources */
let of_source = List.map((source: source) => source.ty);

/* How type provenance information should be collated when
   meeting unknown types. This probably requires more thought,
   but right now TypeHole strictly predominates over Internal
   which strictly predominates over SynSwitch. */
let meet_type_provenance =
    (p1: TermBase.type_provenance, p2: TermBase.type_provenance)
    : TermBase.type_provenance =>
  switch (p1, p2) {
  | (Hole(h1), Hole(h2)) when h1 == h2 => Hole(h1)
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
  | Projector(_, ty)
  | Splice(ty) => strip_wrappers(ty)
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
  | Sig(_) => ty
  };

let rec match_tup_optional_label = (ty: t) =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => match_tup_optional_label(ty)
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
  | Var(v) => List.mem(v, bound) ? [] : [v]
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => free_vars(~bound, ty)
  | List(ty) => free_vars(~bound, ty)
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => free_vars(~bound, t1) @ free_vars(~bound, t2)
  | Sum(sm) => ConstructorMap.free_variables(free_vars(~bound), sm)
  | Prod(tys) => List.concat_map(free_vars(~bound), tys)
  | ProdProjection(t1, _) => free_vars(~bound, t1)
  | TupLabel(_, ty) => free_vars(~bound, ty)
  | Rec(x, ty)
  | Poly(x, ty) =>
    free_vars(~bound=(x |> TPat.tyvar_of_utpat |> Option.to_list) @ bound, ty)
  | ProofOf(_) => []
  | Sig(items) =>
    /* Type members bind their name for the items that follow. */
    items
    |> List.fold_left(
         ((bound, acc), item) =>
           switch (Sig.member_of_item(item)) {
           | Some(Val(_, ty)) => (bound, acc @ free_vars(~bound, ty))
           | Some(TypeManifest(name, ty)) => (
               [name, ...bound],
               acc @ free_vars(~bound, ty),
             )
           | Some(TypeAbstract(name)) => ([name, ...bound], acc)
           | None => (bound, acc)
           },
         (bound, []),
       )
    |> snd
  };

let rec vars = (ty: t): list(Var.t) =>
  switch (ty.term) {
  | Atom(_)
  | DrvQuoteTy(_) => []
  | Unknown(_) => []
  | Var(x) => [x]
  | Arrow(ty1, ty2) => vars(ty1) @ vars(ty2)
  | Prod(tys) => List.concat_map(vars, tys)
  | Sum(sm) =>
    List.concat_map(
      fun
      | ConstructorMap.BadEntry(_) => []
      | Variant(_, _, None) => []
      | Variant(_, _, Some(typ)) => vars(typ),
      sm,
    )
  | Rec({term: Var(x), _}, ty) =>
    /* Remove recursive type references */
    vars(ty) |> List.filter((x': string) => x' != x)
  | Rec(_, ty) => vars(ty)
  | List(ty) => vars(ty)
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => vars(ty)
  | Poly({term: Var(x), _}, ty) =>
    vars(ty) |> List.filter((x': string) => x' != x)
  | Poly(_, ty) => vars(ty)
  | ProofOf(_) => []
  | ExplicitNonlabel
  | Label(_) => []
  | TupLabel(_, ty)
  | ProdProjection(ty, _) => vars(ty)
  | ProdExtension(ty1, ty2) => vars(ty1) @ vars(ty2)
  | Sig(_) => []
  };

let rec aliases_deep = (ctx: Ctx.t, ty: t): list((string, t)) => {
  let defs =
    List.concat_map(
      var =>
        switch (Ctx.lookup_alias(ctx, var)) {
        | Some(ty) => [(var, ty)]
        | None => [(var, fresh(Unknown(Internal)))]
        },
      vars(ty),
    )
    |> List.sort_uniq(((x, _), (y, _)) => compare(x, y));
  let rec_calls =
    List.concat_map(((_, ty')) => aliases_deep(ctx, ty'), defs);
  rec_calls @ defs;
};

let var_count = ref(0);
let fresh_var = (var_name: string) => {
  let x = var_count^;
  var_count := x + 1;
  var_name ++ "_α" ++ string_of_int(x);
};

/* Calculates the total number of nodes (compound
   and leaf) in the type AST. */
let rec num_nodes = (ty: t): int => {
  switch (ty.term) {
  | Atom(_)
  | DrvQuoteTy(_)
  | Unknown(_) => 1
  | Var(_) => 1
  | Arrow(t1, t2) => 1 + num_nodes(t1) + num_nodes(t2)
  | Prod(tys) =>
    1 + List.fold_left((acc, ty) => acc + num_nodes(ty), 0, tys)
  | Sum(sm) =>
    1
    + List.fold_left(
        (acc, variant) =>
          switch (variant) {
          | ConstructorMap.BadEntry(_) => acc
          | Variant(_, _, ty) =>
            acc + Util.OptUtil.get(() => 0, Option.map(num_nodes, ty))
          },
        0,
        sm,
      )
  | Rec(_, ty) => 1 + num_nodes(ty)
  | List(ty) => 1 + num_nodes(ty)
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => 1 + num_nodes(ty)
  | Poly(_, ty) => 1 + num_nodes(ty)
  | ExplicitNonlabel
  | Label(_) => 1
  | TupLabel(_, ty) => 1 + num_nodes(ty)
  | ProofOf(_) => 10 // TODO[Matt]: this is a hack to make sure that Yes types are not counted as small
  | ProdProjection(ty1, ty2) => 1 + num_nodes(ty1) + num_nodes(ty2)
  | ProdExtension(ty1, ty2) => 1 + num_nodes(ty1) + num_nodes(ty2)
  | Sig(_) => 1
  };
};

/* Number of Unknown constructors in type AST */
let rec count_unknowns = (ty: t): int =>
  switch (ty.term) {
  | Unknown(_) => 1
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_) => 0
  | Arrow(t1, t2) => count_unknowns(t1) + count_unknowns(t2)
  | Prod(tys) =>
    List.fold_left((acc, ty) => acc + count_unknowns(ty), 0, tys)
  | Sum(sm) =>
    List.fold_left(
      (acc, variant) =>
        switch (variant) {
        | ConstructorMap.BadEntry(_) => acc
        | Variant(_, _, ty) =>
          acc + Util.OptUtil.get(() => 0, Option.map(count_unknowns, ty))
        },
      0,
      sm,
    )
  | Rec(_, ty) => count_unknowns(ty)
  | List(ty) => count_unknowns(ty)
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => count_unknowns(ty)
  | Poly(_, ty) => count_unknowns(ty)
  | ProofOf(_) => 0
  | ExplicitNonlabel
  | Label(_) => 0
  | TupLabel(_, ty) => count_unknowns(ty)
  | ProdProjection(ty1, _) => count_unknowns(ty1)
  | ProdExtension(ty1, ty2) => count_unknowns(ty1) + count_unknowns(ty2)
  | Sig(items) =>
    List.fold_left(
      (acc, m: Sig.member) =>
        switch (m) {
        | Val(_, ty)
        | TypeManifest(_, ty) => acc + count_unknowns(ty)
        | TypeAbstract(_) => acc
        },
      0,
      Sig.members(items),
    )
  };

let contains_unknown = (ty: t): bool => count_unknowns(ty) > 0;

let rec contains_sum_or_var = (ty: t): bool =>
  switch (ty.term) {
  | Atom(_)
  | DrvQuoteTy(_)
  | Unknown(_) => false
  | Var(_)
  | Sum(_) => true
  | Arrow(t1, t2) => contains_sum_or_var(t1) || contains_sum_or_var(t2)
  | Prod(tys) => List.exists(contains_sum_or_var, tys)
  | Rec(_, ty) => contains_sum_or_var(ty)
  | List(ty) => contains_sum_or_var(ty)
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => contains_sum_or_var(ty)
  | Poly(_, ty) => contains_sum_or_var(ty)
  | ProofOf(_) => false
  | ProdProjection(ty1, _) => contains_sum_or_var(ty1)
  | ProdExtension(ty1, ty2) =>
    contains_sum_or_var(ty1) || contains_sum_or_var(ty2)
  | ExplicitNonlabel
  | Label(_) => false
  | TupLabel(_, ty) => contains_sum_or_var(ty)
  | Sig(_) => false
  };

/* Capture-avoiding substitution of `s` for `x` in `ty`.

   When recursing under a type binder `Poly(tp2, body)` or `Rec(tp2, body)`
   whose name occurs free in `s`, naive substitution would let occurrences of
   that name introduced by substituting `s` be captured by the binder. To
   avoid this, we alpha-rename the clashing binder to a fresh name (via
   `fresh_var`) before recursing. The inner subst used for renaming is itself
   capture-avoiding, so repeated collisions are handled naturally. */
let rec subst = (s: t, x: TPat.t, ty: t): t => {
  let avoid_capture = (tp2: TPat.t, body: t): (TPat.t, t) =>
    switch (TPat.tyvar_of_utpat(tp2)) {
    | Some(name) when List.mem(name, free_vars(s)) =>
      let fresh = fresh_var(name);
      let tp2': TPat.t = Var(fresh) |> TPat.fresh;
      let body' = subst(Var(fresh) |> temp, tp2, body);
      (tp2', body');
    | _ => (tp2, body)
    };
  switch (TPat.tyvar_of_utpat(x)) {
  | Some(str) =>
    let (term, rewrap) = Annotated.unwrap(ty);
    switch (term) {
    | Atom(_)
    | Label(_)
    | ExplicitNonlabel
    | Unknown(_)
    | ProofOf(_) => ty
    | Arrow(ty1, ty2) =>
      let ty1' = subst(s, x, ty1);
      let ty2' = subst(s, x, ty2);
      if (ty1' === ty1 && ty2' === ty2) {
        ty;
      } else {
        Grammar.Arrow(ty1', ty2') |> rewrap;
      };
    | Prod(tys) =>
      let tys' = List.map(subst(s, x), tys);
      if (List.for_all2((a, b) => a === b, tys, tys')) {
        ty;
      } else {
        Prod(tys') |> rewrap;
      };
    | TupLabel(label, t) =>
      let label' = subst(s, x, label);
      let t' = subst(s, x, t);
      if (label' === label && t' === t) {
        ty;
      } else {
        TupLabel(label', t') |> rewrap;
      };
    | Sum(sm) =>
      let sm' = ConstructorMap.map(Option.map(subst(s, x)), sm);
      if (sm' === sm) {
        ty;
      } else {
        Sum(sm') |> rewrap;
      };
    | Poly(tp2, _) when TPat.tyvar_of_utpat(x) == TPat.tyvar_of_utpat(tp2) => ty
    | Poly(tp2, t) =>
      let (tp2', t') = avoid_capture(tp2, t);
      let t'' = subst(s, x, t');
      if (tp2' === tp2 && t'' === t) {
        ty;
      } else {
        Poly(tp2', t'') |> rewrap;
      };
    | Rec(tp2, _) when TPat.tyvar_of_utpat(x) == TPat.tyvar_of_utpat(tp2) => ty
    | Rec(tp2, t) =>
      let (tp2', t') = avoid_capture(tp2, t);
      let t'' = subst(s, x, t');
      if (tp2' === tp2 && t'' === t) {
        ty;
      } else {
        Rec(tp2', t'') |> rewrap;
      };
    | List(t) =>
      let t' = subst(s, x, t);
      if (t' === t) {
        ty;
      } else {
        List(t') |> rewrap;
      };
    | Var(y) => str == y ? s : ty
    | Parens(t) =>
      let t' = subst(s, x, t);
      if (t' === t) {
        ty;
      } else {
        Parens(t') |> rewrap;
      };
    | Projector(data, t) =>
      let t' = subst(s, x, t);
      if (t' === t) {
        ty;
      } else {
        Projector(data, t') |> rewrap;
      };
    | Splice(t) =>
      let t' = subst(s, x, t);
      if (t' === t) {
        ty;
      } else {
        Splice(t') |> rewrap;
      };
    | ProdProjection(t1, t2) =>
      let t1' = subst(s, x, t1);
      let t2' = subst(s, x, t2);
      if (t1' === t1 && t2' === t2) {
        ty;
      } else {
        ProdProjection(t1', t2') |> rewrap;
      };
    | ProdExtension(t1, t2) =>
      let t1' = subst(s, x, t1);
      let t2' = subst(s, x, t2);
      if (t1' === t1 && t2' === t2) {
        ty;
      } else {
        ProdExtension(t1', t2') |> rewrap;
      };
    | Sig(items) =>
      /* Type members bind their name for later items and cannot be renamed
         (member names are labels and `M.T` keys), so on capture we fall
         back to substituting Unknown into the remaining items. */
      let fv_s = free_vars(s);
      let rec go = (items: list(Sig.t)) =>
        switch (items) {
        | [] => []
        | [item, ...rest] =>
          let item' = Sig.map_typ(subst(s, x), item);
          switch (Sig.member_of_item(item)) {
          | Some(TypeManifest(n, _) | TypeAbstract(n)) when n == str => [
              item',
              ...rest,
            ]
          | Some(TypeManifest(n, _) | TypeAbstract(n))
              when List.mem(n, fv_s) => [
              item',
              ...List.map(
                   Sig.map_typ(subst(Unknown(Internal) |> temp, x)),
                   rest,
                 ),
            ]
          | _ => [item', ...go(rest)]
          };
        };
      Sig(go(items)) |> rewrap;
    | DrvQuoteTy(_) => ty
    };
  | None => ty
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
    | Splice(ty)
    | TupLabel({term: ExplicitNonlabel, _}, ty) => go(bound, ty)
    | Rec(tp, body) =>
      let named =
        TPat.tyvar_of_utpat(tp) |> Option.map(x => (x, tp)) |> Option.to_list;
      go(named @ bound, body);
    | Var(x) => List.assoc_opt(x, bound)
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
  | Splice(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => Some(ty)
  };

/* ==================== Signature member projection ====================
   Later signature items may mention earlier type members by name, so the
   type of a member is only meaningful outside the signature once those
   references are substituted away. The walk threads a substitution
   (latest binder first) over the items in order. */
let apply_sig_subst = (sigma: list((Var.t, t)), ty: t): t =>
  List.fold_left(
    (ty, (name, def)) => subst(def, Var(name) |> TPat.fresh, ty),
    ty,
    sigma,
  );

/* What an abstract type member [name] stands for outside its signature:
   the path `self.T` when the signature is that of a module path, `?` when it
   is not (a non-path expression's abstract types cannot be named), or its own
   bare name when [keep_local] (the enclosing module body binds it). */
let abstract_replacement =
    (~self: option(t), ~keep_local: Var.t => bool, name: Var.t): option(t) =>
  switch (self, keep_local(name)) {
  | (_, true) => None
  | (Some(path), false) =>
    Some(ProdProjection(path, Label(name) |> temp) |> temp)
  | (None, false) => Some(Unknown(Internal) |> temp)
  };

/* Each well-formed member paired with its type after substituting the
   type members declared before it. */
/* [keep_local name]: leave member [name] as a bare name for later members
   instead of substituting its definition or replacement (the enclosing module
   body binds it). */
let sig_members_closed =
    (~self=?, ~keep_local=_ => false, items: list(Sig.t))
    : list((Sig.member, t)) => {
  let (_, rev) =
    List.fold_left(
      ((sigma, acc), item) =>
        switch (Sig.member_of_item(item)) {
        | Some(Val(_, ty) as m) => (
            sigma,
            [(m, apply_sig_subst(sigma, ty)), ...acc],
          )
        | Some(TypeManifest(name, def) as m) =>
          let def = apply_sig_subst(sigma, def);
          let sigma = keep_local(name) ? sigma : [(name, def), ...sigma];
          (sigma, [(m, def), ...acc]);
        | Some(TypeAbstract(name) as m) =>
          switch (abstract_replacement(~self, ~keep_local, name)) {
          | Some(ty) => ([(name, ty), ...sigma], [(m, ty), ...acc])
          | None => (sigma, [(m, Var(name) |> temp), ...acc])
          }
        | None => (sigma, acc)
        },
      ([], []),
      items,
    );
  List.rev(rev);
};

/* The type of value member [name] (last declaration wins), closed with
   respect to the signature's own type members. */
/* Only the REQUESTED member is substituted into. Closing every member to
   read one made each `M.x` cost a pass over the whole signature, and `Html`
   has ~50 members whose T is a 47-constructor sum: that alone took
   `cli analyze` on nutrient-rotation.hz from 2.1s to 30s. The substitution
   sigma is built from TYPE members only, so skipping the other VALUE
   members is exact, not an approximation -- sig_members_closed's own fold
   never reads a Val when extending sigma. Last declaration wins, as there. */
let sig_project_value =
    (~self=?, ~keep_local=_ => false, items: list(Sig.t), name: Var.t)
    : option(t) => {
  let (_, found) =
    List.fold_left(
      ((sigma, found), item) =>
        switch (Sig.member_of_item(item)) {
        | Some(Val(x, ty)) when x == name => (
            sigma,
            Some(apply_sig_subst(sigma, ty)),
          )
        | Some(Val(_)) => (sigma, found)
        | Some(TypeManifest(n, def)) =>
          let def = apply_sig_subst(sigma, def);
          let sigma = keep_local(n) ? sigma : [(n, def), ...sigma];
          (sigma, found);
        | Some(TypeAbstract(n)) =>
          switch (abstract_replacement(~self, ~keep_local, n)) {
          | Some(ty) => ([(n, ty), ...sigma], found)
          | None => (sigma, found)
          }
        | None => (sigma, found)
        },
      ([], None),
      items,
    );
  found;
};

/* The last type member named [name] with what it stands for: its definition
   when manifest, its replacement (see abstract_replacement) when abstract. */
/* As sig_project_value: value members are never read when extending sigma,
   so reading one TYPE member does not need the others substituted into. */
let sig_project_type_member_uncached =
    (~self=?, ~keep_local=_ => false, items: list(Sig.t), name: Var.t)
    : option((Sig.member, t)) => {
  let (_, found) =
    List.fold_left(
      ((sigma, found), item) =>
        switch (Sig.member_of_item(item)) {
        | Some(TypeManifest(n, def) as m) =>
          let def = apply_sig_subst(sigma, def);
          let sigma = keep_local(n) ? sigma : [(n, def), ...sigma];
          (sigma, n == name ? Some((m, def)) : found);
        | Some(TypeAbstract(n) as m) =>
          switch (abstract_replacement(~self, ~keep_local, n)) {
          | Some(ty) => (
              [(n, ty), ...sigma],
              n == name ? Some((m, ty)) : found,
            )
          | None => (sigma, n == name ? Some((m, Var(n) |> temp)) : found)
          }
        | Some(Val(_))
        | None => (sigma, found)
        },
      ([], None),
      items,
    );
  found;
};

/* The answer depends only on the items, self and the name, and the same
   signature (Html's, the Livelit signature's) is projected from over and over:
   on the Dynamic Row or Column slide this was ~20% of statics, most of it
   re-substituting every manifest member for each projection. So the last few
   answers are kept, keyed on the items physically -- a list that is the same
   object is the same signature -- and on self by structure. keep_local is a closure and cannot
   be compared, so a call that passes one is not cached. */
let sig_project_type_member_cache:
  ref(list((list(Sig.t), option(t), Var.t, option((Sig.member, t))))) =
  ref([]);

let sig_project_type_member =
    (~self: option(t)=?, ~keep_local=?, items: list(Sig.t), name: Var.t)
    : option((Sig.member, t)) =>
  switch (keep_local) {
  | Some(keep_local) =>
    sig_project_type_member_uncached(~self?, ~keep_local, items, name)
  | None =>
    let same_self = (s: option(t)) =>
      switch (s, self) {
      | (None, None) => true
      /* self is rebuilt on every call (path_sig makes `Var(n)` afresh),
         so it is compared by structure; it is a short path. */
      | (Some(a), Some(b)) => a === b || Equality.semantic.typ(a, b)
      | _ => false
      };
    switch (
      List.find_opt(
        ((its, s, n, _)) => its === items && n == name && same_self(s),
        sig_project_type_member_cache^,
      )
    ) {
    | Some((_, _, _, found)) => found
    | None =>
      let found = sig_project_type_member_uncached(~self?, items, name);
      sig_project_type_member_cache :=
        [
          (items, self, name, found),
          ...ListUtil.take(15, sig_project_type_member_cache^),
        ];
      found;
    };
  };

let sig_project_type =
    (~self=?, ~keep_local=?, items: list(Sig.t), name: Var.t): option(t) =>
  sig_project_type_member(~self?, ~keep_local?, items, name)
  |> Option.map(snd);

/* An abstract type member projected out of a module path, `M.T`, does not
   reduce: weak_head_normalize returns it as it is. Only meaningful on a
   weak-head-normalized type. */
let is_stuck_path_term = (ty: t): bool =>
  switch (term_of(ty)) {
  | ProdProjection(_, {term: Label(_), _}) => true
  | _ => false
  };

/* Type Equality: This coincides with alpha equivalence for normalized types.
   Other types may be equivalent but this will not detect so if they are not normalized. */
let fast_equal = Equality.semantic.typ;
/* fast_equal, with Equality's hash shortcut: for near-copies. */
let fast_equal_hashed =
  Equality.(equality(~hash_shortcut=true, semantic_settings)).typ;
/* fast_equal, but an unknown's provenance counts: for shortcuts in meet,
   which must merge provenances rather than drop one. Alpha-equal types
   that are equal under this meet to themselves, exactly. */
let exact_equal =
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_unknown_provenance: false,
  }).
    typ;
let equal = (t1: t, t2: t): bool => Equality.syntactic.typ(t1, t2);

let project_type = (tys: list(t), label: string): option(t) =>
  List.find_map(
    ty =>
      switch (match_tup_label(ty)) {
      | Some((l, ty)) when l == label => Some(ty)
      | _ => None
      },
    tys,
  );

let product_extension = (tys1: list(t), tys2: list(t)): term => {
  let get_lv = (t: t) => {
    switch (match_tup_label(t)) {
    | Some((l, t)) => (Some(l), t)
    | None => (None, t)
    };
  };

  let new_tys =
    LabeledTuple.extension(List.map(get_lv, tys1), List.map(get_lv, tys2))
    |> List.map(((l, ty)) =>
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
      ((seen_duplicates, rev_deduplicated_types), ty) => {
        let tup_label = match_tup_label(ty);
        switch (tup_label) {
        | Some((l, _))
            when
              List.mem(l, duplicate_labels) && List.mem(l, seen_duplicates) => (
            seen_duplicates,
            rev_deduplicated_types,
          )
        | Some((l, _)) when List.mem(l, duplicate_labels) => (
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
      ([], []),
      tys,
    );
  List.rev(rev_deduplicated);
};

/* Out of fuel the type comes back unreduced -- stuck, which is what this
   function already returns for anything else it cannot reduce -- so a type
   with no weak head normal form is a type error where it is used, not a crash
   of the whole analysis. A signature can name itself through a same-named
   outer binding (`let m : { type T = m.T } = ...` with an `m` already in
   scope), and path_sig hands `m.T` straight back here. */
let rec weak_head_normalize = (~rec_counter=0, ctx: Ctx.t, ty: t): t =>
  if (rec_counter > 1000) {
    ty;
  } else {
    switch (term_of(ty)) {
    | Parens(t)
    | Projector(_, t) =>
      weak_head_normalize(~rec_counter=rec_counter + 1, ctx, t)
    | Var(x) =>
      switch (Ctx.lookup_alias(ctx, x)) {
      | Some(ty) => weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
      | None => ty
      }
    | TupLabel({term: ExplicitNonlabel, _}, ty) =>
      weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
    | ProdProjection(t, label) =>
      let (_, rewrap) = unwrap(ty);
      let default = Unknown(Internal) |> rewrap;
      switch (label.term) {
      | Label(l) =>
        switch (path_sig(~rec_counter=rec_counter + 1, ctx, t)) {
        | Some((items, self)) =>
          /* `M.T`: type member of a module path or of a signature alias. An
             abstract member is a stuck path and is returned as it is. */
          switch (sig_project_type_member(~self?, items, l)) {
          | Some((TypeAbstract(_), ty')) => ty'
          | Some((_, ty')) =>
            weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty')
          | None => default
          }
        | None =>
          /* `P.x`: label of a labeled tuple type. */
          let normalized_t =
            weak_head_normalize(~rec_counter=rec_counter + 1, ctx, t);
          switch (normalized_t.term) {
          | Prod(tys) => project_type(tys, l) |> Option.value(~default)
          | _ => default // It would be better to do this via a more direct error recovery mechanism in statics
          };
        }
      | _ => default
      };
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
  }
/* The signature items a module path denotes, if any. A path is a variable
   naming a module (looked up in the value namespace once it is not a type
   alias) or a projection of a value member out of another path. A type
   alias whose expansion is a signature also counts, so `S.T` resolves on
   `type S = { type T = Int }`. Never uses Ctx.lookup_alias: it returns an
   invalid-hole type for unbound names, which would shadow the value
   namespace. */
/* Returns the signature's items and, when the path is rooted at a module
   VALUE (as opposed to a signature alias), the path itself: abstract type
   members are then named through it (`M.T`, `M.P.T`). */
and path_sig =
    (~rec_counter=0, ctx: Ctx.t, t: t): option((list(Sig.t), option(t))) =>
  if (rec_counter > 1000) {
    None;
  } else {
    switch (term_of(t)) {
    | Parens(t)
    | Projector(_, t) => path_sig(~rec_counter=rec_counter + 1, ctx, t)
    | Var(n) =>
      switch (Ctx.lookup_tvar(ctx, n)) {
      | Some(Singleton(alias)) =>
        as_sig(~rec_counter, ctx, alias)
        |> Option.map(items => (items, None))
      | Some(Abstract) => None
      | None =>
        switch (Ctx.lookup_var(ctx, n)) {
        | Some({typ, _}) =>
          as_sig(~rec_counter, ctx, typ)
          |> Option.map(items => (items, Some(Var(n) |> temp)))
        | None => None
        }
      }
    | ProdProjection(p, {term: Label(l), _} as label) =>
      switch (path_sig(~rec_counter=rec_counter + 1, ctx, p)) {
      | Some((items, Some(self))) =>
        switch (sig_project_value(~self, items, l)) {
        | Some(ty) =>
          as_sig(~rec_counter, ctx, ty)
          |> Option.map(items' =>
               (items', Some(ProdProjection(self, label) |> temp))
             )
        | None => None
        }
      /* A signature alias has no value members to project through. */
      | Some((_, None))
      | None => None
      }
    | _ => None
    };
  }
and as_sig = (~rec_counter, ctx: Ctx.t, ty: t): option(list(Sig.t)) => {
  let ty = weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty);
  let ty =
    switch (term_of(ty)) {
    | Rec(_) =>
      switch (unroll(ty)) {
      | Some(ty') =>
        weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty')
      | None => ty
      }
    | _ => ty
    };
  switch (term_of(ty)) {
  | Sig(items) => Some(items)
  | _ => None
  };
};

/* Selfification: seen through the path [path] (`M`, `M.P`), a signature's
   abstract type members are the manifest paths `M.T`, so that an alias of M
   shares M's abstract types (`module N = M` gives `N.T = M.T`) and a member
   `x : T` projects to `M.T`. Identity on types without abstract members. */
let strengthen = (ctx: Ctx.t, ty: t, ~path: t): t => {
  let w = weak_head_normalize(ctx, ty);
  let is_abstract = (item: Sig.t) =>
    switch (item.term) {
    | SigTypeAbstract(_) => true
    | _ => false
    };
  switch (term_of(w)) {
  | Sig(items) when List.exists(is_abstract, items) =>
    Sig(
      List.map(
        (item: Sig.t) =>
          switch (item.term) {
          | SigTypeAbstract({term: Var(name), _} as tp) => {
              ...item,
              term: (
                SigType(
                  tp,
                  ProdProjection(path, Label(name) |> temp) |> temp,
                ): Sig.term
              ),
            }
          | _ => item
          },
        items,
      ),
    )
    |> temp
  | _ => ty
  };
};
let sig_module_member_names = (ctx: Ctx.t, items: list(Sig.t)): list(Var.t) =>
  Sig.members(items)
  |> Sig.value_names
  |> List.filter(x =>
       switch (sig_project_value(items, x)) {
       | Some(ty) => as_sig(~rec_counter=0, ctx, ty) != None
       | None => false
       }
     );

/* The field a signature's `let` item declares: `let x : T` gives
   ("x", Some(T)) and `let x` gives ("x", None), looking through Parens and
   Projector on both the item and the bound variable. Other patterns
   declare no field. */
let sig_let_field = (pat: Pat.t): option((Var.t, option(t))) => {
  let var_of = (p: Pat.t): option(Var.t) =>
    switch (Pat.strip_wrappers(p).term) {
    | Var(name) => Some(name)
    | Splice(_)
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
  | Asc(p, typ) => var_of(p) |> Option.map(name => (name, Some(typ)))
  | Splice(_)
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
  | Projector(_, t)
  | Splice(t) => normalize(ctx, t)
  | List(t) =>
    let t' = normalize(ctx, t);
    t === t' ? ty : List(t') |> rewrap;
  | Arrow(t1, t2) =>
    let t1' = normalize(ctx, t1);
    let t2' = normalize(ctx, t2);
    t1 === t1' && t2 === t2' ? ty : Arrow(t1', t2') |> rewrap;
  | Prod(ts) =>
    let ts' = List.map(normalize(ctx), ts);
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(match_tup_label, ts');
    let ts'' =
      List.is_empty(duplicate_labels)
        ? ts' : remove_duplicate_labels(~duplicate_labels, ts');
    List.length(ts) == List.length(ts'') && List.for_all2((===), ts, ts'')
      ? ty : Prod(ts'') |> rewrap;
  | ProdProjection(_) =>
    /* An abstract member projected from a module path is stuck: normalizing
       it again would not make progress, and recurring on it does not
       terminate. */
    let w = weak_head_normalize(ctx, ty);
    is_stuck_path_term(w) ? w : normalize(ctx, w);
  | ProdExtension(_) => weak_head_normalize(ctx, ty) |> normalize(ctx)
  | TupLabel({term: ExplicitNonlabel, _}, ty) => normalize(ctx, ty)
  | TupLabel(label, t) =>
    let label' = normalize(ctx, label);
    let t' = normalize(ctx, t);
    label === label' && t === t' ? ty : TupLabel(label', t') |> rewrap;
  | Sum(ts) =>
    let ts' = ConstructorMap.map(Option.map(normalize(ctx)), ts);
    ts === ts' ? ty : Sum(ts') |> rewrap;
  | Rec(tpat, t) =>
    let t' = normalize(Ctx.extend_dummy_tvar(ctx, tpat), t);
    t === t' ? ty : Rec(tpat, t') |> rewrap;
  | Poly(name, t) =>
    let t' = normalize(Ctx.extend_dummy_tvar(ctx, name), t);
    t === t' ? ty : Poly(name, t') |> rewrap;
  | ProofOf(_) => ty
  | Sig(items) =>
    /* Signatures are dependent records: normalize each member in a context
       extended with the type members declared before it. Malformed items
       (holes, non-variable patterns) are dropped from the normal form. */
    let (_, rev) =
      List.fold_left(
        ((ctx, acc), item: Sig.t) =>
          switch (Sig.member_of_item(item)) {
          | Some(Val(_)) =>
            let item' = Sig.map_typ(normalize(ctx), item);
            (Ctx.extend_sig_item(ctx, item'), [item', ...acc]);
          | Some(TypeManifest(_)) =>
            let item' = Sig.map_typ(normalize(ctx), item);
            (Ctx.extend_sig_item(ctx, item'), [item', ...acc]);
          | Some(TypeAbstract(_)) => (
              Ctx.extend_sig_item(ctx, item),
              [item, ...acc],
            )
          | None => (ctx, acc)
          },
        (ctx, []),
        items,
      );
    Sig(List.rev(rev)) |> rewrap;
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
      |> List.filter_map((item: Sig.t) =>
           switch (item.term) {
           | SigLet(pat) =>
             sig_let_field(pat)
             |> Option.map(((name, typ)) =>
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
           | SigTypeAbstract(_)
           | SigModule(_)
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
  | Prod(ts) => Prod(List.map(desugar_sig(ctx), ts)) |> rewrap
  | List(t) => List(desugar_sig(ctx, t)) |> rewrap
  | TupLabel(label, ty) =>
    TupLabel(desugar_sig(ctx, label), desugar_sig(ctx, ty)) |> rewrap
  | Sum(sm) =>
    Sum(ConstructorMap.map(Option.map(desugar_sig(ctx)), sm)) |> rewrap
  | Rec(tpat, t) => Rec(tpat, desugar_sig(ctx, t)) |> rewrap
  | Splice(t) => Splice(desugar_sig(ctx, t)) |> rewrap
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
        | Splice(t)
        | TupLabel(_, t)
        | ProdProjection(t, _) => go(~depth=depth + 1, ctx, t)
        | Arrow(_)
        | Poly(_)
        | ProofOf(_) => true
        | Var(x) =>
          switch (Ctx.lookup_alias(ctx, x)) {
          | Some(t) => go(~depth=depth + 1, ctx, t)
          | None => false
          }
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
        | ExplicitNonlabel => false
        | Sig(items) =>
          items
          |> List.fold_left(
               ((ctx, found), item: Sig.t) =>
                 switch (Sig.member_of_item(item)) {
                 | Some(Val(_, t)) => (
                     ctx,
                     found || go(~depth=depth + 1, ctx, t),
                   )
                 | Some(TypeManifest(_) | TypeAbstract(_)) => (
                     Ctx.extend_sig_item(ctx, item),
                     found,
                   )
                 | None => (ctx, found)
                 },
               (ctx, false),
             )
          |> snd
        | List(t) => go(~depth=depth + 1, ctx, t)
        | Rec(tp, t) =>
          go(~depth=depth + 1, Ctx.extend_dummy_tvar(ctx, tp), t)
        | Sum(sm) =>
          List.exists(
            fun
            | ConstructorMap.Variant(_, _, Some(t)) =>
              go(~depth=depth + 1, ctx, t)
            | _ => false,
            sm,
          )
        | Prod(tys) => List.exists(go(~depth=depth + 1, ctx), tys)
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
    } else if (a === b || fast_equal(a, b)) {
      true;
    } else {
      let go = go(~depth=depth + 1);
      let a = weak_head_normalize(ctx, a);
      let b = weak_head_normalize(ctx, b);
      switch (term_of(a), term_of(b)) {
      | (Var(n1), Var(n2)) => n1 == n2 /* both unresolvable in ctx */
      /* Stuck paths (abstract type members) are equal only to themselves. */
      | (ProdProjection(_), ProdProjection(_)) => fast_equal(a, b)
      | (Sig(xs), Sig(ys)) =>
        /* Positional: type members bind their name for later items. */
        let rec go_members = (ctx, xs: list(Sig.t), ys: list(Sig.t)) =>
          switch (xs, ys) {
          | ([], []) => true
          | ([x, ...xs], [y, ...ys]) =>
            switch (Sig.member_of_item(x), Sig.member_of_item(y)) {
            | (Some(Val(n1, t1)), Some(Val(n2, t2))) =>
              n1 == n2
              && go(ctx, t1, t2)
              && go_members(Ctx.extend_sig_item(ctx, x), xs, ys)
            | (Some(TypeManifest(n1, d1)), Some(TypeManifest(n2, d2))) =>
              n1 == n2
              && go(ctx, d1, d2)
              && go_members(
                   Ctx.extend_dummy_tvar(ctx, Var(n1) |> TPat.fresh),
                   xs,
                   ys,
                 )
            | (Some(TypeAbstract(n1)), Some(TypeAbstract(n2))) =>
              n1 == n2
              && go_members(
                   Ctx.extend_dummy_tvar(ctx, Var(n1) |> TPat.fresh),
                   xs,
                   ys,
                 )
            | (None, None) => go_members(ctx, xs, ys)
            | _ => false
            }
          | _ => false
          };
        go_members(ctx, xs, ys);
      | (List(x), List(y)) => go(ctx, x, y)
      | (Arrow(x1, y1), Arrow(x2, y2)) =>
        go(ctx, x1, x2) && go(ctx, y1, y2)
      | (Prod(xs), Prod(ys)) =>
        List.length(xs) == List.length(ys)
        && List.for_all2(go(ctx), xs, ys)
      | (TupLabel(l1, x), TupLabel(l2, y)) =>
        fast_equal(l1, l2) && go(ctx, x, y)
      | (Sum(xs), Sum(ys)) => ConstructorMap.equal(go(ctx), xs, ys)
      | (Rec(tp1, x), Rec(tp2, y))
      | (Poly(tp1, x), Poly(tp2, y)) =>
        switch (TPat.tyvar_of_utpat(tp1), TPat.tyvar_of_utpat(tp2)) {
        | (Some(n1), Some(n2)) when n1 == n2 =>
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
  List.exists(String.equal(name), free_vars(def))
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
    List.exists(String.equal(x), Lazy.force(free));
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

/* [seen] holds the (recursive type, other type) pairs being met through an
   unrolling on the way here. Physically equal types meet themselves. A path
   like `Html.T` is compared against itself constantly, and normalizing a
   47-constructor sum each time is what the path-preserving projection exists
   to avoid. Split from the body so the fast path costs one pointer
   comparison. */
let rec meet =
        (~seen: list((t, t))=[], ctx: Ctx.t, ty1: t, ty2: t): option(t) =>
  ty1 === ty2 ? Some(ty1) : meet_body(~seen, ctx, ty1, ty2)

and meet_body =
    (~seen: list((t, t)), ctx: Ctx.t, ty1: t, ty2: t): option(t) => {
  let meet' = meet(~seen, ctx);
  /* [ty_rec] against [ty] through [ty_rec]'s unrolling, which [meet_unrolled]
     meets in [ty_rec]'s position. A pair already in [seen] is consistent: the
     only way back to it is through heads that matched (Amadio and Cardelli),
     and the recursive type is its meet. The result is [ty_rec] itself when
     the meet is exactly its unrolling. */
  let through_unrolling =
      (
        ty_rec: t,
        ty: t,
        meet_unrolled: (~seen: list((t, t)), t) => option(t),
      )
      : option(t) =>
    if (List.exists(((r, o)) => equal(r, ty_rec) && equal(o, ty), seen)) {
      Some(ty_rec);
    } else {
      let* ty_rec' = unroll(ty_rec);
      let+ ty_meet = meet_unrolled(~seen=[(ty_rec, ty), ...seen], ty_rec');
      equal(ty_rec', ty_meet) ? ty_rec : ty_meet;
    };
  switch (term_of(ty1), term_of(ty2)) {
  | (_, Parens(ty2))
  | (_, Projector(_, ty2))
  | (_, Splice(ty2)) => meet'(ty1, ty2)
  | (Parens(ty1), _)
  | (Projector(_, ty1), _)
  | (Splice(ty1), _) => meet'(ty1, ty2)
  | (TupLabel({term: ExplicitNonlabel, _}, ty1'), _) => meet'(ty1', ty2)
  | (_, TupLabel({term: ExplicitNonlabel, _}, ty2')) => meet'(ty1, ty2')
  | (Unknown(p1), Unknown(p2)) =>
    Some(Unknown(meet_type_provenance(p1, p2)) |> temp)
  | (Unknown(_), _) => Some(ty2)
  | (_, Unknown(_)) => Some(ty1)
  | (Var(n1), Var(n2)) =>
    if (n1 == n2) {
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
  /* The same path, in the one context both are read in, is the same type,
     and a type meets itself in itself. Normalizing first costs dearly for a
     builtin path: Html.T expands to a sum of 100+ recursive variants, and
     every ViewCmd type carries it (Editor's continuation), so each check
     against a ViewCmd met two full copies. Measured: three quarters of
     statics on the livelit slides was here. fast_equal has no false
     positives, so this can only skip work, never change an answer. */
  | (ProdProjection(_), ProdProjection(_)) when exact_equal(ty1, ty2) =>
    Some(ty1)
  | (ProdProjection(_), _)
  | (_, ProdProjection(_)) =>
    /* A projection reduces to its member's type, or is stuck on an abstract
       type member: such a path meets only itself (and Unknown). */
    let w1 = weak_head_normalize(ctx, ty1);
    let w2 = weak_head_normalize(ctx, ty2);
    switch (is_stuck_path_term(w1), is_stuck_path_term(w2)) {
    | (true, true) => fast_equal(w1, w2) ? Some(w1) : None
    | (true, false) =>
      switch (term_of(w2)) {
      | Unknown(_) => Some(w1)
      | _ => None
      }
    | (false, true) =>
      switch (term_of(w1)) {
      | Unknown(_) => Some(w2)
      | _ => None
      }
    | (false, false) => meet'(w1, w2)
    };
  | (ProdExtension(_), _) => meet'(weak_head_normalize(ctx, ty1), ty2)
  | (_, ProdExtension(_)) => meet'(ty1, weak_head_normalize(ctx, ty2))
  /* Two copies of one recursive type -- the builtin HTML type, from a path
     normalized on one side and a builtin's result on the other, met 200
     times checking one slide -- meet to themselves. One equality pass,
     with no normalizing and no allocation, instead of a meet that expands
     every variant's paths. */
  | (Rec(_), Rec(_)) when exact_equal(ty1, ty2) => Some(ty1)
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
    let (tp, body1, body2) = shared_binder(tp1, body1, tp2, body2);
    let+ ty_body = meet(~seen, Ctx.extend_dummy_tvar(ctx, tp), body1, body2);
    Poly(tp, ty_body) |> temp;
  | (Poly(_), _) => None
  | (Atom(c1), Atom(c2)) when c1 == c2 => Some(ty1)
  | (Atom(_), _) => None
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when d1 == d2 => Some(ty1)
  | (DrvQuoteTy(_), _) => None
  | (Label(_), Label("")) => Some(ty1)
  | (Label(""), Label(_)) => Some(ty2)
  | (Label(name1), Label(name2))
      when LabeledTuple.match_labels(name1, name2) =>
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
  | (Sig(xs), Sig(ys)) =>
    /* Exact consistency: the same value-member names and the same
       type-member names (order-insensitive), members pairwise consistent.
       Sealing between signatures lives in `coercion`, not here. */
    let xs = Sig.dedup_last_items(xs);
    let mx = Sig.members(xs);
    let my = Sig.members(ys) |> Sig.dedup_last;
    let same_names = (a, b) =>
      List.sort_uniq(compare, a) == List.sort_uniq(compare, b);
    if (!same_names(Sig.value_names(mx), Sig.value_names(my))
        || !same_names(Sig.type_names(mx), Sig.type_names(my))) {
      None;
    } else {
      /* Rebuild from the left operand's items so each keeps its form. */
      let rec go_items = (ctx, items: list(Sig.t), acc) =>
        switch (items) {
        | [] => Some(List.rev(acc))
        | [item, ...items] =>
          switch (Sig.member_of_item(item)) {
          | Some(Val(x, t1)) =>
            let* t2 = Sig.find_value(my, x);
            let* t = meet(ctx, t1, t2);
            let item' = Sig.map_typ(_ => t, item);
            go_items(
              Ctx.extend_sig_item(ctx, item'),
              items,
              [item', ...acc],
            );
          | Some(TypeManifest(n, d1)) =>
            /* A manifest member is not consistent with an abstract one. */
            let* d2 = Sig.find_type_def(my, n);
            let* d = meet(ctx, d1, d2);
            go_items(
              Ctx.extend_alias(ctx, n, Id.invalid, d),
              items,
              [Sig.map_typ(_ => d, item), ...acc],
            );
          | Some(TypeAbstract(n)) =>
            switch (Sig.find_type(my, n)) {
            | Some(TypeAbstract(_)) =>
              go_items(
                Ctx.extend_dummy_tvar(ctx, Var(n) |> TPat.fresh),
                items,
                [item, ...acc],
              )
            | _ => None
            }
          | None => go_items(ctx, items, acc)
          }
        };
      let+ items = go_items(ctx, xs, []);
      Sig(items) |> temp;
    };
  | (Sig(_), _) => None
  };
};

/* Coercive subtyping `from ≲ to_`, checked only at coercion sites: an
   ascription, an annotated binder, an application argument. Consistency, or,
   structurally through tuple components, a signature with more members than
   `to_` declares; the runtime coercion is the sealing cast in Ascriptions.re.
   Returns the coerced expression's type: the meet, or the sealed signature.
   Everywhere else the relation is `meet`. */
let rec coercion = (ctx: Ctx.t, ~from: t, ~to_: t): option(t) =>
  switch (meet(ctx, to_, from)) {
  | Some(_) as r => r
  | None =>
    switch (
      term_of(weak_head_normalize(ctx, from)),
      term_of(weak_head_normalize(ctx, to_)),
    ) {
    | (Parens(f), _) => coercion(ctx, ~from=f, ~to_)
    | (_, Parens(t)) => coercion(ctx, ~from, ~to_=t)
    | (TupLabel({term: ExplicitNonlabel, _}, f), _) =>
      coercion(ctx, ~from=f, ~to_)
    | (_, TupLabel({term: ExplicitNonlabel, _}, t)) =>
      coercion(ctx, ~from, ~to_=t)
    | (Sig(f), Sig(t)) => sig_sub(ctx, ~from=f, ~to_=t) ? Some(to_) : None
    /* forall a. F coerces to forall b. T when F does to T, b renamed to
       a, with a in scope as an abstract type. */
    | (Poly(pf, f), Poly(pt, t)) =>
      switch (TPat.tyvar_of_utpat(pf), TPat.tyvar_of_utpat(pt)) {
      | (Some(a), Some(_)) =>
        let t = subst(Var(a) |> temp, pt, t);
        let+ r = coercion(Ctx.extend_dummy_tvar(ctx, pf), ~from=f, ~to_=t);
        Poly(pf, r) |> temp;
      | _ => None
      }
    | (Prod(fs), Prod(ts)) when List.length(fs) == List.length(ts) =>
      let+ tys =
        List.map2((f, t) => coercion(ctx, ~from=f, ~to_=t), fs, ts)
        |> OptUtil.sequence;
      Prod(tys) |> temp;
    | (TupLabel(lf, f), TupLabel(lt, t)) =>
      let* l = meet(ctx, lt, lf);
      let+ t = coercion(ctx, ~from=f, ~to_=t);
      TupLabel(l, t) |> temp;
    | _ => None
    }
  }
/* `from <: to_` for signatures: every member `to_` declares is provided by
   `from` with a type that coerces to it; extra `from` members are ignored. */
and sig_sub = (ctx: Ctx.t, ~from: list(Sig.t), ~to_: list(Sig.t)): bool => {
  let from_members = Sig.members(from) |> Sig.dedup_last;
  /* Open `from`: its type members get fresh names so they cannot collide
     with `to_`'s; references inside its member types follow the renaming. */
  let (ctx, sigma) =
    List.fold_left(
      ((ctx, sigma), m: Sig.member) =>
        switch (m) {
        | TypeManifest(name, def) =>
          let f = fresh_var(name);
          (
            Ctx.extend_alias(ctx, f, Id.invalid, apply_sig_subst(sigma, def)),
            [(name, Var(f) |> temp), ...sigma],
          );
        | TypeAbstract(name) =>
          /* An abstract member of syn is an opaque type: only itself and
             an abstract ana member fit it. */
          let f = fresh_var(name);
          (
            Ctx.extend_tvar(
              ctx,
              {
                name: f,
                id: Id.invalid,
                kind: Abstract,
              },
            ),
            [(name, Var(f) |> temp), ...sigma],
          );
        | Val(_) => (ctx, sigma)
        },
      (ctx, []),
      from_members,
    );
  let from_value = x =>
    Sig.find_value(from_members, x) |> Option.map(apply_sig_subst(sigma));
  /* What `from`'s type member [t] stands for: its (renamed) definition when
     manifest, its opaque fresh name when abstract. */
  let from_type = t =>
    switch (Sig.find_type(from_members, t)) {
    | Some(TypeManifest(_, def)) => Some(apply_sig_subst(sigma, def))
    | Some(TypeAbstract(_)) => List.assoc_opt(t, sigma)
    | Some(Val(_))
    | None => None
    };
  let rec go = (ctx, ms: list(Sig.member)) =>
    switch (ms) {
    | [] => true
    | [Sig.Val(x, t_to), ...ms] =>
      switch (from_value(x)) {
      | Some(t_from) =>
        /* Later required members may name x's type members through it
           (`x.T`); like an abstract T, they mean what the module actually
           provides for x, so x is bound to the provided type. */
        let ctx' =
          Ctx.extend(
            ctx,
            VarEntry({
              name: x,
              id: Id.invalid,
              typ: t_from,
              custom_statics: None,
            }),
          );
        Option.is_some(coercion(ctx, ~from=t_from, ~to_=t_to))
        && go(ctx', ms);
      | None => false
      }
    | [Sig.TypeManifest(t, d_to), ...ms] =>
      switch (from_type(t)) {
      | Some(d_from) =>
        Option.is_some(meet(ctx, d_to, d_from))
        && go(Ctx.extend_alias(ctx, t, Id.invalid, d_to), ms)
      | None => false
      }
    | [Sig.TypeAbstract(t), ...ms] =>
      /* Sealing: `to_`'s abstract T is realized by whatever `from`
         provides. */
      switch (from_type(t)) {
      | Some(ds) => go(Ctx.extend_alias(ctx, t, Id.invalid, ds), ms)
      | None => false
      }
    };
  go(ctx, Sig.members(to_) |> Sig.dedup_last);
};

/* REQUIRES NORMALIZED TYPES
   Remove synswitches from t1 by matching against t2 */
let rec match_synswitch = (t1: t, t2: t) => {
  let (term1, rewrap1) = unwrap(t1);
  switch (term1, term_of(t2)) {
  | (Parens(t1), _) => Parens(match_synswitch(t1, t2)) |> rewrap1
  | (Projector(data, t1), _) =>
    Projector(data, match_synswitch(t1, t2)) |> rewrap1
  | (Splice(t1), _) => Splice(match_synswitch(t1, t2)) |> rewrap1
  | (Unknown(SynSwitch), _) => t2
  // These cases can't have a synswitch inside
  | (Unknown(_), _)
  | (Atom(_), _)
  | (DrvQuoteTy(_), _)
  | (Label(_), _)
  | (ExplicitNonlabel, _)
  | (Var(_), _)
  | (Rec(_), _)
  | (ProofOf(_), _)
  | (ProdProjection(_), _)
  | (ProdExtension(_), _) => t1
  // These might
  | (List(ty1), List(ty2)) => List(match_synswitch(ty1, ty2)) |> rewrap1
  | (List(_), _) => t1
  | (Arrow(ty1, ty2), Arrow(ty1', ty2')) =>
    Arrow(match_synswitch(ty1, ty1'), match_synswitch(ty2, ty2')) |> rewrap1
  | (Arrow(_), _) => t1
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    let tys = List.map2(match_synswitch, tys1, tys2);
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
    (acc, ty) => OptUtil.and_then(meet(ctx, ty), acc),
    Some(empty),
    ts,
  );

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  meet(ctx, ty1, ty2) != None;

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
      | Splice(_)
      | Rec(_)
      | Poly(_)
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
  | Projector(_, x)
  | Splice(x) => is_syn(x)
  | Unknown(SynSwitch) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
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
  | Projector(_, x)
  | Splice(x) => is_ana_atom(x)
  | Atom(a) => Some(a)
  | DrvQuoteTy(_)
  | Unknown(_)
  | ExplicitNonlabel
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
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
  | Projector(_, x)
  | Splice(x) => is_syn_plus(x)
  | Unknown(SynSwitch) => true
  | Arrow(t1, t2) => is_syn(t1) && is_syn_plus(t2)
  | Poly(_, t) => is_syn(t)
  | ProofOf(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | ExplicitNonlabel
  | Label(_)
  | Var(_)
  | Rec(_)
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
  | Projector(_, ty)
  | Splice(ty) => needs_parens(ty)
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
  | Arrow(_, _)
  | Prod(_)
  | Sum(_) => true /* disambiguate between (A + B) -> C and A + (B -> C) */
  | Sig(_) => false /* already wrapped in {} */
  };

let pretty_print_tvar = (tv: TPat.t): string =>
  switch (IdTagged.term_of(tv)) {
  | Var(x) => x
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => "?"
  };

/* Essentially recreates web/view/Type.re's view_ty but with string output */
let rec pretty_print = (ty: t): string =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => pretty_print(ty)
  | Unknown(_) => "?"
  | Atom(Int) => "Int"
  | Atom(Float) => "Float"
  | Atom(Bool) => "Bool"
  | Atom(String) => "String"
  | DrvQuoteTy(d) => DrvSort.to_string(d)
  | Atom(Nat) => "Nat"
  | Atom(SInt) => "SInt"
  | Var(tvar) => tvar
  | List(t) => "[" ++ pretty_print(t) ++ "]"
  | Arrow(t1, t2) => paren_pretty_print(t1) ++ " -> " ++ pretty_print(t2)
  | Sum(sm) =>
    switch (sm) {
    | [] => "+?"
    | [t0] => "+" ++ ctr_pretty_print(t0)
    | [t0, ...ts] =>
      List.fold_left(
        (acc, t) => acc ++ " + " ++ ctr_pretty_print(t),
        ctr_pretty_print(t0),
        ts,
      )
    }
  | Prod([]) => "()"
  | Prod([t0, ...ts]) =>
    "("
    ++ List.fold_left(
         (acc, t) => acc ++ ", " ++ pretty_print(t),
         pretty_print(t0),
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
      | SigTypeAbstract(tp) => "type " ++ pretty_print_tvar(tp)
      | SigModule(mp) =>
        let rec mpat_str = (mp: TermBase.MPat.t) =>
          switch (IdTagged.term_of(mp)) {
          | Var(x) => x
          | Asc(inner, t) => mpat_str(inner) ++ " : " ++ pretty_print(t)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => "?"
          };
        "module " ++ mpat_str(mp);
      | EmptyHole => "?"
      | Invalid(s) => s
      | MultiHole(_) => "?"
      };
    "{ " ++ String.concat("; ", List.map(sig_item_str, items)) ++ " }";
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

/* Replaces rec types with a variable with the same name as
 * their rec parameter. Intended mostly for printing */
let abstract_rec_types =
  map_term(
    ~f_typ=
      (continue, t) =>
        switch (t.term) {
        | Rec({term: Var(name), _}, _) => {
            ...t,
            term: Var(name),
          }
        | _ => continue(t)
        },
    _,
  );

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
        fun
        | ConstructorMap.Variant(_, ann, opt) => {
            ids := ann.ids @ ids^;
            Option.iter(collect_ann_ids, opt);
          }
        | BadEntry(t) => collect_ann_ids(t),
        variants,
      )
    | Arrow(t1, t2)
    | TupLabel(t1, t2)
    | ProdExtension(t1, t2)
    | ProdProjection(t1, t2) =>
      collect_ann_ids(t1);
      collect_ann_ids(t2);
    | List(t)
    | Parens(t)
    | Projector(_, t)
    | Splice(t)
    | Rec(_, t)
    | Poly(_, t) => collect_ann_ids(t)
    | Prod(ts) => List.iter(collect_ann_ids, ts)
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
    if (List.exists(String.equal(name), expanded_aliases)) {
      None;
    } else {
      ctx |> Option.map(Ctx.lookup_alias(_, name)) |> Option.join;
    };
  switch (term_of(ty), term_of(ty')) {
  | (Parens(t1), _) => diff(~ctx?, ~expanded_aliases, t1, ty')
  | (_, Projector(_, t2)) => diff(~ctx?, ~expanded_aliases, ty, t2)
  | (Projector(_, t1), _) => diff(~ctx?, ~expanded_aliases, t1, ty')
  | (_, Splice(t2)) => diff(~ctx?, ~expanded_aliases, ty, t2)
  | (Splice(t1), _) => diff(~ctx?, ~expanded_aliases, t1, ty')
  /* Parens carry no meaning of their own, so they take the verdict of the
     node they wrap: marked when that node is itself replaced, unmarked when
     it merely contains something that changed. `(Int, ?)` vs `(Int, String)`
     leaves the parens alone -- still the same tuple, one component differs --
     while `?` vs `(a=Int)` marks them, the tuple being wholly new. */
  | (_, Parens(t2)) =>
    let inner = diff(~ctx?, ~expanded_aliases, ty, t2);
    let wrapped_replaced =
      IdTagged.ids(t2) |> List.exists(id => List.mem(id, inner));
    wrapped_replaced ? IdTagged.ids(ty') @ inner : inner;
  /* Runtime knowing less than statics is not something runtime supplied:
     `?` on the right is unmarked whatever stands on the left. */
  | (_, Unknown(_)) => []
  | (Unknown(_), _) => get_ids()
  | (Atom(c1), Atom(c2)) when c1 == c2 => []
  | (Atom(_), _) => get_ids()
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when d1 == d2 => []
  | (DrvQuoteTy(_), _) => get_ids()
  | (Label(l1), Label(l2)) when l1 == l2 => []
  | (Label(_), _) => get_ids()
  | (ExplicitNonlabel, ExplicitNonlabel) => []
  | (ExplicitNonlabel, _) => get_ids()
  | (Var(v1), Var(v2)) when v1 == v2 => []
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
      diff(
        ~ctx?,
        ~expanded_aliases=[name, ...expanded_aliases],
        ty,
        expanded,
      )
      == []
        ? [] : get_ids()
    | None => get_ids()
    }
  | (Rec(tp1, t1), Rec(tp2, t2)) when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  | (Rec(_), _) => get_ids()
  | (Poly(tp1, t1), Poly(tp2, t2)) when Equality.syntactic.tpat(tp1, tp2) =>
    diff(~ctx?, t1, t2)
  | (Poly(_), _) => get_ids()
  | (ProofOf(e1), ProofOf(e2)) =>
    Equality.syntactic.exp(e1, e2) ? [] : get_ids()
  | (ProofOf(_), _) => get_ids()
  | (Arrow(t1a, t1b), Arrow(t2a, t2b)) =>
    diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
  | (Arrow(_), _) => get_ids()
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    List.map2(diff(~ctx?), tys1, tys2) |> List.concat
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
    if (left != []) {
      /* A constructor missing on the right makes the whole Sum different. */
      get_ids();
    } else {
      let matched_ids =
        List.concat_map(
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
      let right_ids = List.concat_map(variant_all_ids, right);
      matched_ids @ right_ids;
    };
  | (Sum(_), _) => get_ids()
  | (Sig(_), Sig(_)) when fast_equal(ty, ty') => []
  | (Sig(_), _) => get_ids()
  };
};
