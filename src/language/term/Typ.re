open Util;
open OptUtil.Syntax;

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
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
let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

let all_ids_temp = {
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, exp) =>
    {
      term: exp.term,
      annotation: IdTagged.IdTag.temp(),
    }
    |> continue;
  ty => map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f, ty);
};

let replace_temp = {
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, exp) =>
    IdTagged.replace_temp(exp) |> continue;
  ty => map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f, ty);
};

let uniquify_ids = (ty: t): (t, Id.Map.t(Id.t)) => {
  let seen = ref(Id.Set.empty);
  let replaced = ref(Id.Map.empty);
  let distinct = id => {
    let distinct =
      if (Id.Set.mem(seen^, id)) {
        let fresh = Id.mk();
        replaced := Id.Map.set(replaced^, ~key=fresh, ~data=id);
        fresh;
      } else {
        id;
      };
    seen := Id.Set.add(seen^, distinct);
    distinct;
  };
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (cont, node) =>
    cont({
      ...node,
      annotation: {
        ...node.annotation,
        ids: List.map(~f=distinct, node.annotation.ids),
      },
    });
  let ty = map_term(~f_typ=f, ~f_tpat=f, ty);
  (ty, replaced^);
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
      ~f=
        fun
        | ConstructorMap.Variant(_, _, Some(t)) => has_fun(t)
        | Variant(_, _, None)
        | BadEntry(_) => false,
      sm,
    )
  | Prod(tys) => List.exists(~f=has_fun, tys)
  | ProdExtension(t1, t2) => has_fun(t1) || has_fun(t2)
  | Sig(items) =>
    List.exists(Sig.members(items), ~f=(m: Sig.member) =>
      switch (m) {
      | Val(_, ty) => has_fun(ty)
      | TypeManifest(_)
      | TypeAbstract(_) => false
      }
    )
  };

/* Whether the type is itself a signature (not looking through parens). */
let is_sig = (typ: t): bool =>
  switch (typ.term) {
  | Sig(_) => true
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
  | Parens(_)
  | Projector(_)
  | TupLabel(_)
  | Arrow(_)
  | ProdProjection(_)
  | ProdExtension(_) => false
  | Splice(_) => false
  };

let is_void = (typ: t) =>
  switch (typ.term) {
  | Sum(ctrs) => ConstructorMap.is_empty(ctrs)
  | Rec(_, { term: Sum(ctrs), _ }) => ConstructorMap.is_empty(ctrs)
  | _ => false
  };

/* Functions below this point assume that types have been through the to_typ function above */

[@deriving (show({ with_path: false }), sexp, yojson)]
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
  /* An unknown the user wrote as a token (an unbound type name, made
     unknown by unbound_to_unknown, or an invalid one) keeps the token,
     which says what the unknown was written as. A displayed type does
     not show it (forget_tokens). */
  | (Hole(Invalid(_)) as written, SynSwitch | Internal)
  | (SynSwitch | Internal, Hole(Invalid(_)) as written) => written
  | (Internal | Hole(_), _)
  | (_, Hole(_)) => Internal
  | (SynSwitch, SynSwitch) => SynSwitch
  };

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

let rec free_vars = (~bound=[], ty: t): list(TyVar.t) =>
  switch (term_of(ty)) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel => []
  | Var(v) => List.mem(bound, v, ~equal=TyVar.equal) ? [] : [v]
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => free_vars(~bound, ty)
  | List(ty) => free_vars(~bound, ty)
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => free_vars(~bound, t1) @ free_vars(~bound, t2)
  | Sum(sm) => ConstructorMap.free_variables(free_vars(~bound), sm)
  | Prod(tys) => List.concat_map(~f=free_vars(~bound), tys)
  | ProdProjection(t1, _) => free_vars(~bound, t1)
  | TupLabel(_, ty) => free_vars(~bound, ty)
  | Rec(x, ty)
  | Poly(x, ty) =>
    free_vars(~bound=(x |> TPat.tyvar_of_utpat |> Option.to_list) @ bound, ty)
  | ProofOf(_) => []
  | Sig(items) =>
    /* Type members bind their name for the items that follow, and so do
       value and module members, as the roots of paths (`Inner.T`), as in
       modules II part 3. */
    items
    |> List.fold_left(~init=(bound, []), ~f=((bound, acc), item) =>
         switch (Sig.member_of_item(item)) {
         | Some(Val(name, ty)) => (
             [TyVar.of_written(name), ...bound],
             acc @ free_vars(~bound, ty),
           )
         | Some(TypeManifest(name, ty)) => (
             [TyVar.of_written(name), ...bound],
             acc @ free_vars(~bound, ty),
           )
         | Some(TypeAbstract(name)) => (
             [TyVar.of_written(name), ...bound],
             acc,
           )
         | None => (bound, acc)
         }
       )
    |> snd
  };

/* Number of Unknown constructors in type AST */
let rec count_unknowns = (ty: t): int =>
  switch (ty.term) {
  | Unknown(_) => 1
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_) => 0
  | Arrow(t1, t2) => count_unknowns(t1) + count_unknowns(t2)
  | Prod(tys) => List.sum((module Int), tys, ~f=count_unknowns)
  | Sum(sm) =>
    List.sum((module Int), sm, ~f=variant =>
      switch (variant) {
      | ConstructorMap.BadEntry(_) => 0
      | Variant(_, _, ty) =>
        Option.value_map(ty, ~default=0, ~f=count_unknowns)
      }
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
    List.sum((module Int), Sig.members(items), ~f=(m: Sig.member) =>
      switch (m) {
      | Val(_, ty)
      | TypeManifest(_, ty) => count_unknowns(ty)
      | TypeAbstract(_) => 0
      }
    )
  };

let contains_unknown = (ty: t): bool => count_unknowns(ty) > 0;

let rec subst = (s: t, x: TPat.t, ty: t): t => {
  let avoid_capture = (tp2: TPat.t, body: t): (TPat.t, t) =>
    switch (TPat.tyvar_of_utpat(tp2)) {
    | Some(name) when List.mem(free_vars(s), name, ~equal=TyVar.equal) =>
      let taken =
        Option.to_list(TPat.tyvar_of_utpat(x))
        @ free_vars(s)
        @ free_vars(body);
      let fresh =
        TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), name);
      /* The binder keeps its id: renamed, it is still the one written there. */
      let tp2' = TPat.rename(fresh, tp2);
      let body' = subst(Var(fresh) |> temp, tp2, body);
      (tp2', body');
    | _ => (tp2, body)
    };
  switch (TPat.tyvar_of_utpat(x)) {
  | Some(str) =>
    let (term, rewrap) = Annotated.unwrap(ty);
    switch (term) {
    | Atom(_) => ty
    | Label(name) => Grammar.Label(name) |> rewrap
    | ExplicitNonlabel => ExplicitNonlabel |> rewrap
    | Unknown(prov) => Unknown(prov) |> rewrap
    | ProofOf(e) => ProofOf(e) |> rewrap
    | Arrow(ty1, ty2) =>
      Arrow(subst(s, x, ty1), subst(s, x, ty2)) |> rewrap
    | Prod(tys) => Prod(List.map(~f=subst(s, x), tys)) |> rewrap
    | TupLabel(label, ty) => TupLabel(label, subst(s, x, ty)) |> rewrap
    | Sum(sm) =>
      Sum(ConstructorMap.map(Option.map(~f=subst(s, x)), sm)) |> rewrap
    | Poly(tp2, ty)
        when
          Option.equal(
            TyVar.equal,
            TPat.tyvar_of_utpat(x),
            TPat.tyvar_of_utpat(tp2),
          ) =>
      Poly(tp2, ty) |> rewrap
    | Poly(tp2, ty) =>
      let (tp2', ty') = avoid_capture(tp2, ty);
      Poly(tp2', subst(s, x, ty')) |> rewrap;
    | Rec(tp2, ty)
        when
          Option.equal(
            TyVar.equal,
            TPat.tyvar_of_utpat(x),
            TPat.tyvar_of_utpat(tp2),
          ) =>
      Rec(tp2, ty) |> rewrap
    | Rec(tp2, ty) =>
      let (tp2', ty') = avoid_capture(tp2, ty);
      Rec(tp2', subst(s, x, ty')) |> rewrap;
    | List(ty) => List(subst(s, x, ty)) |> rewrap
    | Var(y) => TyVar.equal(str, y) ? s : Var(y) |> rewrap
    | Parens(ty) => Parens(subst(s, x, ty)) |> rewrap
    | Projector(data, ty) => Projector(data, subst(s, x, ty)) |> rewrap
    | ProdProjection(t1, t2) =>
      ProdProjection(subst(s, x, t1), subst(s, x, t2)) |> rewrap
    | ProdExtension(t1, t2) =>
      ProdExtension(subst(s, x, t1), subst(s, x, t2)) |> rewrap
    | Splice(ty) => Splice(subst(s, x, ty)) |> rewrap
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
          | Some(TypeManifest(n, _) | TypeAbstract(n))
              when TyVar.equal(TyVar.of_written(n), str) => [
              item',
              ...rest,
            ]
          | Some(TypeManifest(n, _) | TypeAbstract(n))
              when List.mem(fv_s, TyVar.of_written(n), ~equal=TyVar.equal) => [
              item',
              ...List.map(
                   ~f=Sig.map_typ(subst(Unknown(Internal) |> temp, x)),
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

let non_contractive = (ty: t): option(TPat.t) => {
  let rec go = (bound: list((TyVar.t, TPat.t)), ty: t): option(TPat.t) =>
    switch (term_of(ty)) {
    | Parens(ty)
    | Projector(_, ty)
    | Splice(ty)
    | TupLabel({ term: ExplicitNonlabel, _ }, ty) => go(bound, ty)
    | Rec(tp, body) =>
      let named =
        TPat.tyvar_of_utpat(tp)
        |> Option.map(~f=x => (x, tp))
        |> Option.to_list;
      go(named @ bound, body);
    | Var(x) => List.Assoc.find(bound, x, ~equal=TyVar.equal)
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

/* Whether `name` is bound in ctx. Written types enter statics through
   `unbound_to_unknown`, so every type name in ctx is bound there, and
   binding a name that is not bound cannot capture anything. */
let is_bound = (ctx: Ctx.t, name: TyVar.t): bool =>
  Option.is_some(Ctx.lookup_tvar(ctx, name));

let unbound_to_unknown = (ctx: Ctx.t, ty: t): t =>
  List.fold(free_vars(ty), ~init=ty, ~f=(ty, name) =>
    is_bound(ctx, name)
    /* The root of a path (`N` in `N.T`) is a module variable, bound in the
       value namespace, as in modules II part 3. */
    || Option.is_some(
         Option.bind(TyVar.as_written(name), ~f=Ctx.lookup_var(ctx)),
       )
      ? ty
      : subst(
          Unknown(Hole(Invalid(TyVar.written(name)))) |> temp,
          Var(name) |> TPat.fresh,
          ty,
        )
  );

let forget_tokens = (ty: t): t =>
  map_term(
    ~f_typ=
      (continue, ty: t) =>
        switch (ty.term) {
        | Unknown(Hole(Invalid(_))) => {
            ...ty,
            term: Unknown(Internal),
          }
        /* Terms as the user wrote them, tokens included */
        | Unknown(Hole(MultiHole(_)))
        | ProofOf(_) => ty
        | Unknown(Hole(EmptyHole) | SynSwitch | Internal)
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
        | Rec(_)
        | Poly(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | Splice(_) => continue(ty)
        },
    ty,
  );

let unshadow = (ctx: Ctx.t, name: TyVar.t): option(TyVar.t) =>
  is_bound(ctx, name)
    ? Some(TyVar.fresh(~taken=is_bound(ctx), name)) : None;

let bind_named =
    (ctx: Ctx.t, ~name: TyVar.t, tp: TPat.t, kind: Ctx.kind): Ctx.t =>
  Ctx.extend_tvar(
    ctx,
    {
      name,
      id: TPat.rep_id(tp),
      kind,
    },
  );

let bind_tvar =
    (ctx: Ctx.t, ~name: TyVar.t, tp: TPat.t, kind: Ctx.kind)
    : (Ctx.t, TyVar.t, TPat.t) => {
  let (name, tp) =
    switch (unshadow(ctx, name)) {
    | None => (name, tp)
    | Some(renamed) => (renamed, TPat.rename(renamed, tp))
    };
  (bind_named(ctx, ~name, tp, kind), name, tp);
};

/* Whether ctx binds the name of [tp], a binder inside a type read where
   ctx is in scope, as something else. A binder is named apart only from
   the context it was written in, so ctx may since have bound its name,
   and an alias expanded under the binder may mention that binding, which
   the binder must not capture. The alias a recursive type is bound as
   (recursive_def) is not something else: the alias and the binder stand
   for the same type. */
let shadows = (ctx: Ctx.t, tp: TPat.t): bool =>
  switch (TPat.tyvar_of_utpat(tp)) {
  | None => false
  | Some(name) =>
    switch (Ctx.lookup_tvar(ctx, name)) {
    | None => false
    | Some(Abstract) => true
    | Some(Singleton(_)) =>
      !
        Option.equal(
          Id.equal,
          Ctx.lookup_tvar_id(ctx, name),
          Some(TPat.rep_id(tp)),
        )
    }
  };

/* ctx with [tp] bound as an abstract type variable, as it is. Only for a
   binder already named apart from ctx (by under_binder or shared_binder):
   bound as it is, a binder that shadows would capture types in ctx that
   mention the name it shadows. */
let bind_apart = (ctx: Ctx.t, tp: TPat.t): Ctx.t =>
  switch (TPat.tyvar_of_utpat(tp)) {
  | Some(name) =>
    Ctx.extend_tvar(
      ctx,
      {
        kind: Abstract,
        name,
        id: Id.invalid,
      },
    )
  | None => ctx
  };

/* ctx extended to read [body] under its binder [tp], with the binder and
   body to read: a binder that shadows is first renamed apart from ctx and
   from the body. */
let under_binder = (ctx: Ctx.t, tp: TPat.t, body: t): (Ctx.t, TPat.t, t) => {
  let (tp, body) =
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) when shadows(ctx, tp) =>
      let free = free_vars(body);
      let fresh =
        TyVar.fresh(
          ~taken=
            x => is_bound(ctx, x) || List.mem(free, x, ~equal=TyVar.equal),
          name,
        );
      (TPat.rename(fresh, tp), subst(Var(fresh) |> temp, tp, body));
    | Some(_)
    | None => (tp, body)
    };
  (bind_apart(ctx, tp), tp, body);
};

/* One binder to compare the bodies of two binding forms under where ctx
   is in scope, [body1] bound by [tp1] and [body2] by [tp2], with each body
   renamed to it. Its name must not be free in either form, or renaming
   would capture that free variable, and it must not shadow: the second
   binder, else the first, else one of them renamed apart. */
let shared_binder =
    (ctx: Ctx.t, tp1: TPat.t, body1: t, tp2: TPat.t, body2: t)
    : (TPat.t, t, t) => {
  let free = (tp, body) =>
    lazy(free_vars(~bound=Option.to_list(TPat.tyvar_of_utpat(tp)), body));
  let (free1, free2) = (free(tp1, body1), free(tp2, body2));
  let free_in = (x, free) =>
    List.mem(Lazy.force(free), x, ~equal=TyVar.equal);
  let rename = (x, tp, body) => subst(Var(x) |> temp, tp, body);
  /* [tp], of name [x], renamed apart from both forms and from ctx; it keeps
     its id, so the shared binder is still one written in the program. */
  let fresh_binder = (x, tp) => {
    let fresh_name =
      TyVar.fresh(
        ~taken=
          x' =>
            is_bound(ctx, x') || free_in(x', free1) || free_in(x', free2),
        x,
      );
    (
      TPat.rename(fresh_name, tp),
      rename(fresh_name, tp1, body1),
      rename(fresh_name, tp2, body2),
    );
  };
  switch (TPat.tyvar_of_utpat(tp1), TPat.tyvar_of_utpat(tp2)) {
  | (Some(x1), Some(x2)) when TyVar.equal(x1, x2) && !shadows(ctx, tp1) => (
      tp1,
      body1,
      body2,
    ) /* no renaming needed */
  | (_, Some(x2)) when !free_in(x2, free1) && !shadows(ctx, tp2) => (
      tp2,
      rename(x2, tp1, body1),
      body2,
    )
  | (Some(x1), _) when !free_in(x1, free2) && !shadows(ctx, tp1) => (
      tp1,
      body1,
      rename(x1, tp2, body2),
    )
  | (Some(x), _) => fresh_binder(x, tp1)
  | (None, Some(x)) => fresh_binder(x, tp2)
  | (None, None) => (tp2, body1, body2)
  };
};

/* The type variable that `x`, written where ctx is in scope, refers to:
   the latest one bound under that written name. A renaming refers to
   itself. None when nothing in ctx is bound under `x`. */
let lookup_written = (ctx: Ctx.t, x: TyVar.t): option(TyVar.t) => {
  let refers_to = (name: TyVar.t) =>
    switch (TyVar.as_written(x)) {
    | Some(written) => String.equal(TyVar.written(name), written)
    | None => TyVar.equal(name, x)
    };
  List.find_map(
    ctx.entries,
    ~f=
      fun
      | Ctx.TVarEntry({ name, _ }) when refers_to(name) => Some(name)
      | TVarEntry(_)
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_) => None,
  );
};

let rec resolve_vars = (ctx: Ctx.t, ty: t): t =>
  map_term(
    ~f_typ=
      (continue, ty) => {
        let (term, rewrap) = unwrap(ty);
        let bind = (tp: TPat.t) =>
          switch (TPat.tyvar_of_utpat(tp)) {
          | None => (ctx, tp)
          | Some(name) =>
            let (ctx, _, tp) = bind_tvar(ctx, ~name, tp, Abstract);
            (ctx, tp);
          };
        switch (term) {
        | Var(x) =>
          switch (lookup_written(ctx, x)) {
          | Some(name) => Var(name) |> rewrap
          | None => ty
          }
        | Poly(tp, body) =>
          let (ctx, tp) = bind(tp);
          Poly(tp, resolve_vars(ctx, body)) |> rewrap;
        | Rec(tp, body) =>
          let (ctx, tp) = bind(tp);
          Rec(tp, resolve_vars(ctx, body)) |> rewrap;
        | Sig(items) => Sig(resolve_vars_in_sig(ctx, items)) |> rewrap
        | ProofOf(_) => ty
        /* Leaves: no type variables in them. */
        | Atom(_)
        | DrvQuoteTy(_)
        | ExplicitNonlabel
        | Label(_) => ty
        /* A multihole may hold types. */
        | Unknown(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | TupLabel(_)
        | Parens(_)
        | Projector(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Splice(_) => continue(ty)
        };
      },
    ty,
  )
and resolve_vars_in_sig =
    (ctx: Ctx.t, items: list(TermBase.Sig.t)): list(TermBase.Sig.t) =>
  switch (items) {
  | [] => []
  | [item, ...items] =>
    let ctx =
      switch (item.term) {
      | SigType(tp, _)
      | SigTypeAbstract(tp) =>
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(name) =>
          Ctx.extend_tvar(
            ctx,
            {
              name,
              id: TPat.rep_id(tp),
              kind: Abstract,
            },
          )
        | None => ctx
        }
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => ctx
      };
    [
      TermBase.Sig.map_term(~f_typ=(_, ty) => resolve_vars(ctx, ty), item),
      ...resolve_vars_in_sig(ctx, items),
    ];
  };

type shown_var = {
  written: string,
  tag: option(string),
  site: option(Id.t),
};

/* A type variable where it occurs in a type being shown. */
type var_occurrence = {
  node: Id.t,
  var: TyVar.t,
  /* The id it is bound under there, a binder's being its own node's. None
     when nothing binds it. */
  bound_at: option(Id.t),
  /* Whether its written name, read there, means another binding. */
  shadowed: bool,
};

let show_vars_in =
    (~ctx: Ctx.t=Ctx.empty, tys: list(t)): (t => (t, Id.Map.t(shown_var))) => {
  let same_written = (x, y) =>
    String.equal(TyVar.written(x), TyVar.written(y));
  /* The names in the types that nothing binds. */
  let unbound =
    List.concat_map(tys, ~f=ty => free_vars(ty))
    |> List.filter(~f=x => !is_bound(ctx, x));
  /* Whether x's written name, read where ctx is in scope, means x. Of the
     names nothing binds that share a written name, the one written as is
     means itself. */
  let reads_as_itself = (ctx, x) =>
    switch (lookup_written(ctx, TyVar.of_written(TyVar.written(x)))) {
    | Some(y) => TyVar.equal(x, y)
    | None =>
      Option.is_some(TyVar.as_written(x))
      || !
           List.exists(unbound, ~f=y =>
             !TyVar.equal(y, x) && same_written(x, y)
           )
    };
  let binder = (tp: TPat.t): option(var_occurrence) =>
    TPat.tyvar_of_utpat(tp)
    |> Option.map(~f=var =>
         {
           node: TPat.rep_id(tp),
           var,
           bound_at: Some(TPat.rep_id(tp)),
           shadowed: false,
         }
       );
  let bind = (ctx, tp: TPat.t) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) => bind_named(ctx, ~name, tp, Abstract)
    | None => ctx
    };
  /* The type variables of [ty], read where ctx is in scope. */
  let rec occurrences = (ctx: Ctx.t, ty: t): list(var_occurrence) =>
    switch (term_of(ty)) {
    | Var(var) => [
        {
          node: rep_id(ty),
          var,
          bound_at: Ctx.lookup_tvar_id(ctx, var),
          shadowed: !reads_as_itself(ctx, var),
        },
      ]
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_)
    | ProofOf(_) => []
    | Rec(tp, body)
    | Poly(tp, body) =>
      Option.to_list(binder(tp)) @ occurrences(bind(ctx, tp), body)
    | Parens(ty)
    | Projector(_, ty)
    | List(ty)
    | TupLabel(_, ty)
    | ProdProjection(ty, _)
    | Splice(ty) => occurrences(ctx, ty)
    | ProdExtension(t1, t2)
    | Arrow(t1, t2) => occurrences(ctx, t1) @ occurrences(ctx, t2)
    | Sum(sm) => ConstructorMap.free_variables(occurrences(ctx), sm)
    | Prod(tys) => List.concat_map(tys, ~f=occurrences(ctx))
    | Sig(items) =>
      let members =
        List.filter_map(items, ~f=(item: TermBase.Sig.t) =>
          switch (item.term) {
          | SigType(tp, ty) => Some((tp, Some(ty)))
          | SigTypeAbstract(tp) => Some((tp, None))
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | SigModule(_)
          | SigLet(_) => None
          }
        );
      let ctx =
        List.fold(members, ~init=ctx, ~f=(ctx, (tp, _)) => bind(ctx, tp));
      List.filter_map(members, ~f=((tp, _)) => binder(tp))
      @ List.concat_map(members, ~f=((_, ty)) =>
          switch (ty) {
          | Some(ty) => occurrences(ctx, ty)
          | None => []
          }
        );
    };
  /* A tag shows the start of its site's id: three characters, or as many
     more as tell apart the sites tagged under one written name. */
  let site_tag = {
    let tagged =
      List.concat_map(tys, ~f=occurrences(ctx))
      |> List.filter_map(~f=({ var, bound_at, shadowed, _ }) =>
           switch (bound_at) {
           | Some(id) when shadowed && !Id.equal(id, Id.invalid) =>
             Some((TyVar.written(var), id))
           | Some(_)
           | None => None
           }
         )
      |> List.dedup_and_sort(~compare=((_, id), (_, id')) =>
           Id.compare(id, id')
         );
    let start = (len, id) => String.prefix(Id.to_string(id), len);
    let tells_apart = len =>
      !
        List.contains_dup(
          List.map(tagged, ~f=((written, id)) =>
            written ++ "~" ++ start(len, id)
          ),
          ~compare=String.compare,
        );
    let rec from = len => tells_apart(len) ? len : from(len + 1);
    start(from(3));
  };
  /* How each of a type's variables shows, [site] giving where the program
     binds what the type or ctx binds under an id. */
  let show =
      (~site: Id.t => option(Id.t), occurrences: list(var_occurrence))
      : list((Id.t, shown_var)) => {
    let site_of = ({ bound_at, _ }) => Option.bind(bound_at, ~f=site);
    let binding = ({ var, bound_at, _ }) => (var, bound_at);
    let same_binding = ((x, id), (x', id')) =>
      TyVar.equal(x, x') && Option.equal(Id.equal, id, id');
    /* The tag of each shadowed binding with no site. */
    let primes =
      List.fold(occurrences, ~init=[], ~f=(primes, occurrence) =>
        !occurrence.shadowed
        || Option.is_some(site_of(occurrence))
        || List.Assoc.mem(primes, binding(occurrence), ~equal=same_binding)
          ? primes
          : [
            (
              binding(occurrence),
              String.make(
                1
                + List.count(primes, ~f=(((x, _), _)) =>
                    same_written(x, occurrence.var)
                  ),
                '\'',
              ),
            ),
            ...primes,
          ]
      );
    List.map(
      occurrences,
      ~f=occurrence => {
        let site = site_of(occurrence);
        (
          occurrence.node,
          {
            written: TyVar.written(occurrence.var),
            tag:
              switch (occurrence.shadowed, site) {
              | (false, Some(_) | None) => None
              | (true, Some(id)) => Some("~" ++ site_tag(id))
              | (true, None) =>
                List.Assoc.find(
                  primes,
                  binding(occurrence),
                  ~equal=same_binding,
                )
              },
            site,
          },
        );
      },
    );
  };
  ty => {
    let minted = ref(Id.Set.empty);
    let f
        :
            'a.
            (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
            IdTagged.t('a)
           =
        (continue, node) => {
      let replaced = IdTagged.replace_temp(node);
      if (List.equal(Id.equal, IdTagged.ids(node), [Id.invalid])) {
        minted := Id.Set.add(minted^, IdTagged.rep_id(replaced));
      };
      continue(replaced);
    };
    let (ty, repeats) =
      map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f, ty)
      |> uniquify_ids;
    /* A binder's id is a site only if the program holds it: not the
       temporary id, nor a builtin's. A repeated binder's site is that of
       the binder it repeats. */
    let site = id => {
      let id = Option.value(Id.Map.find(repeats, id), ~default=id);
      Option.some_if(
        !Id.equal(id, Id.invalid) && !Id.Set.mem(minted^, id),
        id,
      );
    };
    (ty, Id.Map.of_list(show(~site, occurrences(ctx, ty))));
  };
};

/* The variable a type is, if it is one. */
let var_of = (ty: t): option(TyVar.t) =>
  switch (term_of(ty)) {
  | Var(x) => Some(x)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | ExplicitNonlabel
  | Label(_)
  | ProofOf(_)
  | Rec(_)
  | Poly(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | TupLabel(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Sig(_)
  | Splice(_) => None
  };

/* [f_typ], for a walk with these hooks, kept from a sum's constructors:
   map_term walks each as a type variable of its name
   (TermBase.Typ.map_term), which it is not. Their arguments are walked. */
let rec past_ctrs =
        (
          ~f_exp:
             (TermBase.Exp.t => TermBase.Exp.t, TermBase.Exp.t) =>
             TermBase.Exp.t,
          ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t,
          f_typ: (t => t, t) => t,
          continue: t => t,
          ty: t,
        )
        : t =>
  f_typ(
    ty => {
      let (term, rewrap) = unwrap(ty);
      switch (term) {
      | Sum(sm) =>
        let walk = arg =>
          map_term(
            ~f_exp,
            ~f_typ=past_ctrs(~f_exp, ~f_tpat, f_typ),
            ~f_tpat,
            arg,
          );
        Sum(ConstructorMap.map_preserving(walk, sm)) |> rewrap;
      | Var(_)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | ExplicitNonlabel
      | Label(_)
      | ProofOf(_)
      | Rec(_)
      | Poly(_)
      | Parens(_)
      | Projector(_)
      | List(_)
      | TupLabel(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Arrow(_)
      | Prod(_)
      | Sig(_)
      | Splice(_) => continue(ty)
      };
    },
    ty,
  );

let written_apart_by =
    (
      ~exp_binder: TermBase.Exp.t => option(TPat.t),
      map:
        (
          ~f_exp:
            (TermBase.Exp.t => TermBase.Exp.t, TermBase.Exp.t) =>
            TermBase.Exp.t,
          ~f_typ: (t => t, t) => t,
          ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t,
          'a
        ) =>
        'a,
      x: 'a,
    )
    : 'a => {
  /* Every type variable in a node, each use and each binder, as [map]
     walks a node of its sort. */
  let vars_by = (map, node) => {
    let vars = ref([]);
    let note = x => vars := [x, ...vars^];
    let f_tpat = (continue, tp) => {
      Option.iter(TPat.tyvar_of_utpat(tp), ~f=note);
      continue(tp);
    };
    let _ =
      map(
        ~f_typ=
          past_ctrs(
            ~f_exp=(continue, exp) => continue(exp),
            ~f_tpat,
            (continue, ty) => {
              Option.iter(var_of(ty), ~f=note);
              continue(ty);
            },
          ),
        ~f_tpat,
        node,
      );
    vars^;
  };
  let all =
    vars_by(
      (~f_typ, ~f_tpat, x) =>
        map(~f_exp=(continue, e) => continue(e), ~f_typ, ~f_tpat, x),
      x,
    );
  /* The type binders a type scopes over all of itself. */
  let typ_binders = (ty: t): list(TPat.t) =>
    switch (term_of(ty)) {
    | Rec(tp, _)
    | Poly(tp, _) => [tp]
    | Sig(items) =>
      List.filter_map(items, ~f=(item: TermBase.Sig.t) =>
        switch (item.term) {
        | SigType(tp, _)
        | SigTypeAbstract(tp) => Some(tp)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | SigModule(_)
        | SigLet(_) => None
        }
      )
    | Var(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_)
    | ProofOf(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | TupLabel(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Splice(_) => []
    };
  /* The type variables free in a node: those no binder in the node binds
     where they are used, as [map] walks a node of its sort. */
  let free_by = (map, node) => {
    let free = ref([]);
    let bound = ref([]);
    let under = (binders: list(TPat.t), walk) => {
      let outside = bound^;
      bound := List.filter_map(binders, ~f=TPat.tyvar_of_utpat) @ bound^;
      let walked = walk();
      bound := outside;
      walked;
    };
    let f_exp = (continue, exp) =>
      under(Option.to_list(exp_binder(exp)), () => continue(exp));
    let _ =
      map(
        ~f_exp,
        ~f_typ=
          past_ctrs(
            ~f_exp,
            ~f_tpat=(continue, tp) => continue(tp),
            (continue, ty) => {
              Option.iter(var_of(ty), ~f=y =>
                if (!List.mem(bound^, y, ~equal=TyVar.equal)) {
                  free := [y, ...free^];
                }
              );
              under(typ_binders(ty), () => continue(ty));
            },
          ),
        node,
      );
    free^;
  };
  List.for_all(all, ~f=x => Option.is_some(TyVar.as_written(x)))
    ? x
    : {
      let apart = TyVar.written_apart(all);
      /* The names of the binders whose scope the walk is in. A
         variable no binder in [x] binds prints as written: the names in
         scope where [x] is read are not known here, and a number could
         make it one of them. */
      let scoped = ref([]);
      let printed = x =>
        Option.value_or_thunk(
          List.Assoc.find(scoped^, x, ~equal=TyVar.equal), ~default=() =>
          TyVar.written(x)
        );
      /* Walks a node where [binders] bind, [free] giving the variables
         free in it. A binder prints as written unless a variable free in
         the node already prints so, which it would capture; then as
         apart. */
      let within = (binders: list(TPat.t), free, walk) => {
        let outside = scoped^;
        List.iter(binders, ~f=tp =>
          Option.iter(
            TPat.tyvar_of_utpat(tp),
            ~f=x => {
              let written = TyVar.written(x);
              let captures =
                List.exists(Lazy.force(free), ~f=y =>
                  String.equal(printed(y), written)
                );
              scoped := [(x, captures ? apart(x) : written), ...scoped^];
            },
          )
        );
        let walked = walk();
        scoped := outside;
        walked;
      };
      let free_of_typ =
        free_by((~f_exp, ~f_typ, ty) => map_term(~f_exp, ~f_typ, ty));
      let free_of_exp =
        free_by((~f_exp, ~f_typ, exp) =>
          TermBase.Exp.map_term(~f_exp, ~f_typ, exp)
        );
      let f_exp = (continue, exp) =>
        switch (exp_binder(exp)) {
        | Some(tp) =>
          within([tp], lazy(free_of_exp(exp)), () => continue(exp))
        | None => continue(exp)
        };
      let f_tpat = (continue, tp) =>
        continue(
          Option.value_map(TPat.tyvar_of_utpat(tp), ~default=tp, ~f=x =>
            TPat.rename(TyVar.of_written(printed(x)), tp)
          ),
        );
      map(
        ~f_exp,
        ~f_typ=
          past_ctrs(~f_exp, ~f_tpat, (continue, ty) =>
            switch (var_of(ty)) {
            | Some(x) =>
              let (_, rewrap) = Annotated.unwrap(ty);
              continue(
                (Var(TyVar.of_written(printed(x))): term) |> rewrap,
              );
            | None =>
              within(typ_binders(ty), lazy(free_of_typ(ty)), () =>
                continue(ty)
              )
            }
          ),
        ~f_tpat,
        x,
      );
    };
};

let written_apart =
  written_apart_by(
    ~exp_binder=_ => None,
    (~f_exp, ~f_typ, ~f_tpat, ty) => map_term(~f_exp, ~f_typ, ~f_tpat, ty),
  );

/* ctx extended with type variable `entry`, keeping type resolution
   lexical for a name that cannot be renamed instead (see `unshadow`).
   Types are expanded by name in the context of use, so a type already in
   ctx that mentions the name would come to mean the new binding. Such
   types are rewritten to what the name meant before: the alias it
   shadows, an invalid type if it was unbound, or unknown for a shadowed
   abstract type. Alias definitions then refer only to older bindings, so
   expanding aliases terminates. Variable and constructor types are
   rewritten only when the name shadows an alias, and only those bound
   since it; a variable of a shadowed abstract type keeps it. */
let extend_tvar = (ctx: Ctx.t, entry: Ctx.tvar_entry): Ctx.t => {
  let mentions_typ = ty =>
    List.mem(free_vars(ty), entry.name, ~equal=TyVar.equal);
  let mentions: Ctx.kind => bool =
    fun
    | Singleton(ty) => mentions_typ(ty)
    | Abstract => false;
  let stale =
    fun
    | Ctx.TVarEntry(e) => mentions(e.kind)
    | VarEntry(_)
    | ConstructorEntry(_)
    | LivelitEntry(_) => false;
  let shadowed = Ctx.lookup_tvar(ctx, entry.name);
  let shadows_alias =
    switch (shadowed) {
    | Some(Singleton(_)) => true
    | Some(Abstract)
    | None => false
    };
  if (!shadows_alias
      && !mentions(entry.kind)
      && !List.exists(ctx.entries, ~f=stale)) {
    Ctx.extend_tvar(ctx, entry);
  } else {
    let meant =
      switch (shadowed) {
      | Some(Singleton(ty)) => ty
      | Some(Abstract) => Unknown(Internal) |> temp
      | None => Unknown(Hole(Invalid(TyVar.written(entry.name)))) |> temp
      };
    let refresh_typ = ty =>
      mentions_typ(ty)
        ? subst(meant, Var(entry.name) |> TPat.fresh, ty) : ty;
    let refresh = (e: Ctx.tvar_entry): Ctx.tvar_entry =>
      switch (e.kind) {
      | Singleton(ty) when mentions(e.kind) => {
          ...e,
          kind: Singleton(refresh_typ(ty)),
        }
      | Singleton(_)
      | Abstract => e
      };
    let (_, entries) =
      List.fold_map(
        ctx.entries, ~init=shadows_alias, ~f=(since_shadowed, e: Ctx.entry) =>
        switch (e) {
        | TVarEntry(t) => (
            since_shadowed && !TyVar.equal(t.name, entry.name),
            mentions(t.kind) ? Ctx.TVarEntry(refresh(t)) : e,
          )
        | VarEntry(v) when since_shadowed && mentions_typ(v.typ) => (
            since_shadowed,
            VarEntry({
              ...v,
              typ: refresh_typ(v.typ),
            }),
          )
        | ConstructorEntry(c) when since_shadowed && mentions_typ(c.typ) => (
            since_shadowed,
            ConstructorEntry({
              ...c,
              typ: refresh_typ(c.typ),
            }),
          )
        | VarEntry(_)
        | ConstructorEntry(_)
        | LivelitEntry(_) => (since_shadowed, e)
        }
      );
    Ctx.extend_tvar(
      {
        ...ctx,
        entries,
      },
      refresh(entry),
    );
  };
};

let extend_alias = (ctx: Ctx.t, name: TyVar.t, id: Id.t, ty: t): Ctx.t =>
  extend_tvar(
    ctx,
    {
      name,
      id,
      kind: Singleton(ty),
    },
  );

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
  List.fold_left(sigma, ~init=ty, ~f=(ty, (name, def)) =>
    subst(def, Var(TyVar.of_written(name)) |> TPat.fresh, ty)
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
    List.fold_left(items, ~init=([], []), ~f=((sigma, acc), item) =>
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
        | None => (
            sigma,
            [(m, Var(TyVar.of_written(name)) |> temp), ...acc],
          )
        }
      | None => (sigma, acc)
      }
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
    List.fold_left(items, ~init=([], None), ~f=((sigma, found), item) =>
      switch (Sig.member_of_item(item)) {
      | Some(Val(x, ty)) when String.equal(x, name) => (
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
      }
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
    List.fold_left(items, ~init=([], None), ~f=((sigma, found), item) =>
      switch (Sig.member_of_item(item)) {
      | Some(TypeManifest(n, def) as m) =>
        let def = apply_sig_subst(sigma, def);
        let sigma = keep_local(n) ? sigma : [(n, def), ...sigma];
        (sigma, String.equal(n, name) ? Some((m, def)) : found);
      | Some(TypeAbstract(n) as m) =>
        switch (abstract_replacement(~self, ~keep_local, n)) {
        | Some(ty) => (
            [(n, ty), ...sigma],
            String.equal(n, name) ? Some((m, ty)) : found,
          )
        | None => (
            sigma,
            String.equal(n, name)
              ? Some((m, Var(TyVar.of_written(n)) |> temp)) : found,
          )
        }
      | Some(Val(_))
      | None => (sigma, found)
      }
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
      | (Some(a), Some(b)) =>
        phys_equal(a, b) || Equality.semantic.typ(a, b)
      | _ => false
      };
    switch (
      List.find(sig_project_type_member_cache^, ~f=((its, s, n, _)) =>
        phys_equal(its, items) && String.equal(n, name) && same_self(s)
      )
    ) {
    | Some((_, _, _, found)) => found
    | None =>
      let found = sig_project_type_member_uncached(~self?, items, name);
      sig_project_type_member_cache :=
        [
          (items, self, name, found),
          ...List.take(sig_project_type_member_cache^, 15),
        ];
      found;
    };
  };

let sig_project_type =
    (~self=?, ~keep_local=?, items: list(Sig.t), name: Var.t): option(t) =>
  sig_project_type_member(~self?, ~keep_local?, items, name)
  |> Option.map(~f=snd);

/* An abstract type member projected out of a module path, `M.T`, does not
   reduce: weak_head_normalize returns it as it is. Only meaningful on a
   weak-head-normalized type. */
let is_stuck_path_term = (ty: t): bool =>
  switch (term_of(ty)) {
  | ProdProjection(_, { term: Label(_), _ }) => true
  | _ => false
  };

/* Type Equality: This coincides with alpha equivalence for normalized types.
   Other types may be equivalent but this will not detect so if they are not normalized. */
let fast_equal = Equality.semantic.typ;
let fast_equal_with_annotations = Equality.semantic_with_annotations.typ;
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
let equal_with_annotations = Equality.syntactic_with_annotations.typ;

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
    | TupLabel({ term: ExplicitNonlabel, _ }, ty) =>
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
          | Prod(tys) =>
            /* The field is in the program's own form, such as an alias or a
               tuple type in parentheses. */
            project_type(tys, l)
            |> Option.map(
                 ~f=weak_head_normalize(~rec_counter=rec_counter + 1, ctx),
               )
            |> Option.value(~default)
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
      /* The root is whichever binding of its written name is latest: a
         module bound after an alias of that name (renamed apart, `N/1`)
         roots the path, and an alias bound after a module does. Only when
         both exist is the context searched for the later one. */
      let as_module = lazy(Ctx.lookup_var(ctx, TyVar.written(n)));
      let module_is_latest = () =>
        List.find_map(
          ctx.entries,
          ~f=
            fun
            | Ctx.TVarEntry({ name, _ })
                when String.equal(TyVar.written(name), TyVar.written(n)) =>
              Some(false)
            | VarEntry({ name, _ })
                when String.equal(name, TyVar.written(n)) =>
              Some(true)
            | TVarEntry(_)
            | VarEntry(_)
            | ConstructorEntry(_)
            | LivelitEntry(_) => None,
        )
        |> Option.value(~default=false);
      let module_root = () =>
        switch (Lazy.force(as_module)) {
        | Some({ typ, _ }) =>
          as_sig(~rec_counter, ctx, typ)
          |> Option.map(~f=items =>
               (
                 items,
                 Some(Var(TyVar.of_written(TyVar.written(n))) |> temp),
               )
             )
        | None => None
        };
      switch (Ctx.lookup_tvar(ctx, n)) {
      | Some(_)
          when Option.is_some(Lazy.force(as_module)) && module_is_latest() =>
        module_root()
      | Some(Singleton(alias)) =>
        as_sig(~rec_counter, ctx, alias)
        |> Option.map(~f=items => (items, None))
      | Some(Abstract) => None
      | None => module_root()
      };
    | ProdProjection(p, { term: Label(l), _ } as label) =>
      switch (path_sig(~rec_counter=rec_counter + 1, ctx, p)) {
      | Some((items, Some(self))) =>
        switch (sig_project_value(~self, items, l)) {
        | Some(ty) =>
          as_sig(~rec_counter, ctx, ty)
          |> Option.map(~f=items' =>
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
  | Sig(items) when List.exists(items, ~f=is_abstract) =>
    Sig(
      List.map(
        ~f=
          (item: Sig.t) =>
            switch (item.term) {
            | SigTypeAbstract({ term: Var(name), _ } as tp) => {
                ...item,
                term: (
                  SigType(
                    tp,
                    ProdProjection(path, Label(TyVar.written(name)) |> temp)
                    |> temp,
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
  |> List.filter(~f=x =>
       switch (sig_project_value(items, x)) {
       | Some(ty) => Option.is_some(as_sig(~rec_counter=0, ctx, ty))
       | None => false
       }
     );

let rec normalize = (~rec_counter=0, ~expand=_ => true, ctx: Ctx.t, ty: t): t => {
  let normalize = normalize(~rec_counter=rec_counter + 1, ~expand);
  let (term, rewrap) = unwrap(ty);
  switch (term) {
  /* as in weak_head_normalize */
  | _ when rec_counter > 1000 => ty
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
    phys_equal(t, t') ? ty : List(t') |> rewrap;
  | Arrow(t1, t2) =>
    let t1' = normalize(ctx, t1);
    let t2' = normalize(ctx, t2);
    phys_equal(t1, t1') && phys_equal(t2, t2')
      ? ty : Arrow(t1', t2') |> rewrap;
  | Prod(ts) =>
    let ts' = List.map(~f=normalize(ctx), ts);
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(match_tup_label, ts');
    let ts'' =
      List.is_empty(duplicate_labels)
        ? ts' : remove_duplicate_labels(~duplicate_labels, ts');
    List.length(ts) == List.length(ts'')
    && List.for_all2_exn(ts, ts'', ~f=phys_equal)
      ? ty : Prod(ts'') |> rewrap;
  | ProdProjection(_) =>
    /* An abstract member projected from a module path is stuck: normalizing
       it again would not make progress, and recurring on it does not
       terminate. */
    let w = weak_head_normalize(ctx, ty);
    is_stuck_path_term(w) ? w : normalize(ctx, w);
  | ProdExtension(_) => weak_head_normalize(ctx, ty) |> normalize(ctx)
  | TupLabel({ term: ExplicitNonlabel, _ }, ty) => normalize(ctx, ty)
  | TupLabel(label, t) =>
    let label' = normalize(ctx, label);
    let t' = normalize(ctx, t);
    phys_equal(label, label') && phys_equal(t, t')
      ? ty : TupLabel(label', t') |> rewrap;
  | Sum(ts) =>
    Sum(ConstructorMap.map(Option.map(~f=normalize(ctx)), ts)) |> rewrap
  | Rec(tpat, ty) =>
    /* NOTE: Dummy tvar added has fake id but shouldn't matter
       as in current implementation Recs do not occur in the
       surface syntax, so we won't try to jump to them. */
    let (ctx, tpat, ty) = under_binder(ctx, tpat, ty);
    Rec(tpat, normalize(ctx, ty)) |> rewrap;
  | Poly(tpat, ty) =>
    let (ctx, tpat, ty) = under_binder(ctx, tpat, ty);
    Poly(tpat, normalize(ctx, ty)) |> rewrap;
  | ProofOf(_) => ty // Todo: should we normalize this?
  | Sig(items) =>
    /* Signatures are dependent records: normalize each member in a context
       extended with the type members declared before it. Malformed items
       (holes, non-variable patterns) are dropped from the normal form. */
    let (_, rev) =
      List.fold_left(items, ~init=(ctx, []), ~f=((ctx, acc), item: Sig.t) =>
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
        }
      );
    Sig(List.rev(rev)) |> rewrap;
  };
};

/* A written type with each module path to a manifest type member (`N.U`
   where the module N has `type U = Int`) replaced by what it names where it is written, so a
   module bound later under the same name does not capture it. Paths to
   abstract members, and paths that do not resolve, stay as written. */
let resolve_manifest_paths = (ctx: Ctx.t, ty: t): t =>
  map_term(
    ~f_typ=
      (continue, ty: t) =>
        switch (ty.term) {
        | ProdProjection(head, _)
            when
              switch (path_sig(ctx, head)) {
              | Some((_, Some(_))) => true
              | _ => false
              } =>
          let w = weak_head_normalize(ctx, ty);
          switch (w.term) {
          | ProdProjection(_)
          | Unknown(_) => ty
          | _ => w
          };
        | _ => continue(ty)
        },
    ty,
  );

/* A written type read as the type it stands for: projectors (folds and the
   like) are looked through. modules II: a signature stays a signature, so
   it meets the Sig types modules synthesize; dev read it as a labeled
   tuple here. */
let rec desugar_sig = (ctx: Ctx.t, ty: t): t => {
  let (term, rewrap) = unwrap(ty);
  switch (term) {
  | Sig(_) => ty
  | Parens(t) => Parens(desugar_sig(ctx, t)) |> rewrap
  | Projector(_, t) => desugar_sig(ctx, t)
  | Arrow(t1, t2) =>
    Arrow(desugar_sig(ctx, t1), desugar_sig(ctx, t2)) |> rewrap
  | Prod(ts) => Prod(List.map(~f=desugar_sig(ctx), ts)) |> rewrap
  | List(t) => List(desugar_sig(ctx, t)) |> rewrap
  | TupLabel(label, ty) =>
    TupLabel(desugar_sig(ctx, label), desugar_sig(ctx, ty)) |> rewrap
  | Sum(sm) =>
    Sum(ConstructorMap.map(Option.map(~f=desugar_sig(ctx)), sm)) |> rewrap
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
          Option.exists(
            Ctx.lookup_alias(ctx, x),
            ~f=go(~depth=depth + 1, ctx),
          )
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
        | ExplicitNonlabel => false
        | Sig(items) =>
          items
          |> List.fold_left(
               ~init=(ctx, false), ~f=((ctx, found), item: Sig.t) =>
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
               }
             )
          |> snd
        | List(t) => go(~depth=depth + 1, ctx, t)
        | Rec(tp, t) =>
          let (ctx, _, t) = under_binder(ctx, tp, t);
          go(~depth=depth + 1, ctx, t);
        | Sum(sm) =>
          List.exists(
            ~f=
              fun
              | ConstructorMap.Variant(_, _, Some(t)) =>
                go(~depth=depth + 1, ctx, t)
              | Variant(_, _, None)
              | BadEntry(_) => false,
            sm,
          )
        | Prod(tys) => List.exists(~f=go(~depth=depth + 1, ctx), tys)
        | ProdExtension(t1, t2) =>
          go(~depth=depth + 1, ctx, t1) || go(~depth=depth + 1, ctx, t2)
        }
      );
  go(~depth=0, ctx, ty);
};

let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool => {
  let rec go = (~depth, ctx: Ctx.t, a: t, b: t): bool =>
    if (depth > 256) {
      false;
    } else if (phys_equal(a, b) || fast_equal(a, b)) {
      true;
    } else {
      let go = go(~depth=depth + 1);
      let a = weak_head_normalize(ctx, a);
      let b = weak_head_normalize(ctx, b);
      switch (term_of(a), term_of(b)) {
      | (Var(n1), Var(n2)) => TyVar.equal(n1, n2) /* both unresolvable in ctx */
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
              String.equal(n1, n2)
              && go(ctx, t1, t2)
              && go_members(Ctx.extend_sig_item(ctx, x), xs, ys)
            | (Some(TypeManifest(n1, d1)), Some(TypeManifest(n2, d2))) =>
              String.equal(n1, n2)
              && go(ctx, d1, d2)
              && go_members(
                   bind_apart(ctx, Var(TyVar.of_written(n1)) |> TPat.fresh),
                   xs,
                   ys,
                 )
            | (Some(TypeAbstract(n1)), Some(TypeAbstract(n2))) =>
              String.equal(n1, n2)
              && go_members(
                   bind_apart(ctx, Var(TyVar.of_written(n1)) |> TPat.fresh),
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
        && List.for_all2_exn(xs, ys, ~f=go(ctx))
      | (TupLabel(l1, x), TupLabel(l2, y)) =>
        fast_equal(l1, l2) && go(ctx, x, y)
      | (Sum(xs), Sum(ys)) => ConstructorMap.equal(go(ctx), xs, ys)
      | (Rec(tp1, x), Rec(tp2, y))
      | (Poly(tp1, x), Poly(tp2, y)) =>
        switch (TPat.tyvar_of_utpat(tp1), TPat.tyvar_of_utpat(tp2)) {
        | (Some(n1), Some(n2)) when TyVar.equal(n1, n2) =>
          let (tp, x, y) = shared_binder(ctx, tp1, x, tp2, y);
          go(bind_apart(ctx, tp), x, y);
        | _ => fast_equal(a, b)
        }
      /* Atoms, Unknowns, Labels, and anything alias-free: compared as
         they are, now that their heads are alias-resolved (an alias of
         Int is Int only once resolved, so fast_equal above missed it). */
      | _ => fast_equal(a, b)
      };
    };
  go(~depth=0, ctx, a, b);
};

[@deriving show({ with_path: false })]
type alias_def =
  | Plain
  | Recursive(t);

let recursive_def = (tpat: TPat.t, def: t): alias_def =>
  switch (TPat.tyvar_of_utpat(tpat)) {
  | Some(name) when List.exists(free_vars(def), ~f=TyVar.equal(name)) =>
    Recursive(Rec(tpat, def) |> temp)
  | Some(_)
  | None => Plain
  };

let canonicalize = (ctx: Ctx.t, ty: t): t =>
  normalize(~expand=_ => false, ctx, ty);

let rec meet =
        (~seen: list((t, t))=[], ctx: Ctx.t, ty1: t, ty2: t): option(t) =>
  phys_equal(ty1, ty2) ? Some(ty1) : meet_body(~seen, ctx, ty1, ty2)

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
    if (List.exists(seen, ~f=((r, o)) => equal(r, ty_rec) && equal(o, ty))) {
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
  | (TupLabel({ term: ExplicitNonlabel, _ }, ty1'), _) => meet'(ty1', ty2)
  | (_, TupLabel({ term: ExplicitNonlabel, _ }, ty2')) => meet'(ty1, ty2')
  | (Unknown(p1), Unknown(p2)) =>
    Some(Unknown(meet_type_provenance(p1, p2)) |> temp)
  | (Unknown(_), _) => Some(ty2)
  | (_, Unknown(_)) => Some(ty1)
  | (Var(n1), Var(n2)) =>
    if (TyVar.equal(n1, n2)) {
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
    let (tp, body1, body2) = shared_binder(ctx, tp1, body1, tp2, body2);
    let+ ty_body = meet(~seen, bind_apart(ctx, tp), body1, body2);
    Rec(tp, ty_body) |> temp;
  /* A recursive type meets a structural one through its unrolling; a
     non-contractive type has no unrolling and meets nothing. */
  | (Rec(_), _) =>
    through_unrolling(ty1, ty2, (~seen, ty1') => meet(~seen, ctx, ty1', ty2))
  | (_, Rec(_)) =>
    through_unrolling(ty2, ty1, (~seen, ty2') => meet(~seen, ctx, ty1, ty2'))
  | (Poly(tp1, body1), Poly(tp2, body2)) =>
    let (tp, body1, body2) = shared_binder(ctx, tp1, body1, tp2, body2);
    let+ ty_body = meet(~seen, bind_apart(ctx, tp), body1, body2);
    Poly(tp, ty_body) |> temp;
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
      let+ tys = Option.all(tys);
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
      List.equal(
        String.equal,
        List.dedup_and_sort(~compare=String.compare, a),
        List.dedup_and_sort(~compare=String.compare, b),
      );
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
              Ctx.extend_alias(ctx, TyVar.of_written(n), Id.invalid, d),
              items,
              [Sig.map_typ(_ => d, item), ...acc],
            );
          | Some(TypeAbstract(n)) =>
            switch (Sig.find_type(my, n)) {
            | Some(TypeAbstract(_)) =>
              go_items(
                bind_apart(ctx, Var(TyVar.of_written(n)) |> TPat.fresh),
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
    | (TupLabel({ term: ExplicitNonlabel, _ }, f), _) =>
      coercion(ctx, ~from=f, ~to_)
    | (_, TupLabel({ term: ExplicitNonlabel, _ }, t)) =>
      coercion(ctx, ~from, ~to_=t)
    | (Sig(f), Sig(t)) => sig_sub(ctx, ~from=f, ~to_=t) ? Some(to_) : None
    /* forall a. F coerces to forall b. T when F does to T, b renamed to
       a, with a in scope as an abstract type. */
    | (Poly(pf, f), Poly(pt, t)) =>
      /* The binder is named apart from ctx first: bound as written, a
         binder that shares its name with a later alias would capture
         that alias's meaning (an alias X = T under `poly T`). */
      switch (TPat.tyvar_of_utpat(pf), TPat.tyvar_of_utpat(pt)) {
      | (Some(_), Some(_)) =>
        let (tp, f, t) = shared_binder(ctx, pf, f, pt, t);
        let+ r = coercion(bind_apart(ctx, tp), ~from=f, ~to_=t);
        Poly(tp, r) |> temp;
      | _ => None
      }
    | (Prod(fs), Prod(ts)) when List.length(fs) == List.length(ts) =>
      let+ tys =
        List.map2_exn(fs, ts, ~f=(f, t) => coercion(ctx, ~from=f, ~to_=t))
        |> Option.all;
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
      from_members, ~init=(ctx, []), ~f=((ctx, sigma), m: Sig.member) =>
      switch (m) {
      | TypeManifest(name, def) =>
        let f = TyVar.fresh(~taken=is_bound(ctx), TyVar.of_written(name));
        (
          Ctx.extend_alias(ctx, f, Id.invalid, apply_sig_subst(sigma, def)),
          [(name, Var(f) |> temp), ...sigma],
        );
      | TypeAbstract(name) =>
        /* An abstract member of syn is an opaque type: only itself and
           an abstract ana member fit it. */
        let f = TyVar.fresh(~taken=is_bound(ctx), TyVar.of_written(name));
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
      }
    );
  let from_value = x =>
    Sig.find_value(from_members, x) |> Option.map(~f=apply_sig_subst(sigma));
  /* What `from`'s type member [t] stands for: its (renamed) definition when
     manifest, its opaque fresh name when abstract. */
  let from_type = t =>
    switch (Sig.find_type(from_members, t)) {
    | Some(TypeManifest(_, def)) => Some(apply_sig_subst(sigma, def))
    | Some(TypeAbstract(_)) => List.Assoc.find(sigma, t, ~equal=String.equal)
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
        && go(
             Ctx.extend_alias(ctx, TyVar.of_written(t), Id.invalid, d_to),
             ms,
           )
      | None => false
      }
    | [Sig.TypeAbstract(t), ...ms] =>
      /* Sealing: `to_`'s abstract T is realized by whatever `from`
         provides. */
      switch (from_type(t)) {
      | Some(ds) =>
        go(Ctx.extend_alias(ctx, TyVar.of_written(t), Id.invalid, ds), ms)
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
    ~f=(acc, ty) => Option.bind(acc, ~f=meet(ctx, ty)),
    ~init=Some(empty),
    ts,
  );

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  Option.is_some(meet(ctx, ty1, ty2));

let is_more_precise = (ctx: Ctx.t, ty1: t, ty2: t): bool => {
  meet(ctx, ty1, ty2)
  |> Option.exists(~f=met => Equality.semantic.typ(met, ty1));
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

/* Exactly a synthetic unknown, with no look-through (cf. is_syn). */
let is_syn_switch = (ty: t): bool =>
  switch (ty |> term_of) {
  | Unknown(SynSwitch) => true
  | Unknown(Hole(_) | Internal)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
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
  | Sig(_)
  | Splice(_) => false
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
  | Var(x) => TyVar.written(x)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => "?"
  };

/* [ty] printed with each type variable as written. */
let rec print_written = (ty: t): string =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty)
  | Splice(ty) => print_written(ty)
  | Unknown(_) => "?"
  | Atom(Int) => "Int"
  | Atom(Float) => "Float"
  | Atom(Bool) => "Bool"
  | Atom(String) => "String"
  | DrvQuoteTy(d) => DrvSort.to_string(d)
  | Atom(Nat) => "Nat"
  | Atom(SInt) => "SInt"
  | Var(tvar) => TyVar.written(tvar)
  | List(t) => "[" ++ print_written(t) ++ "]"
  | Arrow(t1, t2) => paren_pretty_print(t1) ++ " -> " ++ print_written(t2)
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
         ~f=(acc, t) => acc ++ ", " ++ print_written(t),
         ~init=print_written(t0),
         ts,
       )
    ++ ")"
  | ProdProjection(t, label) =>
    print_written(t) ++ "." ++ print_written(label)
  | ProdExtension(t, label) =>
    print_written(t) ++ " + " ++ print_written(label)
  | Label(name) => name
  | ExplicitNonlabel => "_"
  | TupLabel(label, t) => print_written(label) ++ "=" ++ print_written(t)
  | Rec(tv, t) =>
    "rec " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | Poly(tv, t) =>
    "poly " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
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
            ++ print_written(t)
          | _ => "?"
          }
        )
      | SigType(tp, t) =>
        "type " ++ pretty_print_tvar(tp) ++ " = " ++ print_written(t)
      | SigTypeAbstract(tp) => "type " ++ pretty_print_tvar(tp)
      | SigModule(mp) =>
        let rec mpat_str = (mp: TermBase.MPat.t) =>
          switch (IdTagged.term_of(mp)) {
          | Var(x) => x
          | Asc(inner, t) => mpat_str(inner) ++ " : " ++ print_written(t)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => "?"
          };
        "module " ++ mpat_str(mp);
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
    ctr ++ "(" ++ print_written(t) ++ ")"
  | ConstructorMap.BadEntry(_) => "?"
and paren_pretty_print = typ =>
  if (needs_parens(typ)) {
    "(" ++ print_written(typ) ++ ")";
  } else {
    print_written(typ);
  };

let pretty_print = (ty: t): string => print_written(written_apart(ty));

/* Replaces rec types with a variable with the same name as
 * their rec parameter. Intended mostly for printing */
let abstract_rec_types =
  map_term(
    ~f_typ=
      (continue, t) =>
        switch (t.term) {
        | Rec({ term: Var(name), _ }, _) => {
            ...t,
            term: Var(name),
          }
        | _ => continue(t)
        },
    _,
  );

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
    | ProdProjection(t1, t2) =>
      collect_ann_ids(t1);
      collect_ann_ids(t2);
    | List(t)
    | Parens(t)
    | Projector(_, t)
    | Splice(t)
    | Rec(_, t)
    | Poly(_, t) => collect_ann_ids(t)
    | Prod(ts) => List.iter(~f=collect_ann_ids, ts)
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

let rec diff =
        (
          ~ctx: option(Ctx.t)=?,
          ~expanded_aliases: list(TyVar.t)=[],
          ty: t,
          ty': t,
        )
        : list(Id.t) => {
  let get_ids = () => all_ids(ty');
  let expand = name =>
    if (List.mem(expanded_aliases, name, ~equal=TyVar.equal)) {
      None;
    } else {
      ctx |> Option.map(~f=Ctx.lookup_alias(_, name)) |> Option.join;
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
  | (Var(v1), Var(v2)) when TyVar.equal(v1, v2) => []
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
