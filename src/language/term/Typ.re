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
  | Label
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
  ty =>
    map_term(
      ~f_exp=f,
      ~f_pat=f,
      ~f_typ=f,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_label=f,
      ~f_eq=_ => IdTagged.IdTag.temp(),
      ty,
    );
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
  ty =>
    map_term(
      ~f_exp=f,
      ~f_pat=f,
      ~f_typ=f,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_label=f,
      ~f_eq=IdTagged.IdTag.replace_temp,
      ty,
    );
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
  let made_distinct: 'a. IdTagged.t('a) => IdTagged.t('a) = node => {
    ...node,
    annotation: {
      ...node.annotation,
      ids: List.map(~f=distinct, node.annotation.ids),
    },
  };
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (cont, node) =>
    cont(made_distinct(node));
  /* The products being walked, innermost first: each one's ids as given and
     as made distinct. A singleton product's `=` holds its product's ids, as
     the only tile that draws it, and goes on holding them. */
  let products = ref([]);
  let f_typ = (cont, node: t): t => {
    let node' = made_distinct(node);
    switch (node.term) {
    | Prod(_) =>
      let outer = products^;
      products := [(IdTagged.ids(node), IdTagged.ids(node')), ...outer];
      let node' = cont(node');
      products := outer;
      node';
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => cont(node')
    };
  };
  let f_eq = (tag: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    ...tag,
    ids:
      switch (products^) {
      | [(given, distinct_ids), ..._]
          when List.equal(Id.equal, tag.ids, given) => distinct_ids
      | [_, ..._]
      | [] => List.map(~f=distinct, tag.ids)
      },
  };
  let ty = map_term(~f_typ, ~f_tpat=f, ~f_label=f, ~f_eq, ty);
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
  | Label(_) => Label
  | Parens(_) => Parens
  | Projector(_) => Projector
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
  | Label => "Label"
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
  | Projector(_, typ) => is_arrow(typ)
  | Arrow(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Label(_)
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
  | ProdProjection(typ, _) => has_fun(typ)
  | Arrow(_)
  | Poly(_)
  | ProofOf(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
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
  | Prod(tys) =>
    List.exists(~f=entry => has_fun(TupleEntry.value(entry)), tys)
  | ProdExtension(t1, t2) => has_fun(t1) || has_fun(t2)
  | Sig(_) => false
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
  | Prod(_)
  | Var(_)
  | Sum(_)
  | Poly(_)
  | ProofOf(_)
  | Rec(_)
  | Parens(_)
  | Projector(_)
  | Arrow(_)
  | ProdProjection(_)
  | ProdExtension(_) => false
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
  | Projector(_, ty) => strip_wrappers(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => ty
  };

let entry_unknown = TupleEntry.type_unknown;
let label_claim = TupleEntry.type_claim;

/* The entry, closed if it is to be and is not, by the parentheses of `(?)`.
   They say just this, that the entry takes no label. A `_` would too, but the
   program may have written none, and a cast gives it to the value, which
   would then show it. */
let closed_if = (closed: bool, entry: TupleEntry.t(t)): TupleEntry.t(t) =>
  switch (label_claim(entry)) {
  | Open when closed => TupleEntry.map(ty => Parens(ty) |> temp, entry)
  | Open
  | Closed
  | Written(_) => entry
  };
let is_closed = (entry: TupleEntry.t(t)): bool =>
  switch (label_claim(entry)) {
  | Closed => true
  | Open
  | Written(_) => false
  };

/* The entry with f applied to its type. One that takes no label still takes
   none if f leaves `?`, as normalizing does with (?) and an alias of `?`, and
   as substituting `?` for a type variable does. */
let map_entry = (f: t => t, entry: TupleEntry.t(t)): TupleEntry.t(t) =>
  closed_if(is_closed(entry), TupleEntry.map(f, entry));

let may_line_up = (e1: TupleEntry.t(t), e2: TupleEntry.t(t)): bool =>
  TupleEntry.may_line_up(label_claim(e1), label_claim(e2));

let may_line_up_all =
    (tys1: list(TupleEntry.t(t)), tys2: list(TupleEntry.t(t))): bool => {
  let claims = List.map(~f=label_claim);
  switch (TupleEntry.line_up_all(claims(tys1), claims(tys2))) {
  | Fit(_)
  | MayFit(_) => true
  | Misfit => false
  };
};

/* A product entry that is labeled or may be: its label if known, and its
   type. An unknown entry or one with an unknown label may be labeled. */
let match_tup_optional_label =
    (entry: TupleEntry.t(t)): option((option(LabeledTuple.label), t)) =>
  switch (entry) {
  | Labeled(_, { term: Label(name), _ }, t) => Some((Some(name), t))
  | Labeled(_, { term: EmptyHole | Invalid(_) | MultiHole(_), _ }, t) =>
    Some((None, t))
  | Labeled(_, { term: ExplicitNonlabel, _ }, _) => None
  | Unlabeled(t) => Option.map(entry_unknown(t), ~f=_ => (None, t))
  };
let is_open_entry = (entry: TupleEntry.t(t)): bool =>
  switch (match_tup_optional_label(entry)) {
  | Some((None, _)) => true
  | Some((Some(_), _))
  | None => false
  };
let value_label_claim = (entry: TupleEntry.t(t)): TupleEntry.claim =>
  is_open_entry(entry)
    ? Written(IdTagged.IdTag.temp(), Label.temp(EmptyHole))
    : label_claim(entry);
type tuple_type =
  | Entries(list(TupleEntry.t(t)))
  | MayBeTuple
  | NoTuple;
let tuple_type = (ty: t): tuple_type =>
  switch (term_of(ty)) {
  | Prod(entries) => Entries(entries)
  | Unknown(_) => MayBeTuple
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => NoTuple
  };

/* A product entry's label and type, if it is labeled */
let match_tup_label =
    (entry: TupleEntry.t(t)): option((LabeledTuple.label, t)) =>
  switch (match_tup_optional_label(entry)) {
  | Some((Some(name), t')) => Some((name, t'))
  | _ => None
  };
/* Whether a tuple's entry may stand where `ty` is expected, as far as labels
   go. A marked label is set aside, so its entry fits where no label is
   expected. */
let entry_may_fit =
    (~label_is_marked: bool, ty: TupleEntry.t(t), entry: TupleEntry.t('e))
    : bool =>
  label_is_marked
    ? Option.is_none(match_tup_label(ty))
    : TupleEntry.may_line_up(label_claim(ty), TupleEntry.term_claim(entry));

let align_entries =
    (tys: list(TupleEntry.t(t)), entries: list(TupleEntry.t('e)))
    : list(TupleEntry.t('e)) => {
  let labels_known = !List.exists(entries, ~f=TupleEntry.label_unknown);
  switch (
    TupleEntry.arrange(
      ~place=label_claim,
      ~entry=TupleEntry.term_claim,
      tys,
      entries,
    )
    |> List.map2(tys, ~f=(ty, entry) =>
         switch (match_tup_label(ty)) {
         | Some((name, _)) when labels_known =>
           TupleEntry.with_inferred_label(name, entry)
         | Some(_)
         | None => entry
         }
       )
  ) {
  | Ok(entries) => entries
  | Unequal_lengths => entries
  };
};

/* match_tup_label in the shape LabeledTuple's helpers take */
let get_label =
    (entry: TupleEntry.t(t))
    : option((LabeledTuple.label, TupleEntry.t(t))) =>
  match_tup_label(entry) |> Option.map(~f=((name, _)) => (name, entry));

/* Where the field labeled `name` among a product's `fields` is declared,
   when its label records it: a module's type labels each member with the
   id of the binding that defines it (see ModuleHelpers). */
let label_site =
    (fields: list(TupleEntry.t(t)), name: string): option(Id.t) => {
  let* label =
    List.find_map(
      fields,
      ~f=
        fun
        | Labeled(_, label, _) =>
          Option.bind(Label.name(label), ~f=l =>
            LabeledTuple.equal_label(l, name) ? Some(label) : None
          )
        | Unlabeled(_) => None,
    );
  let id = Label.rep_id(label);
  Id.equal(id, Id.invalid) ? None : Some(id);
};

/* The ids ty's statics info is stored under: a product also owns its
   entries' `=` tiles */
let info_ids = (ty: t): list(Id.t) =>
  switch (ty.term) {
  | Prod(entries) => IdTagged.ids(ty) @ TupleEntry.eq_ids(entries)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => IdTagged.ids(ty)
  };

/* A product entry labeled by statics rather than written by the user */
let labeled_entry = (name: LabeledTuple.label, ty: t): TupleEntry.t(t) =>
  Labeled(IdTagged.IdTag.temp(), Label.temp(Label(name)), ty);

let rec free_vars = (~bound=[], ty: t): list(TyVar.t) =>
  switch (term_of(ty)) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_) => []
  | Var(v) => List.mem(bound, v, ~equal=TyVar.equal) ? [] : [v]
  | Parens(ty)
  | Projector(_, ty) => free_vars(~bound, ty)
  | List(ty) => free_vars(~bound, ty)
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => free_vars(~bound, t1) @ free_vars(~bound, t2)
  | Sum(sm) => ConstructorMap.free_variables(free_vars(~bound), sm)
  | Prod(tys) =>
    List.concat_map(
      ~f=entry => free_vars(~bound, TupleEntry.value(entry)),
      tys,
    )
  | ProdProjection(t1, _) => free_vars(~bound, t1)
  | Rec(x, ty)
  | Poly(x, ty) =>
    free_vars(~bound=(x |> TPat.tyvar_of_utpat |> Option.to_list) @ bound, ty)
  | ProofOf(_) => []
  | Sig(_) => []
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
    List.sum((module Int), tys, ~f=entry =>
      count_unknowns(TupleEntry.value(entry))
    )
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
  | Projector(_, ty) => count_unknowns(ty)
  | Poly(_, ty) => count_unknowns(ty)
  | ProofOf(_) => 0
  | Label(_) => 0
  | ProdProjection(ty1, _) => count_unknowns(ty1)
  | ProdExtension(ty1, ty2) => count_unknowns(ty1) + count_unknowns(ty2)
  | Sig(_) => 0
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
    | Unknown(prov) => Unknown(prov) |> rewrap
    | Arrow(ty1, ty2) =>
      Arrow(subst(s, x, ty1), subst(s, x, ty2)) |> rewrap
    | Prod(tys) => Prod(List.map(~f=map_entry(subst(s, x)), tys)) |> rewrap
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
    | ProdProjection(t, l) => ProdProjection(subst(s, x, t), l) |> rewrap
    | ProdExtension(t1, t2) =>
      ProdExtension(subst(s, x, t1), subst(s, x, t2)) |> rewrap
    | ProofOf(e) => ProofOf(e) |> rewrap
    | Sig(_) => ty
    | DrvQuoteTy(_) => ty
    };
  | None => ty
  };
};

let non_contractive = (ty: t): option(TPat.t) => {
  let rec go = (bound: list((TyVar.t, TPat.t)), ty: t): option(TPat.t) =>
    switch (term_of(ty)) {
    | Parens(ty)
    | Projector(_, ty) => go(bound, ty)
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
    | Label(_)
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
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_) => continue(ty)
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
        | Label(_) => ty
        /* A multihole may hold types. */
        | Unknown(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | Parens(_)
        | Projector(_)
        | ProdProjection(_)
        | ProdExtension(_) => continue(ty)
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
      | SigType(tp, _) =>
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
    | Label(_)
    | ProofOf(_) => []
    | Rec(tp, body)
    | Poly(tp, body) =>
      Option.to_list(binder(tp)) @ occurrences(bind(ctx, tp), body)
    | Parens(ty)
    | Projector(_, ty)
    | List(ty)
    | ProdProjection(ty, _) => occurrences(ctx, ty)
    | ProdExtension(t1, t2)
    | Arrow(t1, t2) => occurrences(ctx, t1) @ occurrences(ctx, t2)
    | Sum(sm) => ConstructorMap.free_variables(occurrences(ctx), sm)
    | Prod(tys) =>
      List.concat_map(tys, ~f=entry =>
        occurrences(ctx, TupleEntry.value(entry))
      )
    | Sig(items) =>
      let members =
        List.filter_map(items, ~f=(item: TermBase.Sig.t) =>
          switch (item.term) {
          | SigType(tp, ty) => Some((tp, ty))
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | SigLet(_) => None
          }
        );
      let ctx =
        List.fold(members, ~init=ctx, ~f=(ctx, (tp, _)) => bind(ctx, tp));
      List.filter_map(members, ~f=((tp, _)) => binder(tp))
      @ List.concat_map(members, ~f=((_, ty)) => occurrences(ctx, ty));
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
      map_term(
        ~f_exp=f,
        ~f_pat=f,
        ~f_typ=f,
        ~f_tpat=f,
        ~f_rul=f,
        ~f_label=f,
        ~f_eq=IdTagged.IdTag.replace_temp,
        ty,
      )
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
  | Label(_)
  | ProofOf(_)
  | Rec(_)
  | Poly(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Sig(_) => None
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
      | Label(_)
      | ProofOf(_)
      | Rec(_)
      | Poly(_)
      | Parens(_)
      | Projector(_)
      | List(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Arrow(_)
      | Prod(_)
      | Sig(_) => continue(ty)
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
        | SigType(tp, _) => Some(tp)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | SigLet(_) => None
        }
      )
    | Var(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ProofOf(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_) => []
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
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => Some(ty)
  };

let fast_equal = Equality.semantic.typ;
let fast_equal_with_annotations = Equality.semantic_with_annotations.typ;
let equal = (t1: t, t2: t): bool => Equality.syntactic.typ(t1, t2);
let equal_with_annotations = Equality.syntactic_with_annotations.typ;

let project_type = (tys: list(TupleEntry.t(t)), label: string): option(t) =>
  switch (LabeledTuple.find_label(get_label, tys, label)) {
  | Some(entry) => Some(TupleEntry.value(entry))
  | None =>
    List.exists(tys, ~f=is_open_entry)
      ? Some(Unknown(Internal) |> temp) : None
  };

/* Drop `_=` on products of 2+ entries, keeping `?` closed as `(?)`. */
let drop_explicit_nonlabel = (entries: list(TupleEntry.t(t))) =>
  TupleEntry.drop_explicit_nonlabel(
    ~on_drop=
      ty => Option.is_some(entry_unknown(ty)) ? Parens(ty) |> temp : ty,
    entries,
  );

let product_extension =
    (tys1: list(TupleEntry.t(t)), tys2: list(TupleEntry.t(t))): option(t) =>
  TupleEntry.extension_may_collide(~label_unknown=is_open_entry, tys1, tys2)
    ? None
    : Some(
        Prod(TupleEntry.extension(tys1, tys2) |> drop_explicit_nonlabel)
        |> temp,
      );

let remove_duplicate_labels =
    (
      ~duplicate_labels: list(LabeledTuple.label),
      tys: list(TupleEntry.t(t)),
    )
    : list(TupleEntry.t(t)) => {
  let duplicate_labels = String.Set.of_list(duplicate_labels);
  let (_, rev_deduplicated) =
    List.fold(
      tys,
      ~init=(String.Set.empty, []),
      ~f=((seen_duplicates, rev_deduplicated_types), ty) => {
        let tup_label = match_tup_label(ty);
        switch (tup_label) {
        | Some((l, _))
            when Set.mem(duplicate_labels, l) && Set.mem(seen_duplicates, l) => (
            seen_duplicates,
            rev_deduplicated_types,
          )
        | Some((l, _)) when Set.mem(duplicate_labels, l) => (
            Set.add(seen_duplicates, l),
            [
              labeled_entry(l, Unknown(Internal) |> temp),
              ...rev_deduplicated_types,
            ],
          )
        | Some(_) => (seen_duplicates, [ty, ...rev_deduplicated_types])
        | None => (seen_duplicates, [ty, ...rev_deduplicated_types])
        };
      },
    );
  List.rev(rev_deduplicated);
};

let rec weak_head_normalize = (~rec_counter=0, ctx: Ctx.t, ty: t): t => {
  switch (term_of(ty)) {
  /* Out of fuel the type comes back unreduced. Statics binds aliases so
     they form no cycles: an alias's definition is resolved where it is
     written, so it names only older bindings or its own rec type
     (bind_tvar), and a module's name rewrites what it shadows
     (extend_tvar). This caps contexts built with raw Ctx.extend_alias,
     as builtins and tests do, and types nested past the cap. */
  | _ when rec_counter > 1000 => ty
  | Parens(t)
  | Projector(_, t) =>
    weak_head_normalize(~rec_counter=rec_counter + 1, ctx, t)
  | Var(x) =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(ty) => weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
    | None => ty
    }
  | ProdProjection(ty, label) =>
    let (_, rewrap) = unwrap(ty);

    let normalized_ty =
      weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty);

    (
      /* It would be better to recover from a projection that finds nothing
         more directly in statics */
      switch (normalized_ty.term) {
      | Prod(tys) =>
        /* The field is in the program's own form, such as an alias or a
           tuple type in parentheses. */
        Option.bind(Label.name(label), ~f=project_type(tys))
        |> Option.map(
             ~f=weak_head_normalize(~rec_counter=rec_counter + 1, ctx),
           )
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | Sum(_)
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_) => None
      }
    )
    |> Option.value(~default=Unknown(Internal) |> rewrap);
  | Prod(ts) =>
    let (_, rewrap) = unwrap(ty);
    let duplicate_labels = LabeledTuple.get_duplicate_labels(get_label, ts);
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
    switch (tuple_type(t1), tuple_type(t2)) {
    | (Entries(tys1), Entries(tys2)) =>
      switch (product_extension(tys1, tys2)) {
      | Some({ term, _ }) => term |> rewrap
      | None => Unknown(Internal) |> rewrap
      }
    | (MayBeTuple | NoTuple, _)
    | (Entries(_), MayBeTuple | NoTuple) =>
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
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | LabelLit(_)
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
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_)
  | Ap(_) => None
  };
};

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
  | Label(_) => ty
  | Parens(t)
  | Projector(_, t) => normalize(ctx, t)
  | List(t) => List(normalize(ctx, t)) |> rewrap
  | Arrow(t1, t2) =>
    Arrow(normalize(ctx, t1), normalize(ctx, t2)) |> rewrap
  | Prod(ts) =>
    let ts = List.map(~f=map_entry(normalize(ctx)), ts);
    let duplicate_labels = LabeledTuple.get_duplicate_labels(get_label, ts);
    let ts =
      List.is_empty(duplicate_labels)
        ? ts : remove_duplicate_labels(~duplicate_labels, ts);
    Prod(ts) |> rewrap;
  | ProdProjection(_) => weak_head_normalize(ctx, ty) |> normalize(ctx)
  | ProdExtension(_) => weak_head_normalize(ctx, ty) |> normalize(ctx)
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
                  labeled_entry(
                    name,
                    switch (typ) {
                    | Some(typ) => normalize(ctx, typ)
                    | None => Unknown(Internal) |> temp
                    },
                  )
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
                  labeled_entry(
                    name,
                    switch (typ) {
                    | Some(typ) => desugar_sig(ctx, typ)
                    | None => Unknown(Internal) |> temp
                    },
                  )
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
  | Prod(ts) =>
    Prod(List.map(~f=TupleEntry.map(desugar_sig(ctx)), ts)) |> rewrap
  | List(t) => List(desugar_sig(ctx, t)) |> rewrap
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
        | Sig(_) => false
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
        | Prod(tys) =>
          List.exists(
            ~f=entry => go(~depth=depth + 1, ctx, TupleEntry.value(entry)),
            tys,
          )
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
      | (Var(n1), Var(n2)) => TyVar.equal(n1, n2) /* both unresolvable in ctx */
      | (List(x), List(y)) => go(ctx, x, y)
      | (Arrow(x1, y1), Arrow(x2, y2)) =>
        go(ctx, x1, x2) && go(ctx, y1, y2)
      | (Prod(xs), Prod(ys)) =>
        List.length(xs) == List.length(ys)
        && List.for_all2_exn(xs, ys, ~f=(x, y)
             /* labels compare as fast_equal compares them */
             =>
               TupleEntry.both_or_neither_open(x, y)
               && (
                 switch (x, y) {
                 | (
                     Labeled(_, { term: ExplicitNonlabel, _ }, x),
                     Unlabeled(y),
                   )
                 | (
                     Unlabeled(x),
                     Labeled(_, { term: ExplicitNonlabel, _ }, y),
                   )
                 | (Unlabeled(x), Unlabeled(y)) => go(ctx, x, y)
                 | (Labeled(_, l1, x), Labeled(_, l2, y)) =>
                   Equality.semantic.any(Label(l1), Label(l2))
                   && go(ctx, x, y)
                 | (
                     Labeled(
                       _,
                       {
                         term:
                           Label(_) | Invalid(_) | EmptyHole | MultiHole(_),
                         _,
                       },
                       _,
                     ),
                     Unlabeled(_),
                   )
                 | (
                     Unlabeled(_),
                     Labeled(
                       _,
                       {
                         term:
                           Label(_) | Invalid(_) | EmptyHole | MultiHole(_),
                         _,
                       },
                       _,
                     ),
                   ) =>
                   false
                 }
               )
             )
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
        (
          ~seen: list((t, t))=[],
          ~labels_known=false,
          ctx: Ctx.t,
          ty1: t,
          ty2: t,
        )
        : option(t) => {
  let meet = meet(~labels_known);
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
  | (_, Projector(_, ty2)) => meet'(ty1, ty2)
  | (Parens(ty1), _)
  | (Projector(_, ty1), _) => meet'(ty1, ty2)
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
  | (ProdProjection(_), _) => meet'(weak_head_normalize(ctx, ty1), ty2)
  | (_, ProdProjection(_)) => meet'(ty1, weak_head_normalize(ctx, ty2))
  | (ProdExtension(_), _) => meet'(weak_head_normalize(ctx, ty1), ty2)
  | (_, ProdExtension(_)) => meet'(ty1, weak_head_normalize(ctx, ty2))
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
  | (Prod(tys1), Prod(tys2)) =>
    let dedup = tys =>
      remove_duplicate_labels(
        ~duplicate_labels=LabeledTuple.get_duplicate_labels(get_label, tys),
        tys,
      );
    let (tys1, tys2) = (dedup(tys1), dedup(tys2));
    /* Entries meet in place: products are not reordered by label here. A
       label not known yet meets any, unless `labels_known`. */
    let claims = List.map(~f=label_claim);
    switch (TupleEntry.line_up_all(claims(tys1), claims(tys2))) {
    | Misfit => None
    | MayFit(_) when labels_known => None
    | Fit(slots)
    | MayFit(slots) =>
      let+ tys =
        List.map2_exn(tys1, tys2, ~f=(e1, e2) =>
          meet'(TupleEntry.value(e1), TupleEntry.value(e2))
        )
        |> Option.all;
      let closed =
        List.map2_exn(tys1, tys2, ~f=(e1, e2) =>
          is_closed(e1) || is_closed(e2)
        );
      Prod(
        List.map3_exn(slots, tys, closed, ~f=(slot, ty, closed) =>
          closed_if(closed, TupleEntry.with_slot(slot, ty))
        ),
      )
      |> temp;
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
  | (Sig(_), _) => None
  };
};

let synswitch_to_internal: t => t =
  map_term(~f_typ=(continue, ty) =>
    switch (ty.term) {
    | Unknown(SynSwitch) => {
        ...ty,
        term: Unknown(Internal),
      }
    /* Every other type is kept, with the same done inside it: also right for
       a type former added later. */
    | _ => continue(ty)
    }
  );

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
    /* an unknown label takes t2's */
    let match_entry = (e1: TupleEntry.t(t), e2: TupleEntry.t(t)) =>
      switch (e1, e2) {
      | (
          Labeled(
            eq,
            { term: EmptyHole | Invalid(_) | MultiHole(_), _ },
            ty1,
          ),
          Labeled(_, l2, ty2),
        ) =>
        Grammar.Labeled(eq, l2, match_synswitch(ty1, ty2))
      | (
          Labeled(eq, { term: Label(_) | ExplicitNonlabel, _ } as l1, ty1),
          Labeled(_, _, ty2),
        ) =>
        Labeled(eq, l1, match_synswitch(ty1, ty2))
      | (Unlabeled(ty1), Unlabeled(ty2)) =>
        closed_if(
          is_closed(e1) || is_closed(e2),
          Unlabeled(match_synswitch(ty1, ty2)),
        )
      /* an explicit _ lines up with an unlabeled entry */
      | (
          Labeled(eq, { term: ExplicitNonlabel, _ } as l1, ty1),
          Unlabeled(ty2),
        ) =>
        Labeled(eq, l1, match_synswitch(ty1, ty2))
      | (Unlabeled(ty1), Labeled(_, { term: ExplicitNonlabel, _ }, ty2)) =>
        closed_if(true, Unlabeled(match_synswitch(ty1, ty2)))
      | (
          Unlabeled(ty1),
          Labeled(
            eq,
            { term: Label(_) | Invalid(_) | EmptyHole | MultiHole(_), _ } as l2,
            ty2,
          ),
        ) =>
        switch (entry_unknown(ty1)) {
        | Some(SynSwitch) => Labeled(eq, l2, match_synswitch(ty1, ty2))
        | Some(Internal | Hole(_))
        | None => e1
        }
      | (
          Labeled(
            _,
            { term: Label(_) | Invalid(_) | EmptyHole | MultiHole(_), _ },
            _,
          ),
          Unlabeled(_),
        ) => e1
      };
    Prod(List.map2_exn(tys1, tys2, ~f=match_entry)) |> rewrap1;
  | (Prod(_), _) => t1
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
      | Label(_)
      | Parens(_)
      | Projector(_)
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
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* Exactly a synthetic unknown, with no look-through (cf. is_syn). */
let is_syn_switch = (ty: t): bool =>
  switch (ty |> term_of) {
  | Unknown(SynSwitch) => true
  | Unknown(Hole(_) | Internal)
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
  | Sig(_) => false
  };

let rec is_ana_atom = (ty: t) =>
  switch (ty |> term_of) {
  | Parens(x)
  | Projector(_, x) => is_ana_atom(x)
  | Atom(a) => Some(a)
  | DrvQuoteTy(_)
  | Unknown(_)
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
  | Parens(x)
  | Projector(_, x) => is_syn_plus(x)
  | Unknown(SynSwitch) => true
  | Arrow(t1, t2) => is_syn(t1) && is_syn_plus(t2)
  | Poly(_, t) => is_syn(t)
  | ProofOf(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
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
  | Projector(_, ty) => needs_parens(ty)
  | Unknown(_)
  | Atom(_)
  | Label(_)
  | DrvQuoteTy(_)
  | List(_) /* is already wrapped in [] */
  | ProofOf(_)
  | Var(_) => false
  | ProdProjection(_, _)
  | ProdExtension(_, _)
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
  | Projector(_, ty) => print_written(ty)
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
    ++ List.fold(ts, ~init=print_written_entry(t0), ~f=(acc, t) =>
         acc ++ ", " ++ print_written_entry(t)
       )
    ++ ")"
  | ProdProjection(t, label) =>
    print_written(t) ++ "." ++ print_written_label(label)
  | ProdExtension(t, label) =>
    print_written(t) ++ " + " ++ print_written(label)
  | Label(name) => name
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
  }
and print_written_label = (l: Label.t): string =>
  switch (l.term) {
  | Label(name) => name
  | ExplicitNonlabel => "_"
  | Invalid(s) => s
  | EmptyHole
  | MultiHole(_) => "?"
  }
and print_written_entry = (entry: TupleEntry.t(t)): string =>
  switch (entry) {
  | Labeled(_, l, t) => print_written_label(l) ++ "=" ++ print_written(t)
  | Unlabeled(t) => print_written(t)
  };

let pretty_print = (ty: t): string => print_written(written_apart(ty));

let as_shown: t => t =
  map_term(~f_typ=(continue, ty) => {
    let ty = continue(ty);
    switch (term_of(ty)) {
    | Parens(inner) when Option.is_some(TupleEntry.type_unknown(inner)) => inner
    | _ => ty
    };
  });

let to_product = (tys: list(t)): t => TempGrammar.Typ.(prod(tys));

/* Every id in a type: its nodes', labels' and `=` tiles', and the
   variant_ann ids on Sum constructors. */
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
    | ProdExtension(t1, t2) =>
      collect_ann_ids(t1);
      collect_ann_ids(t2);
    | ProdProjection(t, _)
    | List(t)
    | Parens(t)
    | Projector(_, t)
    | Rec(_, t)
    | Poly(_, t) => collect_ann_ids(t)
    | Prod(ts) =>
      List.iter(~f=entry => collect_ann_ids(TupleEntry.value(entry)), ts)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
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
    List.map2_exn(
      tys1,
      tys2,
      ~f=(e1, e2) => {
        let same_label =
          Option.equal(
            String.equal,
            TupleEntry.known_label_name(e1),
            TupleEntry.known_label_name(e2),
          );
        let values_diff = () =>
          diff(~ctx?, TupleEntry.value(e1), TupleEntry.value(e2));
        /* As with a printed `?` above, a printed entry knowing less than
           statics is not marked: its label is unknown, or it is `?` */
        let printed_knows_less =
          switch (TupleEntry.label_status(e2), e2) {
          | (UnknownLabel, _) => true
          | (Named(_) | NoLabel, Unlabeled(v)) =>
            Option.is_some(entry_unknown(v))
          | (Named(_) | NoLabel, Labeled(_)) => false
          };
        if (printed_knows_less || same_label) {
          values_diff();
        } else {
          switch (e2) {
          | Grammar.Labeled(_, l, _) => Label.ids(l) @ values_diff()
          /* The printed entry dropped a label: it has no label to mark, so
             the whole entry is */
          | Unlabeled(v) => all_ids(v)
          };
        };
      },
    )
    |> List.concat
  | (Prod(_), _) => get_ids()
  | (List(t1), List(t2)) => diff(~ctx?, t1, t2)
  | (List(_), _) => get_ids()
  /* As with a printed `?`, a printed unknown label is not marked */
  | (ProdProjection(t1, l1), ProdProjection(t2, l2)) =>
    diff(~ctx?, t1, t2)
    @ (
      switch (Label.status(l1), Label.status(l2)) {
      | (Named(_) | NoLabel | UnknownLabel, UnknownLabel)
      | (NoLabel, NoLabel) => []
      | (Named(n1), Named(n2)) when String.equal(n1, n2) => []
      | (Named(_) | NoLabel | UnknownLabel, Named(_) | NoLabel) =>
        Label.ids(l2)
      }
    )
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
