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
  /* `_` in a type application's argument slot, `T(String, _)` */
  | Deferral
  /* Classes statics gives a module path's parts, not term forms: a path's
     root naming no type (`M` in `M.T`), a projection out of a module
     (`M.T`, `M.P`), and the label naming the member. */
  | ModuleRef
  | ModuleProjection
  | ModuleMember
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
  | Sig
  | ModulePath
  | TypeMember;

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

/* The element type of a list as the user writes it, which statics settles. */
let unsettled: t = temp(Unknown(SynSwitch));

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
      annotation: {
        ...IdTagged.IdTag.temp(),
        called: IdTagged.names(exp),
      },
    }
    |> continue;
  /* One object stays one object, wherever the type holds it, and whenever.
     VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let f_typ = (continue, ty) =>
    ObjectTable.find_or_add(table, ty, () => f(continue, ty));
  ty =>
    map_term(
      ~f_exp=f,
      ~f_pat=f,
      ~f_typ,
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
      ~f_typ=TypWalk.once(f),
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
        let fresh = Id.is_implicit(id) ? Id.mk_implicit() : Id.mk();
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
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Path(_)
    | TypeMember(_)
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
  | TypAbs(_) => TypAbs
  | TypParamAp(_) => TypParamAp
  | TypTuple(_) => TypTuple
  | Deferral => Deferral
  | ProofOf(_) => ProofOf
  | ProdProjection(_) => ProdProjection
  | ProdExtension(_) => ProdExtension
  | Sig(_) => Sig
  | Path(_) => ModulePath
  | TypeMember(_) => TypeMember;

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
  | Deferral => "Deferred type argument"
  | ModuleRef => "Module reference"
  | ModuleProjection => "Module projection"
  | ModuleMember => "Module member"
  | List => "List type"
  | Arrow => "Function type"
  | Prod => "Tuple type"
  | Label => "Label"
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
  | Sig => "Signature type"
  | ModulePath => "Module path"
  | TypeMember => "Type member";

let rec is_arrow = (~under_polys=false, typ: t) => {
  switch (typ.term) {
  | Parens(typ)
  | Projector(_, typ) => is_arrow(~under_polys, typ)
  | Arrow(_) => true
  | Poly(_, typ) => under_polys && is_arrow(~under_polys, typ)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Deferral
  | Label(_)
  | Prod(_)
  | Var(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | ProofOf(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) => false
  };
};

/* Whether the type is itself a signature (not looking through parens). */
let is_sig = (typ: t): bool =>
  switch (typ.term) {
  | Sig(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Deferral
  | Label(_)
  | Prod(_)
  | Var(_)
  | Sum(_)
  | Poly(_)
  | ProofOf(_)
  | Rec(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Parens(_)
  | Projector(_)
  | Arrow(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_) => false
  };

let is_void = (typ: t) =>
  switch (typ.term) {
  | Sum(ctrs) => ConstructorMap.is_empty(ctrs)
  | Rec(_, { term: Sum(ctrs), _ }) => ConstructorMap.is_empty(ctrs)
  /* Only a sum type can say that it has no values. */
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
     which says what the unknown was written as, as does one that stands
     for an ill-kinded type (ill_kinded). A displayed type does not show
     it (forget_tokens). */
  | (
      Hole(Invalid(_) | MultiHole([Typ(_)])) as written,
      SynSwitch | Internal,
    )
  | (
      SynSwitch | Internal,
      Hole(Invalid(_) | MultiHole([Typ(_)])) as written,
    ) => written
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
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) => ty
  };

type path_root = {
  name: TyVar.t,
  replace: t => t,
  rename: TyVar.t => t,
};

let rec path_root = (left: t): option(path_root) => {
  let (term, rewrap) = unwrap(left);
  let within = (inner: t, wrap: t => term) =>
    path_root(inner)
    |> Option.map(~f=({ name, replace, rename }) =>
         {
           name,
           replace: ty => wrap(replace(ty)) |> rewrap,
           rename: x => wrap(rename(x)) |> rewrap,
         }
       );
  switch (term) {
  | Var(name) =>
    Some({
      name,
      replace: Fn.id,
      rename: x => Var(x) |> rewrap,
    })
  | Parens(inner) => within(inner, ty => Parens(ty))
  | Projector(data, inner) => within(inner, ty => Projector(data, ty))
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) => None
  };
};

let entry_unknown = TupleEntry.type_unknown;
let label_claim = TupleEntry.type_claim;

let closed_if = TupleEntry.close_type_if;
let is_closed = TupleEntry.type_is_closed;
let map_entry = TupleEntry.map_type;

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
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Sig(_)
  | Path(_)
  | TypeMember(_) => NoTuple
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
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_)
  | Sig(_) => IdTagged.ids(ty)
  };

/* A product entry labeled by statics rather than written by the user */
let labeled_entry = (name: LabeledTuple.label, ty: t): TupleEntry.t(t) =>
  Labeled(IdTagged.IdTag.temp(), Label.temp(Label(name)), ty);

let ill_kinded = (at_unknown_args: t): t =>
  Unknown(Hole(MultiHole([Typ(at_unknown_args)]))) |> temp;

let parts = TypWalk.parts;
let somewhere = (~in_names=?, holds) => TypWalk.somewhere(~in_names?, holds);
let free_vars = TypWalk.free_vars;
let mentioned_vars = TypWalk.mentioned_vars;

/* [ty], called [names] first of all, and then what it was called already. */
let also_called = (names: list(IdTagged.IdTag.called), ty: t): t =>
  switch (names) {
  | [] => ty
  | [_, ..._] => IdTagged.with_called(names @ IdTagged.called(ty), ty)
  };

let rec names_of = (ty: t): list(IdTagged.IdTag.called) =>
  switch (IdTagged.names(ty), term_of(ty)) {
  | (Names([]), TypParamAp(fn, arg)) =>
    List.map(names_of(fn), ~f=({ args, _ } as called) =>
      {
        ...called,
        args: args @ [arg],
      }
    )
  /* No other form is made of what a name stands for in part. */
  | (Names(names), _) => names
  | (Disagree(_), _) => []
  };

/* [ty] with [f] of the arguments of the names it was written by. */
let map_names = (~f: t => t, ty: t): t =>
  switch (IdTagged.called(ty)) {
  | [] => ty
  | [_, ..._] as names =>
    IdTagged.with_called(
      List.map(names, ~f=({ args, _ } as called) =>
        {
          ...called,
          args: List.map(args, ~f),
        }
      ),
      ty,
    )
  };

let is_nameless = (ty: t): bool =>
  switch (IdTagged.names(ty)) {
  | Names([]) => true
  | Names([_, ..._])
  | Disagree(_) => false
  };

/* Whether [ty] or a part of it was written by a name. */
let has_names: t => bool = somewhere(ty => !is_nameless(ty));

/* [ty] without the names that it and its parts were written by. */
let nameless = (ty: t): t =>
  has_names(ty)
    ? map_term(
        ~f_typ=
          TypWalk.once((continue, ty) =>
            continue(is_nameless(ty) ? ty : IdTagged.with_called([], ty))
          ),
        ty,
      )
    : ty;

/* Names, each once. What is collected from every place that holds one type
   doubles with the type if it is not. */
let union = (xs: list(TyVar.t), ys: list(TyVar.t)): list(TyVar.t) =>
  List.filter(xs, ~f=x => !List.mem(ys, x, ~equal=TyVar.equal)) @ ys;

/* Whether a signature not closed yet is in [ty]. */
let has_open_sig: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Sig(Open(_)) => true
    /* No other form is one. */
    | _ => false
    }
  );

/* An item of a signature that is a hole could declare anything, and one written
   without a type has the type `?`. */
let has_unknown =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Unknown(_) => true
    | Sig(s) =>
      List.exists(Sig.items(s), ~f=item =>
        Sig.is_hole(item) || Sig.has_unknown_type(item)
      )
    /* No other form holds one but in its parts. */
    | _ => false
    }
  );

let has_hole_item =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Sig(s) => Sig.has_hole_item(Sig.items(s))
    /* Any other form has one only in its parts. */
    | _ => false
    }
  );

let hole_signatures_to_unknown = (ty: t): t => {
  let visits = TypWalk.visits();
  let rec go = ty =>
    TypWalk.visit(visits, ty, () =>
      switch (term_of(ty)) {
      | Sig(s) when Sig.has_hole_item(Sig.items(s)) =>
        Unknown(Internal) |> temp
      /* Any other form has one only in its parts. */
      | _ => TypWalk.map_parts(go, ty)
      }
    );
  has_hole_item(ty) ? go(ty) : ty;
};

let any_module: t =
  Sig(Closed(ClosedSig.of_items([Sig.temp(EmptyHole)]))) |> temp;

let is_any_module = (ty: t): bool =>
  switch (term_of(strip_wrappers(ty))) {
  | Sig(s) =>
    let items = Sig.items(s);
    !List.is_empty(items) && List.for_all(items, ~f=Sig.is_hole);
  /* No other type is one of modules only. */
  | _ => false
  };

let knows_a_module =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Sig(_) => !is_any_module(ty)
    /* Any other form has one only in its parts. */
    | _ => false
    }
  );

/* The binder [tp], which may be a group `a, b`, and its scope [body], with each
   variable that would capture one free in what is substituted for [x] in the
   scope renamed. A scope is a type here, and an expression in DHExp.ty_subst:
   [subst] substitutes in it, and [free_vars] are those of it. [beside] are
   the names bound with [tp], which a fresh name must not repeat. */
let rec avoid_capture
        : type scope.
            (
              ~beside: list(TyVar.t)=?,
              ~x: TPat.t,
              ~free_in_s: Lazy.t(list(TyVar.t)),
              ~subst: (t, TPat.t, scope) => scope,
              ~free_vars: scope => list(TyVar.t),
              TPat.t,
              scope
            ) =>
            (TPat.t, scope) =
        (~beside=[], ~x, ~free_in_s, ~subst, ~free_vars, tp, body) => {
  let avoid_capture = avoid_capture(~x, ~free_in_s, ~subst, ~free_vars);
  let captures = List.mem(Lazy.force(free_in_s), ~equal=TyVar.equal);
  let (term, rewrap) = IdTagged.unwrap(tp);
  switch (term) {
  | Var(name) when captures(name) =>
    let taken =
      Option.to_list(TPat.tyvar_of_utpat(x))
      @ Lazy.force(free_in_s)
      @ beside
      @ free_vars(body);
    let fresh =
      TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), name);
    /* The binder keeps its id: renamed, it is still the one written there. */
    (TPat.rename(fresh, tp), subst(Var(fresh) |> temp, tp, body));
  | Parens(inner) =>
    let (inner, body) = avoid_capture(~beside, inner, body);
    ((Parens(inner): TPat.term) |> rewrap, body);
  | Tuple(tps) =>
    /* Each beside the others as they now are: renamed before it, still to
       come after it. */
    let rec each = (~before, tps, body) =>
      switch (tps) {
      | [] => (List.rev(before), body)
      | [tp, ...after] =>
        let beside =
          beside @ List.concat_map(before @ after, ~f=TPat.tyvars_of);
        let (tp, body) = avoid_capture(~beside, tp, body);
        each(~before=[tp, ...before], after, body);
      };
    let (tps, body) = each(~before=[], tps, body);
    ((Tuple(tps): TPat.term) |> rewrap, body);
  | Var(_)
  | Param(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (tp, body)
  };
};

let has_member_ref: t => bool =
  somewhere(~in_names=true, ty =>
    switch (term_of(ty)) {
    | TypeMember(_) => true
    /* Only that leaf refers to a member. */
    | _ => false
    }
  );

/* The visits of a pass over a type for which only the number of signatures
   around a part matters: those of each number. So a signature that is shared is
   gone through once for each, however many hold it. */
let visits_by_depth = (): (int => TypWalk.visits(t)) => {
  let table = Hashtbl.create((module Int));
  up =>
    Hashtbl.find_or_add(table, up, ~default=() =>
      TypWalk.visits_keeping(~after=0)
    );
};

/* [ty], the type of an item of a signature, with [f] of each reference in it to
   a member of that signature, or, by [out] more, of one further out, in its
   place: of its `TypeMember` leaves, those that lead out of all the signatures
   inside [ty]. */
let map_refs_out = (~f: (~out: int, Grammar.member_ref, t) => t): (t => t) => {
  let visits_at = visits_by_depth();
  let rec at_depth = (~up: int): (t => t) => {
    let visits = visits_at(up);
    let rec go = ty =>
      if (!has_member_ref(ty)) {
        ty;
      } else {
        map_term(
          ~f_typ=
            (continue, ty) =>
              TypWalk.visit(
                visits,
                ty,
                () => {
                  let ty = map_names(~f=go, ty);
                  let (term, rewrap) = unwrap(ty);
                  switch (term) {
                  | TypeMember(member) =>
                    member.up >= up ? f(~out=member.up - up, member, ty) : ty
                  | Sig(Closed(items)) =>
                    let inside = at_depth(~up=up + 1);
                    Sig(Closed(ClosedSig.map(Sig.map_typ(inside), items)))
                    |> rewrap;
                  | ProofOf(_) => ty
                  | Sig(Open(_))
                  | Unknown(_)
                  | Atom(_)
                  | DrvQuoteTy(_)
                  | Deferral
                  | Label(_)
                  | Var(_)
                  | Parens(_)
                  | Projector(_)
                  | List(_)
                  | Arrow(_)
                  | Sum(_)
                  | Prod(_)
                  | Rec(_)
                  | Poly(_)
                  | TypAbs(_)
                  | TypParamAp(_)
                  | TypTuple(_)
                  | ProdProjection(_)
                  | Path(_)
                  | ProdExtension(_) => continue(ty)
                  };
                },
              ),
          ty,
        );
      };
    go;
  };
  at_depth(~up=0);
};

/* Of the references to members of that signature, and no further. */
let map_member_refs = (~f: (Grammar.member_ref, t) => t): (t => t) =>
  map_refs_out(~f=(~out, member, ty) => out == 0 ? f(member, ty) : ty);

/* [ty], the type of an item of a signature, as it is read inside [by] more
   signatures. */
let further_in = (~by: int): (t => t) =>
  map_refs_out(~f=(~out as _, member, ty) => {
    let (_, rewrap) = unwrap(ty);
    TypeMember({
      ...member,
      up: member.up + by,
    })
    |> rewrap;
  });

let rec subst = (s: t, x: TPat.t, ty: t): t => {
  /* Found once for all the binders of `ty`: `s` can be large, and `ty` can
     bind many names, as an expanded recursive type does. */
  let free_in_s = lazy(mentioned_vars(s));
  let avoid_capture =
    avoid_capture(~x, ~free_in_s, ~subst, ~free_vars=body =>
      mentioned_vars(body)
    );
  /* `x` shadows the binder if it appears anywhere in the binder's
     flattened tyvars list. */
  let binder_shadows_x = (tp2: TPat.t): bool =>
    switch (TPat.tyvar_of_utpat(x)) {
    | Some(name) => List.mem(TPat.tyvars_of(tp2), name, ~equal=TyVar.equal)
    | None => false
    };
  switch (TPat.tyvar_of_utpat(x)) {
  | Some(str) =>
    /* What becomes of a type depends on nothing but the type, so an object in
       many places becomes one, in as many. */
    let visits = TypWalk.visits();
    let rec go = (ty: t): t =>
      TypWalk.visit(visits, ty, () =>
        switch (IdTagged.called(ty)) {
        | [] => within(ty)
        | [_, ..._]
            when !List.mem(mentioned_vars(ty), str, ~equal=TyVar.equal) => ty
        | [_, ..._] =>
          let ty = map_names(~f=go, ty);
          switch (term_of(ty)) {
          | Var(y) when TyVar.equal(str, y) =>
            also_called(IdTagged.called(ty), s)
          | _ => within(ty)
          };
        }
      )
    and within = (ty: t): t => {
      let (term, rewrap) = Annotated.unwrap(ty);
      switch (term) {
      | Prod(_)
      | Sum(_)
      | Arrow(_)
      | TypParamAp(_)
      | TypTuple(_)
      | ProdExtension(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | Sig(Closed(_))
          when !List.mem(mentioned_vars(ty), str, ~equal=TyVar.equal) => ty
      | Atom(_)
      | Path(Literal(_))
      | TypeMember(_) => ty
      | Label(name) => Grammar.Label(name) |> rewrap
      | Deferral => ty
      | Unknown(Hole(MultiHole([Typ(ty)]))) =>
        Unknown(Hole(MultiHole([Typ(go(ty))]))) |> rewrap
      | Unknown(prov) => Unknown(prov) |> rewrap
      | Arrow(ty1, ty2) => Arrow(go(ty1), go(ty2)) |> rewrap
      | Path(Instantiate(l, r)) =>
        Path(Instantiate(go(l), go(r))) |> rewrap
      | Path(Narrow(l, r)) => Path(Narrow(go(l), go(r))) |> rewrap
      | TypParamAp(ty1, ty2) => TypParamAp(go(ty1), go(ty2)) |> rewrap
      | TypTuple(ts) => TypTuple(List.map(~f=go, ts)) |> rewrap
      | Prod(tys) => Prod(List.map(~f=map_entry(go), tys)) |> rewrap
      | Sum(sm) => Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
      | Poly(tp2, ty) when binder_shadows_x(tp2) => Poly(tp2, ty) |> rewrap
      | Poly(tp2, ty) =>
        let (tp2', ty') = avoid_capture(tp2, ty);
        Poly(tp2', go(ty')) |> rewrap;
      | TypAbs(tp2, ty) when binder_shadows_x(tp2) =>
        TypAbs(tp2, ty) |> rewrap
      | TypAbs(tp2, ty) =>
        let (tp2', ty') = avoid_capture(tp2, ty);
        TypAbs(tp2', go(ty')) |> rewrap;
      | Rec(tp2, ty) when binder_shadows_x(tp2) => Rec(tp2, ty) |> rewrap
      | Rec(tp2, ty) =>
        let (tp2', ty') = avoid_capture(tp2, ty);
        Rec(tp2', go(ty')) |> rewrap;
      | List(ty) => List(go(ty)) |> rewrap
      | Var(y) => TyVar.equal(str, y) ? s : Var(y) |> rewrap
      | Parens(ty) => Parens(go(ty)) |> rewrap
      | Projector(data, ty) => Projector(data, go(ty)) |> rewrap
      | ProdProjection(t, l) => ProdProjection(go(t), l) |> rewrap
      | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
      | ProofOf(e) => ProofOf(e) |> rewrap
      /* The items bind nothing by name, but a member can be referred to in
         [s], by where it is, which is further out from in here. */
      | Sig(items) =>
        let go = has_member_ref(s) ? subst(further_in(~by=1, s), x) : go;
        Sig(Closed(ClosedSig.map(Sig.map_typ(go), Sig.closed(items))))
        |> rewrap;
      | DrvQuoteTy(_) => ty
      };
    };
    go(ty);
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
              ~f=x => List.mem(names, x, ~equal=TyVar.equal),
              mentioned_vars(arg),
            ),
        args,
      )) {
    let taken_base =
      names
      @ List.concat_map(args, ~f=arg => mentioned_vars(arg))
      @ mentioned_vars(body);
    let (_, rev_renamed) =
      List.fold_left(
        binders, ~init=(taken_base, []), ~f=((taken, acc), b: TPat.t) =>
        switch (TPat.tyvar_of_utpat(b)) {
        | Some(x) =>
          let x' =
            TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), x);
          ([x', ...taken], [TPat.rename(x', b), ...acc]);
        | None => (taken, [b, ...acc])
        }
      );
    let renamed = List.rev(rev_renamed);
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

/* The member [path] leads to from the type [ty] of a module or of a type:
   `ty.I.T`. */
let project = (ty: t, path: list(string)): t =>
  List.fold(path, ~init=ty, ~f=(ty, label) =>
    ProdProjection(ty, Label.temp(Label(label))) |> temp
  );

let member_as_written =
    (
      { root: ValueRoot(name) | TypeRoot(name), path, _ }: Grammar.member_ref,
    )
    : t =>
  project(Var(TyVar.of_written(name)) |> temp, path);

/* The variable a path is projected from, and its labels. */
let rec path_of = (~labels=[], ty: t): option((TyVar.t, list(string))) =>
  switch (term_of(ty)) {
  | Var(x) => Some((x, labels))
  | Parens(ty)
  | Projector(_, ty) => path_of(~labels, ty)
  | ProdProjection(ty, { term: Label(label), _ }) =>
    path_of(~labels=[label, ...labels], ty)
  /* No other form is a path. */
  | _ => None
  };
/* A name and its arguments, as a type. */
let applied_name = ({ name, args }: IdTagged.IdTag.called): t =>
  List.fold(args, ~init=name, ~f=(fn, arg) => TypParamAp(fn, arg) |> temp);

/* [ty], the type of an item of a signature, with each mention of a member in
   [siblings], given as the name it is bound as and what it is called, made a
   reference to the member by where it is: the type `T` is `this.T`, and the
   path `I.T`, projected from the module `I`, `this.I.T`. Inside a signature in
   [ty] the member is as many signatures further out. */
let to_member_refs =
    (~siblings: Ctx.TyVarMap.t(Grammar.member_root)): (t => t) => {
  let reference = (~up: int, ty: t): option(t) => {
    let (_, rewrap) = unwrap(ty);
    Option.bind(path_of(ty), ~f=((x, labels)) =>
      Ctx.TyVarMap.find(siblings, x)
      |> Option.map(~f=root =>
           TypeMember({
             up,
             root,
             path: labels,
           })
           |> rewrap
         )
    );
  };
  let mentions_one = ty =>
    List.exists(mentioned_vars(ty), ~f=Ctx.TyVarMap.mem(siblings))
    || has_names(ty);
  let visits_at = visits_by_depth();
  let rec at_depth = (~up: int): (t => t) => {
    let visits = visits_at(up);
    let rec go = (ty: t): t =>
      map_term(
        ~f_typ=
          (continue, ty) =>
            TypWalk.visit(
              visits,
              ty,
              () => {
                let ty = map_names(~f=go, ty);
                /* A retained definition has already been normalized for
                   evaluation. Recover a sibling only by the binding site
                   recorded on that normal form, never by resemblance to
                   the representation of a readonly type. */
                let named =
                  List.find_map(IdTagged.called(ty), ~f=({ name, args }) =>
                    switch (path_of(name)) {
                    | Some((x, _)) when Option.is_some(TyVar.site(x)) =>
                      reference(~up, name)
                      |> Option.map(~f=name =>
                           applied_name({
                             name,
                             args,
                           })
                         )
                    | _ => None
                    }
                  );
                switch (named) {
                | Some(ref_ty) => ref_ty
                | None =>
                  let (term, rewrap) = unwrap(ty);
                  switch (term) {
                  | Var(_)
                  | ProdProjection(_) =>
                    switch (reference(~up, ty)) {
                    | Some(ty) => ty
                    | None => continue(ty)
                    }
                  | Sig(Closed(items)) =>
                    let inside = at_depth(~up=up + 1);
                    Sig(Closed(ClosedSig.map(Sig.map_typ(inside), items)))
                    |> rewrap;
                  /* A constructor is no type variable, though map_term walks it as
                     one. */
                  | Sum(sm) =>
                    Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
                  | ProofOf(_) => ty
                  | Sig(Open(_))
                  | Path(_)
                  | TypeMember(_)
                  | Unknown(_)
                  | Atom(_)
                  | DrvQuoteTy(_)
                  | Deferral
                  | Label(_)
                  | Parens(_)
                  | List(_)
                  | Projector(_)
                  | Arrow(_)
                  | Prod(_)
                  | Rec(_)
                  | Poly(_)
                  | TypAbs(_)
                  | TypParamAp(_)
                  | TypTuple(_)
                  | ProdExtension(_) => continue(ty)
                  };
                };
              },
            ),
        ty,
      );
    go;
  };
  ty => mentions_one(ty) ? at_depth(~up=0, ty) : ty;
};

let of_member_refs =
    (~siblings: Ctx.TyVarMap.t(Grammar.member_root)): (t => t) => {
  let names = Hashtbl.Poly.create();
  Ctx.TyVarMap.iteri(siblings, ~f=(~key as x, ~data as root) =>
    Hashtbl.set(names, ~key=root, ~data=x)
  );
  map_member_refs(~f=({ root, path, _ }, ty) => {
    let (_, rewrap) = unwrap(ty);
    Hashtbl.find(names, root)
    |> Option.value_map(~default=ty, ~f=x =>
         term_of(project(Var(x) |> temp, path)) |> rewrap
       );
  });
};

/* What a type may have to do with a path that starts at a value or a type of
   it, as far as it is written: whether it has members, or it cannot be known
   from it alone. */
type members_seen =
  | Signature(Grammar.signature(IdTagged.IdTag.t))
  | NoMembers
  | NotSeen;
let rec members_seen = (ty: t): members_seen =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => members_seen(ty)
  | Sig(s) => Signature(s)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | ProofOf(_) => NoMembers
  | Var(_)
  | Rec(_)
  | TypParamAp(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_) => NotSeen
  };

/* Whether `self.M.T` may lead elsewhere than to the `T` of the type `M`: a
   label on the way is a module's if there is one (project_named). */
let hidden_in_path =
    (members: list(Sig.member), { root, path, _ }: Grammar.member_ref) =>
  switch (root, path) {
  | (TypeRoot(name), [_, ..._]) =>
    Option.is_some(Sig.find_value(members, name))
  | (TypeRoot(_), [])
  | (ValueRoot(_), _) => false
  };
/* The same rule when resolving a signature and when selecting just
   one definition. A module can hide a type of its name on the path. */
let through_path = (self, all, member, fallback) =>
  if (hidden_in_path(all, member)) {
    fallback();
  } else {
    let { root: ValueRoot(name) | TypeRoot(name), path, _ }: Grammar.member_ref = member;
    project(self, [name, ...path]);
  };

/* A closed signature's items, each read on its own: a reference to a sibling
   (`this.T`, `this.I.T`) is replaced by what it refers to, the member's
   definition or, given the module path [self] the signature is read through, the
   member of that path (`self.T`, `self.I.T`). */
let resolved_items =
    (~self: option(t)=?, s: Grammar.signature(IdTagged.IdTag.t))
    : list(Sig.t) => {
  let rec go = (~self: option(t), s): list(Sig.t) => {
    let items = ClosedSig.items(Sig.closed(s));
    /* A path from outside finds the later members too, and the one whose type
       it is in. */
    let all = Sig.members(items);
    /* Keep type and value bindings apart. A reference to T after
       many values should visit just the type definitions. */
    let (_, _, rev) =
      List.fold_left(
        ~f=
          ((types, values, acc), item: Sig.t) => {
            let item =
              Sig.map_typ(
                map_member_refs(~f=(member, ref_ty) => {
                  let definition = () =>
                    member_of(types, values, member)
                    |> Option.value(~default=Unknown(Internal) |> temp);
                  switch (self) {
                  | Some(self) => through_path(self, all, member, definition)
                  /* With no owner yet this is still a bound member, not a hole. */
                  | None
                      when
                        switch (member.root) {
                        | TypeRoot(x) =>
                          Option.is_some(Sig.hidden_params(types, x))
                        | ValueRoot(_) => false
                        } => ref_ty
                  /* A path to nothing is unknown, as any is. */
                  | None => definition()
                  };
                }),
                item,
              );
            let acc = [item, ...acc];
            switch (Sig.member_of_item(item)) {
            | Some(Type(_) as member) => ([member, ...types], values, acc)
            | Some(Val(_) as member) => (types, [member, ...values], acc)
            | None => (types, values, acc)
            };
          },
        ~init=([], [], []),
        items,
      );
    List.rev(rev);
  }
  /* What a reference leads to among [members], each already read on its own. */
  and member_of =
      (types, values, { root, path, _ }: Grammar.member_ref): option(t) =>
    (
      switch (root) {
      | ValueRoot(name) => Sig.find_value(values, name)
      | TypeRoot(name) => Sig.find_type_def(types, name)
      }
    )
    |> Option.map(~f=ty => member_in(ty, path))
  /* The type [path] leads to from [ty]. Where it goes on through a label that is
     both a value's and a type's, it is the module's if that is one, as in
     project_named. */
  and member_in = (ty: t, path: list(string)): t => {
    let through =
      switch (members_seen(ty), path) {
      | (_, []) => Some(ty)
      | (Signature(Closed(_) as s), [name, ...rest]) =>
        let members = Sig.members(go(~self=None, s));
        let type_ = Sig.find_type_def(members, name);
        switch (rest, Sig.find_value(members, name), type_) {
        | ([], _, _)
        | (_, None, _) => Option.map(type_, ~f=ty => member_in(ty, rest))
        | (_, Some(value), None) => Some(member_in(value, rest))
        | (_, Some(value), Some(type_)) =>
          switch (members_seen(value)) {
          | Signature(_) => Some(member_in(value, rest))
          | NoMembers => Some(member_in(type_, rest))
          | NotSeen => None
          }
        };
      /* The signature goes by a name, `module I : S`, or the path is into a
         tuple type. */
      | (Signature(Open(_)) | NoMembers | NotSeen, _) => None
      };
    Option.value(through, ~default=project(ty, path));
  };
  go(~self, s);
};

let sig_members = (~self: option(t)=?, s): list(Sig.member) =>
  Sig.members(resolved_items(~self?, s));

/* Index the closed declarations once, before substituting any owner.
   Repeated patterns on M.T need only the declaration of T, even if
   hundreds of values of M mention it. */
type member_index = {
  declared: list(Sig.member),
  resolved: Lazy.t(list(Sig.member)),
  labels: list(string),
  values: String.Map.t(t),
  types: String.Map.t(Sig.exposure),
};

let member_index = {
  let table = ObjectTable.create();
  s =>
    ObjectTable.find_or_add(
      table,
      s,
      () => {
        let declared = Sig.members(ClosedSig.items(Sig.closed(s)));
        let (types, values) = Sig.index_members(declared);
        {
          declared,
          resolved: lazy(sig_members(s)),
          labels: Sig.value_names(declared),
          types,
          values,
        };
      },
    );
};

/* Keep the sharing of common sibling definitions when reading more
   than one member of the same signature. */
let resolved_members = s => Lazy.force(member_index(s).resolved);

/* Read just this member. Only the ambiguous path through a type
   shadowed by a module needs the earlier declarations resolved. */
let read_at = (path, s, ~lookup, def) =>
  if (!has_member_ref(def)) {
    def;
  } else {
    let index = member_index(s);
    exception Shadowed;
    switch (
      map_member_refs(def, ~f=(member, _) =>
        through_path(path, index.declared, member, () => raise(Shadowed))
      )
    ) {
    | read => read
    | exception Shadowed =>
      Option.value_exn(lookup(sig_members(~self=path, s)))
    };
  };

let value_members = (~self=?, s) => {
  let index = member_index(s);
  let find =
    switch (self) {
    | None => Sig.find_value(resolved_members(s))
    | Some(path) => (
        name =>
          Option.map(
            Map.find(index.values, name),
            ~f=read_at(path, s, ~lookup=Sig.find_value(_, name)),
          )
      )
    };
  (index.labels, find);
};

/* Whether `name` is bound in ctx: as a type, or as a value, which roots
   paths (`m` in `m.T`). Written types enter statics through
   `unbound_to_unknown`, so every type name in ctx is bound there, and
   binding a name that is not bound cannot capture anything. */
let is_bound = (ctx: Ctx.t, name: TyVar.t): bool =>
  Option.is_some(Ctx.lookup_tvar(ctx, name))
  || Option.is_some(Ctx.lookup_var_named(ctx, name));

let unbound_to_unknown = (ctx: Ctx.t, ty: t): t =>
  List.fold(free_vars(ty), ~init=ty, ~f=(ty, name) =>
    Ctx.is_alias(ctx, name)
    || Ctx.is_abstract(ctx, name)
    || Option.is_some(Ctx.lookup_var_named(ctx, name))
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
      TypWalk.once((continue, ty: t) =>
        switch (ty.term) {
        | Unknown(Hole(Invalid(_) | MultiHole([Typ(_)]))) => {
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
        | Deferral
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | Path(_)
        | TypeMember(_) => continue(ty)
        }
      ),
    ty,
  );

/* An expression in a type stays as the user wrote it. Equality sees through the
   folds in it, and to go through it at every type around it would take time
   that grows with the square of how deep they are nested. */
let forget_projectors = (ty: t): t =>
  map_term(
    ~f_exp=(_, e) => e,
    ~f_typ=
      TypWalk.once((continue, ty: t) => {
        let ty = continue(ty);
        switch (term_of(ty)) {
        | Projector(_, inner) => inner
        /* Any other form stays. */
        | _ => ty
        };
      }),
    ty,
  );

let bind =
    (
      ctx: Ctx.t,
      ~name: TyVar.t,
      ~in_term: TyVar.t,
      ~typ_kind: TypKind.t=TypKind.Type,
      tp: TPat.t,
      kind: Ctx.kind,
    )
    : Ctx.t =>
  Ctx.extend_tvar(
    ctx,
    {
      name,
      in_term,
      id: TPat.rep_id(tp),
      kind,
      typ_kind,
    },
  );

let bind_named = (ctx: Ctx.t, ~name: TyVar.t, ~typ_kind=?, tp, kind): Ctx.t => {
  let in_term = TyVar.of_written(TyVar.written(name));
  bind(ctx, ~name, ~in_term, ~typ_kind?, tp, kind);
};

let bind_binders =
    (
      ~skip_base=false,
      ~typ_kind=?,
      ~kind=Ctx.Abstract,
      ctx: Ctx.t,
      binders: list(TPat.t),
    )
    : Ctx.t =>
  List.fold(binders, ~init=ctx, ~f=(ctx, tp) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) when !(skip_base && Ctx.is_base_typ(name)) =>
      bind_named(ctx, ~name, ~typ_kind?, tp, kind)
    | Some(_)
    | None => ctx
    }
  );

let bind_unseen = (ctx: Ctx.t, binders: list(TPat.t)): Ctx.t =>
  List.fold(binders, ~init=ctx, ~f=(ctx, tp) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) =>
      let taken = x => Option.is_some(Ctx.lookup_in_term(ctx, x));
      let in_term = TyVar.fresh(~taken, name);
      bind(ctx, ~name, ~in_term, tp, Abstract);
    | None => ctx
    }
  );

/* [name] renamed apart from everything ctx binds, if it binds [name]. */
let unshadowed = (ctx: Ctx.t, name: TyVar.t): TyVar.t =>
  is_bound(ctx, name) ? TyVar.fresh(~taken=is_bound(ctx), name) : name;

/* A binder already given its name keeps it, as a copy of an expression has the
   names the elaborator gave its original. Inside another copy of the same
   binder it is renamed, or it would capture types of ctx that mention the
   outer one. */
let bind_tvar =
    (
      ctx: Ctx.t,
      ~name as in_term: TyVar.t,
      ~typ_kind: TypKind.t=TypKind.Type,
      tp: TPat.t,
      kind: Ctx.kind,
    )
    : (Ctx.t, TyVar.t, TPat.t) => {
  let name = unshadowed(ctx, TyVar.named_at(in_term, TPat.rep_id(tp)));
  let tp = TPat.rename(name, tp);
  (bind(ctx, ~name, ~in_term, ~typ_kind, tp, kind), name, tp);
};

let rec bind_tpat_abstract =
        (~site: bool, ~skip_base=false, ctx: Ctx.t, tp: TPat.t)
        : (Ctx.t, TPat.t) => {
  let (term, rewrap) = IdTagged.unwrap(tp);
  switch (term) {
  | Var(name) when skip_base && Ctx.is_base_typ(name) => (ctx, tp)
  | Var(name) when site =>
    let (ctx, _, tp) = bind_tvar(ctx, ~name, tp, Abstract);
    (ctx, tp);
  | Var(in_term) =>
    let name = unshadowed(ctx, in_term);
    let tp = TPat.rename(name, tp);
    (bind(ctx, ~name, ~in_term, tp, Abstract), tp);
  | Parens(inner) =>
    let (ctx, inner) = bind_tpat_abstract(~site, ~skip_base, ctx, inner);
    (ctx, (Parens(inner): TPat.term) |> rewrap);
  | Tuple(tps) =>
    let (ctx, tps) =
      List.fold_map(
        tps,
        ~init=ctx,
        ~f=bind_tpat_abstract(~site, ~skip_base),
      );
    (ctx, (Tuple(tps): TPat.term) |> rewrap);
  | Param(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (ctx, tp)
  };
};

let bind_value =
    (ctx: Ctx.t, ~name: TyVar.t, ~id: Id.t, ~typ: t, ~custom_statics)
    : (Ctx.t, TyVar.t) => (
  Ctx.extend(
    ctx,
    VarEntry({
      name,
      id,
      typ,
      custom_statics,
      member_aliases: [],
      sealed_from: None,
      stands_for: None,
    }),
  ),
  name,
);

let bind_var =
    (ctx: Ctx.t, ~name: string, ~id: Id.t, ~typ: t, ~custom_statics=None, ()) =>
  bind_value(
    ctx,
    ~name=TyVar.at(name, Binder(id)),
    ~id,
    ~typ,
    ~custom_statics,
  );

let bind_sig_item = (ctx: Ctx.t, item: Sig.t) =>
  switch (item.term) {
  | SigType(_, tp, None) =>
    switch (TPat.alias_head(tp)) {
    | Some((written, head, params)) =>
      bind_named(
        ctx,
        ~name=TyVar.named_at(written, TPat.rep_id(head)),
        ~typ_kind=Sig.hidden_kind(params),
        head,
        Abstract,
      )
    | None => ctx
    }
  | SigLet(_)
  | SigModule(_) =>
    switch (Sig.member_of_item(item), Sig.declared_value(item)) {
    | (Some(Val(_, typ)), Some((name, id))) =>
      bind_var(ctx, ~name, ~id, ~typ, ()) |> fst
    /* An incomplete binding has no value to add. */
    | _ => ctx
    }
  | SigType(_, _, Some(_))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => ctx
  };

let bind_path_root = (ctx: Ctx.t, ~name: string, ~id: Id.t, ~typ: t) =>
  bind_value(
    ctx,
    ~name=TyVar.at(name, PathRoot(id)),
    ~id,
    ~typ,
    ~custom_statics=None,
  );

let equal = (t1: t, t2: t): bool => Equality.syntactic.typ(t1, t2);

/* Whether ctx binds the name of [tp], a binder inside a type read where
   ctx is in scope, as something else. A binder is named apart only from
   the context it was written in, so ctx may since have bound its name,
   and an alias expanded under the binder may mention that binding, which
   the binder must not capture. The alias a recursive type is bound as
   (recursive_def) is not something else, as long as [body], what [tp] binds
   in, is still the alias's definition: the alias and the binder then stand
   for the same type. Under a `typfun a`, a step or a type application makes
   `rec T -> + N + C(Int, T)` of it, where T is another type. */
let shadows = (ctx: Ctx.t, tp: TPat.t, body: t): bool =>
  switch (TPat.tyvar_of_utpat(tp)) {
  | None => false
  | Some(name) =>
    switch (Ctx.lookup_tvar(ctx, name)) {
    | None => false
    | Some(Abstract | Called(_)) => true
    | Some(Singleton({ term: Rec(_, definition), _ })) =>
      !
        Option.equal(
          Id.equal,
          Ctx.lookup_tvar_id(ctx, name),
          Some(TPat.rep_id(tp)),
        )
      || !(phys_equal(definition, body) || equal(definition, body))
    /* The alias of a type of any other form is not recursive. */
    | Some(Singleton(_)) => true
    }
  };

/* ctx with [tp] bound as an abstract type variable, as it is. Only for a
   binder already named apart from ctx (by under_binder or shared_binder):
   bound as it is, a binder that shadows would capture types in ctx that
   mention the name it shadows. */
let bind_apart =
    (~typ_kind: TypKind.t=TypKind.Type, ctx: Ctx.t, tp: TPat.t): Ctx.t =>
  List.fold_left(TPat.binders_of(tp), ~init=ctx, ~f=(ctx, tp) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | None => ctx
    | Some(name) =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          in_term: name,
          id: TPat.rep_id(tp),
          kind: Abstract,
          typ_kind,
        },
      )
    }
  );

/* ctx extended to read [body] under its binder [tp], with the binder and
   body to read: a binder that shadows is first renamed apart from ctx and
   from the body. */
let under_binder = (ctx: Ctx.t, tp: TPat.t, body: t): (Ctx.t, TPat.t, t) => {
  let rec go = (ctx: Ctx.t, avoid: list(TyVar.t), tp: TPat.t, body: t) => {
    let (term, rewrap) = IdTagged.unwrap(tp);
    switch (term) {
    | Parens(inner) =>
      let (ctx, inner, body) = go(ctx, avoid, inner, body);
      (ctx, (Parens(inner): TPat.term) |> rewrap, body);
    | Tuple(tps) =>
      let (ctx, rev_tps, body) =
        List.fold_left(
          tps,
          ~init=(ctx, [], body),
          ~f=((ctx, acc, body), b) => {
            let (ctx, b, body) = go(ctx, avoid, b, body);
            (ctx, [b, ...acc], body);
          },
        );
      (ctx, (Tuple(List.rev(rev_tps)): TPat.term) |> rewrap, body);
    | Var(_)
    | Param(_, _)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) =>
      let (tp, body) =
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(name) when shadows(ctx, tp, body) =>
          let free = mentioned_vars(body);
          let fresh =
            TyVar.fresh(
              ~taken=
                x =>
                  is_bound(ctx, x)
                  || List.mem(free, x, ~equal=TyVar.equal)
                  || List.mem(avoid, x, ~equal=TyVar.equal),
              name,
            );
          (TPat.rename(fresh, tp), subst(Var(fresh) |> temp, tp, body));
        | Some(_)
        | None => (tp, body)
        };
      (bind_apart(ctx, tp), tp, body);
    };
  };
  go(ctx, TPat.tyvars_of(tp), tp, body);
};

/* One binder to compare the bodies of two binding forms under where ctx
   is in scope, [body1] bound by [tp1] and [body2] by [tp2], with each body
   renamed to it. Its name must not be free in either form, or renaming
   would capture that free variable, and it must not shadow, with [apart] not
   even the alias it is the definition of: the second
   binder, else the first, else one of them renamed apart. */
let shared_binder =
    (~apart=false, ctx: Ctx.t, tp1: TPat.t, body1: t, tp2: TPat.t, body2: t)
    : (TPat.t, t, t) => {
  let shadows = (ctx, tp, body) =>
    shadows(ctx, tp, body)
    || apart
    && List.exists(TPat.tyvars_of(tp), ~f=is_bound(ctx));
  let free = (tp, body) =>
    lazy(
      mentioned_vars(~bound=Option.to_list(TPat.tyvar_of_utpat(tp)), body)
    );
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
  | (Some(x1), Some(x2))
      when TyVar.equal(x1, x2) && !shadows(ctx, tp1, body1) => (
      tp1,
      body1,
      body2,
    ) /* no renaming needed */
  | (_, Some(x2)) when !free_in(x2, free1) && !shadows(ctx, tp2, body2) => (
      tp2,
      rename(x2, tp1, body1),
      body2,
    )
  | (Some(x1), _) when !free_in(x1, free2) && !shadows(ctx, tp1, body1) => (
      tp1,
      body1,
      rename(x1, tp2, body2),
    )
  | (Some(x), _) => fresh_binder(x, tp1)
  | (None, Some(x)) => fresh_binder(x, tp2)
  | (None, None) => (tp2, body1, body2)
  };
};

/* [shared_binder] for binders that may bind several variables
   (`poly a, b -> …`), compared element-wise; None when the binder counts
   differ, unless one side does not say how many it binds
   (TPat.binds_any_number), as in the `poly ? -> ?` that a type application's
   callee is analyzed against. That side takes the other's. */
let shared_binders =
    (ctx: Ctx.t, tp1: TPat.t, body1: t, tp2: TPat.t, body2: t)
    : option((TPat.t, t, t)) => {
  switch (TPat.binders_of(tp1), TPat.binders_of(tp2)) {
  | ([_], [_]) => Some(shared_binder(ctx, tp1, body1, tp2, body2))
  | _ when TPat.binds_any_number(tp1) =>
    let (_, tp2, body2) = under_binder(ctx, tp2, body2);
    Some((tp2, body1, body2));
  | _ when TPat.binds_any_number(tp2) =>
    let (_, tp1, body1) = under_binder(ctx, tp1, body1);
    Some((tp1, body1, body2));
  | (bs1, bs2) when List.length(bs1) != List.length(bs2) => None
  | (bs1, bs2) =>
    /* All binders are renamed at once ([subst_many]): one at a time, a
       permuted list (`poly a, b` against `poly b, a`) would capture. Each
       position takes the second side's name, else the first's, as long
       as it is free in neither body, does not shadow ctx, and is not
       already taken; otherwise a fresh renaming. */
    let names = bs => List.filter_map(~f=TPat.tyvar_of_utpat, bs);
    let free1 = lazy(mentioned_vars(~bound=names(bs1), body1));
    let free2 = lazy(mentioned_vars(~bound=names(bs2), body2));
    let mem = (x, xs) => List.mem(xs, x, ~equal=TyVar.equal);
    let usable = (used, x) =>
      !is_bound(ctx, x)
      && !mem(x, Lazy.force(free1))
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
            | (Some(x), _)
                when
                  !shadows(ctx, b2, body2)
                  && !mem(x, Lazy.force(free1))
                  && !mem(x, Lazy.force(free2))
                  && !mem(x, used) =>
              Some((x, b2))
            | (_, Some(x))
                when
                  !shadows(ctx, b1, body1)
                  && !mem(x, Lazy.force(free1))
                  && !mem(x, Lazy.force(free2))
                  && !mem(x, used) =>
              Some((x, b1))
            | (Some(x), _) =>
              let x' = TyVar.fresh(~taken=x' => !usable(used, x'), x);
              Some((x', TPat.rename(x', b2)));
            | (None, Some(x)) =>
              let x' = TyVar.fresh(~taken=x' => !usable(used, x'), x);
              Some((x', TPat.rename(x', b1)));
            | (None, None) => None
            };
          (
            [target, ...rev_targets],
            Option.value_map(target, ~default=used, ~f=((x, _)) =>
              [x, ...used]
            ),
          );
        },
      );
    let targets = List.rev(rev_targets);
    let args =
      List.map(targets, ~f=target =>
        switch (target) {
        | Some((x, _)) => Var(x) |> temp
        | None => Unknown(Internal) |> temp
        }
      );
    let binders =
      List.map2_exn(targets, bs2, ~f=(target, b2) =>
        switch (target) {
        | Some((_, b)) => b
        | None => b2
        }
      );
    Some((
      TPat.fresh(Tuple(binders)),
      subst_many(args, bs1, body1),
      subst_many(args, bs2, body2),
    ));
  };
};

/* What the parameters of a type member's name bind in its definition, with the
   name's pattern given the names they are bound as. */
let bind_member_params = (ctx: Ctx.t, tp: TPat.t): (Ctx.t, TPat.t) => {
  let rec go = (tp: TPat.t): (Ctx.t, TPat.t) => {
    let (term, rewrap) = IdTagged.unwrap(tp);
    switch (term) {
    | Parens(inner) =>
      let (ctx, inner) = go(inner);
      (ctx, (Parens(inner): TPat.term) |> rewrap);
    | Param(head, params) =>
      let (ctx, params) =
        List.fold_map(params, ~init=ctx, ~f=(ctx, param) =>
          bind_tpat_abstract(~site=false, ~skip_base=true, ctx, param)
        );
      (ctx, (Param(head, params): TPat.term) |> rewrap);
    | Var(_)
    | Tuple(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => (ctx, tp)
    };
  };
  go(tp);
};

/* Whether a `let` of this definition may bind its name in it: for functions,
   as Exp.get_num_of_functions counts them, but that module comes after this
   one. */
let rec may_be_recursive = (def: TermBase.Exp.t): bool =>
  switch (def.term) {
  | Fun(_)
  | TypFun(_)
  | BuiltinFun(_) => true
  | Parens(def)
  | Projector(_, def)
  | Asc(def, _) => may_be_recursive(def)
  | Tuple([_, ..._] as entries) =>
    List.for_all(entries, ~f=entry =>
      may_be_recursive(TupleEntry.value(entry))
    )
  | Tuple([])
  | Dot(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | LabelLit(_)
  | ListLit(_)
  | TupleExtension(_)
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
  | Filter(_)
  | Cons(_)
  | ListConcat(_)
  | Closure(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | LivelitName(_)
  | Constructor(_)
  | Module(_)
  | ModuleExp(_) => false
  };

/* ctx where the names [tp] binds stay as they are written. */
let keep_written =
    (~arity=0, ~kind=Ctx.Abstract, ctx: Ctx.t, tp: TPat.t): Ctx.t =>
  List.fold(TPat.binders_of(tp), ~init=ctx, ~f=(ctx, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(name) =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          in_term: name,
          id: TPat.rep_id(TPat.unwrap_parens(b)),
          kind,
          typ_kind: TypKind.of_param_count(arity),
        },
      )
    | None => ctx
    }
  );

/* The parameters of the declaration that [tp] is the head of, and its name. */
let head_and_params = (tp: TPat.t): (TPat.t, list(TPat.t)) =>
  switch (TPat.unwrap_parens(tp).term) {
  | Param(head, params) => (head, params)
  | Var(_)
  | Tuple(_)
  | Parens(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (tp, [])
  };

let rec is_syn = (ty: t): bool =>
  switch (ty |> term_of) {
  | Parens(x)
  | Projector(_, x) => is_syn(x)
  | Unknown(SynSwitch) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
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
  | Path(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* Whether a value checked at `poly tp -> body` is put under a `typfun` for it:
   each binder can be named, and the body says something. */
let puts_under_typfun = (tp: TPat.t, body: t): bool => {
  let names = TPat.tyvars_of(tp);
  List.length(names) == List.length(TPat.binders_of(tp))
  && !List.contains_dup(names, ~compare=TyVar.compare)
  && !List.exists(names, ~f=Ctx.is_base_typ)
  && !is_syn(body);
};

/* ctx where the values [names] stay as they are written: a path may start at
   one (`m` in `m.T`), and statics reads it where they are bound. */
let keep_values_written = (ctx: Ctx.t, names: list(Var.t)): Ctx.t =>
  List.fold(names, ~init=ctx, ~f=(ctx, x) =>
    Ctx.extend(
      ctx,
      VarEntry({
        name: TyVar.of_written(x),
        id: Id.invalid,
        typ: Unknown(Internal) |> temp,
        custom_statics: None,
        member_aliases: [],
        sealed_from: None,
        stands_for: None,
      }),
    )
  );

/* What is done with the types in an expression, each where ctx has the names
   that the expression itself binds above it. */
type in_exp = {
  f_typ: (Ctx.t, t) => t,
  /* The name of a `typfun`. */
  f_binder: (Ctx.t, TPat.t) => Ctx.t,
  /* The declaration `type tp = def`, and ctx below it. */
  f_decl: (Ctx.t, TPat.t, t) => (Ctx.t, TPat.t, t),
};
/* The names are in scope where statics has them: a variable of a pattern in
   the parts of the pattern after it too, and a function's in the function. */
let map_types_in_exp =
    ({ f_typ, f_binder, f_decl }: in_exp, ctx: Ctx.t, exp: TermBase.Exp.t)
    : TermBase.Exp.t => {
  let rec go = (ctx, exp) =>
    TermBase.Exp.map_term(
      ~f_exp=node(ctx),
      ~f_typ=(_, ty) => f_typ(ctx, ty),
      exp,
    )
  and node = (ctx, continue, exp: TermBase.Exp.t): TermBase.Exp.t => {
    let (term, rewrap) = IdTagged.unwrap(exp);
    switch (term) {
    | TypFun(tp, body, name) =>
      let ctx = f_binder(ctx, tp);
      (TypFun(tp, go(ctx, body), name): TermBase.Exp.term) |> rewrap;
    | TyAlias(tp, def, body) =>
      let (ctx, tp, def) = f_decl(ctx, tp, def);
      (TyAlias(tp, def, go(ctx, body)): TermBase.Exp.term) |> rewrap;
    | Fun(p, body, typ, name) =>
      let (below, p) = pat(ctx, p);
      let typ = Option.map(typ, ~f=f_typ(ctx));
      (Fun(p, go(below, body), typ, name): TermBase.Exp.term) |> rewrap;
    | Let(p, def, body) =>
      let (below, p, def) = binding(ctx, p, def);
      (Let(p, def, go(below, body)): TermBase.Exp.term) |> rewrap;
    | ModuleExp(mp, def, body) =>
      let (below, mp, def) = module_binding(ctx, mp, def);
      (ModuleExp(mp, def, go(below, body)): TermBase.Exp.term) |> rewrap;
    | Theorem(p, def, body) =>
      let (below, p) = pat(ctx, p);
      (Theorem(p, go(ctx, def), go(below, body)): TermBase.Exp.term)
      |> rewrap;
    | Forall(p, body) =>
      let (below, p) = pat(ctx, p);
      (Forall(p, go(below, body)): TermBase.Exp.term) |> rewrap;
    | FixF(p, body, env) =>
      let (below, p) = pat(ctx, p);
      (FixF(p, go(below, body), env): TermBase.Exp.term) |> rewrap;
    | Match(scrut, rules) =>
      let rule = ((p, body)) => {
        let (below, p) = pat(ctx, p);
        (p, go(below, body));
      };
      let scrut = go(ctx, scrut);
      (Match(scrut, List.map(rules, ~f=rule)): TermBase.Exp.term) |> rewrap;
    | Module(items) =>
      let (_, items) = List.fold_map(items, ~init=ctx, ~f=item);
      (Module(items): TermBase.Exp.term) |> rewrap;
    /* The forms above are the ones that bind type variables or values. */
    | _ => continue(exp)
    };
  }
  and item = (ctx, item: TermBase.Mod.t): (Ctx.t, TermBase.Mod.t) => {
    let (term, rewrap) = IdTagged.unwrap(item);
    let map = () =>
      TermBase.Mod.map_term(
        ~f_exp=node(ctx),
        ~f_typ=(_, ty) => f_typ(ctx, ty),
        item,
      );
    switch (term) {
    | ModType(q, tp, def) =>
      let (ctx, tp, def) = f_decl(ctx, tp, def);
      (ctx, (ModType(q, tp, def): TermBase.Mod.term) |> rewrap);
    | ModLet(q, p, def) =>
      let (below, p, def) = binding(ctx, p, def);
      (below, (ModLet(q, p, def): TermBase.Mod.term) |> rewrap);
    | ModRenamed(labels, p, def) =>
      let (below, p, def) = binding(ctx, p, def);
      (below, (ModRenamed(labels, p, def): TermBase.Mod.term) |> rewrap);
    | ModuleMod(q, mp, def) =>
      let (below, mp, def) = module_binding(ctx, mp, def);
      (below, (ModuleMod(q, mp, def): TermBase.Mod.term) |> rewrap);
    | ModVal(x, _) => (keep_values_written(ctx, [x]), map())
    | ModExp(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => (ctx, map())
    };
  }
  and pat = (ctx, p: TermBase.Pat.t): (Ctx.t, TermBase.Pat.t) => {
    let (term, rewrap) = IdTagged.unwrap(p);
    let (ctx, term): (Ctx.t, TermBase.Pat.term) =
      switch (term) {
      | Var(x) => (keep_values_written(ctx, [x]), term)
      | Asc(inner, ty) =>
        let ty = f_typ(ctx, ty);
        let (ctx, inner) = pat(ctx, inner);
        (ctx, Asc(inner, ty));
      | Tuple(entries) =>
        let (ctx, entries) =
          List.fold_map(
            entries,
            ~init=ctx,
            ~f=(ctx, entry) => {
              let (ctx, value) = pat(ctx, TupleEntry.value(entry));
              (ctx, TupleEntry.map(_ => value, entry));
            },
          );
        (ctx, Tuple(entries));
      | ListLit(ps) =>
        let (ctx, ps) = List.fold_map(ps, ~init=ctx, ~f=pat);
        (ctx, ListLit(ps));
      | Cons(hd, tl) =>
        let (ctx, hd) = pat(ctx, hd);
        let (ctx, tl) = pat(ctx, tl);
        (ctx, Cons(hd, tl));
      | TypeParams(fn, tp) =>
        let (ctx, fn) = pat(ctx, fn);
        (ctx, TypeParams(fn, tp));
      | Ap(fn, arg) =>
        let (ctx, fn) = pat(ctx, fn);
        let (ctx, arg) = pat(ctx, arg);
        (ctx, Ap(fn, arg));
      | Parens(inner) =>
        let (ctx, inner) = pat(ctx, inner);
        (ctx, Parens(inner));
      | Projector(data, inner) =>
        let (ctx, inner) = pat(ctx, inner);
        (ctx, Projector(data, inner));
      | Constructor(_)
      | MultiHole(_) =>
        let p =
          TermBase.Pat.map_term(
            ~f_exp=node(ctx),
            ~f_typ=(_, ty) => f_typ(ctx, ty),
            p,
          );
        (ctx, p.term);
      | Invalid(_)
      | EmptyHole
      | Wild
      | Atom(_)
      | LabelLit(_) => (ctx, term)
      };
    (ctx, term |> rewrap);
  }
  /* `let p = def`. In `let f(x)(y) : t = def` each parameter is in scope after
     it, t and def included, and f with them. */
  and binding =
      (ctx, p: TermBase.Pat.t, def): (Ctx.t, TermBase.Pat.t, TermBase.Exp.t) =>
    switch (SugaredLet.detect(p)) {
    | Some(_) =>
      let below =
        keep_values_written(ctx, Pat.bound_vars(SugaredLet.binder(p)));
      let rec spine = (p: TermBase.Pat.t): (Ctx.t, TermBase.Pat.t) =>
        switch (p.term) {
        | TypeParams(fn, tp) =>
          let (ctx, fn) = spine(fn);
          (
            f_binder(ctx, tp),
            {
              ...p,
              term: TypeParams(fn, tp),
            },
          );
        | Ap(fn, arg) =>
          let (ctx, fn) = spine(fn);
          let (ctx, arg) = pat(ctx, arg);
          (
            ctx,
            {
              ...p,
              term: Ap(fn, arg),
            },
          );
        /* What the parameters are applied to is the name, by SugaredLet.detect. */
        | _ => (below, snd(pat(ctx, p)))
        };
      let (within, p) =
        switch (p.term) {
        | Asc({ term: Ap(_) | TypeParams(_), _ } as inner, ret) =>
          let (within, inner) = spine(inner);
          (
            within,
            {
              ...p,
              term: (Asc(inner, f_typ(within, ret)): TermBase.Pat.term),
            },
          );
        /* Without a type for its result, it is the applications itself. */
        | _ => spine(p)
        };
      (below, p, go(within, def));
    | None =>
      let (below, p) = pat(ctx, p);
      (below, p, go(may_be_recursive(def) ? below : ctx, def));
    }
  and module_binding =
      (ctx, mp: TermBase.MPat.t, def)
      : (Ctx.t, TermBase.MPat.t, TermBase.Exp.t) => {
    /* This walk also runs before printing. Map a parameterized header
       under exactly the scopes of a let, then put its module syntax back. */
    let p = MPat.to_pat(mp);
    if (Option.is_some(SugaredLet.detect(p))) {
      let (below, p, def) = binding(ctx, p, def);
      (below, Option.value_exn(MPat.of_pat(p)), def);
    } else {
      let below = keep_values_written(ctx, Option.to_list(MPat.name(mp)));
      (
        below,
        TermBase.MPat.map_term(~f_typ=(_, ty) => f_typ(ctx, ty), mp),
        go(may_be_recursive(def) ? below : ctx, def),
      );
    };
  };
  go(ctx, exp);
};

/* The variable a type path (`m.T`, `m.P.T`, `S(Int).T`) is rooted at. */
let rec long_path_root = (ty: t): option(TyVar.t) =>
  switch (term_of(ty)) {
  | Var(root) => Some(root)
  | Parens(ty)
  | Projector(_, ty)
  | Path(Instantiate(ty, _) | Narrow(ty, _))
  | TypParamAp(ty, _)
  | ProdProjection(ty, _) => long_path_root(ty)
  | Path(Literal(_))
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | ProdExtension(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => None
  };

/* f(A) has the syntax of type application. In a path the binding of
   the head tells whether it is a value call. */
let value_root = (ctx, t) =>
  Option.bind(long_path_root(t), ~f=x =>
    switch (TyVar.as_written(x)) {
    | Some(name) => Ctx.lookup_var(ctx, name)
    | None => Ctx.lookup_var_named(ctx, x)
    }
  );

/* Whether a path may go on from [ty], or, if [is_value], from a value of that type:
   from a module, or from a type with members or entries. */
let rec leads_on = (~is_value: bool, ctx: Ctx.t, ty: t): bool =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => leads_on(~is_value, ctx, ty)
  /* An alias is defined by older ones, so this ends. */
  | Var(x) =>
    switch (Ctx.lookup_tvar(ctx, x)) {
    | Some(Singleton(def)) => leads_on(~is_value, ctx, def)
    | Some(Abstract | Called(_))
    | None => false
    }
  | Rec(tp, body) => leads_on(~is_value, keep_written(ctx, tp), body)
  | Prod(_) => !is_value
  | Unknown(_)
  | Sig(_)
  | TypParamAp(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | ProofOf(_) => Ctx.may_be_module(ty)
  };

/* Whether a path may go on from what [entry] binds. */
let is_path_root = (ctx: Ctx.t, entry: Ctx.entry): bool =>
  switch (entry) {
  | VarEntry({ typ, _ }) => leads_on(~is_value=true, ctx, typ)
  | TVarEntry({ kind: Singleton(def), _ }) =>
    leads_on(~is_value=false, ctx, def)
  | TVarEntry({ kind: Abstract | Called(_), _ })
  | ConstructorEntry(_)
  | LivelitEntry(_) => false
  };

let rec is_arrow_like = (ty: t): bool =>
  switch (term_of(ty)) {
  | Unknown(_) => true
  | Arrow(_, _) => true
  | Poly(_, t) => is_arrow_like(t)
  | Parens(t)
  | Projector(_, t) => is_arrow_like(t)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Rec(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) => false
  };

/* A bare application needs a callable binding. For a selected
   function it is the module path that must lead on. As for M.T,
   lookup_root_in_term considers the latest binding in each namespace. */
let may_be_value_call = (ctx, ty) => {
  let rec callable = ty =>
    switch (term_of(strip_wrappers(ty))) {
    | Var(x) => Option.exists(Ctx.lookup_alias(ctx, x), ~f=callable)
    /* All other shapes are decided by the usual arrow test. */
    | _ => is_arrow_like(ty)
    };
  let leads = (entry: Ctx.entry) =>
    switch (entry) {
    | VarEntry({ typ, _ }) => callable(typ)
    /* An unknown kind admits application (TypKind.apply_slots), as for
       the binder in rec x -> x(Int), even beside a callable value x. */
    | TVarEntry({ typ_kind: Arrow(_) | Unknown, _ }) => true
    | TVarEntry(_)
    | ConstructorEntry(_)
    | LivelitEntry(_) => false
    };
  let rec value = fn =>
    switch (term_of(strip_wrappers(fn))) {
    | TypParamAp(f, _) => value(f)
    | Path(Instantiate(_)) => true
    | Var(x) =>
      Ctx.lookup_root_in_term(~leads, ctx, x)
      |> Option.value(~default=x)
      |> Ctx.newest_tvar_or_var(ctx)
      |> Option.exists(
           ~f=
             fun
             | `Var(_) => true
             | `TVar(_) => false,
         )
    | ProdProjection(_) => Option.is_some(value_root(ctx, fn))
    /* Other types cannot name a function. */
    | _ => false
    };
  switch (term_of(ty)) {
  | TypParamAp(fn, _) => value(fn)
  | Path(Instantiate(_)) => true
  /* Only a call or instantiation needs expression checking here. */
  | _ => false
  };
};

/* What an alias of [params] parameters is bound as while names are resolved: it
   is asked only whether a path may start at it (is_path_root), which differs
   between types that lead on for values too (signatures) and those that lead on
   for types alone (products). That is settled here, in the scope of its
   definition: a name in that may mean another type below, or the alias itself.
   One with parameters is a type function, which has no members. */
let kind_as_root = (ctx_def: Ctx.t, ~params: list(TPat.t), def: t): Ctx.kind =>
  if (!List.is_empty(params)) {
    Abstract;
  } else if (leads_on(~is_value=true, ctx_def, def)) {
    Singleton(Unknown(Internal) |> temp);
  } else if (leads_on(~is_value=false, ctx_def, def)) {
    Singleton(Prod([]) |> temp);
  } else {
    Abstract;
  };

/* Whether a projection (`m.T`) occurs in [ty], or in the argument of a name
   that it was written by, as in `Tag(m.T)` where `type Tag(a) = Int`. leave_scope runs at the end of
   every scope: for a type that has none, as most do, this saves comparing the
   contexts, which showed in the scaling check. */
let has_projection: t => bool =
  somewhere(~in_names=true, ty =>
    switch (term_of(ty)) {
    | ProdProjection(_) => true
    /* No other form is one. */
    | _ => false
    }
  );

/* Expressions in types as resolve_vars left them, each with the type names that
   were in scope. VALID in that scope (Ctx.type_scope), which is all that
   resolving asks of a ctx, and so only the newest is kept. */
let resolved_exps:
  ObjectTable.t(TermBase.Exp.t, (list(Ctx.entry), TermBase.Exp.t)) =
  ObjectTable.create();

let rec resolve_vars = (~on_line=(_, p) => p, ctx: Ctx.t, ty: t): t => {
  /* Path operands name values, while @<...> and a narrowing's signature
     contain ordinary types. Keep the binding sites even after shadowing. */
  let rec value = (p: t) => {
    let (term, wrap) = unwrap(p);
    switch (term) {
    | Var(_) =>
      Option.value_map(value_root(ctx, p), ~default=p, ~f=v =>
        wrap(Var(v.name))
      )
    | ProdProjection(l, r) => wrap(ProdProjection(value(l), r))
    | TypParamAp(f, a) => wrap(TypParamAp(value(f), value(a)))
    | Path(Instantiate(f, t)) =>
      wrap(Path(Instantiate(value(f), resolve_vars(~on_line, ctx, t))))
    | Path(Narrow(f, t)) =>
      wrap(Path(Narrow(value(f), resolve_vars(~on_line, ctx, t))))
    | Parens(p) => wrap(Parens(value(p)))
    | Projector(d, p) => wrap(Projector(d, value(p)))
    /* The remaining forms have no value operands to resolve. */
    | _ => p
    };
  };
  let under = (~site=false, tp, body) => {
    let (ctx, tp) = bind_tpat_abstract(~site, ctx, tp);
    (tp, resolve_vars(~on_line, ctx, body));
  };
  map_term(
    /* An expression in a type hole: it binds names, as a proof type's does. */
    ~f_exp=(_, e) => resolve_vars_in_exp(ctx, e),
    ~f_typ=
      TypWalk.once((continue, ty) => {
        let (term, rewrap) = unwrap(ty);
        switch (term) {
        | Var(x) =>
          switch (Ctx.lookup_in_term(ctx, x)) {
          | Some(name) => Var(name) |> rewrap
          | None => ty
          }
        /* What a path starts at may be a value: `m` in `m.T`. */
        | ProdProjection(left, label)
            when may_be_value_call(ctx, strip_wrappers(left)) =>
          ProdProjection(value(left), label) |> rewrap
        | ProdProjection(left, label) =>
          switch (path_root(left)) {
          | Some({ name, rename, _ }) =>
            let left =
              Ctx.lookup_root_in_term(~leads=is_path_root(ctx), ctx, name)
              |> Option.value_map(~default=left, ~f=rename);
            ProdProjection(left, label) |> rewrap;
          | None => continue(ty)
          }
        | Poly(tp, body) =>
          let (tp, body) = under(tp, body);
          Poly(tp, body) |> rewrap;
        | TypAbs(tp, body) =>
          let (tp, body) = under(tp, body);
          TypAbs(tp, body) |> rewrap;
        | Rec(tp, body) =>
          /* The recursive name can root a projection. A later value
             of the same spelling must not capture it on recheck. */
          let (tp, body) = under(~site=has_projection(body), tp, body);
          Rec(tp, body) |> rewrap;
        | Sig(Open(items)) =>
          Sig(Open(resolve_vars_in_items(~on_line, ctx, items))) |> rewrap
        /* No item of a closed signature is in scope in another. */
        | Sig(Closed(items)) =>
          Sig(
            Closed(
              ClosedSig.map(
                Sig.map_typ(resolve_vars(~on_line, ctx)),
                items,
              ),
            ),
          )
          |> rewrap
        | ProofOf(e) => ProofOf(resolve_vars_in_exp(ctx, e)) |> rewrap
        /* Leaves: no type variables in them. */
        | Deferral
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
        | Path(_)
        | TypeMember(_) => ty
        /* A multihole may hold types. */
        | Unknown(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | Parens(_)
        | Projector(_)
        | ProdExtension(_)
        | TypParamAp(_)
        | TypTuple(_) => continue(ty)
        };
      }),
    ty,
  );
}
/* resolve_vars in `type tp = def`, and ctx with its name as written: a name to
   leave to what the declaration is part of. */
and resolve_vars_in_decl =
    (~on_line=(_, p) => p, ctx: Ctx.t, tp: TPat.t, def: t)
    : (Ctx.t, TPat.t, t) => {
  let (head, params) = head_and_params(tp);
  let bound_as = kind =>
    keep_written(
      ~arity=List.length(params),
      ~kind,
      ctx,
      TPat.unwrap_parens(head),
    );
  let (def_ctx, params) =
    List.fold_map(params, ~init=bound_as(Abstract), ~f=(ctx, p) =>
      bind_tpat_abstract(~site=false, ctx, p)
    );
  let def = resolve_vars(~on_line, def_ctx, def);
  let rec with_params = (tp: TPat.t): TPat.t =>
    switch (tp.term) {
    | Parens(inner) => {
        ...tp,
        term: Parens(with_params(inner)),
      }
    | Param(head, _) => {
        ...tp,
        term: Param(head, params),
      }
    | Var(_)
    | Tuple(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => tp
    };
  (bound_as(kind_as_root(def_ctx, ~params, def)), with_params(tp), def);
}
/* Written items scope sequentially. A type member is in scope in its own
   definition; a value member roots the paths after it. Each is bound by its
   site, as a declaration in the program is, which is how closing the
   signature knows its mentions (to_member_refs). */
and resolve_vars_in_items =
    (~on_line, ctx: Ctx.t, items: list(Sig.t)): list(Sig.t) =>
  Sig.declarations(items)
  |> List.folding_map(~init=ctx, ~f=(ctx, (item: Sig.t, declares)) =>
       switch (item.term) {
       | SigType(q, tp, def) =>
         let bound_as = kind =>
           switch (declares) {
           | Some((_, name)) => bind_named(ctx, ~name, tp, kind)
           | None => ctx
           };
         let (ctx_def, tp') = bind_member_params(bound_as(Abstract), tp);
         let def = Option.map(def, ~f=resolve_vars(~on_line, ctx_def));
         let item: Sig.t = {
           ...item,
           term: SigType(q, tp', def),
         };
         let (_, params) = head_and_params(tp);
         (
           bound_as(
             Option.value_map(
               def,
               ~default=Ctx.Abstract,
               ~f=kind_as_root(ctx_def, ~params),
             ),
           ),
           item,
         );
       | SigLet(_)
       | SigModule(_)
       | Invalid(_)
       | EmptyHole
       | MultiHole(_) =>
         let item: Sig.t =
           switch (item.term) {
           | SigLet(q, p) => {
               ...item,
               term: SigLet(q, on_line(ctx, p)),
             }
           | SigModule(_)
           | SigType(_)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => item
           };
         let item' =
           TermBase.Sig.map_term(
             ~f_typ=(_, ty) => resolve_vars(~on_line, ctx, ty),
             item,
           );
         (
           Option.is_some(declares) ? bind_sig_item(ctx, item') : ctx,
           item',
         );
       }
     )
/* resolve_vars in the types of an expression that is part of a type. A name
   that the expression binds itself is left to statics, which names it when it
   checks the expression, as are the names that a signature's line in it
   quantifies.

   Statics resolves an annotation each time it looks at it, and an expression
   nested in types once more for each type around it. What is resolved already
   is taken as it is, so that this does not grow with the nesting. */
and resolve_vars_in_exp = (ctx: Ctx.t, exp: TermBase.Exp.t): TermBase.Exp.t => {
  let scope = Ctx.type_scope(ctx);
  switch (ObjectTable.find(resolved_exps, exp)) {
  | Some((known, resolved)) when phys_equal(known, scope) => resolved
  | Some(_)
  | None =>
    let resolved =
      map_types_in_exp(
        {
          f_typ: (ctx, ty) => resolve_vars(ctx, ty),
          f_binder: (ctx, tp) => keep_written(ctx, tp),
          f_decl: (ctx, tp, def) => resolve_vars_in_decl(ctx, tp, def),
        },
        ctx,
        exp,
      );
    ObjectTable.set(resolved_exps, exp, (scope, resolved));
    ObjectTable.set(resolved_exps, resolved, (scope, resolved));
    resolved;
  };
};

/* The id of the binder [x] names in ctx: a type variable's, or a value's,
   which roots paths. */
let binder_id = (ctx: Ctx.t, x: TyVar.t): option(Id.t) =>
  switch (Ctx.lookup_tvar_id(ctx, x)) {
  | Some(id) => Some(id)
  | None =>
    Ctx.lookup_var_named(ctx, x) |> Option.map(~f=(v: Ctx.var_entry) => v.id)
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

/* [ty] with each reference to a sibling member (`this.T`) as the variable the
   member's declaration binds, so that showing and printing, which may rename
   that binder, or tag it, treat the reference as the mention it reads as; so
   with a path from a type member (`this.T.a`) or into a sibling module
   (`this.I.T`), whose name is that of its pattern. [scopes]: the members of the
   signatures around [ty], the innermost first. */
let members_as_vars =
    (~scopes: list(list((Grammar.member_root, TyVar.t)))=[], ty: t): t => {
  let rec in_scopes =
          (scopes: list(list((Grammar.member_root, TyVar.t)))): (t => t) => {
    let visits = TypWalk.visits();
    ty =>
      if (!has_member_ref(ty)) {
        ty;
      } else {
        map_term(
          ~f_typ=
            (continue, ty) =>
              TypWalk.visit(
                visits,
                ty,
                () => {
                  let (term, rewrap) = unwrap(ty);
                  switch (term) {
                  | TypeMember({ up, root, path } as member) =>
                    let mention =
                      List.nth(scopes, up)
                      |> Option.bind(
                           ~f=
                             List.Assoc.find(
                               ~equal=Grammar.equal_member_root,
                               _,
                               root,
                             ),
                         )
                      |> Option.map(~f=x => project(Var(x) |> temp, path));
                    term_of(
                      Option.value_or_thunk(mention, ~default=() =>
                        member_as_written(member)
                      ),
                    )
                    |> rewrap;
                  | Sig(Closed(items)) =>
                    let declared =
                      List.filter_map(
                        ClosedSig.items(items), ~f=(item: Sig.t) =>
                        switch (item.term) {
                        | SigType(_, tp, _) =>
                          TPat.alias_head(tp)
                          |> Option.map(~f=((x, _, _)) =>
                               (Grammar.TypeRoot(TyVar.written(x)), x)
                             )
                        | SigLet(_)
                        | SigModule(_) =>
                          Sig.declared_value(item)
                          |> Option.map(~f=((name, id)) =>
                               (
                                 Grammar.ValueRoot(name),
                                 TyVar.at(name, Binder(id)),
                               )
                             )
                        | Invalid(_)
                        | EmptyHole
                        | MultiHole(_) => None
                        }
                      );
                    let inside = in_scopes([declared, ...scopes]);
                    /* Its items name each other now, as in one that is
                       written. */
                    Sig(
                      Open(
                        List.map(
                          ClosedSig.items(items),
                          ~f=Sig.map_typ(inside),
                        ),
                      ),
                    )
                    |> rewrap;
                  | ProofOf(_) => ty
                  | Sig(Open(_))
                  | Unknown(_)
                  | Atom(_)
                  | DrvQuoteTy(_)
                  | Deferral
                  | Label(_)
                  | Var(_)
                  | Parens(_)
                  | Projector(_)
                  | List(_)
                  | Arrow(_)
                  | Sum(_)
                  | Prod(_)
                  | Rec(_)
                  | Poly(_)
                  | TypAbs(_)
                  | TypParamAp(_)
                  | TypTuple(_)
                  | ProdProjection(_)
                  | Path(_)
                  | ProdExtension(_) => continue(ty)
                  };
                },
              ),
          ty,
        );
      };
  };
  in_scopes(scopes, ty);
};

let read_in = (~as_root: bool, ctx: Ctx.t, x: TyVar.t): option(TyVar.t) =>
  as_root
    ? Ctx.lookup_root_as_written(
        ~leads=is_path_root(ctx),
        ctx,
        TyVar.written(x),
      )
    : List.find_map(
        ctx.entries,
        ~f=
          fun
          | Ctx.TVarEntry({ name, _ })
              when String.equal(TyVar.written(name), TyVar.written(x)) =>
            Some(name)
          | TVarEntry(_)
          | VarEntry(_)
          | ConstructorEntry(_)
          | LivelitEntry(_) => None,
      );

let bind_alias =
    (ctx: Ctx.t, tp: TPat.t, ~params: list(TPat.t), def: t): (Ctx.t, Ctx.t) => {
  let heads = TPat.binders_of(tp);
  let ctx_def =
    bind_binders(ctx, heads @ List.concat_map(params, ~f=TPat.binders_of));
  let kind = kind_as_root(ctx_def, ~params, def);
  (ctx_def, bind_binders(~kind, ctx, heads));
};

/* show_vars_in, for types with their written type functions applied. */
let show_vars_in_applied =
    (~ctx: Ctx.t=Ctx.empty, tys: list(t)): (t => (t, Id.Map.t(shown_var))) => {
  let tys = List.map(tys, ~f=ty => members_as_vars(ty));
  let same_written = (x, y) =>
    String.equal(TyVar.written(x), TyVar.written(y));
  /* The names in the types that nothing binds. */
  let unbound = List.concat_map(tys, ~f=ty => free_vars(ty));
  /* Whether x's written name, read where ctx is in scope, means x. Of the
     names nothing binds that share a written name, the one written as is
     means itself. */
  let reads_as_itself = (~as_root, ctx: Ctx.t, x) => {
    /* What the name means there, or, if it means nothing, as that of an
       implicit `typfun` nobody can name, the latest it is short for. */
    let in_term =
      as_root
        ? None : Ctx.lookup_in_term(ctx, TyVar.of_written(TyVar.written(x)));
    switch (Option.first_some(in_term, read_in(~as_root, ctx, x))) {
    | Some(y) => TyVar.equal(x, y)
    | None =>
      Option.is_some(TyVar.as_written(x))
      || !
           List.exists(unbound, ~f=y =>
             !TyVar.equal(y, x) && same_written(x, y)
           )
    };
  };
  let binders = (tp: TPat.t): list(var_occurrence) =>
    List.filter_map(TPat.binders_of(tp), ~f=b =>
      TPat.tyvar_of_utpat(b)
      |> Option.map(~f=var =>
           {
             node: TPat.rep_id(b),
             var,
             bound_at: Some(TPat.rep_id(b)),
             shadowed: false,
           }
         )
    );
  let bind = (ctx, tp: TPat.t) => bind_binders(ctx, TPat.binders_of(tp));
  let collect = (f: (list(var_occurrence) => unit) => unit) => {
    let found = ref([]);
    f(xs => found := [xs, ...found^]);
    List.concat(List.rev(found^));
  };
  /* The type variables of [ty], read where ctx is in scope, and as the root of a
     path if [as_root]. */
  let rec occurrences =
          (~as_root=false, ctx: Ctx.t, ty: t): list(var_occurrence) =>
    switch (term_of(ty)) {
    | Var(var) => [
        {
          node: rep_id(ty),
          var,
          bound_at: binder_id(ctx, var),
          shadowed: !reads_as_itself(~as_root, ctx, var),
        },
      ]
    /* Only inside its signature is a reference to a sibling one. */
    | Path(Instantiate(p, t) | Narrow(p, t)) =>
      occurrences(~as_root=true, ctx, p) @ occurrences(ctx, t)
    | Path(Literal(_))
    | TypeMember(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_) => []
    | ProofOf(e) => occurrences_in_exp(ctx, e)
    | Rec(tp, body)
    | Poly(tp, body)
    | TypAbs(tp, body) => binders(tp) @ occurrences(bind(ctx, tp), body)
    | Parens(ty)
    | Projector(_, ty) => occurrences(~as_root, ctx, ty)
    | ProdProjection(ty, _) => occurrences(~as_root=true, ctx, ty)
    | List(ty) => occurrences(ctx, ty)
    | TypParamAp(f, x) when may_be_value_call(ctx, ty) =>
      occurrences(~as_root=true, ctx, f) @ occurrences(~as_root=true, ctx, x)
    | ProdExtension(t1, t2)
    | Arrow(t1, t2)
    | TypParamAp(t1, t2) => occurrences(ctx, t1) @ occurrences(ctx, t2)
    | Sum(sm) => ConstructorMap.free_variables(occurrences(ctx), sm)
    | Prod(tys) =>
      List.concat_map(tys, ~f=entry =>
        occurrences(ctx, TupleEntry.value(entry))
      )
    | TypTuple(tys) => List.concat_map(tys, ~f=occurrences(ctx))
    | Sig(s) =>
      /* Each item is read below those before it (resolve_vars_in_items). */
      List.folding_map(
        Sig.items(s),
        ~init=ctx,
        ~f=(ctx, item) => {
          let of_type = Option.to_list(Sig.typ_of_item(item));
          switch (item.term) {
          | SigType(_, tp, Some(def)) => in_decl(ctx, tp, def)
          | SigType(_, tp, None) =>
            /* members_as_vars uses the name on the binder. Giving it
               a fresh site here makes every mention look shadowed. */
            let (head, _) = head_and_params(tp);
            (bind(ctx, head), binders(head));
          | SigLet(_)
          | SigModule(_) => (
              bind_sig_item(ctx, item),
              List.concat_map(of_type, ~f=occurrences(ctx)),
            )
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => (
              ctx,
              List.concat_map(of_type, ~f=occurrences(ctx)),
            )
          };
        },
      )
      |> List.concat
    }
  /* Those of `type tp = def`, and ctx below it. */
  and in_decl = (ctx, tp, def) => {
    let (head, params) = head_and_params(tp);
    let (ctx_def, ctx) = bind_alias(ctx, head, ~params, def);
    (
      ctx,
      List.concat_map([head, ...params], ~f=binders)
      @ occurrences(ctx_def, def),
    );
  }
  and occurrences_in_exp = (ctx, exp) =>
    collect(note =>
      map_types_in_exp(
        {
          f_typ: (ctx, ty) => {
            note(occurrences(ctx, ty));
            ty;
          },
          f_binder: (ctx, tp) => {
            note(binders(tp));
            bind(ctx, tp);
          },
          f_decl: (ctx, tp, def) => {
            let (ctx, found) = in_decl(ctx, tp, def);
            note(found);
            (ctx, tp, def);
          },
        },
        ctx,
        exp,
      )
      |> ignore
    );
  let in_all_types = lazy(List.concat_map(tys, ~f=occurrences(ctx)));
  /* A tag shows the start of its site's id: three characters, or as many
     more as tell apart the sites tagged under one written name. */
  let site_tag = {
    let tagged =
      Lazy.force(in_all_types)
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
    /* Whether a name, which can have primes of its own, is taken: by a
       variable in the types shown, or by one in ctx. */
    let is_taken = (name: string): bool => {
      let is_name = x => String.equal(TyVar.written(x), name);
      List.exists(occurrences @ Lazy.force(in_all_types), ~f=({ var, _ }) =>
        is_name(var)
      )
      || List.exists(
           ctx.entries,
           ~f=
             fun
             | Ctx.TVarEntry({ name, _ }) => is_name(name)
             | VarEntry(_)
             | ConstructorEntry(_)
             | LivelitEntry(_) => false,
         );
    };
    let rec free_tag = (written: string, given: list(string), tag: string) =>
      is_taken(written ++ tag)
      || List.mem(given, written ++ tag, ~equal=String.equal)
        ? free_tag(written, given, tag ++ "'") : tag;
    /* Assign primes across the whole display, so two types shown together
       cannot give the same spelling to different implicit binders. */
    let primes =
      List.fold(
        /* An invalid id will be minted separately for each binder below. */
        List.filter(Lazy.force(in_all_types), ~f=({ bound_at, _ }) =>
          Option.exists(bound_at, ~f=Id.is_implicit)
        )
        @ occurrences,
        ~init=[],
        ~f=(primes, occurrence) =>
        !occurrence.shadowed
        || Option.is_some(site_of(occurrence))
        || List.Assoc.mem(primes, binding(occurrence), ~equal=same_binding)
          ? primes
          : [
            (
              binding(occurrence),
              free_tag(
                TyVar.written(occurrence.var),
                List.map(primes, ~f=(((x, _), tag)) =>
                  TyVar.written(x) ++ tag
                ),
                "'",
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
      if (IdTagged.is_temp(node)) {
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
      /* Members are told apart by the ids of their names, and what a mention
         of one is made of has no ids. */
      |> members_as_vars
      |> map_term(~f_typ=f, ~f_label=f)
      |> uniquify_ids;
    /* A binder's id is a site only if the program holds it: not the
       temporary id, nor a builtin's, nor an implicit quantifier's. A repeated binder's site is that of the binder it repeats. */
    let site = id => {
      let id = Option.value(Id.Map.find(repeats, id), ~default=id);
      Option.some_if(
        !Id.equal(id, Id.invalid)
        && !Id.is_implicit(id)
        && !Id.Set.mem(minted^, id),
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
  | Path(_)
  | TypeMember(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | ProofOf(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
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
      | Path(_)
      | TypeMember(_)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Deferral
      | Label(_)
      | ProofOf(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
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

/* Whether a variable is used or bound in [ty], or may be: not looked at where it
   holds other terms. */
let names_vars: t => bool =
  somewhere(ty =>
    TermBase.holds_other_terms(ty)
    || (
      switch (term_of(ty)) {
      | Var(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_) => true
      /* No other form uses or binds one itself. */
      | _ => false
      }
    )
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
  let x =
    map(
      ~f_exp=(continue, exp) => continue(exp),
      ~f_typ=(_, ty) => members_as_vars(ty),
      ~f_tpat=(continue, tp) => continue(tp),
      x,
    );
  /* A type with no variable prints as it is, wherever it is. */
  let if_vars = (walk, continue, ty) =>
    names_vars(ty) ? walk(continue, ty) : ty;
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
            if_vars((continue, ty) => {
              Option.iter(var_of(ty), ~f=note);
              continue(ty);
            }),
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
  let flatten_tpat = (tp: TPat.t): list(TPat.t) =>
    switch (TPat.unwrap_parens(tp).term) {
    | Param(head, params) => [head, ...params]
    | Var(_)
    | Tuple(_)
    | Parens(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => TPat.binders_of(tp)
    };
  /* The type members a signature declares, as they are where it is used:
     their parameters are not among them. */
  let member_heads = (ty: t): list(TyVar.t) =>
    switch (term_of(ty)) {
    | Sig(s) =>
      Sig.items(s)
      |> List.filter_map(~f=(item: Sig.t) =>
           switch (item.term) {
           | SigType(_, tp, _) =>
             TPat.alias_head(tp) |> Option.map(~f=((x, _, _)) => x)
           | SigLet(_)
           | SigModule(_)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => None
           }
         )
    /* Only a signature declares members. */
    | _ => []
    };
  /* The type binders a type scopes over all of itself. */
  let typ_binders = (ty: t): list(TPat.t) =>
    switch (term_of(ty)) {
    | Rec(tp, _)
    | Poly(tp, _)
    | TypAbs(tp, _) => flatten_tpat(tp)
    | Sig(s) =>
      List.concat_map(Sig.items(s), ~f=(item: Sig.t) =>
        switch (item.term) {
        | SigType(_, tp, _) => flatten_tpat(tp)
        | SigLet(_)
        | SigModule(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => []
        }
      )
    | Var(_)
    | Path(_)
    | TypeMember(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | ProofOf(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_) => []
    };
  /* In an open signature the binder keeps its spelling but a mention
     can already be resolved to its declaration site. They must agree
     both when looking for free variables and when printing a use. */
  let member_sites = (~types_only=false, ty: t) =>
    switch (ty.term) {
    | Sig(Open(items)) =>
      List.filter_map(Sig.declarations(items), ~f=((item, decl)) =>
        types_only && !Sig.declares_type(item) ? None : decl
      )
    | _ => []
    };
  /* The type variables free in a node: those no binder in the node binds
     where they are used, as [map] walks a node of its sort. */
  let free_by = (map, node) => {
    let free = ref([]);
    let bound = ref([]);
    let under = (~members=[], binders: list(TPat.t), walk) => {
      let outside = bound^;
      bound :=
        List.concat_map(binders, ~f=flatten_tpat)
        |> List.filter_map(~f=TPat.tyvar_of_utpat)
        |> (xs => xs @ members @ bound^);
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
            if_vars((continue, ty) => {
              Option.iter(var_of(ty), ~f=y =>
                if (!List.mem(bound^, y, ~equal=TyVar.equal)) {
                  free := [y, ...free^];
                }
              );
              let members = List.map(member_sites(ty), ~f=snd);
              under(~members, typ_binders(ty), () => continue(ty));
            }),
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
      let same = (x, (y, site, _)) =>
        TyVar.equal(x, y) || Option.exists(site, ~f=TyVar.equal(x));
      let printed = x =>
        List.find(scoped^, ~f=same(x))
        |> Option.value_map(~default=TyVar.written(x), ~f=((_, _, name)) =>
             name
           );
      let free_of_typ =
        free_by((~f_exp, ~f_typ, ty) => map_term(~f_exp, ~f_typ, ty));
      let free_of_exp =
        free_by((~f_exp, ~f_typ, exp) =>
          TermBase.Exp.map_term(~f_exp, ~f_typ, exp)
        );
      let written_alike = (x, y) =>
        String.equal(TyVar.written(x), TyVar.written(y))
        && !TyVar.equal(x, y);
      /* The variables used in a signature that has a member written the
         same. */
      let behind_member = {
        let vars = List.dedup_and_sort(all, ~compare=TyVar.compare);
        let found = ref([]);
        let f_exp = (continue, exp) => continue(exp);
        let _ =
          map(
            ~f_exp,
            ~f_typ=
              past_ctrs(
                ~f_exp,
                ~f_tpat=(continue, tp) => continue(tp),
                if_vars((continue, ty) => {
                  let members =
                    List.filter(member_heads(ty), ~f=x =>
                      List.exists(vars, ~f=written_alike(x))
                    );
                  if (!List.is_empty(members)) {
                    found :=
                      List.filter(free_of_typ(ty), ~f=x =>
                        List.exists(members, ~f=written_alike(x))
                      )
                      @ found^;
                  };
                  continue(ty);
                }),
              ),
            ~f_tpat=(continue, tp) => continue(tp),
            x,
          );
        found^;
      };
      /* Walks a node where [binders] bind, [free] giving the variables
         free in it. A member of a signature, one of [members], prints as
         written: it is known by that name. Any other binder does too, unless
         it would capture a variable free in the node, which prints so already,
         or a member would capture one of its own, or a distinct sibling binder
         in [binders] shares its written name; then as apart. */
      let within =
          (~members=[], ~sites=[], binders: list(TPat.t), free, walk) => {
        let outside = scoped^;
        let bound_here =
          List.filter_map(
            List.concat_map(binders, ~f=flatten_tpat),
            ~f=TPat.tyvar_of_utpat,
          );
        let taken = ref([]);
        List.iter(
          bound_here,
          ~f=x => {
            let written = TyVar.written(x);
            let mem = List.mem(_, x, ~equal=TyVar.equal);
            let clashes_sibling = () =>
              Option.is_none(TyVar.as_written(x))
              && List.exists(bound_here, ~f=y =>
                   !TyVar.equal(x, y)
                   && String.equal(TyVar.written(y), written)
                 )
              || List.exists(taken^, ~f=((y, name)) =>
                   !TyVar.equal(x, y) && String.equal(name, written)
                 );
            let to_part = () =>
              mem(behind_member)
              || clashes_sibling()
              || List.exists(Lazy.force(free), ~f=y =>
                   String.equal(printed(y), written)
                 );
            let name = !mem(members) && to_part() ? apart(x) : written;
            taken := [(x, name), ...taken^];
            let site =
              mem(members)
                ? List.Assoc.find(sites, written, ~equal=String.equal) : None;
            scoped := [(x, site, name), ...scoped^];
          },
        );
        let walked = walk();
        scoped := outside;
        walked;
      };
      /* A use of [x] prints as its binder does, unless a member of a
         signature around it has that name: the use is then named apart
         from it, by a name nothing has, as a member keeps its own. */
      let used = x => {
        let name = printed(x);
        switch (
          List.find(scoped^, ~f=((_, _, name')) =>
            String.equal(name, name')
          )
        ) {
        | Some(binding) when !same(x, binding) => apart(x)
        | Some(_)
        | None => name
        };
      };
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
          past_ctrs(
            ~f_exp,
            ~f_tpat,
            if_vars((continue, ty) =>
              switch (var_of(ty)) {
              | Some(x) =>
                let (_, rewrap) = Annotated.unwrap(ty);
                continue((Var(TyVar.of_written(used(x))): term) |> rewrap);
              | None =>
                within(
                  ~members=member_heads(ty),
                  ~sites=member_sites(~types_only=true, ty),
                  typ_binders(ty),
                  lazy(free_of_typ(ty)),
                  () =>
                  continue(ty)
                )
              }
            ),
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

/* Beta-reduce the type-level application `fn(arg)` when `fn` is a type
   function (looking through parens and projectors, so a folded callee
   applies as a parenthesized one does). A multi-binder
   `abs a, b -> body` takes a `TypTuple` of matching arity in one step; a
   single binder takes `arg` as is. A type hole applied to arguments (`?(Int)`) is a hole, as
   an applied expression hole `?(1)` is: a hole may stand for a type
   function of any kind. None when `fn` is not a type function or the
   arity does not match (an ill-kinded application, which statics marks,
   stays stuck). An application with deferred slots (`T(String, _)`) is a
   type function of those slots, so it steps to that function
   (`TypDeferral.expand`) whatever its callee; and as a callee it applies
   as that function, so `Either(Int, _)(Bool)` steps to
   `Either(Int, Bool)`. */
let rec beta = (fn: t, arg: t): option(t) =>
  switch (term_of(fn)) {
  | Parens(fn)
  | Projector(_, fn) => beta(fn, arg)
  | Unknown(_) => Some(fn)
  | TypAbs(p, body) when !TypDeferral.has_deferral(arg) =>
    switch (TPat.binders_of(p), TypDeferral.slots(arg)) {
    | ([_], [arg]) => Some(subst(arg, p, body))
    | (binders, args) =>
      List.length(binders) == List.length(args)
        ? Some(subst_many(args, binders, body)) : None
    }
  | TypParamAp(f, a) when !TypDeferral.has_deferral(arg) =>
    Option.bind(
      TypDeferral.expand(~annotation=IdTagged.IdTag.temp(), f, a), ~f=abs =>
      beta(abs, arg)
    )
  | TypAbs(_)
  | TypParamAp(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) =>
    TypDeferral.expand(~annotation=IdTagged.IdTag.temp(), fn, arg)
  };

/* Whether [ty] is a written `abs`, or one applied to arguments. */
let rec headed_by_abs = (ty: t): bool =>
  switch (term_of(ty)) {
  | TypAbs(_) => true
  | Parens(ty)
  | Projector(_, ty)
  | TypParamAp(ty, _) => headed_by_abs(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) => false
  };

let has_written_application: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | TypParamAp(fn, _) => headed_by_abs(fn)
    /* No other form is an application. */
    | _ => false
    }
  );

/* Callee and arguments are reduced first and the result is not reduced
   again. That leaves no application of a written `abs` in a well-kinded
   type, as parameters have kind Type, so substituting for one applies
   nothing new; and it ends on an ill-kinded one, such as `abs x -> x(x)`
   applied to itself. */
let rec apply_written_abs = (ty: t): t =>
  has_written_application(ty) ? apply_written_abs_in(ty) : ty
and apply_written_abs_in = (ty: t): t =>
  map_term(
    ~f_typ=
      TypWalk.once((continue, ty) => {
        let (term, rewrap) = unwrap(ty);
        switch (term) {
        | TypParamAp(fn, arg) when headed_by_abs(fn) =>
          switch (TypDeferral.expand(~annotation=ty.annotation, fn, arg)) {
          /* `fn(String, _)` is `abs d -> fn(String, d)`, where nothing
             is deferred. */
          | Some(abs) => apply_written_abs(abs)
          | None =>
            let fn = apply_written_abs(fn);
            let arg = apply_written_abs(arg);
            beta(fn, arg)
            |> Option.value_map(
                 ~default=TypParamAp(fn, arg) |> rewrap,
                 ~f=also_called(names_of(ty)),
               );
          }
        /* An entry that takes no label shows none taken once reduced (map_entry,
           but with each part done once). */
        | Prod(entries) =>
          let done_ = continue(ty);
          switch (tuple_type(done_)) {
          | Entries(reduced) =>
            Prod(
              List.map2_exn(entries, reduced, ~f=entry =>
                closed_if(is_closed(entry))
              ),
            )
            |> rewrap
          /* Its parts are mapped, and it is what it was. */
          | MayBeTuple
          | NoTuple => done_
          };
        /* Terms as the user wrote them */
        | Unknown(Hole(MultiHole(_)))
        | ProofOf(_) => ty
        | Unknown(Hole(EmptyHole | Invalid(_)) | SynSwitch | Internal)
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Deferral
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | Path(_)
        | TypeMember(_) => continue(ty)
        };
      }),
    ty,
  );

/* How many parts of a type are shown, and how many times longer than what is
   held of it a type may be written out before it is cut to that. */
let max_shown = 200;
let max_unfolding = 4;

/* A multi-argument list `TypTuple` is part of its enclosing `TypParamAp`,
   not a type of its own: cutting it to a single `…` changes the arity. */
let is_arg_bundle = (ty: t): bool =>
  switch (term_of(ty)) {
  | TypTuple(_) => true
  | Unknown(_)
  | Path(_)
  | TypeMember(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | ProofOf(_)
  | Sig(_)
  | Var(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | ProdProjection(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | ProdExtension(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_) => false
  };

/* The types [ty] is made of, itself included, one object once, however often it
   is held, counted no further than [limit].

   What goes through a type below a growing call has to take each object once
   too. An argument that doubles at each step, `P((a, a))`, is one object more
   at each, and too much to walk through as a tree after a few. */
let size_up_to = (~parts=parts, limit: int, ty: t): int => {
  let count = ref(0);
  let seen = ObjectTable.create();
  let rec go = ty =>
    if (count^ < limit) {
      ObjectTable.find_or_add(
        seen,
        ty,
        () => {
          count := count^ + 1;
          List.iter(parts(ty), ~f=go);
        },
      );
    };
  go(ty);
  count^;
};

/* What [ty] is made of as it is shown. Parens and multi-argument bundles are
   neither a level nor a part, so that a type is cut the same with parens and
   without, and a multi-argument application keeps its arity. */
let rec shown_parts = (ty: t): list(t) =>
  List.concat_map(
    parts(ty),
    ~f=child => {
      let child = strip_wrappers(child);
      is_arg_bundle(child) ? shown_parts(child) : [child];
    },
  );

/* Whether [ty] has at most [limit] parts written out, at every place that holds
   one. Looks at no more than that many. */
let is_written_within = (limit: int, ty: t): bool => {
  let written = ref(0);
  let rec go = ty => {
    incr(written);
    written^ <= limit && List.for_all(shown_parts(ty), ~f=go);
  };
  go(strip_wrappers(ty));
};

/* How many levels of [ty] to show, if it is to be cut. */
let shown_levels = (ty: t): option(int) => {
  let ty = strip_wrappers(ty);
  let objects = () => size_up_to(~parts=shown_parts, Int.max_value, ty);
  if (is_written_within(max_shown, ty)
      || is_written_within(max_unfolding * objects(), ty)) {
    None;
  } else {
    /* Ends, as there are more than [max_shown] parts. */
    let rec levels = (n, written, level: list(t)) => {
      let written = written + List.length(level);
      written > max_shown
        ? n - 1
        : levels(n + 1, written, List.concat_map(level, ~f=shown_parts));
    };
    /* At least the form of the type itself. */
    Some(max(1, levels(0, 0, [ty])));
  };
};

let cut_mark = TyVar.of_written("…");

/* [ty] with [cut_mark] for what is made of parts below that many levels. */
let rec cut_below = (levels: int, ty: t): t => {
  let bare = strip_wrappers(ty);
  if (is_arg_bundle(bare)) {
    TypWalk.map_parts(cut_below(levels), ty);
  } else if (List.is_empty(parts(bare))) {
    ty;
  } else if (levels <= 0) {
    Var(cut_mark) |> temp;
  } else {
    let is_level = phys_equal(bare, ty);
    TypWalk.map_parts(cut_below(is_level ? levels - 1 : levels), ty);
  };
};

let fewest_levels = (tys: list(t)): option(int) =>
  List.filter_map(tys, ~f=shown_levels) |> List.min_elt(~compare=Int.compare);

let cut_outer = (~among: list(t)=[], ty: t): t =>
  switch (shown_levels(ty)) {
  | None => ty
  | Some(levels) =>
    let levels =
      Option.value_map(
        fewest_levels(among),
        ~default=levels,
        ~f=min(levels),
      );
    cut_below(levels, ty);
  };

/* Types nested inside non-type terms (Sig, ProofOf, MultiHole) are skipped by
   parts/cut_below; cut them too once the outer type itself is small. */
let cut_nested_terms = (ty: t): t =>
  TermBase.holds_other_terms(ty)
    ? map_term(
        ~f_typ=
          (continue, t) => {
            let t = phys_equal(t, ty) ? t : cut_outer(t);
            TermBase.holds_other_terms(t) ? continue(t) : t;
          },
        ty,
      )
    : ty;

let cut_to_show = (~among: list(t)=[], ty: t): t =>
  cut_outer(~among, ty) |> cut_nested_terms;

/* A fold is how the editor shows a written type: a type shown in the
   inspector or a message is the one it hides (#2177). */
let as_displayed = (ty: t): t => ty |> forget_projectors |> apply_written_abs;

/* Put in the form they are displayed in first, as applying can put a variable
   under a binder that shadows it, and repeats nodes, each copy of which is to
   have ids of its own. */
let show_vars_in =
    (~ctx: option(Ctx.t)=?, tys: list(t)): (t => (t, Id.Map.t(shown_var))) => {
  let among = List.map(tys, ~f=as_displayed);
  let show =
    show_vars_in_applied(~ctx?, List.map(among, ~f=cut_to_show(~among)));
  ty => show(cut_to_show(~among, as_displayed(ty)));
};

/* What a type application is of, under all its arguments, and these, the first
   given first: `T` and `[(a, b), c]` for `T(a, b)(c)`. Argument groups stay
   whole, as each is a beta step of its own. A type that is no application is its
   own head. Parentheses and folds around a callee are looked through. */
let head_and_args = (ty: t): (t, list(t)) => {
  let rec go = (ty, args) =>
    switch (term_of(ty)) {
    | TypParamAp(fn, arg) => go(fn, [arg, ...args])
    | Parens(ty)
    | Projector(_, ty) => go(ty, args)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypTuple(_)
    | Sig(_)
    | Path(_)
    | TypeMember(_) => (ty, args)
    };
  go(ty, []);
};
let callee = (ty: t): t => fst(head_and_args(ty));

/* A recursive type, or a recursive family at arguments. */
type recursive_spine = {
  head: t,
  binder: TPat.t,
  body: t,
  args: list(t),
};

let recursive_spine = (ty: t): option(recursive_spine) => {
  let (head, args) = head_and_args(ty);
  switch (term_of(head)) {
  /* Deferred slots make a type function, not a family instance. */
  | Rec(binder, body) when !List.exists(args, ~f=TypDeferral.has_deferral) =>
    Some({
      head,
      binder,
      body,
      args,
    })
  /* Only a recursive type is one, applied or not. */
  | _ => None
  };
};

let recursive_head = ty => Option.map(recursive_spine(ty), ~f=s => s.head);

let recursive_binder = ty =>
  Option.map(recursive_spine(ty), ~f=s => s.binder);

let fast_equal = Equality.semantic.typ;
let fast_equal_with_annotations = Equality.semantic_with_annotations.typ;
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

[@deriving show({ with_path: false })]
type alias_def =
  | Plain
  | Recursive(t);

let type_function = (params: list(TPat.t), body: t): t =>
  switch (params) {
  | [] => body
  | [param] => TypAbs(param, body) |> temp
  | [_, ..._] => TypAbs(TPat.fresh(Tuple(params)), body) |> temp
  };

let recursive_def = (tpat: TPat.t, def: t): alias_def =>
  switch (TPat.tyvar_of_utpat(tpat)) {
  | Some(name) when List.exists(free_vars(def), ~f=TyVar.equal(name)) =>
    Recursive(Rec(tpat, def) |> temp)
  | Some(_)
  | None => Plain
  };

/* The normal forms [normalize] has found, by the type object: what a name
   stands for is one object, and so is an argument wherever it was put. Each is
   normalized once, and its normal form is one object in the result. Written out
   at each use, records of records grow past all use. Found where applications
   are [reduced], and where they are [kept]. Names are looked for from the
   start, and other types after some [steps], as most are small, and gone
   through in less than it takes to keep anything.

   Two applications of one name are two objects, though what they are applied to
   is written alike: `type P2(a) = (P1(a), P1(a))`. So what one gives is found
   again by the normal form of its function, which is one object, and by how
   that of its argument is written ([applied]). Else each name in such a chain
   would write the one before it out twice.

   VALID in one ctx, for one [expand]. A binder on the way adds an abstract
   variable to ctx, which changes nothing for a type without its name. Where it
   has the name of an alias, as that of the alias's own definition has, the
   alias means the variable there, and a type with that name in it has another
   normal form (TypWalk.under). Any other name was not bound before, and means
   the variable outside as inside. */
type normal_forms = {
  /* Whether every name is expanded, as where an entry is taken
     (pick_entries), which then keeps what it finds here too. */
  all_names: bool,
  steps: ref(int),
  reduced: TypWalk.visits(t),
  kept: TypWalk.visits(t),
  applied: ObjectTable.t(t, Hashtbl.t(TypHash.t, list(applied))),
  /* A normal form with each list of names it was given, so that this is one
     object too.

     VALID for good: it depends on the two alone. */
  named: ObjectTable.t(t, list((list(IdTagged.IdTag.called), t))),
  /* How often a type was nested past the limit on the way, and came back as it
     is, or one around such a type was found again. What is found while this
     grows is no normal form. It is kept apart, for one call only (for_one_call):
     from another place, the limit is further down. */
  cuts: ref(int),
  cut_reduced: TypWalk.visits(t),
  cut_kept: TypWalk.visits(t),
}
and applied = {
  arg: t,
  given: t,
  is_cut: bool,
};
let steps_to_keep = 50;
let new_normal_forms = (~all_names=true, ()): normal_forms => {
  all_names,
  steps: ref(0),
  reduced: TypWalk.visits(),
  kept: TypWalk.visits(),
  applied: ObjectTable.create(),
  named: ObjectTable.create(),
  cuts: ref(0),
  cut_reduced: TypWalk.visits(),
  cut_kept: TypWalk.visits(),
};

/* Those to pass on in one call, of [forms] that outlive it. Applications are
   found again by the hash of their arguments, which nothing drops, so they are
   kept for one call too. */
let for_one_call = (forms: normal_forms): normal_forms => {
  ...forms,
  applied: ObjectTable.create(),
  cuts: ref(0),
  cut_reduced: TypWalk.visits(),
  cut_kept: TypWalk.visits(),
};

/* In the scope of a binder of these names. */
let under_names = (names: list(TyVar.t), forms: normal_forms): normal_forms => {
  ...forms,
  reduced: TypWalk.under(names, forms.reduced),
  kept: TypWalk.under(names, forms.kept),
  applied: ObjectTable.create(),
  cut_reduced: TypWalk.under(names, forms.cut_reduced),
  cut_kept: TypWalk.under(names, forms.cut_kept),
};

/* Where the normal form of [ty] is kept. */
let forms_for = (~forms: normal_forms, ~apply: bool, ty: t) =>
  TypWalk.table_for([ty], apply ? forms.reduced : forms.kept);

/* [normal], a normal form, called [names] too. */
let normal_called =
    (~forms, ~apply, names: list(IdTagged.IdTag.called), normal: t): t =>
  switch (names) {
  | [] => normal
  | [_, ..._] =>
    let same_names =
      List.equal((a: IdTagged.IdTag.called, b: IdTagged.IdTag.called) =>
        fast_equal(a.name, b.name) && List.equal(phys_equal, a.args, b.args)
      );
    let known =
      ObjectTable.find(forms.named, normal) |> Option.value(~default=[]);
    switch (List.Assoc.find(known, names, ~equal=same_names)) {
    | Some(named) => named
    | None =>
      let named = also_called(names, normal);
      ObjectTable.set(forms.named, normal, [(names, named), ...known]);
      /* A type around a cut is not a normal form for another call. */
      if (forms.cuts^ == 0) {
        ObjectTable.set(forms_for(~forms, ~apply, named), named, named);
      };
      named;
    };
  };

/* Whether [ty] has a projection or an extension in it, or an application, which
   can reduce to one. */
let may_project: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | ProdProjection(_)
    | ProdExtension(_)
    | TypParamAp(_) => true
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | TypTuple(_)
    | ProofOf(_)
    | Sig(_)
    | Path(_)
    | TypeMember(_) => false
    }
  );

let members_of = ty =>
  switch (term_of(ty)) {
  | Sig(s) => resolved_members(s)
  /* Only a signature has members. */
  | _ => []
  };

/* What a projection takes from a type (projection). [Blocked]: nothing yet, as
   there is an application in the way that was to be left as it is. */
type projected =
  | Hidden(list(TPat.t))
  | Projected(t)
  | Blocked
  | Nothing;

/* What a name stands for, past every name on the way. As in
   weak_head_normalize, names in a raw ctx can stand for each other. */
let rec without_names = (~fuel=1000, ctx: Ctx.t, ty: t): t =>
  switch (var_of(ty)) {
  | Some(x) when fuel > 0 =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(ty) => without_names(~fuel=fuel - 1, ctx, strip_wrappers(ty))
    | None => ty
    }
  | Some(_)
  | None => ty
  };

/* A name or a path as written (`T`, `M.T`), for what it stands for to be called
   by; None for any other type. */
let rec name_of = (ty: t): option(t) =>
  switch (term_of(ty)) {
  | Var(x) => Some(Var(x) |> temp)
  | Parens(ty)
  | Projector(_, ty) => name_of(ty)
  | ProdProjection(
      { term: TypParamAp(_) | Path(Instantiate(_)), _ } as call,
      { term: Label(label), _ },
    ) =>
    Some(project(call, [label]))
  | ProdProjection(ty, { term: Label(label), _ }) =>
    name_of(ty) |> Option.map(~f=ty => project(ty, [label]))
  /* A member of a type written out, or by where it is in a signature, has no
     name that could be shown further out. */
  | _ => None
  };

/* A direct alias keeps its written path, for the name of the type.
   In a compound definition, use the shared definitions of visible
   siblings. Only references to hidden siblings still need an owner.
   The pattern view needs just the one declared sum. */
let definition_at = (~patterns=false, path, s, name) =>
  switch (Map.find(member_index(s).types, name)) {
  | Some(Visible(def)) when !patterns =>
    let read = read_at(path, s, ~lookup=Sig.find_type_def(_, name));
    let written = read(def);
    if (!has_member_ref(def) || Option.is_some(name_of(written))) {
      Some(written);
    } else {
      Sig.find_type_def(resolved_members(s), name) |> Option.map(~f=read);
    };
  | Some(Hidden(_, Some(def))) when patterns =>
    Some(read_at(path, s, ~lookup=Sig.patterns(_, name), def))
  | Some(Visible(_) | Hidden(_))
  | None => None
  };

let rec canonical_path = (ctx: Ctx.t, path: t): t => {
  let (term, rewrap) = unwrap(path);
  switch (term) {
  | Parens(path)
  | Projector(_, path) => canonical_path(ctx, path)
  | TypParamAp(fn, arg) =>
    rewrap(TypParamAp(canonical_path(ctx, fn), canonical_path(ctx, arg)))
  | Path(Instantiate(fn, t)) =>
    rewrap(Path(Instantiate(canonical_path(ctx, fn), t)))
  | Path(Narrow(p, _)) => canonical_path(ctx, p)
  | Var(x) =>
    Ctx.lookup_var_named(ctx, x)
    |> Option.bind(~f=(entry: Ctx.var_entry) => entry.stands_for)
    |> Option.value(~default=path)
  | ProdProjection(left, label) =>
    let canonical = canonical_path(ctx, left);
    let path =
      phys_equal(canonical, left)
        ? path : ProdProjection(canonical, label) |> rewrap;
    switch (path_of(path)) {
    | Some((root, labels)) =>
      Ctx.lookup_var_named(ctx, root)
      |> Option.bind(~f=(entry: Ctx.var_entry) =>
           List.Assoc.find(
             entry.member_aliases,
             labels,
             ~equal=List.equal(String.equal),
           )
         )
      |> Option.value(~default=path)
    | None => path
    };
  /* No other form is a path. */
  | _ => path
  };
};

/* What a type is called that is written as [name] where ctx is in scope: that,
   and the path that stays where another name of the module ends. */
let called_by = (ctx: Ctx.t, name: t): list(IdTagged.IdTag.called) => {
  let canonical = canonical_path(ctx, name);
  List.map(
    phys_equal(canonical, name) ? [name] : [name, canonical], ~f=name =>
    {
      IdTagged.IdTag.name,
      args: [],
    }
  );
};

let arrow_of_head = ty =>
  switch (term_of(strip_wrappers(ty))) {
  | Arrow(ty_in, ty_out) => Some((ty_in, ty_out))
  | Unknown(SynSwitch) =>
    Some((Unknown(SynSwitch) |> temp, Unknown(SynSwitch) |> temp))
  /* No other head has the form of an arrow type. */
  | _ => None
  };

let poly_of_head = ty =>
  switch (term_of(strip_wrappers(ty))) {
  | Poly(t, ty) => Some((Some(t), ty))
  | Unknown(SynSwitch) => Some((None, Unknown(SynSwitch) |> temp))
  /* No other head has the form of a polymorphic type. */
  | _ => None
  };

/* Both expression checking and value paths instantiate a poly at the
   written argument group. An unnamed binder accepts any arity. On
   mismatch only the checker needs the binders, to cast the recovery. */
let instantiate_poly = (binder, body, arg) =>
  switch (binder) {
  | None => Ok(body)
  | Some(tp) when TPat.binds_any_number(tp) => Ok(body)
  | Some(tp) =>
    let binders = TPat.binders_of(tp);
    let args = TypDeferral.slots(arg);
    let actual = List.length(args);
    List.length(binders) == actual
      ? Ok(subst_many(args, binders, body)) : Error((binders, actual));
  };

let rec weak_head_normalize =
        (
          ~rec_counter=0,
          ~apply=true,
          ~recursive_names=false,
          ~on_variable=ignore,
          /* The normal forms found so far, in ctx, for those that taking an
             entry needs. */
          ~forms: option(normal_forms)=?,
          ctx: Ctx.t,
          ty: t,
        )
        : t => {
  let go = ty =>
    weak_head_normalize(
      ~rec_counter=rec_counter + 1,
      ~apply,
      ~recursive_names,
      ~on_variable,
      ~forms?,
      ctx,
      ty,
    );
  /* What entries are taken from, by its name if it is recursive, which then
     stands for it in them. */
  let operand = ty =>
    weak_head_normalize(
      ~rec_counter=rec_counter + 1,
      ~apply,
      ~recursive_names=true,
      ~on_variable,
      ~forms?,
      ctx,
      ty,
    );
  switch (term_of(ty)) {
  /* Out of fuel the type comes back unreduced. Statics binds aliases so
     they form no cycles: a definition is resolved where it is written, so
     it names only older bindings, each by its site, or its own rec type
     (bind_tvar). This caps contexts built with raw Ctx.extend_alias,
     as builtins and tests do, and types nested past the cap. */
  | _ when rec_counter > 1000 => ty
  | Parens(t)
  | Projector(_, t) => go(t)
  /* All the names on the way to one type have that type's head, so it is found
     once for all of them. */
  | Var(_) when recursive_names =>
    let head = weak_head_normalize(~on_variable, ~forms?, ctx, ty);
    switch (recursive_spine(head)) {
    | Some({ args: [], _ }) => ty
    | None when apply => head
    | Some({ args: [_, ..._], _ })
    | None =>
      let definition = without_names(ctx, ty);
      Option.is_some(var_of(definition)) ? definition : go(definition);
    };
  | Var(x) =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(ty) => go(ty)
    | None => ty
    }
  | TypParamAp(_) when !apply => ty
  | TypParamAp(fn, arg) =>
    let (_, rewrap) = unwrap(ty);
    let fn_whnf = go(fn);
    /* `T(String, _)` is the type function `abs d -> T(String, d)`, a weak
       head normal form, kept over its callee as written. A hole applied
       to arguments, deferred or not, is a hole (`beta`). */
    let expansion =
      switch (term_of(fn_whnf)) {
      | Unknown(_) => None
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | Sum(_)
      | Prod(_)
      | Deferral
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_)
      | Path(_)
      | TypeMember(_) =>
        TypDeferral.expand(~annotation=ty.annotation, fn, arg)
      };
    switch (expansion) {
    | Some(abs) => abs
    | None =>
      switch (beta(fn_whnf, arg)) {
      | Some(ty) => go(ty)
      /* Stuck, or a recursive family at an argument: that is a normal
         form, peered into one step at a time by `unfold`. */
      | None => TypParamAp(fn_whnf, arg) |> rewrap
      }
    };
  | ProdProjection(left, label) =>
    let (_, rewrap) = unwrap(left);
    let projected =
      switch (Label.name(label)) {
      | Some(l) =>
        projection(~rec_counter, ~apply, ~on_variable, ~forms?, ctx, left, l)
      /* A hole names nothing. It would be better to do this via a more
         direct error recovery mechanism in statics. */
      | None => Nothing
      };
    switch (projected) {
    | Projected(definition) =>
      let head = go(definition);
      switch (term_of(head), name_of(ty)) {
      /* Unfolded, it has itself in it, which goes by this name then. */
      | (Rec(_), Some(name)) when List.is_empty(IdTagged.called(head)) =>
        also_called(called_by(ctx, name), head)
      /* Any other type is only what it is defined as. */
      | _ => head
      };
    | Hidden(_) =>
      switch (long_path_root(left)) {
      | Some(root)
          when
            Option.is_some(Ctx.lookup_var_named(ctx, root))
            && List.for_all(free_vars(left), ~f=is_bound(ctx)) => ty
      | _ => Unknown(Internal) |> rewrap
      }
    | Blocked => ty
    | Nothing => Unknown(Internal) |> rewrap
    };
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

    let (t1, t2) = (operand(t1), operand(t2));
    let product =
      pick_entries(~on_variable, ~forms?, ctx, ~pick=ty =>
        switch (term_of(ty)) {
        | Prod(_) => Some(ty)
        /* Only a tuple type has entries. */
        | _ => None
        }
      );
    switch (term_of(t1), term_of(t2)) {
    | (TypParamAp(_) | ProdProjection(_) | ProdExtension(_), _)
    | (_, TypParamAp(_) | ProdProjection(_) | ProdExtension(_)) when !apply => ty
    /* Both are reduced to their heads: whatever these are, product finds the
       entries. */
    | _ =>
      switch (
        Option.map(product(t1), ~f=term_of),
        Option.map(product(t2), ~f=term_of),
      ) {
      | (Some(Prod(tys1)), Some(Prod(tys2))) =>
        product_extension(tys1, tys2)
        |> Option.value_map(~default=Unknown(Internal): term, ~f=term_of)
        |> rewrap
      /* Only products extend each other. It would be better to do this via a
         more direct error recovery mechanism in statics. */
      | _ => Unknown(Internal) |> rewrap
      }
    };
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | ProofOf(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) => ty
  };
}
/* What the projection of [label] from [left] is: from a module or a signature
   its type member of that name, and from a tuple type the entry. [on_variable]
   and [forms] are as in [pick_entries]. */
and projection =
    (
      ~rec_counter=0,
      ~apply=true,
      ~on_variable=ignore,
      ~forms: option(normal_forms)=?,
      ctx: Ctx.t,
      left: t,
      label: string,
    )
    : projected =>
  switch (
    projected_from(~rec_counter, ~apply, ~on_variable, ~forms?, ctx, left)
  ) {
  | Projected(ty) =>
    project_named(
      ~rec_counter,
      ~apply,
      ~on_variable,
      ~forms?,
      ~within_path=false,
      ~path=left,
      ctx,
      ty,
      label,
    )
  | (Hidden(_) | Blocked | Nothing) as other => other
  }
/* The type a projection from [left] takes from: that of the module it names,
   if it names one, or else the type it is. A name is whichever of a type and a
   value was bound later, and a value that is no module has no types in it, so
   `m.x` is none. Further on, a label (`P` in `M.P.T`) is a module's or, if
   there is none, a type's. */
and projected_from =
    (
      ~rec_counter=0,
      ~apply=true,
      ~on_variable=ignore,
      ~forms: option(normal_forms)=?,
      ctx: Ctx.t,
      left: t,
    )
    : projected => {
  let from = projected_from(~rec_counter, ~apply, ~on_variable, ~forms?, ctx);
  switch (term_of(left)) {
  | Parens(left)
  | Projector(_, left) => from(left)
  | Var(x) =>
    switch (Ctx.newest_tvar_or_var(ctx, x)) {
    | Some(`Var({ typ, _ })) =>
      is_module(ctx, typ) ? Projected(typ) : Nothing
    | Some(`TVar(_))
    | None => Projected(left)
    }
  | TypParamAp(_)
  | Path(Instantiate(_)) when may_be_value_call(ctx, left) =>
    Option.value_map(
      value_path_type(ctx, left), ~default=Projected(left), ~f=t =>
      Projected(t)
    )
  | ProdProjection(path, { term: Label(label), _ }) =>
    switch (from(path)) {
    | Projected(ty) =>
      project_named(
        ~rec_counter,
        ~apply,
        ~on_variable,
        ~forms?,
        ~within_path=true,
        ~path,
        ctx,
        ty,
        label,
      )
    | (Hidden(_) | Blocked | Nothing) as other => other
    }
  /* Any other form is a type, and no path. */
  | _ => Projected(left)
  };
}
/* Follow the declared result. Argument checking belongs to the ordinary
   expression checker, and no binding for a value parameter is introduced. */
and value_path_type = (ctx, p: t): option(t) => {
  let head = f =>
    Option.bind(value_path_type(ctx, f), ~f=ty =>
      pick_entries(ctx, ~pick=ty => Some(ty), ty)
    );
  switch (term_of(p)) {
  | Var(x) => Option.map(Ctx.lookup_var_named(ctx, x), ~f=v => v.typ)
  | Parens(p)
  | Projector(_, p) => value_path_type(ctx, p)
  | Path(Literal(a)) => Some(temp(Atom(Atom.cls_of_t(a))))
  | Path(Narrow(_, s)) => Some(s)
  | ProdProjection(m, { term: Label(l), _ }) =>
    switch (head(m)) {
    | Some({ term: Sig(s), _ }) =>
      let (_, find_value) = value_members(~self=m, s);
      find_value(l);
    /* Only a signature has module members. */
    | Some(_)
    | None => None
    }
  | TypParamAp(f, _) =>
    Option.bind(head(f), ~f=arrow_of_head) |> Option.map(~f=snd)
  | Path(Instantiate(f, arg)) =>
    let* ty = head(f);
    let* (binder, body) = poly_of_head(ty);
    Result.ok(instantiate_poly(binder, body, arg));
  /* A type or an unfinished selection cannot name a value. */
  | _ => None
  };
}
and project_named =
    (
      ~rec_counter,
      ~apply,
      ~on_variable,
      ~forms: option(normal_forms)=?,
      ~within_path,
      ~path,
      ctx: Ctx.t,
      ty: t,
      label: string,
    )
    : projected => {
  /* By its name if it is recursive, which then stands for it in the entry. */
  let named =
    weak_head_normalize(
      ~rec_counter=rec_counter + 1,
      ~apply,
      ~recursive_names=true,
      ~on_variable,
      ~forms?,
      ctx,
      ty,
    );
  switch (term_of(named)) {
  /* An application left as it is blocks the projections from it. */
  | TypParamAp(_)
  | ProdProjection(_)
  | ProdExtension(_) when !apply => Blocked
  /* Any other head has what is picked from it, or does not. */
  | _ =>
    let hidden = ref(None);
    let pick = ty =>
      switch (term_of(ty)) {
      | Prod(entries) => project_type(entries, label)
      | Sig(s) =>
        let inner_module =
          within_path
            ? Sig.find_value(members_of(ty), label)
              |> Option.filter(~f=is_module(ctx))
            : None;
        hidden :=
          (
            switch (Map.find(member_index(s).types, label)) {
            | Some(Hidden(params, _)) => Some(params)
            | Some(Visible(_))
            | None => None
            }
          );
        Option.first_some(inner_module, definition_at(path, s, label));
      /* Nothing else has entries or members. */
      | _ => None
      };
    switch (pick_entries(~on_variable, ~forms?, ctx, ~pick, named)) {
    | Some(ty) => Projected(ty)
    | None => Option.value_map(hidden^, ~default=Nothing, ~f=ps => Hidden(ps))
    };
  };
}
/* Whether a value of type [ty] is a module: whether its type is a signature. */
and is_module = (ctx: Ctx.t, ty: t): bool =>
  pick_entries(
    ctx,
    ~pick=
      ty =>
        switch (term_of(ty)) {
        | Sig(_) => Some(ty)
        /* A tuple is no module, nor is anything else. */
        | _ => None
        },
    ty,
  )
  |> Option.is_some
/* A recursive type, or a recursive family at arguments, as it is defined: its
   body at the arguments, reduced to its head. The type's own name is abstract
   there, bound in the ctx returned, as the variable returned. */
and definition =
    (
      ~on_variable=ignore,
      ctx: Ctx.t,
      { binder, body, args, _ }: recursive_spine,
    )
    : (Ctx.t, TPat.t, t) => {
  /* The arguments are outside the binder's scope and may mention its name, as
     in `C(C(Int))`, so it is renamed apart from them. */
  let (tp, body) =
    switch (args, TPat.tyvar_of_utpat(binder)) {
    | ([_, ..._], Some(name)) =>
      let free =
        List.concat_map([body, ...args], ~f=mentioned_vars(~bound=[]));
      let fresh =
        TyVar.fresh(
          ~taken=
            x => is_bound(ctx, x) || List.mem(free, x, ~equal=TyVar.equal),
          name,
        );
      (
        TPat.rename(fresh, binder),
        subst(Var(fresh) |> temp, binder, body),
      );
    | ([], _)
    | (_, None) => (binder, body)
    };
  let (ctx, tp, body) = under_binder(ctx, tp, body);
  let applied =
    List.fold(args, ~init=body, ~f=(fn, arg) => TypParamAp(fn, arg) |> temp);
  (ctx, tp, weak_head_normalize(~on_variable, ctx, applied));
}
/* What [pick] takes from what [ty] is defined as: a tuple type's entries, or a
   signature's members; None if it finds none. A recursive type's are those of
   its definition, with the type itself for its name.

   INVARIANT: reducing ends, although here it goes through recursion. A
   projection from a type inside its own definition is from a variable, and
   unknown: were it unfolded, `type T = (a = (T.a, T.a))` would have no normal
   form. So an entry that could hold such a projection is normalized while the
   name is still abstract; no other needs it, and keeps its names.

   [on_variable] is called if nothing is found as a type variable stands for the
   type, so that it can still come to be known. */
and pick_entries =
    (
      ~on_variable=ignore,
      ~forms: option(normal_forms)=?,
      ctx: Ctx.t,
      ~pick: t => option(t),
      named: t,
    )
    : option(t) => {
  let ty = weak_head_normalize(~on_variable, ~forms?, ctx, named);
  switch (recursive_spine(ty)) {
  | None =>
    if (Option.is_some(var_of(callee(ty)))) {
      on_variable();
    };
    pick(ty);
  | Some(spine) =>
    let (ctx, tp, ty) = definition(~on_variable, ctx, spine);
    let own = TPat.tyvars_of(tp);
    let forms = Option.map(forms, ~f=under_names(own));
    let+ picked = pick_entries(~on_variable, ~forms?, ctx, ~pick, ty);
    let has_own = List.exists(~f=List.mem(own, ~equal=TyVar.equal));
    let to_normalize = picked =>
      has_own(free_vars(picked)) && may_project(picked);
    let picked =
      if (to_normalize(picked)) {
        /* Its head first, which can leave little to go through: `?`, for
           `type T(a) = (x = Drop(a, T(a)))`. */
        let picked = weak_head_normalize(~on_variable, ~forms?, ctx, picked);
        if (to_normalize(picked)) {
          if (List.exists(free_vars(picked), ~f=x =>
                !List.mem(own, x, ~equal=TyVar.equal)
                && !Ctx.is_alias(ctx, x)
              )) {
            on_variable();
          };
          /* Entries within entries come here each time. So what is found is kept
             from the start, and with what was found around it. */
          let forms = Option.value(forms, ~default=new_normal_forms());
          forms.steps := max(forms.steps^, steps_to_keep);
          normalize(~forms, ctx, picked);
        } else {
          picked;
        };
      } else {
        picked;
      };
    has_own(mentioned_vars(picked))
      ? subst(callee(named), tp, picked) : picked;
  };
}
and normalize =
    (
      ~rec_counter=0,
      ~expand=_ => true,
      ~apply=true,
      ~forms=new_normal_forms(),
      ctx: Ctx.t,
      ty: t,
    )
    : t =>
  switch (term_of(ty)) {
  | Prod(_)
  | Sum(_)
  | Arrow(_)
  | TypParamAp(_)
  | TypTuple(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | Sig(_) =>
    incr(forms.steps);
    incr(TypWalk.work);
    forms.steps^ < steps_to_keep
      ? normalize_term(~rec_counter, ~expand, ~apply, ~forms, ctx, ty)
      : normalize_kept(~rec_counter, ~expand, ~apply, ~forms, ctx, ty);
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | ProofOf(_)
  | Path(_)
  | TypeMember(_) =>
    normalize_term(~rec_counter, ~expand, ~apply, ~forms, ctx, ty)
  }
/* The normal form of [ty], or what the limit leaves of it, found once. */
and normalize_kept =
    (~rec_counter, ~expand, ~apply, ~forms, ctx: Ctx.t, ty: t): t => {
  let table = forms_for(~forms, ~apply, ty);
  let cut_table = () =>
    TypWalk.table_for([ty], apply ? forms.cut_reduced : forms.cut_kept);
  let before = forms.cuts^;
  switch (ObjectTable.find(table, ty)) {
  | Some(normal) => normal
  | None =>
    switch (before > 0 ? ObjectTable.find(cut_table(), ty) : None) {
    | Some(cut) =>
      incr(forms.cuts);
      cut;
    | None =>
      let normal =
        normalize_term(~rec_counter, ~expand, ~apply, ~forms, ctx, ty);
      let table = forms.cuts^ == before ? table : cut_table();
      ObjectTable.set(table, ty, normal);
      ObjectTable.set(table, normal, normal);
      normal;
    }
  };
}
/* [arg], which the normal form [fn] is applied to, with what [fn] uses of it
   normalized. An argument that it discards can be far larger than what is left,
   and is not looked at. One that it uses is normalized before it is put in, or
   it would be again in each place. */
and normalize_used = (~normalize_arg: t => t, fn: t, arg: t): t => {
  let slots = TypDeferral.slots(arg);
  switch (term_of(fn)) {
  | TypAbs(p, body)
      when List.length(TPat.binders_of(p)) == List.length(slots) =>
    let free = free_vars(body);
    let is_used = binder =>
      Option.exists(
        TPat.tyvar_of_utpat(binder),
        ~f=List.mem(free, ~equal=TyVar.equal),
      );
    let normalized =
      List.map2_exn(TPat.binders_of(p), slots, ~f=(binder, slot) =>
        is_used(binder) ? normalize_arg(slot) : slot
      );
    switch (normalized) {
    | [slot] => slot
    | slots =>
      let (_, rewrap) = unwrap(arg);
      TypTuple(slots) |> rewrap;
    };
  /* A hole discards whatever it is applied to (beta). */
  | Unknown(_) => arg
  | TypAbs(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_)
  | Sig(_) => normalize_arg(arg)
  };
}
/* What the application of [t1], a normal form, to [t2], one but for what [t1]
   discards of it (normalize_used), gives, found once. */
and applied_once =
    (~forms, t1: t, t2: t, give: unit => option(t)): option(t) =>
  switch (TypHash.hash(t2)) {
  /* It has an expression in it. */
  | None => give()
  | Some(key) =>
    let of_fn =
      switch (ObjectTable.find(forms.applied, t1)) {
      | Some(table) => table
      | None =>
        let table = Hashtbl.Poly.create();
        ObjectTable.set(forms.applied, t1, table);
        table;
      };
    let found = Hashtbl.find(of_fn, key) |> Option.value(~default=[]);
    /* The hash does not tell how a `?` came about, nor by which names the
       argument was written, which what is given has in it. */
    switch (
      List.find(found, ~f=({ arg, _ }) => equal_with_annotations(arg, t2))
    ) {
    | Some({ given, is_cut, _ }) =>
      if (is_cut) {
        incr(forms.cuts);
      };
      Some(given);
    | None =>
      let before = forms.cuts^;
      let given = give();
      Option.iter(
        given,
        ~f=given => {
          let is_cut = forms.cuts^ > before;
          Hashtbl.set(
            of_fn,
            ~key,
            ~data=[
              {
                arg: t2,
                given,
                is_cut,
              },
              ...found,
            ],
          );
        },
      );
      given;
    };
  }
and normalize_term =
    (~rec_counter, ~expand, ~apply, ~forms, ctx: Ctx.t, ty: t): t => {
  let normalize_naming = normalize(~rec_counter=rec_counter + 1, ~expand);
  let normalize_with = normalize_naming(~forms);
  let normalize = normalize_with(~apply);
  let shared = forms.all_names ? Some(forms) : None;
  /* The body of a binder [tp]. */
  let under = (ctx, tp, body) => {
    let (ctx', tp', body) = under_binder(ctx, tp, body);
    let forms =
      switch (List.filter(TPat.tyvars_of(tp'), ~f=is_bound(ctx))) {
      | [] => forms
      | names => under_names(names, forms)
      };
    (tp', normalize_naming(~forms, ~apply, ctx', body));
  };
  let (term, rewrap) = unwrap(ty);
  /* What [ty] stands for, called what [ty] is, and [ty] itself if it is a
     name. */
  let named = (~by=[], normal) =>
    normal_called(~forms, ~apply, IdTagged.called(ty) @ by, normal);
  let by_itself = () =>
    name_of(ty) |> Option.value_map(~default=[], ~f=called_by(ctx));
  switch (term) {
  /* as in weak_head_normalize */
  | _ when rec_counter > 1000 =>
    incr(forms.cuts);
    ty;
  | Var(x) when expand(x) =>
    switch (Ctx.lookup_alias(ctx, x)) {
    | Some(definition) =>
      normalize_kept(
        ~rec_counter=rec_counter + 1,
        ~expand,
        ~apply,
        ~forms,
        ctx,
        definition,
      )
      |> named(~by=by_itself())
    | None => ty
    }
  | Var(_) => ty
  /* Held (ill_kinded), so its names leave their scope as others do */
  | Unknown(Hole(MultiHole([Typ(ty)]))) =>
    Unknown(Hole(MultiHole([Typ(normalize(ctx, ty))]))) |> rewrap
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Path(_)
  | TypeMember(_) => ty
  | Parens(t)
  | Projector(_, t) => normalize(ctx, t)
  | List(t) => List(normalize(ctx, t)) |> rewrap
  | TypParamAp(t1, t2) =>
    /* With `expand` off for the callee's alias, `Option(Int)` stays
       compact; a recursive family's application is left as is.
       `T(String, _)` normalizes as `abs d -> T(String, d)` (`beta`).
       Reduced within even when it is itself kept: what the arguments
       discard or repeat would otherwise pile up in each type built on it. */
    let t1 = normalize_with(~apply=true, ctx, t1);
    let normalize_arg = normalize_with(~apply=true, ctx);
    let t2 =
      apply ? normalize_used(~normalize_arg, t1, t2) : normalize_arg(t2);
    let applied =
      List.map(IdTagged.called(t1), ~f=({ args, _ } as called) =>
        {
          ...called,
          args: args @ [t2],
        }
      );
    let give = () =>
      beta(t1, t2)
      |> Option.map(~f=ty =>
           normal_called(~forms, ~apply, applied, normalize(ctx, ty))
         );
    let given =
      if (!apply) {
        None;
      } else if (forms.steps^ < steps_to_keep) {
        give();
      } else {
        applied_once(~forms, t1, t2, give);
      };
    switch (given) {
    | Some(normal) => named(normal)
    | None =>
      let normal = TypParamAp(t1, t2) |> rewrap;
      /* What has names already has these among them, if it had them first. */
      List.is_empty(IdTagged.called(ty))
        ? normal_called(~forms, ~apply, applied, normal) : normal;
    };
  | Arrow(t1, t2) =>
    Arrow(normalize(ctx, t1), normalize(ctx, t2)) |> rewrap
  | TypTuple(ts) => TypTuple(List.map(~f=normalize(ctx), ts)) |> rewrap
  | Prod(ts) =>
    let ts = List.map(~f=map_entry(normalize(ctx)), ts);
    let duplicate_labels = LabeledTuple.get_duplicate_labels(get_label, ts);
    let ts =
      List.is_empty(duplicate_labels)
        ? ts : remove_duplicate_labels(~duplicate_labels, ts);
    Prod(ts) |> rewrap;
  /* One that an application blocks comes back as it is. */
  | ProdProjection(tuple, label) =>
    /* By the names the module has it by: `M.T` where `type U = T`. */
    let definition =
      switch (Label.name(label), projected_from(~apply, ctx, tuple)) {
      | (Some(name), Projected({ term: Sig(s), _ })) =>
        definition_at(tuple, s, name)
      | (_, Projected(_) | Hidden(_) | Blocked | Nothing) => None
      };
    let reduct =
      Option.value_or_thunk(definition, ~default=() =>
        weak_head_normalize(~apply, ~forms=?shared, ctx, ty)
      );
    phys_equal(reduct, ty)
      ? Option.is_some(name_of(ty))
          ? ty : ProdProjection(normalize(ctx, tuple), label) |> rewrap
      : normalize(ctx, reduct) |> named(~by=by_itself());
  | ProdExtension(t1, t2) =>
    let reduct = weak_head_normalize(~apply, ~forms=?shared, ctx, ty);
    phys_equal(reduct, ty)
      ? ProdExtension(normalize(ctx, t1), normalize(ctx, t2)) |> rewrap
      : normalize(ctx, reduct);
  | Sum(ts) =>
    Sum(ConstructorMap.map_preserving(normalize(ctx), ts)) |> rewrap
  | Rec(tpat, ty) =>
    /* NOTE: Dummy tvar added has fake id but shouldn't matter
       as in current implementation Recs do not occur in the
       surface syntax, so we won't try to jump to them. */
    let (tpat, ty) = under(ctx, tpat, ty);
    Rec(tpat, ty) |> rewrap;
  | Poly(tpat, ty) =>
    let (tpat, ty) = under(ctx, tpat, ty);
    Poly(tpat, ty) |> rewrap;
  | TypAbs(tpat, ty) =>
    let (tpat, ty) = under(ctx, tpat, ty);
    TypAbs(tpat, ty) |> rewrap;
  | ProofOf(_) => ty // Todo: should we normalize this?
  | Sig(s) =>
    /* An item that declares no member is dropped from the normal form,
       except a hole, which could declare any. A reference to a sibling
       stays, so the normal form shows `let x : T` as written. */
    Sig(
      Closed(
        Sig.closed(s)
        |> ClosedSig.filter(item =>
             Option.is_some(Sig.member_of_item(item)) || Sig.is_hole(item)
           )
        |> ClosedSig.map(Sig.map_typ(normalize(ctx))),
      ),
    )
    |> rewrap
  };
};

let weak_head_normalize =
    (
      ~rec_counter=?,
      ~apply=?,
      ~recursive_names=?,
      ~on_variable=?,
      ~forms=?,
      ctx: Ctx.t,
      ty: t,
    )
    : t =>
  weak_head_normalize(
    ~rec_counter?,
    ~apply?,
    ~recursive_names?,
    ~on_variable?,
    ~forms=?Option.map(forms, ~f=for_one_call),
    ctx,
    ty,
  );

let normal_form = (~forms: normal_forms, ctx: Ctx.t, ty: t): t =>
  normalize_kept(
    ~rec_counter=0,
    ~expand=_ => true,
    ~apply=true,
    ~forms=for_one_call(forms),
    ctx,
    ty,
  );
let normalize = (~expand=?, ~apply=?, ctx: Ctx.t, ty: t): t =>
  normalize(
    ~expand?,
    ~apply?,
    ~forms=new_normal_forms(~all_names=Option.is_none(expand), ()),
    ctx,
    ty,
  );
let new_normal_forms = () => new_normal_forms();

/* Bound on nested unfoldings of recursive families, whose arguments may
   grow without end, so that no two unfoldings need be equal. */
let max_family_unfoldings = 64;

/* [ty] with every application, projection and extension in it reduced that can
   be, and names left: `T([Id(a)])` is `T([a])`. A type is written in many ways,
   and a recursive call that writes its parameter as `Id(a)` hands on another
   text at each step but no other type.

   Left as they are: what a type variable blocks, the function of a recursive
   call, and what is under a binder, which would have to be renamed. */
let reduce_within = (ctx: Ctx.t, ty: t): t => {
  /* VALID for this ctx, which stays the same: no binder is gone under. */
  let table = ObjectTable.create();
  let rec go = ty =>
    !may_project(ty)
      ? ty
      : ObjectTable.find_or_add(table, ty, () =>
          switch (term_of(ty)) {
          | TypParamAp(_)
          | ProdProjection(_)
          | ProdExtension(_) =>
            let blocked = ref(false);
            let ty' =
              weak_head_normalize(
                ~recursive_names=true,
                ~on_variable=() => blocked := true,
                ctx,
                ty,
              );
            switch (term_of(ty')) {
            | _ when blocked^ => TypWalk.map_parts(go, ty)
            | TypParamAp(_)
            | ProdProjection(_)
            | ProdExtension(_) => TypWalk.map_parts(go, ty')
            /* Reduced to another form, whose parts are not yet. */
            | _ => go(ty')
            };
          | Rec(_)
          | Poly(_)
          | TypAbs(_) => ty
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | Deferral
          | Label(_)
          | Parens(_)
          | Projector(_)
          | TypTuple(_)
          | ProofOf(_)
          | Path(_)
          | TypeMember(_)
          | Sig(_) => TypWalk.map_parts(go, ty)
          }
        );
  go(ty);
};

let non_contractive = (ctx: Ctx.t, ty: t): option(TPat.t) => {
  /* [bound]: the binders [ty] is under, each abstract in ctx, so the head of
     [ty] reduces to one of them just when the loop closes. */
  let rec go =
          (~unfoldings, ~bound: list((TyVar.t, TPat.t)), ctx: Ctx.t, ty: t)
          : option(TPat.t) => {
    let ty = weak_head_normalize(ctx, ty);
    /* The type's own name stays abstract, so this one step both finds a loop
       through a family and follows its head into the arguments. */
    let enter = (~unfoldings, { binder, _ } as spine: recursive_spine) => {
      let (ctx, tp, ty) = definition(ctx, spine);
      let named =
        TPat.tyvar_of_utpat(tp)
        |> Option.map(~f=x => (x, binder))
        |> Option.to_list;
      go(~unfoldings, ~bound=named @ bound, ctx, ty);
    };
    switch (term_of(ty)) {
    | Rec(binder, body) =>
      enter(
        ~unfoldings,
        {
          head: ty,
          binder,
          body,
          args: [],
        },
      )
    | Var(x) => List.Assoc.find(bound, x, ~equal=TyVar.equal)
    /* a recursive family `rec L -> abs a -> L(…)` reaches its own
       binder through the type function and the application head */
    | TypAbs(tp, body) =>
      let (ctx, _, body) = under_binder(ctx, tp, body);
      go(~unfoldings, ~bound, ctx, body);
    | TypParamAp(fn, _) =>
      switch (recursive_spine(ty)) {
      | Some({ binder, _ }) when unfoldings >= max_family_unfoldings =>
        Some(binder)
      /* The head may be an argument:
         `type G(a) = Fst(a, G(a)) in type F = G(F)`. */
      | Some(spine) => enter(~unfoldings=unfoldings + 1, spine)
      | None => go(~unfoldings, ~bound, ctx, fn)
      }
    | Parens(_)
    | Projector(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Poly(_)
    | TypTuple(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_)
    | Path(_)
    | TypeMember(_) => None
    };
  };
  go(~unfoldings=0, ~bound=[], ctx, ty);
};

/* A recursive type, or a recursive family at arguments, by its definition,
   which has the type itself, as [self], for its name. The arguments are put
   back as they were: the definition may take them one by one, and need
   unfolding in between, as `F(T(Int))(Bool)` does where `T = F(T(Int))`. */
let by_definition = (~self: t, { binder, body, args, _ }: recursive_spine): t =>
  List.fold(args, ~init=subst(self, binder, body), ~f=(fn, arg) =>
    TypParamAp(fn, arg) |> temp
  );

let unroll = (ctx: Ctx.t, ty: t): option(t) =>
  switch (recursive_spine(ty)) {
  | Some({ head, _ }) when Option.is_some(non_contractive(ctx, head)) =>
    None
  | Some({ head, _ } as spine) => Some(by_definition(~self=head, spine))
  | None => Some(ty)
  };

/* One step of looking through a recursive type. [unroll] gives only its
   definition, as written. Whatever has to see through a recursive type takes
   this step, or repeats it (unfold_recursive). Its result is reduced to its
   head, and may be recursive again. */
type unfolding =
  | Unfolded(t)
  | Loop(t)
  | NotRecursive(t);

let unfold = (ctx: Ctx.t, ty: t): unfolding => {
  let named = weak_head_normalize(~recursive_names=true, ctx, ty);
  /* Only a name is left to follow. */
  let ty =
    Option.is_some(var_of(callee(named)))
      ? weak_head_normalize(ctx, named) : named;
  switch (recursive_spine(ty)) {
  | None => NotRecursive(ty)
  | Some({ head, _ }) when Option.is_some(non_contractive(ctx, head)) =>
    Loop(ty)
  | Some(spine) =>
    Unfolded(
      by_definition(~self=callee(named), spine) |> weak_head_normalize(ctx),
    )
  };
};

let unfold_once = (ctx: Ctx.t, ty: t): option(t) =>
  switch (unfold(ctx, ty)) {
  | Unfolded(ty) => Some(ty)
  | Loop(_)
  | NotRecursive(_) => None
  };

/* [ty] with its recursive structure exposed: a recursive type unrolled
   and a higher-kinded recursive family at its arguments unfolded,
   repeatedly, until the head is neither, at most [max_family_unfoldings]
   times. One unfolding need not expose the structure:
   `type T = F(T(Int), _)` with `F` itself recursive unfolds at `Bool` to
   `F(T(Int), Bool)`, a family once more. The head is weak-head normalized
   before each step. None for a loop ([non_contractive]), which has no
   unrolling, or when out of unfoldings. Statics
   ([get_sum_constructors]) and dynamics (ascriptions) both use it, so a
   value's type exposes at run time exactly the sum statics checked it
   against. */
let unfold_recursive = (ctx: Ctx.t, ty: t): option(t) => {
  let rec go = (~unfoldings, ty: t) =>
    switch (var_of(ty)) {
    /* A type variable of the evaluated program, which no context binds. */
    | Some(x) when !is_bound(ctx, x) => Some(ty)
    | Some(_)
    | None =>
      switch (unfold(ctx, ty)) {
      | NotRecursive(ty) => Some(ty)
      | Loop(_) => None
      | Unfolded(ty) =>
        unfoldings < max_family_unfoldings
          ? go(~unfoldings=unfoldings + 1, ty) : None
      }
    };
  go(~unfoldings=0, ty);
};

let head_type = (ctx: Ctx.t, ty: t): t =>
  unfold_recursive(ctx, ty)
  |> Option.value_or_thunk(~default=() => weak_head_normalize(ctx, ty));

/* The type a path is projected from ([projection]): that of the module it
   names, or the type it is. */
let path_type = (ctx: Ctx.t, path: t): option(t) =>
  switch (projected_from(ctx, path)) {
  | Projected(ty) => Some(ty)
  | Hidden(_)
  | Blocked
  | Nothing => None
  };

let as_sig = (ctx: Ctx.t, ty: t): option(ClosedSig.t(Sig.t)) =>
  switch (term_of(head_type(ctx, ty))) {
  | Sig(s) => Some(ClosedSig.of_items(resolved_items(s)))
  /* No other type has members. */
  | _ => None
  };

let head_sig =
    (ctx: Ctx.t, ty: t): option(Grammar.signature(IdTagged.IdTag.t)) =>
  switch (term_of(head_type(ctx, ty))) {
  | Sig(s) => Some(s)
  /* No other type is a signature. */
  | _ => None
  };

/* M.F(A) can apply a type member F even though M is a value. Look
   through every application, including a deferred M.F(_, A)(B). */
let is_value_call = (~in_path=true, ctx, ty) =>
  may_be_value_call(ctx, ty)
  && {
    let (head, _) = head_and_args(ty);
    switch (term_of(head)) {
    | ProdProjection(_) => Option.is_some(value_path_type(ctx, head))
    /* Outside a path a value call could only be an error. A bare
       application of a bound type still belongs to that binder,
       even when it has the wrong kind for an application. */
    | Var(x) => in_path || Option.is_none(Ctx.lookup_in_term(ctx, x))
    /* Only a selection can name a type member of a value. */
    | _ => true
    };
  };
let path_has_signature = (ctx, path) =>
  Option.is_some(Option.bind(path_type(ctx, path), ~f=head_sig(ctx)));

let path_sig = (ctx: Ctx.t, path: t): option(ClosedSig.t(Sig.t)) =>
  Option.bind(path_type(ctx, path), ~f=as_sig(ctx));

let path_prod = (ctx: Ctx.t, path: t): option(list(TupleEntry.t(t))) =>
  Option.bind(path_type(ctx, path), ~f=ty =>
    switch (term_of(head_type(ctx, ty))) {
    | Prod(tys) => Some(tys)
    /* No other type has entries. */
    | _ => None
    }
  );

/* The definition of the type member the path [ty] names, as its signature
   gives it; None if it is no path to one. */
let member_definition = (ctx: Ctx.t, ty: t): option(t) =>
  switch (term_of(ty)) {
  | ProdProjection(path, { term: Label(label), _ })
      when Option.is_some(path_sig(ctx, path)) =>
    switch (projection(ctx, path, label)) {
    | Projected(def) => Some(def)
    | Hidden(_)
    | Blocked
    | Nothing => None
    }
  /* No other form is a path. */
  | _ => None
  };

let hidden_path = (ctx: Ctx.t, ty: t) =>
  switch (term_of(ty)) {
  | ProdProjection(path, { term: Label(label), _ }) =>
    switch (projection(ctx, path, label)) {
    | Hidden(params) => Some((path, label, params))
    | Projected(_)
    | Nothing
    | Blocked => None
    }
  /* Only a projection can denote a hidden path. */
  | _ => None
  };

let readonly_definition = (ctx, head) =>
  Util.OptUtil.Syntax.(
    let* (path, name, _) = hidden_path(ctx, head);
    let* module_type = path_type(ctx, path);
    let* s = head_sig(ctx, module_type);
    definition_at(~patterns=true, path, s, name)
  );

/* Unfold first, preserving the written name of an ordinary recursive
   family. Only pattern consumers may then open a readonly path. Recursive
   occurrences in its definition keep the path as their name. */
let pattern_head = (ctx, ty) => {
  Util.OptUtil.Syntax.(
    let* ty = unfold_recursive(ctx, ty);
    let (head, args) = head_and_args(ty);
    switch (readonly_definition(ctx, head)) {
    | None => Some(ty)
    | Some(def) =>
      let applied =
        List.fold(args, ~init=def, ~f=(fn, arg) =>
          temp(TypParamAp(fn, arg))
        );
      let body =
        switch (recursive_spine(applied)) {
        | Some(spine) => by_definition(~self=head, spine)
        | None => applied
        };
      unfold_recursive(ctx, body);
    };
  );
};

/* Paths are compared by their names, not by the definition of a member.
   A new path form only has to say which names it has here. */
let same_path = (~same_type, a, b) => {
  /* Canonical calls share their arguments. Remember pairs only within
     this comparison, where same_type has one fixed context. */
  let compared = ObjectTable.create();
  let rec same = (a, b) =>
    phys_equal(a, b)
    || (
      switch (term_of(a), term_of(b)) {
      | (ProdProjection(p, l), ProdProjection(q, r)) =>
        Label.equal(l, r) && same(p, q)
      | (TypParamAp(f, x), TypParamAp(g, y)) =>
        let right = ObjectTable.find_or_add(compared, a, ObjectTable.create);
        ObjectTable.find_or_add(right, b, () => same(f, g) && same(x, y));
      | (Path(Instantiate(f, x)), Path(Instantiate(g, y))) =>
        same(f, g) && same_type(x, y)
      /* Canonical leaves compare structurally. Different forms are unequal. */
      | _ => fast_equal(a, b)
      }
    );
  same(a, b);
};

let same_hidden = (~same_type, ctx, a, b) => {
  Option.is_some(hidden_path(ctx, a))
  && List.exists(called_by(ctx, a), ~f=left =>
       List.exists(called_by(ctx, b), ~f=right =>
         same_path(~same_type, left.name, right.name)
       )
     );
};

let path_definition = (ctx: Ctx.t, ty: t): t =>
  Option.value_or_thunk(member_definition(ctx, ty), ~default=() =>
    weak_head_normalize(ctx, ty)
  );

let leave_scope =
    (
      ~on_hidden=ignore,
      ~keep: TyVar.t => bool=_ => false,
      ~inner: Ctx.t,
      ~outer: Ctx.t,
      ty: t,
    )
    : t =>
  if (!has_projection(ty)) {
    ty;
  } else {
    /* Looked up, as there can be many bindings between the two, and this is
       asked for each member of a module. */
    let bound_in = (ctx: Ctx.t, root: TyVar.t): option(Id.t) =>
      switch (
        Ctx.lookup_var_named(ctx, root),
        Ctx.lookup_tvar_entry(ctx, root),
      ) {
      | (Some({ id, _ }), _)
      | (None, Some({ id, kind: Singleton(_), _ })) => Some(id)
      | (None, Some({ kind: Abstract | Called(_), _ }) | None) => None
      };
    /* Only a path can lose its owner. In (x=T, y=Bool).x inside
       rec T, opening T here would unfold the same projection forever.
       Visit the entries normally, leaving substitution to the binder. */
    let escaping_name = path =>
      Option.bind(long_path_root(path), ~f=_ =>
        List.find(
          free_vars(path),
          ~f=root => {
            let bound = bound_in(inner, root);
            Option.is_some(bound)
            && !Option.equal(Id.equal, bound, bound_in(outer, root))
            && !keep(root);
          },
        )
      );
    let escapes = path => Option.is_some(escaping_name(path));
    let leaves = path =>
      switch (term_of(path)) {
      | ProdProjection(_) =>
        escapes(path) && escapes(canonical_path(inner, path))
      /* No other form is a path. */
      | _ => false
      };
    let is_applied_there = ty => leaves(fst(head_and_args(ty)));
    let visits = TypWalk.visits();
    let rec go = ty =>
      map_term(
        ~f_typ=
          (continue, ty) =>
            TypWalk.visit(
              visits,
              ty,
              () => {
                let ty = map_names(~f=go, ty);
                switch (term_of(ty)) {
                /* What a type function gives, and not its definition applied: that
                   would hold the definitions of all that it mentions. */
                | TypParamAp(_) when is_applied_there(ty) =>
                  let given = weak_head_normalize(inner, ty);
                  is_applied_there(given) ? continue(ty) : go(given);
                | ProdProjection(_) when escapes(ty) =>
                  let canonical = canonical_path(inner, ty);
                  switch (escaping_name(canonical)) {
                  | None => canonical
                  | Some(name) when Option.is_some(hidden_path(inner, ty)) =>
                    on_hidden((ty, name));
                    ty;
                  /* A final result may already have left the scope of the
                     maker. Its path remains for display only. A type
                     argument can belong to a surrounding poly even
                     when the maker itself is still in scope. */
                  | Some(_)
                      when
                        Option.exists(long_path_root(ty), ~f=x =>
                          !is_bound(inner, x)
                        ) => ty
                  | Some(_) => go(path_definition(inner, ty))
                  };
                | ProdProjection(_)
                | Unknown(_)
                | Atom(_)
                | DrvQuoteTy(_)
                | Var(_)
                | List(_)
                | Arrow(_)
                | Sum(_)
                | Prod(_)
                | Deferral
                | Label(_)
                | Parens(_)
                | Projector(_)
                | Rec(_)
                | Poly(_)
                | TypAbs(_)
                | TypParamAp(_)
                | TypTuple(_)
                | ProofOf(_)
                | ProdExtension(_)
                | Sig(_)
                | Path(_)
                | TypeMember(_) => continue(ty)
                };
              },
            ),
        ty,
      );
    go(ty);
  };

/* Open only the members this signature hides. The ordinary signature
   comparison checks the resulting types, including every value that uses
   the representation. An already abstract member remains abstract. */
let define_hidden = (~open_patterns=true, ~by, items) =>
  List.map(items, ~f=item =>
    switch (Sig.member_of_item(item)) {
    | Some(Type(name, Hidden(params, patterns))) =>
      switch (
        open_patterns
          ? Option.first_some(patterns, by(name, params)) : by(name, params)
      ) {
      | Some(def) => Sig.item_of_member(Type(name, Visible(def)))
      | None => item
      }
    | Some(Type(_, Visible(_)) | Val(_))
    | None => item
    }
  );

/* For observations of a whole module, a readonly sum tells us
   the representation of a sibling's value just as it does after
   projection. Leave fully abstract members hidden. */
let open_readonly = ty =>
  switch (term_of(ty)) {
  | Sig(s)
      when
        Map.exists(
          member_index(s).types,
          ~f=
            fun
            | Hidden(_, Some(_)) => true
            | Hidden(_, None)
            | Visible(_) => false,
        ) =>
    let items = define_hidden(~by=(_, _) => None, Sig.items(s));
    Sig(Closed(ClosedSig.of_items(items))) |> temp;
  | _ => ty
  };

/* In evaluation a hidden path has no binding. A signature still
   declares what it hides until the cast checks that the module has it. */
let erase_hidden = (ctx, ty) =>
  !has_projection(ty)
    ? ty
    : map_term(
        ~f_typ=
          TypWalk.once((continue, t) =>
            switch (term_of(t)) {
            | ProdProjection(_)
            | TypParamAp(_)
                when
                  Option.is_some(hidden_path(ctx, fst(head_and_args(t)))) =>
              Unknown(Internal) |> temp
            /* Nested occurrences in all other types are erased recursively. */
            | _ => continue(t)
            }
          ),
        ty,
      );

let sig_module_member_names = (ctx: Ctx.t, items: list(Sig.t)): list(Var.t) => {
  let members = Sig.members(items);
  let continues = (~through_tuple, ty) =>
    switch (term_of(head_type(ctx, ty))) {
    | Sig(_)
    | Unknown(_) => true
    | Prod(_) => through_tuple
    /* Nothing else has members or entries. */
    | _ => false
    };
  let continuing = (~through_tuple, names, find) =>
    List.filter(
      ~f=
        x =>
          Option.value_map(
            find(members, x),
            ~default=false,
            ~f=continues(~through_tuple),
          ),
      names,
    );
  continuing(~through_tuple=false, Sig.value_names(members), Sig.find_value)
  @ continuing(
      ~through_tuple=true,
      Sig.type_names(members),
      Sig.find_type_def,
    );
};

let rec spell_out = (~def: TyVar.t => option(t), ty: t): t =>
  switch (
    List.find_map(free_vars(ty), ~f=x =>
      Option.map(def(x), ~f=defined => (x, defined))
    )
  ) {
  | Some((x, defined)) =>
    spell_out(~def, subst(defined, Var(x) |> TPat.fresh, ty))
  | None => ty
  };

/* Where in a type a function is: under the value members [members], at [ty]. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

let fun_in =
    (~on_hidden=ignore, ~on_visit=ignore, ctx: Ctx.t, ty: t): option(fun_in) => {
  /* Substitution shares the argument. Later beta steps may rebuild it,
     preserving its annotation even if its contents changed. */
  let same_arg = (x: t, y: t) =>
    phys_equal(x, y)
    || phys_equal(x.annotation, y.annotation)
    && equal(x, y);
  /* An object in many places is gone through once: [visits] has the answers. A
     type that holds one of [seen], or is too deep, is taken to have no function
     in it, as the type around it will show if that has one. That is so only
     inside it, and is kept in [resting]; [rested] counts these. */
  let rested = ref(0);
  let rec go =
          (~depth, ~seen, ~known, ~visits, ~resting, ctx: Ctx.t, ty: t)
          : option(fun_in) =>
    if (depth > 256) {
      incr(rested);
      None;
    } else {
      on_visit(ty);
      let is_long = TypWalk.is_long(visits);
      let inspect = () =>
        inspect(~depth, ~seen, ~known, ~visits, ~resting, ctx, ty);
      switch (List.Assoc.find(known, ty, ~equal=same_arg)) {
      | Some(found) => found
      | None when !is_long => inspect()
      | None =>
        let table = TypWalk.table_for([ty], visits);
        switch (ObjectTable.find(table, ty)) {
        | Some(found) => found
        | None =>
          switch (ObjectTable.find(resting, ty)) {
          | Some(found) => found
          | None =>
            let before = rested^;
            let found = inspect();
            ObjectTable.set(
              Option.is_some(found) || rested^ == before ? table : resting,
              ty,
              found,
            );
            found;
          }
        };
      };
    }
  and inspect = (~depth, ~seen, ~known, ~visits, ~resting, ctx, ty) => {
    let visit = go(~depth=depth + 1, ~seen, ~known, ~visits, ~resting, ctx);
    switch (term_of(ty)) {
    | Parens(t)
    | Projector(_, t)
    | List(t) => visit(t)
    | Arrow(_)
    | Poly(_)
    | ProofOf(_) =>
      /* By what it is, as where a name is unfolded. */
      Some({
        members: [],
        ty: IdTagged.with_called([], ty),
      })
    | Rec(tp, t)
    | TypAbs(tp, t) =>
      let (ctx, tp, t) = under_binder(ctx, tp, t);
      go(
        ~depth=depth + 1,
        ~seen,
        ~known=[],
        ~visits=TypWalk.under(TPat.tyvars_of(tp), visits),
        ~resting=ObjectTable.create(),
        ctx,
        t,
      );
    | Var(x) => Option.bind(Ctx.lookup_alias(ctx, x), ~f=visit)
    | TypParamAp(_) =>
      let app = weak_head_normalize(ctx, ty);
      let (head, args) = head_and_args(app);
      let app =
        switch (readonly_definition(ctx, head)) {
        | None => app
        | Some(def) =>
          List.fold(args, ~init=def, ~f=(fn, arg) =>
            temp(TypParamAp(fn, arg))
          )
          |> weak_head_normalize(ctx)
        };
      switch (term_of(app)) {
      | TypParamAp(fn, arg) =>
        let stuck = () => Option.first_some(visit(fn), visit(arg));
        switch (recursive_spine(app)) {
        | None => stuck()
        | Some({ head, args, _ }) =>
          /* R([a]) can grow forever without changing these flags,
             while R(a -> a) can expose a function on the next unfolding. */
          /* One flag per parameter, however the parameters are grouped. */
          let params = List.concat_map(args, ~f=TypDeferral.slots);
          let found = List.map(params, ~f=visit);
          let flags = List.map(found, ~f=Option.is_some);
          if (List.exists(seen, ~f=((r, previous)) =>
                fast_equal(head, r)
                && List.equal(Bool.equal, flags, previous)
              )) {
            incr(rested);
            None;
          } else {
            switch (unfold_once(ctx, app)) {
            | Some(body) =>
              /* Reuse what was found wherever substitution puts the arguments,
                 both in payloads and in recursive calls. Only an occurrence
                 in the body counts, so phantom parameters stay harmless.
                 Entering a binder above clears these context-local facts. */
              go(
                ~depth=depth + 1,
                ~seen=[(head, flags), ...seen],
                ~known=List.zip_exn(params, found) @ known,
                ~visits,
                ~resting=ObjectTable.create(),
                ctx,
                body,
              )
            | None => stuck()
            };
          };
        };
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | Sum(_)
      | Prod(_)
      | Deferral
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | TypAbs(_)
      | TypTuple(_)
      | Sig(_)
      | Path(_)
      | TypeMember(_) => visit(app)
      };
    | TypTuple(tys) => List.find_map(tys, ~f=visit)
    | Prod(entries) =>
      List.find_map(entries, ~f=entry => visit(TupleEntry.value(entry)))
    | Sum(sm) =>
      List.find_map(
        sm,
        ~f=
          fun
          | ConstructorMap.Variant(_, _, Some(t)) => visit(t)
          | Variant(_, _, None)
          | BadEntry(_) => None,
      )
    /* What the projection names and the extension leaves, not the fields
       either drops. */
    | ProdProjection(_)
    | ProdExtension(_) =>
      let reduced = weak_head_normalize(ctx, ty);
      if (phys_equal(reduced, ty)) {
        switch (readonly_definition(ctx, ty)) {
        | Some(def) => visit(def)
        | None =>
          Option.iter(hidden_path(ctx, ty), ~f=((owner, _, _)) =>
            on_hidden((ty, Some(owner)))
          );
          None;
        };
      } else {
        visit(reduced);
      };
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Path(_)
    | Deferral => None
    | TypeMember(member) =>
      /* The signature has already substituted all shown definitions. */
      on_hidden((member_as_written(member), None));
      None;
    | Sig(_) =>
      List.find_map(members_of(open_readonly(ty)), ~f=(member: Sig.member) =>
        switch (member) {
        | Val(x, ty) =>
          visit(ty)
          |> Option.map(~f=({ members, ty }) =>
               {
                 members: [x, ...members],
                 ty,
               }
             )
        | Type(_) => None
        }
      )
    };
  };
  go(
    ~depth=0,
    ~seen=[],
    ~known=[],
    ~visits=TypWalk.visits(),
    ~resting=ObjectTable.create(),
    ctx,
    ty,
  );
};

let has_fun_up_to_aliases = (~on_visit=?, ctx: Ctx.t, ty: t): bool =>
  Option.is_some(fun_in(~on_visit?, ctx, ty));

let has_fun = has_fun_up_to_aliases(Ctx.empty_post_elaboration);

/* Whether two signatures' members have the same value names and the same
   type names, in any order. */
let same_member_names = (a: list(Sig.member), b: list(Sig.member)): bool => {
  let same = (a, b) =>
    List.equal(
      String.equal,
      List.sort(~compare=String.compare, a),
      List.sort(~compare=String.compare, b),
    );
  same(Sig.value_names(a), Sig.value_names(b))
  && same(Sig.type_names(a), Sig.type_names(b));
};

let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool => {
  /* [equal_to]: what each object was found to be equal to. Each pair is compared
     once, as names can stand for types that are huge written out. An answer
     holds where the names in the two types mean the same: under a binder, only
     for types without its name (TypWalk.under), which can be an alias
     outside. */
  let rec go =
          (
            ~depth,
            ~equal_to: TypWalk.visits(list(t)),
            ctx: Ctx.t,
            a: t,
            b: t,
          )
          : bool =>
    if (depth > 256) {
      false;
    } else if (phys_equal(a, b)) {
      true;
    } else if (TypWalk.is_long(equal_to)) {
      let table = TypWalk.table_for([a, b], equal_to);
      let equal_to_a = Option.value(ObjectTable.find(table, a), ~default=[]);
      List.exists(equal_to_a, ~f=phys_equal(b))
      || compare(~depth, ~equal_to, ctx, a, b)
      && {
        ObjectTable.set(table, a, [b, ...equal_to_a]);
        true;
      };
    } else {
      compare(~depth, ~equal_to, ctx, a, b);
    }
  and compare = (~depth, ~equal_to, ctx, a, b) =>
    if (fast_equal(a, b)) {
      true;
    } else {
      let go_under = names =>
        go(~depth=depth + 1, ~equal_to=TypWalk.under(names, equal_to));
      let go = go(~depth=depth + 1, ~equal_to);
      let a = weak_head_normalize(ctx, a);
      let b = weak_head_normalize(ctx, b);
      switch (term_of(a), term_of(b)) {
      | (ProdProjection(_), ProdProjection(_)) =>
        same_hidden(~same_type=go(ctx), ctx, a, b)
      | (Var(n1), Var(n2)) => TyVar.equal(n1, n2) /* both unresolvable in ctx */
      | (Sig(Open(_)), _)
      | (_, Sig(Open(_))) => raise(Sig.OpenSignature)
      | (Sig(sx), Sig(sy)) =>
        /* Order-insensitive, as in [meet]. A hole item could still declare
           extra members, so a signature with one is not equal to one without. */
        let mx = sig_members(sx);
        let my = sig_members(sy);
        Bool.equal(
          Sig.has_hole_item(Sig.items(sx)),
          Sig.has_hole_item(Sig.items(sy)),
        )
        && same_member_names(mx, my)
        && List.for_all(
             ~f=
               (m: Sig.member) =>
                 switch (m) {
                 | Val(x, t1) =>
                   Sig.find_value(my, x)
                   |> Option.value_map(~default=false, ~f=go(ctx, t1))
                 | Type(n, Hidden(ps, sum)) =>
                   Option.exists(Sig.find_hidden(my, n), ~f=((qs, other)) =>
                     List.length(ps) == List.length(qs)
                     && Option.equal(go(ctx), sum, other)
                   )
                 | Type(n, Visible(t1)) =>
                   Sig.find_type_def(my, n)
                   |> Option.value_map(~default=false, ~f=go(ctx, t1))
                 },
             mx,
           );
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
      | (Poly(tp1, x), Poly(tp2, y))
      | (TypAbs(tp1, x), TypAbs(tp2, y)) =>
        /* A hole that binds nothing is no binder that does. */
        let bound = tp => List.length(TPat.tyvars_of(tp));
        bound(tp1) == bound(tp2)
        && (
          switch (shared_binders(ctx, tp1, x, tp2, y)) {
          | Some((tp, x, y)) =>
            go_under(TPat.tyvars_of(tp), bind_apart(ctx, tp), x, y)
          | None => false
          }
        );
      | (TypParamAp(f1, a1), TypParamAp(f2, a2)) =>
        go(ctx, f1, f2) && go(ctx, a1, a2)
      | (TypTuple(xs), TypTuple(ys)) =>
        List.length(xs) == List.length(ys)
        && List.for_all2_exn(xs, ys, ~f=go(ctx))
      /* Atoms, Unknowns, Labels, and anything alias-free: compared as
         they are, now that their heads are alias-resolved (an alias of
         Int is Int only once resolved, so fast_equal above missed it). */
      | _ => fast_equal(a, b)
      };
    };
  go(~depth=0, ~equal_to=TypWalk.visits(), ctx, a, b);
};

/* What a type uses: [vars], those of the variables bound around it that matter
   in it, and, if it is a type function, whether each of its parameters does.
   [rest] answers for the parameters past those listed. */
type usage = {
  vars: list(TyVar.t),
  params: list(bool),
  rest: bool,
};

/* Which parameters of the type function [fn] matter.

   RULE. A parameter matters if the definition uses it outside the function's
   own recursive calls, or passes it to a parameter of one that matters: the
   least such set, with functions defined inside each other taken together. A
   parameter passed to another function matters if it matters there.

   Two uses of one recursive function are the same type exactly when their
   arguments agree on the parameters that matter. If one that matters differs,
   follow the calls that pass it on to the place that uses it: the two types
   differ there, at a finite depth. And at whatever depth the types are looked
   at, only those parameters have been used, so a difference in another never
   shows. No unrolling is needed to see it, which for a function that calls
   itself at a changing argument, `T(a) = + E + C(T((a, a)))`, would not end.

   Where a parameter is used only in part, `P(a).x` in `P`, all of it counts: two
   arguments that differ in another entry only are then told apart, and types
   that differ are never taken for the same. So the rule above holds one way
   only there, and such a type can equal a third that both of the two equal,
   without their being equal. An entry that another takes the place of is not
   used, as far as the tuples are written out: a label written twice, and `x` of
   `(x=a) ... (x=Int)`. */
let usage = (ctx: Ctx.t, fn: t): usage => {
  let none = {
    vars: [],
    params: [],
    rest: false,
  };
  let mem = (xs, x) => List.mem(xs, x, ~equal=TyVar.equal);
  let without = (xs, ys) => List.filter(xs, ~f=x => !mem(ys, x));
  /* The entries of a tuple type written out, as they are once it is reduced. */
  let rec written_entries = (tuple: t): option(list(TupleEntry.t(t))) =>
    switch (term_of(strip_wrappers(tuple))) {
    | Prod(tys) =>
      let duplicate_labels =
        LabeledTuple.get_duplicate_labels(get_label, tys);
      Some(remove_duplicate_labels(~duplicate_labels, tys));
    | ProdExtension(t1, t2) =>
      let* tys1 = written_entries(t1);
      let* tys2 = written_entries(t2);
      /* None also where an entry of one may take the place of one of the
         other. That is `?`, and uses nothing, but like any other part that is
         not written out, it counts whole. */
      let* extended = product_extension(tys1, tys2);
      written_entries(extended);
    /* A tuple type of any other form has to be reduced to one. */
    | _ => None
    };
  let written_entry = (tuple, label) =>
    Option.bind(written_entries(tuple), ~f=project_type(_, label));
  /* An alias mentions no variable bound here, and is looked at once. VALID for
     this ctx, which does not change on the way: what is bound on the way is in
     [bound], and is looked for there first. */
  let aliases: Hashtbl.t(TyVar.t, usage) = Hashtbl.create((module TyVar));
  /* [bound]: the parameters and other variables bound on the way, innermost
     first; [calls]: the recursive functions around [ty], as far as their
     usage is known; [visits]: what each type was found to use, as far. */
  let rec go =
          (~bound, ~calls: list((TyVar.t, usage)), ~visits, ty: t): usage =>
    TypWalk.visit(visits, ty, () => within(~bound, ~calls, ~visits, ty))
  and within = (~bound, ~calls, ~visits, ty) => {
    let here = go(~bound, ~calls, ~visits);
    let under = (tp, ty) => {
      let names = TPat.tyvars_of(tp);
      go(
        ~bound=names @ bound,
        ~calls=List.filter(calls, ~f=((x, _)) => !mem(names, x)),
        ~visits=TypWalk.under(names, visits),
        ty,
      );
    };
    /* A part with none of the variables in it needs no look. */
    let all = (tys): usage => {
      ...none,
      vars:
        List.fold(tys, ~init=[], ~f=(vars, ty) =>
          List.exists(free_vars(ty), ~f=x =>
            mem(bound, x) || List.Assoc.mem(calls, x, ~equal=TyVar.equal)
          )
            ? union(here(ty).vars, vars) : vars
        ),
    };
    let all_entries = entries => all(List.map(entries, ~f=TupleEntry.value));
    let whole = (): usage => {
      vars: List.filter(free_vars(ty), ~f=mem(bound)),
      params: [],
      rest: true,
    };
    switch (term_of(ty)) {
    | Var(x) =>
      switch (List.Assoc.find(calls, x, ~equal=TyVar.equal)) {
      | Some(usage) => usage
      | None when mem(bound, x) || !Ctx.is_alias(ctx, x) => whole()
      | None =>
        Hashtbl.find_or_add(aliases, x, ~default=() =>
          Option.value_map(
            Ctx.lookup_alias(ctx, x),
            ~default=none,
            ~f=go(~bound=[], ~calls=[], ~visits=TypWalk.visits()),
          )
        )
      }
    | TypAbs(tp, body) =>
      let body = under(tp, body);
      {
        ...body,
        vars: without(body.vars, TPat.tyvars_of(tp)),
        params:
          List.map(TPat.binders_of(tp), ~f=b =>
            Option.exists(TPat.tyvar_of_utpat(b), ~f=mem(body.vars))
          )
          @ body.params,
      };
    | TypParamAp(fn, arg) =>
      let fn = here(fn);
      List.fold(
        TypDeferral.slots(arg),
        ~init=(fn, []),
        ~f=((fn, deferred), slot) => {
          let (matters, params) =
            switch (fn.params) {
            | [matters, ...params] => (matters, params)
            | [] => (fn.rest, [])
            };
          let fn = {
            ...fn,
            params,
          };
          if (TypDeferral.is_deferral(slot)) {
            (fn, [matters, ...deferred]);
          } else if (matters) {
            (
              {
                ...fn,
                vars: union(here(slot).vars, fn.vars),
              },
              deferred,
            );
          } else {
            (fn, deferred);
          };
        },
      )
      |> (
        ((fn, deferred)) => {
          ...fn,
          params: List.rev_append(deferred, fn.params),
        }
      );
    /* Its own calls start out using nothing, and use more as more is found to,
       until nothing changes.

       This ends. How many parameters are listed depends on the head of the
       definition. If that is no call of the function itself, the first round
       finds them all, and after it one of them can only come to matter: the
       last round is at most the one after as many as there are. If it is, as
       in `type T = abs a -> T`, each round can list more, and there would be
       no last. That is a loop ([non_contractive]): no type former is ever
       reached, so nothing it is given shows. It is told by the second round
       listing more than the first. */
    | Rec(tp, body) =>
      switch (TPat.tyvar_of_utpat(tp)) {
      | None => under(tp, body)
      | Some(name) =>
        let round = (call: usage) => {
          let found =
            go(
              ~bound=[name, ...bound],
              ~calls=[(name, call), ...calls],
              ~visits=TypWalk.under([name], visits),
              body,
            );
          {
            ...found,
            vars: without(found.vars, [name]),
          };
        };
        let rec last = (before: usage) => {
          let found =
            round({
              ...before,
              vars: [],
            });
          if (List.length(found.params) != List.length(before.params)) {
            none;
          } else {
            List.equal(Bool.equal, found.params, before.params)
              ? found : last(found);
          };
        };
        last(round(none));
      }
    | Poly(tp, body) =>
      let { vars, _ } = under(tp, body);
      {
        ...none,
        vars: without(vars, TPat.tyvars_of(tp)),
      };
    | Parens(ty)
    | Projector(_, ty) => here(ty)
    /* The entry named of a tuple written out is all that is used of it. */
    | ProdProjection(tuple, { term: Label(label), _ })
        when Option.is_some(written_entry(tuple, label)) =>
      written_entry(tuple, label) |> Option.value_map(~default=none, ~f=here)
    | ProdExtension(_) when Option.is_some(written_entries(ty)) =>
      written_entries(ty) |> Option.value_map(~default=none, ~f=all_entries)
    | ProdProjection(_)
    | ProdExtension(_) =>
      let { vars, _ } as used = whole();
      if (List.is_empty(vars)
          && !
               List.exists(
                 free_vars(ty),
                 ~f=List.Assoc.mem(calls, ~equal=TyVar.equal),
               )) {
        /* Nothing bound here is in it, so ctx is all it takes to reduce. */
        let reduct = weak_head_normalize(ctx, ty);
        switch (term_of(reduct)) {
        | ProdProjection(_)
        | ProdExtension(_) => used
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | Deferral
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | ProofOf(_)
        | Sig(_)
        | Path(_)
        | TypeMember(_) => here(reduct)
        };
      } else {
        used;
      };
    | List(ty) => all([ty])
    | Arrow(t1, t2) => all([t1, t2])
    | Prod(_) =>
      written_entries(ty) |> Option.value_map(~default=none, ~f=all_entries)
    | TypTuple(tys) => all(tys)
    | Sum(sm) =>
      all(
        List.filter_map(
          sm,
          ~f=
            fun
            | ConstructorMap.Variant(_, _, ty) => ty
            | BadEntry(ty) => Some(ty),
        ),
      )
    | Sig(Closed(_) as s) =>
      all(List.filter_map(resolved_items(s), ~f=Sig.typ_of_item))
    | Sig(Open(_)) => raise(Sig.OpenSignature)
    /* Items are read on their own, with none. */
    | Path(_)
    | TypeMember(_) => none
    /* Substitution leaves a proof's expression alone. */
    | ProofOf(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_) => none
    };
  };
  go(~bound=[], ~calls=[], ~visits=TypWalk.visits(), fn);
};

let is_unknown = (ty: t): bool =>
  switch (term_of(ty)) {
  | Unknown(_) => true
  /* Only a hole is unknown. */
  | _ => false
  };

/* The argument of a type application with these slots. */
let argument_group = (slots: list(t)): t =>
  switch (slots) {
  | [slot] => slot
  | _ => TypTuple(slots) |> temp
  };

let parameter_matters = (used: usage, i: int): bool =>
  List.nth(used.params, i) |> Option.value(~default=used.rest);

/* [ty] with `?` for each argument that is [idle], by its place, of a call of the
   variable [name]. */
let without_idle_arguments = (~idle: int => bool, name: TyVar.t, ty: t): t => {
  let visits = TypWalk.visits();
  let rec go = ty =>
    !List.mem(free_vars(ty), name, ~equal=TyVar.equal)
      ? ty : TypWalk.visit(visits, ty, () => within(ty))
  /* A binder of that name hides it, and then it is not free. */
  and within = ty =>
    switch (term_of(ty)) {
    | TypParamAp(_) => fst(call(ty))
    /* A call is an application. */
    | _ => TypWalk.map_parts(go, ty)
    }
  /* Applied to arguments, and how many of the variable's own they are; None for
     another function. */
  and call = (ty: t): (t, option(int)) =>
    switch (unwrap(ty)) {
    | (Var(x), _) when TyVar.equal(x, name) => (ty, Some(0))
    | (TypParamAp(fn, arg), rewrap) =>
      let (fn, before) = call(fn);
      let slots = TypDeferral.slots(arg);
      let slots' =
        List.mapi(slots, ~f=(i, slot) =>
          Option.exists(before, ~f=n => idle(n + i))
          && !TypDeferral.is_deferral(slot)
            ? Unknown(Internal) |> temp : go(slot)
        );
      (
        TypParamAp(fn, argument_group(slots')) |> rewrap,
        /* What a deferred slot takes comes after the others. */
        TypDeferral.has_deferral(arg)
          ? None : Option.map(before, ~f=n => n + List.length(slots)),
      );
    /* Not the variable at arguments, so there is none of its arguments to
       leave out. */
    | _ => (go(ty), None)
    };
  go(ty);
};

/* The recursive type or function [fn], handing on `?` for each argument to itself
   that does not matter. */
let without_idle_calls = (used: usage, fn: t): t =>
  switch (unwrap(fn)) {
  | (Rec(tp, body), rewrap) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) =>
      let idle = i => !parameter_matters(used, i);
      let body' = without_idle_arguments(~idle, name, body);
      phys_equal(body', body) ? fn : Rec(tp, body') |> rewrap;
    | None => fn
    }
  /* Only a `rec` calls itself. */
  | _ => fn
  };

/* The most work a meet does below a recursive function called again in another
   pair: all that TypWalk.work counts, which is types met, gone through,
   reduced and unfolded, plus the nodes of the arguments; and how many such calls
   it follows into each other. */
let max_growing_work = 50_000;
let max_growing_calls = 64;

/* What a meet of two types found. [left] says that the meet is the first of
   them, as written, and [right] that it is the second. [on]: the outermost of
   the pairs assumed to meet on the way here (see [assumed]) that this rests
   on, by its place. [blocked]: a projection from a type variable was taken for
   `?`, which holds only until the variable is known.

   [is1] and [is2] say the same as [left] and [right] of the types themselves,
   whatever they are written as: arguments that do not matter can differ, and
   how a `?` came about, and `Id(?)` is `?`. Found only if asked, as names have
   to be followed for it. [unmatched]: the variables bound on the way here that
   are in what one of the two says where the other has `?`. */
type met = {
  ty: t,
  left: bool,
  right: bool,
  is1: Lazy.t(bool),
  is2: Lazy.t(bool),
  unmatched: list(TyVar.t),
  on: int,
  blocked: bool,
};
let on_nothing = Int.max_value;

let yes = Lazy.from_val(true);
let no = Lazy.from_val(false);
let both = (a: Lazy.t(bool), b: Lazy.t(bool)): Lazy.t(bool) =>
  if (phys_equal(a, yes) || phys_equal(b, no)) {
    b;
  } else if (phys_equal(b, yes) || phys_equal(a, no)) {
    a;
  } else {
    lazy(Lazy.force(a) && Lazy.force(b));
  };

/* The meet of two types that are the same: [ty], the first. */
let is_first = (ty: t): met => {
  ty,
  left: true,
  right: true,
  is1: yes,
  is2: yes,
  unmatched: [],
  on: on_nothing,
  blocked: false,
};

/* The head [ty] reduces to, and whether that rests on a projection from a type
   variable, which is taken for `?`. */
let reduce_head = (ctx: Ctx.t, ty: t): (t, bool) => {
  let blocked = ref(false);
  let ty = weak_head_normalize(~on_variable=() => blocked := true, ctx, ty);
  (ty, blocked^);
};

/* Whether [ty] is `?`, however it is written. */
let is_hole = (ctx: Ctx.t, ty: t): bool =>
  is_unknown(ty)
  || (
    switch (reduce_head(ctx, ty)) {
    | (ty, blocked) => !blocked && is_unknown(ty)
    }
  );

/* The variables of [bound] that are free in [ty]. */
let among = (bound: list(TyVar.t), ty: t): list(TyVar.t) =>
  List.is_empty(bound)
    ? []
    : List.filter(free_vars(ty), ~f=List.mem(bound, ~equal=TyVar.equal));

/* The meet of `?` and [ty], which is [ty]: `?` is the first of the two, or, with
   [flipped], the second. */
let with_unknown =
    (~flipped: bool, ~bound: list(TyVar.t), ctx: Ctx.t, ty: t): met => {
  let hole =
    switch (term_of(ty)) {
    | Unknown(_) => yes
    | Var(_)
    | TypParamAp(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Parens(_)
    | Projector(_) => lazy(is_hole(ctx, ty))
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | TypTuple(_)
    | ProofOf(_)
    | Path(_)
    | TypeMember(_)
    | Sig(_) => no
    };
  let variables = among(bound, ty);
  let met = {
    ...is_first(ty),
    unmatched: List.is_empty(variables) || Lazy.force(hole) ? [] : variables,
  };
  flipped
    ? {
      ...met,
      right: false,
      is2: hole,
    }
    : {
      ...met,
      left: false,
      is1: hole,
    };
};

/* A recursive type, or recursive function at arguments, as one side of a pair:
   [fn] is the recursion, and [at] the type, `?` for each argument that does
   not matter. Types that differ in those only are the same ([usage]). The
   definition hands on `?` for them too ([without_idle_calls]), so no type that
   it unfolds to has one. The arguments are reduced ([reduce_within]), so that one
   that is only written in another way is seen not to have changed. */
type call = {
  fn: t,
  at: t,
};

/* [tys] with the [i]th of the variables of [bound] in them, in the order that they
   come up in, called `#i`, and those variables. What a variable bound on the way
   is called says nothing, so types that are the same so are the same but for
   that. Only for comparing them. */
let anonymous =
    (~bound: list(TyVar.t), tys: list(t)): (list(t), list(TyVar.t)) =>
  switch (
    List.fold(tys, ~init=[], ~f=(xs, ty) => union(xs, among(bound, ty)))
  ) {
  | [] => (tys, [])
  | variables =>
    let names =
      List.mapi(variables, ~f=(i, _) =>
        Var(TyVar.of_written("#" ++ Int.to_string(i))) |> temp
      );
    let binders =
      List.map(variables, ~f=x => (Var(x): TPat.term) |> TPat.temp);
    (List.map(tys, ~f=subst_many(names, binders)), variables);
  };

/* A pair of types assumed to meet, as they are being met: their own meet, where
   it comes up again below, is called [name]. [as_both]: it is first taken to be
   both of the two, as it is wherever nothing tells them apart. [is1] and [is2]:
   whether it is, of the types (as in [met]).

   It comes up again where the two [sides] do, `?` for each argument that does not
   matter, but for what the variables bound on the way are called: [variables] are
   those in it, and the [sides] are [anonymous]. So [name] is a function of them. */
type assumed = {
  calls: (option(call), option(call)),
  sides: list(t),
  variables: list(TyVar.t),
  name: TyVar.t,
  as_both: bool,
  is1: Lazy.t(bool),
  is2: Lazy.t(bool),
  mutable came_up: bool,
};

/* What a meet asks of two types: their meet, or that of two recursive types by
   their definitions as written. By hash (TypHash), so that each copy of a pair
   finds what is known of it. */
type question =
  | Meet((TypHash.t, TypHash.t))
  | By_definitions((TypHash.t, TypHash.t));

/* What is known while one meet is found. [settled]: the pairs met so far, None
   for two that do not meet. A type with names in it is small, and can stand for
   one that is huge: records of eight fields, five levels deep, are forty fields
   written and 32,768 to walk through. With each pair settled once, the work is
   in proportion to what is written.

   That two types do not meet holds for good, unless the limit was met on the
   way, which [given_up] counts. That they do may rest on a pair
   that is still only assumed to. [resting] are the questions so answered, the
   latest first: they are gone through again when that pair is settled.

   VALID while the one meet goes on. By hash, so for every copy of a pair, in
   every scope on the way: ctx grows only by variables named apart from it and
   from both types (the INVARIANT at [meet_within]), so one name means one thing
   throughout. A binder that keeps the name of an alias, as [shadows] lets that
   of the alias's own definition, would break this, and is renamed here
   (`~apart`). The answer is given with the ids of the pair that asks where it is
   one of the two, and with those of the first copy where it is neither. The
   same goes for [usages], by the hash of the function.

   [steps]: the pairs looked at. Most meets are of small types and take a few,
   less than it costs to keep anything, or to make the tables, so this starts
   after some. */
let steps_to_settle = 100;
type known = {
  /* Whether a pair of tuples whose labels only may fit does not meet. */
  labels_known: bool,
  settled: Lazy.t(Hashtbl.t(question, option(met))),
  mutable resting: list(question),
  mutable steps: int,
  mutable given_up: int,
  /* What TypWalk.work was when it was last looked at. */
  mutable counted: int,
  /* Whether definitions are compared as written ([by_definitions]), and whether
     that said of two types, at the arguments they have, that one says less than
     it may. */
  by_definitions: bool,
  mutable said_less: bool,
  /* And the function without idle calls. */
  usages: Lazy.t(Hashtbl.t(TypHash.t, (usage, t))),
};

/* Whether two types are the same as written, but for how a `?` came about: by
   hash, as a walk through types that hold one object in many places can be
   long. */
let same = (ty1: t, ty2: t): bool =>
  phys_equal(ty1, ty2)
  || (
    switch (TypHash.hash(ty1), TypHash.hash(ty2)) {
    | (Some(h1), Some(h2)) => Poly.equal(h1, h2)
    | (None, _)
    | (_, None) => fast_equal(ty1, ty2)
    }
  );

/* Whether two entries say the same of their labels, as types: `_` is no label,
   and a label hole is one whatever was written there. And whether they say it in
   the same writing, but for the ids. */
let same_claim = (c1: TupleEntry.claim, c2: TupleEntry.claim): bool => {
  let says = (c: TupleEntry.claim): option(Label.status) =>
    switch (c) {
    | Open => None
    | Closed => Some(NoLabel)
    | Written(_, l) => Some(Label.status(l))
    };
  Option.equal(Label.equal_status, says(c1), says(c2));
};
let same_written_claim = (c1: TupleEntry.claim, c2: TupleEntry.claim): bool =>
  switch (c1, c2) {
  | (Open, Open)
  | (Closed, Closed) => true
  | (Written(_, l1), Written(_, l2)) => Label.equal(l1, l2)
  | (Open | Closed | Written(_), _) => false
  };

/* Whether [side], one of two types, lists all that their meet [met] does, beside
   the parts that both have: the entries of a sum, and how many types a `poly` or
   an `abs` takes. A hole for them says less than the thing itself, and the meet
   has what the other side says. The two are of one form, or this is not asked of
   them: another form is met by what it reduces to. Tuples have as many entries on
   both sides, and what those say of their labels is looked at where they are lined
   up ([same_claim]). */
let lists_all = (side: t, met: t): bool =>
  switch (term_of(side), term_of(met)) {
  | (Sum(entries), Sum(met)) =>
    let names = sm =>
      List.filter_map(
        sm,
        ~f=
          fun
          | ConstructorMap.Variant(c, _, _) => Some(c)
          | BadEntry(_) => None,
      );
    let entries_named = String.Set.of_list(names(entries));
    List.for_all(names(met), ~f=Set.mem(entries_named))
    && Bool.equal(
         ConstructorMap.has_bad_entry(entries),
         ConstructorMap.has_bad_entry(met),
       );
  /* The members, and the hole that could be more. */
  | (Sig(side), Sig(met)) =>
    let (side, met) = (Sig.items(side), Sig.items(met));
    Bool.equal(Sig.has_hole_item(side), Sig.has_hole_item(met))
    && List.for_all(
         Sig.members(met),
         ~f=Sig.contains(Sig.index_members(Sig.members(side))),
       );
  | (Poly(tp, _), Poly(tp_met, _))
  | (TypAbs(tp, _), TypAbs(tp_met, _)) =>
    !TPat.binds_any_number(tp) || TPat.binds_any_number(tp_met)
  /* No other form has more than its parts. */
  | _ => true
  };

/* Lattice meet on types. This was called 'join' in the 2019 Hazelnut live paper,
   but we're now calling it 'meet' to clarify that Unknown represents the top
   (least precise) element in the precision ordering: specific types dominate Unknown.

   RECURSION. A recursive type is what it unfolds to, without end. Two uses of
   one recursive function are compared by the arguments that matter ([usage]).
   Any other pair with a recursive type in it is assumed to meet ([assumed])
   while what the two unfold to is met. A pair that comes up again, by whatever
   names for the variables bound on the way ([anonymous]), meets, as
   nothing has told the two apart: only a contractive type unfolds
   ([non_contractive]), so there was a type former on the way (Amadio and
   Cardelli). Its meet is then the type being made, `rec X -> …`, unless that
   turns out to be one of the two; with variables bound on the way in the pair,
   `rec X -> abs p -> …` at them.

   Without arguments that change, finitely many pairs can come up, and this
   ends: those that do not matter are left out of every call that a definition
   makes to itself ([without_idle_calls]), so they are in neither side of a pair,
   and a new name for a variable is no change.

   With arguments that change it may not: `P((a, a))` below `P(a)` is a new pair
   at every step, and seven that are permuted come in 5,040 orders. What is below
   a function that is called again, in a pair that has not come up, is [growing],
   and limited by [work] and
   [max_growing_calls]. When either runs out the answer is None: the two count
   as different, though they might be the same. That is the safe side. Some(_)
   lets a value of one type be used as the other, so it is only given for a pair
   compared to its end; None at worst marks a program that is well typed, or
   leaves a cast in place at run time. So two definitions of one type whose
   recursion changes an argument that matters stay undecided. Issue #3384 says
   why there is no simple way to decide them.

   WRITING. Names, applications, projections and wrappers say nothing by
   themselves: a type is what it reduces to. Two types are met by their heads,
   and are the same as soon as they are so as written. Whatever else is asked of
   a type is asked of what it reduces to: whether it is a `?` ([is_hole]), and
   whether a call has come up before ([call]). Asked of the text, the answer
   would depend on which side is reduced first, and on how a call hands its
   parameter on.

   Binding forms (`poly`, `abs`) meet when their bodies do under a shared
   binder ([shared_binders]). An application with deferred slots is an implicit
   `abs` over them: `Result(String, _)` is met as `abs d -> Result(String, d)`
   (TypDeferral.expand, which reducing it to its head does), so with one written
   out, and with another whose slots are at other places.

   What the meet is called, if it is one of the two, is found on the way
   ([met]). A pair assumed to be both, and used so, that turns out to be neither
   is gone through again, this time with nothing assumed to be so in it
   ([as_both]), so that all of it is made.

   [at_top]: nothing recursive has been looked into yet. [bound]: the variables
   bound on the way, those that ctx grew by.

   INVARIANT: ctx grows only by abstract variables, named apart from it and
   from both types, so a name free in either type means the same all along, and
   what is [known] holds all along. */
let rec meet_within =
        (
          ~work: ref(int),
          ~known: known,
          ~assumed: list(assumed),
          ~growing: int,
          ~at_top: bool,
          ~as_both: bool,
          ~bound: list(TyVar.t),
          ctx: Ctx.t,
          ty1: t,
          ty2: t,
        )
        : option(met) => {
  known.steps = known.steps + 1;
  incr(TypWalk.work);
  switch (term_of(ty1), term_of(ty2)) {
  /* Most pairs are of these. */
  | (Atom(c1), Atom(c2)) =>
    Atom.equal_cls(c1, c2) ? Some(is_first(ty1)) : None
  | (Label(l1), Label(l2)) =>
    LabeledTuple.equal_label(l1, l2) ? Some(is_first(ty1)) : None
  | (Var(x1), Var(x2)) when TyVar.equal(x1, x2) => Some(is_first(ty1))
  | (
      Unknown(_),
      Atom(_) | Var(_) | List(_) | Arrow(_) | Prod(_) | Sum(_) | TypParamAp(_) |
      Rec(_) |
      Poly(_),
    ) =>
    Some(with_unknown(~flipped=false, ~bound, ctx, ty2))
  | (
      Atom(_) | Var(_) | List(_) | Arrow(_) | Prod(_) | Sum(_) | TypParamAp(_) |
      Rec(_) |
      Poly(_),
      Unknown(_),
    ) =>
    Some(with_unknown(~flipped=true, ~bound, ctx, ty1))
  /* Any other pair, whatever its forms, is for the general case. */
  | _ =>
    meet_terms(
      ~work,
      ~known,
      ~assumed,
      ~growing,
      ~at_top,
      ~as_both,
      ~bound,
      ctx,
      ty1,
      ty2,
    )
  };
}
and meet_terms =
    (
      ~work: ref(int),
      ~known: known,
      ~assumed: list(assumed),
      ~growing: int,
      ~at_top: bool,
      ~as_both: bool,
      ~bound: list(TyVar.t),
      ctx: Ctx.t,
      ty1: t,
      ty2: t,
    )
    : option(met) => {
  let meet_under =
    meet_within(~work, ~known, ~assumed, ~growing, ~at_top, ~as_both);
  let meet = meet_under(~bound);
  let spend = (cost: int) => work := work^ - cost;
  if (growing > 0) {
    spend(TypWalk.work^ - known.counted);
  };
  known.counted = TypWalk.work^;

  /* Whether what is found is kept by now, and types are looked at by their
     hashes only: from the start where arguments grow. */
  let long = growing > 0 || known.steps >= steps_to_settle;

  /* What the meets of the parts say of the whole. */
  let (left, right) = (ref(true), ref(true));
  let (is1, is2) = (ref(yes), ref(yes));
  let unmatched = ref([]);
  let on = ref(on_nothing);
  let blocked = ref(false);
  let forget = () => {
    left := true;
    right := true;
    is1 := yes;
    is2 := yes;
    unmatched := [];
    on := on_nothing;
    blocked := false;
  };
  let note = (met: met) => {
    left := left^ && met.left;
    right := right^ && met.right;
    is1 := both(is1^, met.is1);
    is2 := both(is2^, met.is2);
    if (!List.is_empty(met.unmatched)) {
      unmatched := union(met.unmatched, unmatched^);
    };
    on := met.on < on^ ? met.on : on^;
    blocked := blocked^ || met.blocked;
  };
  let part = (ty1, ty2) => {
    let+ met = meet(ctx, ty1, ty2);
    note(met);
    met.ty;
  };
  /* The bodies of two binding forms, both bound by [tp]. */
  let part_under = (tp, ty1, ty2) => {
    let bound = TPat.tyvars_of(tp) @ bound;
    let+ met = meet_under(~bound, bind_apart(ctx, tp), ty1, ty2);
    note(met);
    met.ty;
  };
  /* [ty], made of the meets of the parts, or the one of the two that the meet
     is, by the names it has there. The parts say of a side whether it is the meet
     in them ([note]). What else the meet has, a side has too or it is not the
     meet: that is looked at here, for every form ([lists_all]). */
  let whole = (ty: t): met => {
    let (all1, all2) = (lists_all(ty1, ty), lists_all(ty2, ty));
    if (!all1) {
      left := false;
      is1 := no;
    };
    if (!all2) {
      right := false;
      is2 := no;
    };
    if (!all1 || !all2) {
      unmatched :=
        union(among(bound, ty1), union(among(bound, ty2), unmatched^));
    };
    {
      ty: left^ ? ty1 : right^ ? ty2 : ty,
      left: left^,
      right: right^,
      is1: is1^,
      is2: is2^,
      unmatched: unmatched^,
      on: on^,
      blocked: blocked^,
    };
  };
  let first = Some(is_first(ty1));
  let give_up = () => {
    known.given_up = known.given_up + 1;
    None;
  };
  /* The answer to a question, if it was not settled before, and settled now. */
  let settle = (question, (ty1, ty2), answer) => {
    let hashed =
      !long ? None : Option.both(TypHash.hash(ty1), TypHash.hash(ty2));
    switch (hashed) {
    | None => answer()
    | Some(hashes) =>
      let question = question(hashes);
      switch (Hashtbl.find(Lazy.force(known.settled), question)) {
      | Some(Some(met)) =>
        Some({
          ...met,
          /* Equal types can have other names. */
          ty: met.left ? ty1 : met.right ? ty2 : nameless(met.ty),
        })
      | Some(None) => None
      | None =>
        let given_up = known.given_up;
        let met = answer();
        if (Option.is_some(met) || known.given_up == given_up) {
          Hashtbl.set(Lazy.force(known.settled), ~key=question, ~data=met);
        };
        if (Option.exists(met, ~f=met => met.on < on_nothing)) {
          known.resting = [question, ...known.resting];
        };
        met;
      };
    };
  };
  /* What was found since [before], while the pair at [place] was assumed to
     meet, now that it was [met] or not. If it is both of the two, all it was
     assumed to be is so, and what rests on it rests on what that does. If not,
     those answers have to be found again where they are needed. So has a type
     that was made meanwhile, as it can have the name of that pair in it. */
  let settle_resting = (~before, ~place, met: option(met)) => {
    let rec go = resting =>
      if (phys_equal(resting, before)) {
        before;
      } else {
        switch (resting) {
        | [] => before
        | [question, ...resting] =>
          let resting = go(resting);
          switch (met, Hashtbl.find(Lazy.force(known.settled), question)) {
          | (Some({ left: true, right: true, on, _ }), Some(Some(answer)))
              when answer.left || answer.right =>
            /* An answer that rests on a pair further out may rest on this one
               as well, and so on what this one does. */
            let on = answer.on >= place ? on : min(answer.on, on);
            Hashtbl.set(
              Lazy.force(known.settled),
              ~key=question,
              ~data=
                Some({
                  ...answer,
                  on,
                }),
            );
            on < on_nothing ? [question, ...resting] : resting;
          | _ =>
            Hashtbl.remove(Lazy.force(known.settled), question);
            resting;
          };
        };
      };
    known.resting = go(known.resting);
  };
  let usage_and_calls = fn => {
    let find = () => {
      let used = usage(ctx, fn);
      (used, without_idle_calls(used, fn));
    };
    switch (TypHash.hash(fn)) {
    | Some(key) =>
      Hashtbl.find_or_add(Lazy.force(known.usages), key, ~default=find)
    | None => find()
    };
  };
  let usage = fn => fst(usage_and_calls(fn));
  /* The variables bound on the way that stand for types: those of a `poly` or an
     `abs`, and no name of a function (by_definitions). */
  let variables =
    lazy(
      List.filter(bound, ~f=x =>
        switch (Ctx.lookup_tvar_typ_kind(ctx, x)) {
        | Some(Type) => true
        | Some(_)
        | None => false
        }
      )
    );
  let anonymous = tys =>
    List.is_empty(bound)
      ? (tys, []) : anonymous(~bound=Lazy.force(variables), tys);

  /* A pair with a recursive type in it. */
  let call_of = (ty: t): option(call) => {
    let+ { head, args, _ } = recursive_spine(ty);
    let (used, fn) =
      List.is_empty(args)
        ? (lazy(usage(head)), head)
        : {
          let (used, fn) = usage_and_calls(head);
          (lazy(used), fn);
        };
    let (_, args) =
      List.fold_map(
        args,
        ~init=0,
        ~f=(i, arg) => {
          let slots = TypDeferral.slots(arg);
          let slots' =
            List.mapi(slots, ~f=(j, slot) =>
              parameter_matters(Lazy.force(used), i + j)
                ? reduce_within(ctx, slot) : Unknown(Internal) |> temp
            );
          (i + List.length(slots), argument_group(slots'));
        },
      );
    let at =
      List.fold(args, ~init=fn, ~f=(fn, arg) => TypParamAp(fn, arg) |> temp);
    {
      fn,
      at,
    };
  };
  let at_variables = (fn, variables) =>
    List.is_empty(variables)
      ? fn
      : TypParamAp(
          fn,
          argument_group(List.map(variables, ~f=x => Var(x) |> temp)),
        )
        |> temp;
  let through_recursion = (): option(met) => {
    forget();
    let calls = (call_of(ty1), call_of(ty2));
    let side = (call, ty) =>
      Option.value_map(call, ~default=ty, ~f=c => c.at);
    let (sides, variables) =
      anonymous([side(fst(calls), ty1), side(snd(calls), ty2)]);
    let met_before = (pair: assumed) =>
      List.for_all2_exn(pair.sides, sides, ~f=same);
    switch (List.findi(assumed, ~f=(_, pair) => met_before(pair))) {
    | Some((i, { name, as_both, is1, is2, _ } as pair)) =>
      pair.came_up = true;
      Some({
        ty: at_variables(Var(name) |> temp, variables),
        left: as_both,
        right: as_both,
        is1,
        is2,
        /* What is unmatched in the pair is found where it came up first, by the
           names it has there. */
        unmatched:
          List.equal(TyVar.equal, variables, pair.variables) ? [] : variables,
        on: List.length(assumed) - 1 - i,
        blocked: false,
      });
    | None =>
      /* The same function again, at arguments, in a pair that has not come up:
         they have changed, by themselves or against the other side. */
      let again = (call, before) =>
        switch (call, before) {
        | (Some(call), Some(before)) =>
          !phys_equal(call.at, call.fn) && same(call.fn, before.fn)
        | (Some(_) | None, Some(_) | None) => false
        };
      let grows =
        List.exists(assumed, ~f=({ calls: (c1, c2), _ }) =>
          again(fst(calls), c1) || again(snd(calls), c2)
        );
      let growing = grows ? growing + 1 : growing;
      if (growing > 0) {
        List.iter([fst(calls), snd(calls)], ~f=call =>
          Option.iter(call, ~f=({ at, _ }) =>
            Option.iter(recursive_spine(at), ~f=({ args, _ }) =>
              List.iter(args, ~f=arg => spend(size_up_to(work^, arg)))
            )
          )
        );
      };
      if (growing > 0 && (work^ <= 0 || growing > max_growing_calls)) {
        give_up();
      } else {
        /* As a [call], so that no argument grows for nothing. */
        let unfolded = (call, ty) =>
          switch (call) {
          | Some({ at, _ }) => unfold_once(ctx, at)
          | None => Some(ty)
          };
        let* ty1' = unfolded(fst(calls), ty1);
        let* ty2' = unfolded(snd(calls), ty2);
        /* One of the names the two have for themselves. */
        let name =
          List.find_map([fst(calls), snd(calls)], ~f=call =>
            switch (Option.map(call, ~f=({ fn, _ }) => term_of(fn))) {
            | Some(Rec(tp, _)) => TPat.tyvar_of_utpat(tp)
            /* A call is of a `rec`. */
            | _ => None
            }
          )
          |> Option.value(~default=TyVar.of_written("X"))
          |> TyVar.fresh(~taken=is_bound(ctx));
        let tp: TPat.t = Var(name) |> TPat.temp;
        /* [name] in the meet made of the pair, bound. */
        let closed = ty =>
          switch (variables) {
          | _ when !List.mem(free_vars(ty), name, ~equal=TyVar.equal) => ty
          | [] => Rec(tp, ty) |> temp
          | _ =>
            let binders =
              List.map(variables, ~f=x => (Var(x): TPat.term) |> TPat.temp);
            let binder: TPat.t =
              switch (binders) {
              | [tp] => tp
              | _ => (Tuple(binders): TPat.term) |> TPat.temp
              };
            let fn = Rec(tp, TypAbs(binder, ty) |> temp) |> temp;
            at_variables(fn, variables);
          };
        let place = List.length(assumed);
        let rec go = (~as_both, ~is1, ~is2) => {
          let before = known.resting;
          let pair = {
            calls,
            sides,
            variables,
            name,
            as_both,
            is1,
            is2,
            came_up: false,
          };
          let met =
            meet_within(
              ~work,
              ~known,
              ~at_top=false,
              ~as_both,
              ~assumed=[pair, ...assumed],
              ~growing,
              ~bound,
              bind_apart(ctx, tp),
              ty1',
              ty2',
            )
            |> Option.map(~f=met =>
                 {
                   ...met,
                   ty: met.left || met.right ? met.ty : closed(met.ty),
                   on: met.on >= place ? on_nothing : met.on,
                 }
               );
          settle_resting(~before, ~place, met);
          switch ((met: option(met))) {
          /* It is gone through again for the text of its meet. Whether that is
             one of the two types is found: if it is under the assumption that
             it is, it is, as nothing in it says less. */
          | Some({ left: false, right: false, is1, is2, _ })
              when as_both && pair.came_up =>
            go(~as_both=false, ~is1, ~is2)
            |> Option.map(~f=(met: met) =>
                 {
                   ...met,
                   is1,
                   is2,
                 }
               )
          | Some(_)
          | None => met
          };
        };
        let met =
          as_both
            ? go(~as_both, ~is1=yes, ~is2=yes)
            : go(~as_both, ~is1=no, ~is2=no);
        let+ met = met;
        note(met);
        whole(met.ty);
      };
    };
  };
  /* Two recursive types by their definitions, as they are written, with one name
     for both. It decides functions whose arguments grow alike, as unfolding
     could not. None if the definitions do not meet.

     CONDITION. The meet M of the definitions of F and G, at the meet of their
     arguments, is the meet of F and G at their own, in two cases ([holds_at]).

     One: no variable of the definitions, a parameter or their name, is in what
     one of the two says where the other has `?` ([unmatched]). Then both have
     each variable in the same places. Whatever else they differ in is the same
     at any arguments, and met once and for all; at a parameter are the meets of
     the arguments, and a recursive call is again of such a pair.

     Two: M is F, and so are the meets of the arguments F's. If each place in
     F's definition says at least what that place in G's says, and each argument
     of F at least what G's says, then F at its arguments says at least what G
     does at its own, at every depth, as a recursive call is again of such a
     pair. So the meet is F at its arguments. The same with G for F.

     Otherwise M can say more than the two do. Where one uses its parameter `a`
     and the other has `?`, M has `a`, but the meet of F(?) and G(Int) has what
     F has, `?`. Where one calls itself at `?` and the other at `a`, the
     arguments are alike here and not in the call. And where one calls itself
     and the other has `?`, M calls itself, though that place is only the one's.
     Such a pair has to be unfolded. */
  let by_definitions = (ty1: t, ty2: t): option(met) =>
    switch (term_of(ty1), term_of(ty2)) {
    | (Rec(tp1, body1), Rec(tp2, body2)) =>
      let (tp, body1, body2) =
        shared_binder(~apart=true, ctx, tp1, body1, tp2, body2);
      /* What the two hand on that matters to neither tells nothing of them. */
      let (body1, body2) = {
        let (used1, used2) = (usage(ty1), usage(ty2));
        let idle = i =>
          !parameter_matters(used1, i) && !parameter_matters(used2, i);
        let is_any =
          List.existsi(used1.params, ~f=(i, _) => idle(i))
          && List.length(used1.params) == List.length(used2.params);
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(name) when is_any => (
            without_idle_arguments(~idle, name, body1),
            without_idle_arguments(~idle, name, body2),
          )
        | Some(_)
        | None => (body1, body2)
        };
      };
      let+ met =
        meet_within(
          ~work,
          ~known,
          ~assumed,
          ~growing,
          ~at_top=false,
          ~as_both,
          ~bound=TPat.tyvars_of(tp) @ bound,
          bind_apart(
            ~typ_kind=
              TypKind.of_param_count(List.length(usage(ty1).params)),
            ctx,
            tp,
          ),
          body1,
          body2,
        );
      {
        ...met,
        ty: met.left ? ty1 : met.right ? ty2 : Rec(tp, met.ty) |> temp,
      };
    /* Only a `rec` is defined by what it says of itself. */
    | _ => None
    };
  /* Whether the meet of two definitions is that of the types at [args1] and
     [args2], the meets of which have been noted, and that of the definitions
     with them. What is unmatched in a definition is so in the types around it
     wherever an argument is put there. */
  let holds_at = (fn: met, args1: list(t), args2: list(t)): bool => {
    let (around, own) =
      List.partition_tf(
        fn.unmatched,
        ~f=List.mem(bound, ~equal=TyVar.equal),
      );
    note({
      ...fn,
      unmatched:
        List.is_empty(own)
          ? around
          : List.fold(args1 @ args2, ~init=around, ~f=(xs, arg) =>
              union(among(bound, arg), xs)
            ),
    });
    /* A place where one says less can be one that says the same at these
       arguments. */
    if (!List.is_empty(own)) {
      known.said_less = true;
    };
    List.is_empty(own) || Lazy.force(is1^) || Lazy.force(is2^);
  };
  /* The meet of the arguments of two uses of recursive functions that meet. If a
     parameter matters to both, its arguments have to meet. If only to one, the
     other has a `?` where that one uses it, and the meet its argument. If to
     neither, the types are the same whatever the arguments are, and no time is
     spent on those: two that are the same are kept, a `?` gives way to the
     other, and any other two become `?`, in either order. */
  let part_of_args = (fn1, fn2, args1, args2): option(list(t)) => {
    let (used1, used2) = (usage(fn1), usage(fn2));
    let rec go = (i, args1, args2) =>
      switch (args1, args2) {
      | ([], []) => Some([])
      | ([arg1, ...args1], [arg2, ...args2]) =>
        let slot = (i, slot1, slot2) => {
          let+ met =
            switch (
              parameter_matters(used1, i),
              parameter_matters(used2, i),
            ) {
            | (true, true) => meet(ctx, slot1, slot2)
            | (true, false) =>
              let is_same = same(slot1, slot2);
              Some({
                ...is_first(slot1),
                right: is_same,
                is2: is_same ? yes : no,
                unmatched: among(bound, slot1),
              });
            | (false, true) =>
              let is_same = same(slot1, slot2);
              Some({
                ...is_first(slot2),
                left: is_same,
                is1: is_same ? yes : no,
                unmatched: among(bound, slot2),
              });
            | (false, false) =>
              let (left, right) = (
                is_hole(ctx, slot1),
                is_hole(ctx, slot2),
              );
              Some(
                if (same(slot1, slot2)) {
                  is_first(slot1);
                } else if (right) {
                  {
                    ...is_first(slot1),
                    right: false,
                  };
                } else if (left) {
                  {
                    ...is_first(slot2),
                    left: false,
                  };
                } else {
                  {
                    ...is_first(Unknown(Internal) |> temp),
                    left: false,
                    right: false,
                  };
                },
              );
            };
          note(met);
          met.ty;
        };
        let slots1 = TypDeferral.slots(arg1);
        let* slots =
          ListUtil.map2_opt(
            ((j, slot1), slot2) => slot(i + j, slot1, slot2),
            List.mapi(slots1, ~f=(j, slot) => (j, slot)),
            TypDeferral.slots(arg2),
          );
        let* slots = Option.all(slots);
        let+ args = go(i + List.length(slots), args1, args2);
        [argument_group(slots), ...args];
      | ([], [_, ..._])
      | ([_, ..._], []) => None
      };
    go(0, args1, args2);
  };
  /* Two uses of recursive functions. The functions are one if their
     definitions are the same, however they are written: a name in one may be
     an alias, `N(I(a), P([a]))` for `N(a, P([a]))`, and an argument given in a
     deferred slot, `T(b, _)([a])` for `T(b, [a])`. If the definitions only
     meet, for a `?` in one, so do the types where [by_definitions] says. */
  let of_calls = (call1: recursive_spine, call2: recursive_spine) => {
    let fn =
      same(call1.head, call2.head)
        ? {
          let+ met = first;
          {
            ...met,
            ty: call1.head,
          };
        }
        : !known.by_definitions
            ? None
            : settle(
                hashes => By_definitions(hashes),
                (call1.head, call2.head),
                () => by_definitions(call1.head, call2.head),
              );
    switch (fn) {
    | Some({ blocked: false, _ } as fn) =>
      let args = part_of_args(call1.head, call2.head, call1.args, call2.args);
      switch (args) {
      | Some(args) when holds_at(fn, call1.args, call2.args) =>
        Some(
          whole(
            List.fold(args, ~init=fn.ty, ~f=(fn, arg) =>
              TypParamAp(fn, arg) |> temp
            ),
          ),
        )
      | None when Lazy.force(fn.is1) && Lazy.force(fn.is2) => None
      | Some(_)
      | None => through_recursion()
      };
    | Some({ blocked: true, _ })
    | None => through_recursion()
    };
  };
  let is_call = ty => Option.is_some(recursive_head(ty));
  /* A side as it is compared: the head it reduces to, and whether that rests on
     a projection from a type variable (reduce_head). */
  let side = (ty: t): (t, bool) =>
    switch (term_of(ty)) {
    | TypParamAp(_) when is_call(ty) => (ty, false)
    | TypParamAp(_) =>
      let (head, blocked) = reduce_head(ctx, ty);
      /* One that is stuck, its callee a type variable, is its own head. */
      (same(head, ty) ? ty : head, blocked);
    | Var(_)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_) => reduce_head(ctx, ty)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    /* Its entries are gone through as they are reduced. */
    | Prod(_)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | TypTuple(_)
    | ProofOf(_)
    /* And so are its members. */
    | Sig(_)
    | Path(_)
    | TypeMember(_) => (ty, false)
    };
  /* [ty] without what only wraps a type. */
  let rec unwrapped = ty =>
    switch (term_of(ty)) {
    | Parens(ty)
    | Projector(_, ty) => unwrapped(ty)
    /* Any other form says something of its own. */
    | _ => ty
    };
  /* A path to a type member is the name of a type, and kept as any name is. */
  let is_projection = ty =>
    switch (term_of(ty)) {
    | ProdProjection(_) => Option.is_none(member_definition(ctx, ty))
    | ProdExtension(_) => true
    /* No other form takes entries from a tuple. */
    | _ => false
    };
  /* SYMMETRY. Both sides are reduced before anything is asked of either, and
     what is asked is asked of the two heads. So no answer can depend on which
     side is written as something that reduces, or on which is reduced first.
     Whether a head is blocked is said of the side: what is blocked is no `?`,
     as it can turn out to be another type. A `?` that is none of these meets
     whatever the other can turn out to be, so then it does not matter. */
  let of_heads = () => {
    let ((head1, blocked1), (head2, blocked2)) = (side(ty1), side(ty2));
    let is_hole = (head, blocked) => !blocked && is_unknown(head);
    if (phys_equal(head1, ty1) && phys_equal(head2, ty2)) {
      None;
    } else {
      switch (is_hole(head1, blocked1), is_hole(head2, blocked2)) {
      | (true, false) =>
        Some(Some(with_unknown(~flipped=false, ~bound, ctx, ty2)))
      | (false, true) =>
        Some(Some(with_unknown(~flipped=true, ~bound, ctx, ty1)))
      | (true, true)
      | (false, false) =>
        let met = meet(ctx, head1, head2);
        blocked := blocked1 || blocked2;
        Some(
          /* A projection is not kept as it was written. */
          is_projection(ty1) || is_projection(ty2)
            ? Option.map(met, ~f=met =>
                {
                  ...met,
                  blocked: met.blocked || blocked^,
                }
              )
            : Option.map(
                met,
                ~f=met => {
                  note(met);
                  whole(met.ty);
                },
              ),
        );
      };
    };
  };
  /* Two signatures. They have the same members, in any order, value members by
     name and type members by name, but for those that a hole among the items of
     the other stands for; and each two of one name meet. The meet has the items
     of the first, then the members only the second has, then a hole if both
     have one.

     Every member is paired by its name before any two are compared, and then
     each is read on its own, with a sibling's definition for the sibling. So
     what a member's type says of a sibling does not depend on the order of the
     items, or on which pairs were compared before. */
  let of_signatures = (xs, ys): option(met) => {
    let items1 = ClosedSig.items(xs);
    let hole1 = Sig.has_hole_item(items1);
    let hole2 = Sig.has_hole_item(ClosedSig.items(ys));
    let read1 = resolved_items(Closed(xs));
    let members1 = Sig.members(read1);
    let members2 = sig_members(Closed(ys));
    let (_, values2) as index2 = Sig.index_members(members2);
    let lacks = index => List.filter(~f=m => !Sig.contains(index, m));
    let only1 = lacks(index2, members1);
    let only2 = lacks(Sig.index_members(members1), members2);
    if (!List.is_empty(only1)
        && !hole2
        || !List.is_empty(only2)
        && !hole1
        /* A hole can be filled by a member that the other lacks. */
        || known.labels_known
        && (hole1 || hole2)) {
      None;
    } else {
      /* Each item of the first as written, read on its own, and its type's
         meet, if it declares a member. */
      let compare_item = (written, item) => {
        let compared = (ty, other) =>
          (
            switch (other) {
            | None => Some(is_first(ty))
            | Some(other) => meet(ctx, ty, other)
            }
          )
          |> Option.map(~f=met => {
               note(met);
               (written, item, Some(met));
             });
        switch (Sig.member_of_item(item)) {
        | None => Some((written, item, None))
        | Some(Val(x, ty)) => compared(ty, Map.find(values2, x))
        | Some(Type(x, Hidden(ps, sum))) =>
          switch (Sig.find_hidden(members2, x)) {
          | Some((qs, _)) when List.length(ps) != List.length(qs) => None
          | Some((_, other)) =>
            switch (sum, other) {
            | (Some(a), Some(b)) => compared(a, Some(b))
            | (None, None) => Some((written, item, None))
            | _ => None
            }
          | None when Sig.has_type(members2, x) => None
          | None => Some((written, item, None))
          }
        | Some(Type(x, Visible(_)))
            when Option.is_some(Sig.hidden_params(members2, x)) =>
          None
        | Some(Type(x, Visible(ty))) =>
          compared(ty, Sig.find_type_def(members2, x))
        };
      };
      let+ compared =
        Option.all(List.map2_exn(items1, read1, ~f=compare_item));
      /* An item keeps its form, and its type as written where the meet is that.
         If an earlier member's type is another now (a type member, or a module
         or value member a later path goes through), a reference to it no longer
         says what it did, so later items are given as read on their own. */
      let (_, items) =
        List.fold_map(
          compared,
          ~init=true,
          ~f=(same_before, (written, item, met: option(met))) => {
            let same_after =
              same_before
              && (
                switch (item.term, met) {
                | (SigType(_) | SigLet(_) | SigModule(_), Some({ left, _ })) => left
                | (SigType(_) | SigLet(_) | SigModule(_), None)
                | (Invalid(_) | EmptyHole | MultiHole(_), _) => true
                }
              );
            let out =
              switch (met) {
              | None when Sig.declares_type(item) => Some(written)
              | None => None
              | Some({ left: true, _ }) when same_before => Some(written)
              | Some({ ty, _ }) => Some(Sig.map_typ(_ => ty, item))
              };
            (same_after, out);
          },
        );
      let items = List.filter_opt(items);
      let hole = hole1 && hole2 ? [TempGrammar.Sig.empty_hole()] : [];
      whole(
        Sig(
          Closed(
            ClosedSig.of_items(
              items @ List.map(only2, ~f=Sig.item_of_member) @ hole,
            ),
          ),
        )
        |> temp,
      );
    };
  };
  let rec answer = () =>
    switch (term_of(ty1), term_of(ty2)) {
    | _ when growing > 0 && work^ <= 0 => give_up()
    | (Parens(_) | Projector(_), _)
    | (_, Parens(_) | Projector(_)) =>
      meet(ctx, unwrapped(ty1), unwrapped(ty2))
    /* Identical types are their own meet, whatever their form. Where they have a
       `?`, how it came about is looked at one by one. */
    | _
        when
          long
            ? same(ty1, ty2) && !has_unknown(ty1)
            : Equality.syntactic.typ(ty1, ty2) => first
    | (Unknown(p1), Unknown(p2)) =>
      let ty = Unknown(meet_type_provenance(p1, p2)) |> temp;
      left := equal(ty, ty1);
      right := equal(ty, ty2);
      Some(whole(ty));
    | (Unknown(_), _) =>
      Some(with_unknown(~flipped=false, ~bound, ctx, ty2))
    | (_, Unknown(_)) => Some(with_unknown(~flipped=true, ~bound, ctx, ty1))
    /* of_heads and of_forms name every form. */
    | _ =>
      switch (of_heads()) {
      | Some(met) => met
      | None => of_forms()
      }
    }
  /* Two types that are their own heads. */
  and of_forms = () =>
    switch (term_of(ty1), term_of(ty2)) {
    | (ProdProjection(_), ProdProjection(_))
        when same_hidden(~same_type=equal_up_to_aliases(ctx), ctx, ty1, ty2) => first
    | (
        Unknown(_) | Parens(_) | Projector(_) | ProdProjection(_) |
        ProdExtension(_),
        _,
      )
    | (
        _,
        Unknown(_) | Parens(_) | Projector(_) | ProdProjection(_) |
        ProdExtension(_),
      ) =>
      /* None of these is a head to be compared. */
      None
    | (Var(n1), Var(n2)) when TyVar.equal(n1, n2) => first
    | (TypParamAp(_), TypParamAp(_)) when is_call(ty1) && is_call(ty2) =>
      let* call1 = recursive_spine(ty1);
      let* call2 = recursive_spine(ty2);
      of_calls(call1, call2);
    /* Tried only once on the way, or types in types would be compared twice at
       every step inwards. */
    | (Rec(_), Rec(_)) when at_top && known.by_definitions =>
      switch (by_definitions(ty1, ty2)) {
      | Some({ blocked: false, _ } as met) when holds_at(met, [], []) =>
        Some(whole(met.ty))
      | Some(_)
      | None => through_recursion()
      }
    | _ when is_call(ty1) || is_call(ty2) => through_recursion()
    /* A stuck application meets only an application of the same shape. Whatever
       another type's form is, the two are different heads that will never
       reduce, so nothing equals both. */
    | (TypParamAp(f1, a1), TypParamAp(f2, a2)) =>
      let* f = part(f1, f2);
      let+ a = part(a1, a2);
      whole(TypParamAp(f, a) |> temp);
    | (TypParamAp(_), _)
    | (_, TypParamAp(_)) => None
    | (TypTuple(ts1), TypTuple(ts2))
        when List.length(ts1) == List.length(ts2) =>
      let* tys = ListUtil.map2_opt(part, ts1, ts2);
      let+ tys = Option.all(tys);
      whole(TypTuple(tys) |> temp);
    /* A tuple has a meet only with a tuple of the same width. */
    | (TypTuple(_), _) => None
    /* Every recursive type is a call, above. */
    | (Rec(_), _)
    | (_, Rec(_)) => None
    /* An abstract type variable meets only itself. It is a head normal form
       like the type formers below, so it is judged only here, once the other
       side has no head left to reduce: `Id(a)` is `a`. */
    | (Var(_), _) => None
    | (Poly(tp1, body1), Poly(tp2, body2)) =>
      let* (tp, body1, body2) = shared_binders(ctx, tp1, body1, tp2, body2);
      let+ ty_body = part_under(tp, body1, body2);
      /* Its variables are the same at any arguments of the definitions around
         it, so they are none of theirs. */
      unmatched :=
        List.filter(unmatched^, ~f=x =>
          !List.mem(TPat.tyvars_of(tp), x, ~equal=TyVar.equal)
        );
      whole(Poly(tp, ty_body) |> temp);
    | (TypAbs(tp1, body1), TypAbs(tp2, body2)) =>
      let* (tp, body1, body2) = shared_binders(ctx, tp1, body1, tp2, body2);
      let+ ty_body = part_under(tp, body1, body2);
      whole(TypAbs(tp, ty_body) |> temp);
    /* A type function has no meet with a type of another form. */
    | (TypAbs(_), _) => None
    | (Poly(_), _) => None
    | (Atom(_), _) => None
    | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => first
    | (DrvQuoteTy(_), _) => None
    | (Label(name1), Label(name2))
        when LabeledTuple.equal_label(name1, name2) => first
    | (Label(_), _) => None
    | (Arrow(in1, out1), Arrow(in2, out2)) =>
      let* ty_in = part(in1, in2);
      let+ ty_out = part(out1, out2);
      whole(Arrow(ty_in, ty_out) |> temp);
    | (Arrow(_), _) => None
    | (Prod(entries1), Prod(entries2)) =>
      let dedup = entries =>
        remove_duplicate_labels(
          ~duplicate_labels=
            LabeledTuple.get_duplicate_labels(get_label, entries),
          entries,
        );
      let (entries1, entries2) = (dedup(entries1), dedup(entries2));
      let claims = List.map(~f=label_claim);
      /* Entries meet in place: products are not reordered by label here. A
         label not known yet meets any, or with `labels_known` only itself. */
      switch (
        TupleEntry.line_up_all(
          ~shared_holes=known.labels_known,
          claims(entries1),
          claims(entries2),
        )
      ) {
      | Misfit => None
      | MayFit(_) when known.labels_known => None
      | Fit(slots)
      | MayFit(slots) =>
        let+ tys =
          List.map2_exn(entries1, entries2, ~f=(e1, e2) =>
            part(TupleEntry.value(e1), TupleEntry.value(e2))
          )
          |> Option.all;
        let closed =
          List.map2_exn(entries1, entries2, ~f=(e1, e2) =>
            is_closed(e1) || is_closed(e2)
          );
        let met =
          List.map3_exn(slots, tys, closed, ~f=(slot, ty, closed) =>
            closed_if(closed, TupleEntry.with_slot(slot, ty))
          );
        let all_claims = (same, entries) =>
          List.equal(same, claims(entries), claims(met));
        left := left^ && all_claims(same_written_claim, entries1);
        right := right^ && all_claims(same_written_claim, entries2);
        if (!all_claims(same_claim, entries1)) {
          is1 := no;
        };
        if (!all_claims(same_claim, entries2)) {
          is2 := no;
        };
        whole(Prod(met) |> temp);
      };
    | (Prod(_), _) => None
    | (Sum(sm1), Sum(sm2)) =>
      /* Below a growing call only: before the first one no limit can run out. Not
         [spend]: it goes through no more than the arguments counted there. */
      let size = ty => growing > 0 ? size_up_to(max_growing_work, ty) : 0;
      let+ sm = ConstructorMap.meet(~size, equal, part, sm1, sm2);
      whole(Sum(sm) |> temp);
    | (Sum(_), _) => None
    | (List(ty1), List(ty2)) =>
      let+ ty = part(ty1, ty2);
      whole(List(ty) |> temp);
    | (List(_), _) => None
    | (ProofOf(e1), ProofOf(e2)) =>
      Equality.semantic.exp(e1, e2) ? first : None
    | (ProofOf(_), _) => None
    /* An application with a deferred slot is met as the type function it is
       (TypDeferral.expand), so no slot comes here. */
    | (Deferral, _) => None
    | (Sig(Closed(xs)), Sig(Closed(ys))) => of_signatures(xs, ys)
    | (Sig(Open(_)), _)
    | (_, Sig(Open(_))) => raise(Sig.OpenSignature)
    | (Sig(_), _) => None
    /* Signatures meet by their members read on their own, so a reference to a
       sibling meets only itself. */
    | (Path(_), _)
    | (TypeMember(_), _) => None
    };
  is_unknown(ty1) || is_unknown(ty2)
    ? answer() : settle(hashes => Meet(hashes), (ty1, ty2), answer);
};

let found_meet =
    (~labels_known=false, ctx: Ctx.t, ty1: t, ty2: t): option(met) => {
  let find = (~by_definitions) => {
    let known = {
      labels_known,
      settled: lazy(Hashtbl.Poly.create()),
      resting: [],
      steps: 0,
      given_up: 0,
      counted: 0,
      by_definitions,
      said_less: false,
      usages: lazy(Hashtbl.Poly.create()),
    };
    let met =
      meet_within(
        ~work=ref(max_growing_work),
        ~known,
        ~assumed=[],
        ~growing=0,
        ~at_top=true,
        ~as_both=true,
        ~bound=[],
        ctx,
        ty1,
        ty2,
      );
    (met, known.said_less);
  };
  switch (find(~by_definitions=true)) {
  /* Of definitions it is asked whether one says as much as the other at any
     arguments. At those that the types have, only unfolding them can tell. */
  | (Some(met), true) =>
    let unfolded = lazy(fst(find(~by_definitions=false)));
    let or_unfolded = (is, of_) =>
      lazy(
        Lazy.force(is)
        || Option.exists(Lazy.force(unfolded), ~f=met =>
             Lazy.force(of_(met))
           )
      );
    Some({
      ...met,
      is1: or_unfolded(met.is1, met => met.is1),
      is2: or_unfolded(met.is2, met => met.is2),
    });
  | (met, _) => met
  };
};
let meet = (~labels_known=?, ctx: Ctx.t, ty1: t, ty2: t): option(t) =>
  Option.map(found_meet(~labels_known?, ctx, ty1, ty2), ~f=({ ty, _ }: met) =>
    ty
  );

let has_synswitch =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Unknown(SynSwitch) => true
    /* Any other form is what it says. */
    | _ => false
    }
  );
let synswitch_to_internal = (ty: t): t =>
  has_synswitch(ty)
    ? map_term(
        ~f_typ=
          TypWalk.once((continue, ty: t) =>
            switch (ty.term) {
            | Unknown(SynSwitch) => {
                ...ty,
                term: Unknown(Internal),
              }
            /* Every other type is kept, with the same done inside it: also
               right for a type former added later. */
            | _ => continue(ty)
            }
          ),
        ty,
      )
    : ty;

/* Whether [match_synswitch] can fill anything in [ty]: a synswitch, or what a
   tuple's entry leaves open of its label. */
let is_to_fill =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Unknown(SynSwitch) => true
    | Prod(entries) => List.exists(entries, ~f=is_open_entry)
    /* Any other form is what it says. */
    | _ => false
    }
  );
/* [filled]: what each object was found to become with another beside it, so that
   each pair is matched once. */
let rec match_with =
        (~filled: TypWalk.visits(list((t, t))), t1: t, t2: t): t =>
  if (!is_to_fill(t1)) {
    t1;
  } else {
    TypWalk.visit_pair(filled, t1, t2, () => match_within(~filled, t1, t2));
  }
and match_within = (~filled, t1, t2) => {
  let match_synswitch = match_with(~filled);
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
  | (Deferral, _)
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
  /* A type of another form has no matching parts to fill an application's
     synswitches from. */
  | (TypParamAp(_), _) => t1
  | (TypTuple(ts1), TypTuple(ts2)) when List.length(ts1) == List.length(ts2) =>
    TypTuple(List.map2_exn(ts1, ts2, ~f=match_synswitch)) |> rewrap1
  /* Without a tuple of the same width there are no matching parts to fill
     synswitches from. */
  | (TypTuple(_), _) => t1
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
  | (Path(_), _)
  | (TypeMember(_), _)
  | (Sig(_), _) => t1
  };
};
let match_synswitch = (t1: t, t2: t): t =>
  match_with(~filled=TypWalk.visits(), t1, t2);

let all_consistent = (ctx: Ctx.t, tys: list(t)): bool =>
  List.fold(tys, ~init=Some(temp(Unknown(Internal))), ~f=(met, ty) =>
    Option.bind(met, ~f=meet(ctx, ty))
  )
  |> Option.is_some;

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  Option.is_some(meet(ctx, ty1, ty2));

/* As types, and not as they are written: two can differ in an argument that does
   not matter. */
let is_more_precise = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  found_meet(ctx, ty1, ty2)
  |> Option.exists(~f=({ is1, _ }: met) => Lazy.force(is1));

/* Whether [ty] is its own head whatever the ctx: unfold_recursive and
   weak_head_normalize leave it as it is. */
let is_own_head = (ty: t): bool =>
  switch (term_of(ty)) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Poly(_)
  | TypAbs(_)
  | ProofOf(_) => true
  | Var(_)
  | Prod(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* The constructors of the sum [ty] denotes. A recursive type is unrolled,
   and a higher-kinded recursive family at an argument unfolded, so that
   the constructor types do not mention the rec parameter; their payloads
   refer back to the family at their own (possibly different, for
   non-uniform recursion) arguments. The unrolling need not be a sum
   itself: `type T = Either(T(Int), _)` unfolds at `Bool` to
   `Either(T(Int), Bool)`, a sum once reduced. A loop
   (`type T(a) = Id(T(a))`) has no constructors. The `?` in place of an
   ill-kinded type has those of the type function it holds, so that
   `Done(3)` at `M.Res(Int)`, which lacks an argument, is no unknown name:
   `M`'s constructors are found by the expected type alone. Only once, as
   `type T(a) = T(a, a)` holds itself. */
let get_sum_constructors =
    (~pattern=false, ctx: Ctx.t, ty: t): option(sum_map) => {
  let held = (ty: t): t =>
    switch (term_of(ty)) {
    | Unknown(Hole(MultiHole([Typ(ty)]))) => ty
    /* Every other form is the type itself. */
    | _ => ty
    };
  let unfold = pattern ? pattern_head : unfold_recursive;
  let unfolded =
    Option.bind(unfold(ctx, ty), ~f=ty => unfold_recursive(ctx, held(ty)));
  Option.bind(unfolded, ~f=ty =>
    switch (term_of(ty)) {
    | Sum(sm) => Some(sm)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Deferral
    | Label(_)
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
    | Sig(_)
    | Path(_)
    | TypeMember(_) => None
    }
  );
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
  | Deferral
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Prod(_)
  | Sum(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_)
  | Sig(_) => false
  };

let rec is_syn_plus = (ty: t): bool =>
  switch (ty |> term_of) {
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
  | Deferral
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
  | Path(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* The elements of a tuple of two or more. Written bare as an argument, in
   `T(a, b)` or `e@<a, b>`, they are that many arguments, so a single tuple
   argument is written in its own parentheses: `T((a, b))`. */
let tuple_elements = (ty: t): option(list(TupleEntry.t(t))) =>
  switch (term_of(ty)) {
  | Prod([_, _, ..._] as ts) => Some(ts)
  | Prod([] | [_])
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | Path(_)
  | TypeMember(_) => None
  };

let arg_of_entry = (entry: TupleEntry.t(t)): t =>
  switch (entry) {
  | Labeled(eq, _, _) => {
      term: Prod([entry]),
      annotation: eq,
    }
  | Unlabeled(ty) => ty
  };

let entry_of_arg = (ty: t): TupleEntry.t(t) =>
  switch (ty) {
  | { term: Prod([Labeled(_, l, value)]), annotation } =>
    Labeled(annotation, l, value)
  /* Only the shape above comes from a labeled entry (`arg_of_entry`). */
  | _ => Unlabeled(ty)
  };

/* Does the type require parentheses when on the left of an arrow for printing? */
let rec needs_parens = (ty: t): bool =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => needs_parens(ty)
  | Unknown(_)
  | Atom(_)
  | Deferral
  | Label(_)
  | DrvQuoteTy(_)
  | List(_) /* is already wrapped in [] */
  | ProofOf(_)
  | Var(_)
  | Path(_)
  | TypeMember(_) => false
  | ProdProjection(_, _)
  | ProdExtension(_, _)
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
  | Var(x) => TyVar.written(x)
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
  | Deferral => "_"
  | Var(tvar) => TyVar.written(tvar)
  | TypAbs(tv, t) =>
    "abs " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | TypParamAp(t1, t2) =>
    /* A single tuple argument has its own parentheses, `T((a, b))`, and several
       arguments have none, `T(a, b)`. */
    print_head(t1) ++ "(" ++ print_written(t2) ++ ")"
  | TypTuple(ts) => String.concat(~sep=", ", List.map(~f=print_written, ts))
  | Path(Literal(a)) => Atom.to_literal(a)
  | Path(Instantiate(p, t)) =>
    print_head(p) ++ "@<" ++ print_written(t) ++ ">"
  | Path(Narrow(p, t)) =>
    "(" ++ print_written(p) ++ " : " ++ print_written(t) ++ ")"
  | TypeMember(member) => print_written(member_as_written(member))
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
    print_head(t) ++ "." ++ print_written_label(label)
  | ProdExtension(t, label) =>
    print_written(t) ++ " + " ++ print_written(label)
  | Label(name) => name
  | Rec(tv, t) =>
    "rec " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | Poly(tv, t) =>
    "poly " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | ProofOf(_e) => "yes <e> indeed"
  | Sig(s) =>
    let sig_item_str = (item: Sig.t) =>
      switch (item.term) {
      | SigLet(_, p) =>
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
      | SigType(q, tp, t) =>
        (Grammar.equal_modifier(q, Readonly) ? "readonly type " : "type ")
        ++ pretty_print_tvar(tp)
        ++ Option.value_map(t, ~default="", ~f=t => " = " ++ print_written(t))
      | SigModule(_, mp) => "module " ++ mpat_pretty_print(mp)
      | EmptyHole => "?"
      | Invalid(s) => s
      | MultiHole(_) => "?"
      };
    "{ "
    ++ String.concat(~sep="; ", List.map(~f=sig_item_str, Sig.items(s)))
    ++ " }";
  }
/* In `M : A : B`, A ends where the next `:` begins, so it is written as the head
   of a postfix form is. */
and mpat_pretty_print = (~print_type=print_written, mp: TermBase.MPat.t) =>
  switch (IdTagged.term_of(mp)) {
  | Var(x) => x
  | Asc(mp, t) =>
    mpat_pretty_print(~print_type=print_head, mp) ++ " : " ++ print_type(t)
  | Arguments(_)
  | TypeParams(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => "?"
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
/* The head [ty] of a postfix form, `T(a)` or `T.l`: another postfix form or
   a type in its own brackets as is, any other compound type in parentheses,
   as `(abs a -> a)(Int)` is not `abs a -> a(Int)`. */
and print_head = (ty: t): string =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => print_head(ty)
  | TypParamAp(_)
  | ProdProjection(_)
  | Path(_)
  | Prod(_) => print_written(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => paren_pretty_print(ty)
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
  /* `(?)` takes no label, and `?` may. */
  | Unlabeled(t)
      when is_unknown(strip_wrappers(t)) && TupleEntry.type_is_closed(entry) => "(?)"
  | Unlabeled(t) => print_written(t)
  };

let pretty_print = (ty: t): string =>
  print_written(written_apart(cut_to_show(ty)));

let pretty_print_short = (ty: t): string =>
  is_written_within(max_shown, ty) ? pretty_print(ty) : "…";

/* How many parts [ty] is written with, one in two places counted twice, which a
   float has room for. */
let written_size: t => float = {
  /* VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let rec go = ty =>
    ObjectTable.find_or_add(table, ty, () =>
      List.sum((module Float), parts(ty), ~f=go) +. 1.
    );
  go;
};
let written_binders = (tp: TPat.t): list(string) =>
  List.map(TPat.tyvars_of(tp), ~f=TyVar.written);

/* [met], the meet of [a] and [b], by the names that both were written by. [args]:
   what the arguments of names have been found to share, as those of a name are
   in its type again, with names of their own. */
let rec shared_names_with = (~args, ctx: Ctx.t, ~met: t, a: t, b: t): t => {
  /* Without how a token was spelled, which `::` does not keep. */
  let written = ty => all_ids_temp(strip_wrappers(ty));
  if (is_unknown(a)
      || is_unknown(b)
      || equal_with_annotations(written(a), written(b))) {
    met;
  } else {
    /* A normal form has the names of all its parts. */
    let (a, b) = (normalize(ctx, a), normalize(ctx, b));
    let ty = together(~visits=TypWalk.visits(), ~args, ctx, a, b);
    /* The first is quicker, and does not see one type unfolded differently. */
    let is_met = ty =>
      equal_up_to_aliases(ctx, ty, met)
      || is_more_precise(ctx, ty, met)
      && is_more_precise(ctx, met, ty);
    is_met(ty)
      ? ty
      : with_shared(
          ~args,
          ctx,
          a,
          b,
          written_shorter(ctx, a, b)
          |> Option.filter(~f=is_met)
          |> Option.value_or_thunk(~default=() => normalize(ctx, met)),
        );
  };
}
/* Of two normal forms, the one that says all that both say; if both do, the one
   written shorter, then the first by its text, whichever came first. */
and written_shorter = (ctx: Ctx.t, a: t, b: t): option(t) => {
  let key = x => (written_size(x), pretty_print(x));
  let says_all = (x, y) => is_more_precise(ctx, x, y);
  switch (says_all(a, b), says_all(b, a)) {
  | (true, true) => Some(Poly.compare(key(b), key(a)) < 0 ? b : a)
  | (true, false) => Some(a)
  | (false, true) => Some(b)
  | (false, false) => None
  };
}
/* Two normal forms, part by part. */
and together = (~visits, ~args, ctx: Ctx.t, a: t, b: t): t => {
  let (a, b) = (strip_wrappers(a), strip_wrappers(b));
  let shorter = lazy(fast_equal(a, b) ? None : written_shorter(ctx, a, b));
  let find = () =>
    switch (term_of(a), term_of(b)) {
    | (Unknown(_), _) => b
    | (_, Unknown(_)) => a
    /* One can be unfolded further, its parts elsewhere than in the other. */
    | (Rec(_), _)
    | (_, Rec(_)) when Option.is_some(Lazy.force(shorter)) =>
      Option.value(Lazy.force(shorter), ~default=a)
    | (Rec(tp, _) | Poly(tp, _), Rec(tp', _) | Poly(tp', _))
        when Poly.compare(written_binders(tp'), written_binders(tp)) < 0 =>
      together(~visits, ~args, ctx, b, a)
    | (Rec(tp, x) | Poly(tp, x), Rec(tp', y) | Poly(tp', y)) =>
      /* The binder of [a], whatever is called like it around it. */
      let (_, tp, x) = under_binder(ctx, tp, x);
      switch (shared_binders(ctx, tp', y, tp, x)) {
      | Some((shared, y, x)) =>
        let xs = TPat.tyvars_of(shared);
        let visits = TypWalk.under(xs, visits);
        let args = TypWalk.under(xs, args);
        let body = together(~visits, ~args, bind_apart(ctx, shared), x, y);
        let (term, rewrap) = unwrap(a);
        switch (term) {
        | Rec(_) => rewrap(Rec(shared, body))
        /* The only other form with a binder here. */
        | _ => rewrap(Poly(shared, body))
        };
      | None => a
      };
    /* In any other form by order; shared_names_with finds what does not fit. */
    | _ =>
      let others = ref(parts(b));
      let part = x =>
        switch (others^) {
        | [y, ...rest] =>
          others := rest;
          together(~visits, ~args, ctx, x, y);
        | [] => x
        };
      TypWalk.map_parts(part, a);
    };
  let named = () => with_shared(~args, ctx, a, b, find());
  phys_equal(a, b) ? a : TypWalk.visit_pair(visits, a, b, named);
}
/* [ty] by the names in the lists of both, or in the only list; if none is in
   both, by two that disagree: of the last of each list, which stay however many
   types meet, the first two by where their paths start. */
and with_shared = (~args, ctx: Ctx.t, a: t, b: t, ty: t): t => {
  let called = (name, args): IdTagged.IdTag.called => {
    name,
    args,
  };
  let same_name = (x: IdTagged.IdTag.called, y: IdTagged.IdTag.called) => {
    let arg = (x, y) =>
      TypWalk.visit_pair(args, x, y, () =>
        meet(ctx, x, y)
        |> Option.map(~f=met => shared_names_with(~args, ctx, ~met, x, y))
      );
    switch (List.map2(x.args, y.args, ~f=arg)) {
    | Ok(args) when fast_equal(x.name, y.name) =>
      Option.all(args) |> Option.map(~f=called(x.name))
    | Ok(_)
    | Unequal_lengths => None
    };
  };
  let last = (names: IdTagged.IdTag.names): list(t) =>
    switch (names) {
    | Names(names) =>
      List.last(names)
      |> Option.map(~f=({ name, _ }: IdTagged.IdTag.called) => name)
      |> Option.to_list
    | Disagree(names) => names
    };
  let key = path => (
    Option.map(long_path_root(path), ~f=TyVar.written),
    TypHash.hash(path),
  );
  let compare = (x, y) => Poly.compare(key(x), key(y));
  let names: IdTagged.IdTag.names =
    switch (IdTagged.names(a), IdTagged.names(b)) {
    | (Names([]), names)
    | (names, Names([])) => names
    | (xs, ys) =>
      switch (
        List.filter_map(IdTagged.called(a), ~f=x =>
          List.find_map(IdTagged.called(b), ~f=same_name(x))
        )
      ) {
      | [_, ..._] as both => Names(both)
      | [] =>
        let names = List.dedup_and_sort(last(xs) @ last(ys), ~compare);
        Disagree(List.take(names, 2));
      }
    };
  IdTagged.with_names(names, ty);
};

let shared_names = (ctx: Ctx.t, ~met: t, a: t, b: t): t =>
  shared_names_with(~args=TypWalk.visits(), ctx, ~met, a, b);

let meet_all = (~empty: t, ctx: Ctx.t, ts: list(t)): option(t) =>
  List.fold_left(
    ~f=
      (acc, ty) => {
        let* acc = acc;
        let+ met = meet(ctx, ty, acc);
        shared_names(ctx, ~met, ty, acc);
      },
    ~init=Some(empty),
    ts,
  );

let called_as = (ctx: Ctx.t, a: t, b: t): t =>
  is_more_precise(ctx, a, b) ? shared_names(ctx, ~met=a, a, b) : a;

let as_shown = (ty: t): t =>
  map_term(
    ~f_typ=
      TypWalk.once((continue, ty) => {
        let ty = continue(ty);
        switch (term_of(ty)) {
        | Parens(inner) when Option.is_some(TupleEntry.type_unknown(inner)) => inner
        | _ => ty
        };
      }),
    ty,
  );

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
  /* The annotations of a sum's variants are not terms', wherever the sum is:
     also inside a malformed label, a hole, a proposition or a signature. */
  let _: t =
    map_term(
      ~f_typ=
        (continue, t) => {
          switch (term_of(t)) {
          | Sum(variants) =>
            List.iter(
              ~f=
                fun
                | ConstructorMap.Variant(_, ann, _) => ids := ann.ids @ ids^
                | BadEntry(_) => (),
              variants,
            )
          /* Only a sum has variants. */
          | _ => ()
          };
          continue(t);
        },
      ty,
    );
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
  /* Whether [ty] can stand for a type made of parts: a compound type, an
     abstract type variable, an unknown, or an alias that expands to one. */
  let rec may_have_parts = (~seen=expanded_aliases, ty: t): bool => {
    let ty = strip_wrappers(ty);
    switch (term_of(ty)) {
    | Unknown(_)
    | Path(_)
    | TypeMember(_) => true
    | Var(name) =>
      if (List.mem(seen, name, ~equal=TyVar.equal)) {
        true;
      } else {
        switch (ctx |> Option.bind(~f=Ctx.lookup_alias(_, name))) {
        | Some({ term: Unknown(Hole(Invalid(_))), _ })
        | None => true
        | Some(expanded) => may_have_parts(~seen=[name, ...seen], expanded)
        };
      }
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | ProofOf(_)
    | Sig(_) => false
    | List(_)
    | Arrow(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Rec(_)
    | Poly(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Parens(_)
    | Projector(_)
    | Prod(_)
    | Sum(_) => !List.is_empty(parts(ty))
    };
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
  | (Deferral, Deferral) => []
  | (Deferral, _) => get_ids()
  | (TypeMember(r1), TypeMember(r2))
      when
        Int.equal(r1.up, r2.up)
        && Grammar.equal_member_root(r1.root, r2.root)
        && List.equal(String.equal, r1.path, r2.path) =>
    []
  | (Path(Instantiate(p, x)), Path(Instantiate(q, y)))
  | (Path(Narrow(p, x)), Path(Narrow(q, y))) =>
    diff(~ctx?, p, q) @ diff(~ctx?, x, y)
  | (Path(Literal(a)), Path(Literal(b))) when Atom.equal(a, b) => []
  | (Path(_), _)
  | (TypeMember(_), _) => get_ids()
  | (Var(v1), Var(v2)) when TyVar.equal(v1, v2) => []
  /* What is cut is made of parts. Whether it differs from a compound type, an
     abstract type variable, or an alias for one is not known; an atom or other
     partless type definitely differs. */
  | (Var(cut), _) when TyVar.equal(cut, cut_mark) =>
    may_have_parts(ty') ? [] : get_ids()
  | (_, Var(cut)) when TyVar.equal(cut, cut_mark) =>
    may_have_parts(ty) ? [] : get_ids()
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
  /* A type of another form differs as a whole. */
  | (TypAbs(_), _) => get_ids()
  | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
    diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
  /* A type of another form differs as a whole. */
  | (TypParamAp(_), _) => get_ids()
  | (TypTuple(tys1), TypTuple(tys2))
      when List.length(tys1) == List.length(tys2) =>
    List.map2_exn(tys1, tys2, ~f=diff(~ctx?)) |> List.concat
  /* A type of another form, or a tuple of another width, differs as a whole. */
  | (TypTuple(_), _) => get_ids()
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
