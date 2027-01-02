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
  | ProdProjection
  | ProdExtension
  | Sig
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
        checked: exp.annotation.checked,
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
      ~f_hyp=f,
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
      ~f_hyp=f,
      ~f_label=f,
      ~f_eq=IdTagged.IdTag.replace_temp,
      ty,
    );
};

let uniquify_ids = (ty: t): (t, Id.Map.t(Id.t)) => {
  let seen = ref(Id.Set.empty);
  let replaced = ref(Id.Map.empty);
  /* Most recent id assigned to each duplicated original id in this pre-order
     walk, so incomplete shard masks (including masks carried on a variant
     payload for its enclosing application tile) follow their copy. */
  let latest = ref(Id.Map.empty);
  let distinct = id => {
    let distinct =
      if (Id.Set.mem(seen^, id)) {
        let fresh = Id.is_implicit(id) ? Id.mk_implicit() : Id.mk();
        replaced := Id.Map.set(replaced^, ~key=fresh, ~data=id);
        latest := Id.Map.set(latest^, ~key=id, ~data=fresh);
        fresh;
      } else {
        id;
      };
    seen := Id.Set.add(seen^, distinct);
    distinct;
  };
  let remap_incomplete =
      (incomplete: IdTagged.IdTag.incomplete_tiles)
      : IdTagged.IdTag.incomplete_tiles =>
    switch (incomplete) {
    | [] => []
    | _ =>
      List.map(
        incomplete,
        ~f=((id, mask: IdTagged.IdTag.incomplete_mask)) => {
          let id' = Option.value(Id.Map.find(latest^, id), ~default=id);
          let mask' =
            switch (mask.prefixes) {
            | [] => mask
            | prefixes => {
                ...mask,
                prefixes:
                  List.map(prefixes, ~f=(p: IdTagged.IdTag.shard_prefix) =>
                    {
                      ...p,
                      token_id: distinct(p.token_id),
                      debris: Option.map(p.debris, ~f=distinct),
                    }
                  ),
              }
            };
          (id', mask');
        },
      )
    };
  let made_distinct: 'a. IdTagged.t('a) => IdTagged.t('a) = node => {
    let ids = List.map(~f=distinct, node.annotation.ids);
    let incomplete = remap_incomplete(node.annotation.incomplete);
    {
      ...node,
      annotation: {
        ...node.annotation,
        ids,
        incomplete,
      },
    };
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
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Sig(_) => cont(node')
    };
  };
  let f_eq = (tag: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    let ids =
      switch (products^) {
      | [(given, distinct_ids), ..._]
          when List.equal(Id.equal, tag.ids, given) => distinct_ids
      | [_, ..._]
      | [] => List.map(~f=distinct, tag.ids)
      };
    {
      ...tag,
      ids,
      incomplete: remap_incomplete(tag.incomplete),
    };
  };
  let ty =
    map_term(
      ~f_exp=f,
      ~f_pat=f,
      ~f_typ,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_mod=f,
      ~f_sig=f,
      ~f_mpat=f,
      ~f_hyp=f,
      ~f_label=f,
      ~f_eq,
      ty,
    );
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
  | Unknown(Erased(_) | Internal) => Internal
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
  | Path(_) => ModuleProjection
  | ProdProjection(_) => ProdProjection
  | ProdExtension(_) => ProdExtension
  | Sig(_) => Sig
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
  | ProdProjection => "Tuple projection"
  | ProdExtension => "Tuple extension"
  | Sig => "Signature type"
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
  | Rec(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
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
  | Rec(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Parens(_)
  | Projector(_)
  | Arrow(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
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
  | (Erased(_), _)
  | (_, Erased(_))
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => ty
  };

/* A module root or a sum constructor can be spelled with a token
   that the type parser already read as a built-in type. */
let name_token = (term: term) =>
  switch (term) {
  | Var(name) => Some(name)
  | Atom(cls) => Some(TyVar.of_written(BaseAtom.atom_token(cls)))
  | Sum([]) => Some(TyVar.of_written(BaseAtom.void_token))
  | DrvQuoteTy(s) => Some(TyVar.of_written(DrvSort.to_string(s)))
  | Sum([_, ..._])
  | TypParamAp(_)
  | TypeMember(_)
  | Unknown(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Arrow(_)
  | Prod(_)
  | Sig(_) => None
  };

/* The root of a written module path is a value occurrence. Each
   declaration scopes over later items, even in a signature. */
let rec map_values = (~bind, ~root, ~expression, scope, ty: t): t => {
  let below = map_values(~bind, ~root, ~expression);
  let f_exp = (_, e) => expression(scope, e);
  /* An unfinished type can hold expressions even without a path.
     Those expressions see the same earlier members as a path root. */
  if (!TypWalk.has_module_path(ty) && !TermBase.holds_expressions(ty)) {
    ty;
  } else {
    let f_typ =
      TypWalk.once((continue, ty: t) => {
        let (term, wrap) = unwrap(ty);
        switch (term) {
        | Path(Select(_)) =>
          TypWalk.map_value_path(
            ~written=true,
            ~in_type=below(scope),
            (go, p) => {
              let (term, rewrap) = unwrap(p);
              switch (Option.bind(name_token(term), ~f=TyVar.as_written)) {
              | Some(x) =>
                let y = root(scope, x);
                String.equal(x, y) ? p : Var(TyVar.of_written(y)) |> rewrap;
              | None => go(p)
              };
            },
            ty,
          )
        | Sig(Open(items)) =>
          let items =
            List.folding_map(
              items,
              ~init=scope,
              ~f=(scope, item) => {
                let item =
                  TermBase.Sig.map_term(
                    ~f_typ=(_, ty) => below(scope, ty),
                    ~f_exp=(_, e) => expression(scope, e),
                    item,
                  );
                let scope =
                  switch (Sig.declared_value(item)) {
                  | Some((x, _)) => bind(scope, x)
                  | None => scope
                  };
                (scope, item);
              },
            );
          Sig(Open(items)) |> wrap;
        | _ => continue(ty)
        };
      });
    map_term(~f_typ, ~f_exp, ty);
  };
};

let entry_unknown = TupleEntry.type_unknown;
let label_claim = TupleEntry.type_claim;

let closed_if = TupleEntry.close_type_if;
let is_closed = TupleEntry.type_is_closed;
let map_entries = TupleEntry.map_types;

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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Sig(_)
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => IdTagged.ids(ty)
  };

/* A product entry labeled by statics rather than written by the user */
let labeled_entry = (name: LabeledTuple.label, ty: t): TupleEntry.t(t) =>
  Labeled(IdTagged.IdTag.temp(), Label.temp(Label(name)), ty);

let unknown_with_constructors = (ty: t): t =>
  Unknown(Hole(MultiHole([Typ(ty)]))) |> temp;
let ill_kinded = unknown_with_constructors;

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

/* A substitution visits arguments, not the spelling of an alias. When
   crossing a signature boundary also rebase the paths themselves. A
   reference resolved to its definition may no longer be a path. */
let map_names = (~paths=false, ~keep=(_, _) => true, ~f: t => t, ty: t): t => {
  let path = (name, args) =>
    if (!paths) {
      Some(name);
    } else if (!keep(name, args)) {
      None;
    } else {
      let mapped = f(name);
      switch (term_of(mapped)) {
      | Var(_)
      | TypeMember(_)
      | Path(_)
      | ProdProjection(_) => Some(mapped)
      | _ => None
      };
    };
  switch (IdTagged.names(ty)) {
  | Names([]) => ty
  | Names(names) =>
    IdTagged.with_called(
      List.filter_map(names, ~f=({ name, args }) =>
        Option.map(path(name, args), ~f=(name): IdTagged.IdTag.called =>
          {
            name,
            args: List.map(args, ~f),
          }
        )
      ),
      ty,
    )
  | Disagree(names) when paths =>
    IdTagged.with_names(
      Disagree(List.filter_map(names, ~f=name => path(name, []))),
      ty,
    )
  | Disagree(_) => ty
  };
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

/* Two occurrences of one signature hole have the same possible
   fillings. Two separately written holes can be filled independently.
   Only casts need to distinguish the sites. Their memoized comparisons
   must make the same distinction, even inside another type. */
let item_holes = items => List.filter(items, ~f=Sig.is_hole);

let hole_site = item =>
  Option.value(IdTagged.place(item), ~default=Sig.rep_id(item));

let hash_for_cast = {
  let rec go = (ty: t) =>
    !has_hole_item(ty)
      ? TypHash.hash(ty)
      : TypHash.remember_cast(
          ty,
          () => {
            let* h = TypHash.hash(ty);
            let sites =
              switch (ty.term) {
              | Sig(s) =>
                List.map(item_holes(Sig.items(s)), ~f=item =>
                  TypHash.of_string(Id.to_string(hole_site(item)))
                )
              | _ => []
              };
            let+ parts = Option.all(List.map(TypWalk.parts(ty), ~f=go));
            TypHash.combine(38, [h, ...sites @ parts]);
          },
        );
  go;
};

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
    !List.is_empty(items) && List.for_all(items, ~f=Sig.is_whole_hole);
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

/* A path through a sibling still needs its owner. A sibling bound
   inside an argument, as in f@<{type T; let x:T}>, does not. Keeping
   that argument intact lets an unfolding recognise it in the body. */
let needs_owner = ty => TypWalk.member_depth(ty) > 0;

/* The visits of a pass over a type for which only the number of signatures
   around a part matters: those of each number. So a signature that is shared is
   gone through once for each, however many hold it. */
let visits_by_depth_from = (make: int => TypWalk.visits(t)) => {
  let table = Hashtbl.create((module Int));
  up => Hashtbl.find_or_add(table, up, ~default=() => make(up));
};
let visits_by_depth = () =>
  visits_by_depth_from(_ => TypWalk.visits_keeping(~after=0));

/* [ty], the type of an item of a signature, with [f] of each reference in it to
   a member of that signature, or, by [out] more, of one further out, in its
   place: of its `TypeMember` leaves, those that lead out of all the signatures
   inside [ty]. Pass [after] explicitly so all items use the same visits
   even when there is nothing to do after a projection. */
let map_refs_out =
    (~after: (int, t) => t, ~f: (~out: int, Grammar.member_ref, t) => t)
    : (t => t) => {
  let visits_at = visits_by_depth();
  let rec at_depth = (~up: int): (t => t) => {
    let visits = visits_at(up);
    let rec go = ty =>
      if (!needs_owner(ty)) {
        ty;
      } else {
        map_term(
          ~f_typ=
            (continue, ty) =>
              TypWalk.visit(visits, ty, ()
                /* One object stays one where no reference leads out. */
                =>
                  if (TypWalk.member_depth(ty) <= up) {
                    ty;
                  } else {
                    let ty = map_names(~paths=true, ~f=go, ty);
                    let (term, rewrap) = unwrap(ty);
                    switch (term) {
                    | TypeMember(member) =>
                      member.up >= up
                        ? f(~out=member.up - up, member, ty) : ty
                    | Sig(Closed(items)) =>
                      let inside = at_depth(~up=up + 1);
                      Sig(
                        Closed(ClosedSig.map(Sig.map_typ(inside), items)),
                      )
                      |> rewrap;
                    /* A sibling's name closes a tuple entry even when its
                       definition is a hole. As in substitution, keep it
                       closed when replacing the reference by the definition. */
                    | Prod(entries) =>
                      Prod(map_entries(go, entries)) |> rewrap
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
                    | Rec(_)
                    | Poly(_)
                    | TypAbs(_)
                    | TypParamAp(_)
                    | TypTuple(_)
                    | ProdExtension(_) => continue(ty)
                    | Path(_)
                    | ProdProjection(_) => after(up, continue(ty))
                    };
                  }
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
  map_refs_out(
    ~after=(_, ty) => ty,
    ~f=(~out, member, ty) => out == 0 ? f(member, ty) : ty,
  );

/* An abstract type can stand directly in this signature (T) or
   behind a module that it binds (B.T). Read the latter as one
   selection, never as a substitution for B's type. */
let map_dependencies_at = (~f) => {
  let rec owner = (~call=false, up, sel, labels) =>
    switch (term_of(sel)) {
    | TypeMember({ up: depth, root: ValueRoot(name) }) when depth >= up =>
      Some((depth - up, call, [name, ...labels]))
    | Path(Select(left, ModuleStep, { term: Label(name), _ })) =>
      owner(~call, up, left, [name, ...labels])
    | Path(Call(fn, arg)) =>
      switch (owner(~call=true, up, fn, labels)) {
      | Some(_) as found => found
      | None => owner(~call=true, up, arg, labels)
      }
    | Prod(entries) =>
      List.find_map(entries, ~f=e =>
        owner(~call, up, TupleEntry.value(e), labels)
      )
    | Path(Instantiate(p, _)) => owner(~call=true, up, p, labels)
    | Parens(p)
    | Projector(_, p)
    | Path(Narrow(p, _)) => owner(~call, up, p, labels)
    | _ => None
    };
  map_refs_out(
    ~f=
      (~out, member, ty) =>
        switch (member.root) {
        | TypeRoot(x) => f(~up=member.up - out, ~out, ~call=false, [x], ty)
        | ValueRoot(_) => ty
        },
    ~after=
      (up, ty) =>
        switch (term_of(ty)) {
        | Path(Select(sel, TypeStep, { term: Label(name), _ })) =>
          switch (owner(up, sel, [name])) {
          | Some((out, call, path)) => f(~up, ~out, ~call, path, ty)
          | None => ty
          }
        | _ => ty
        },
  );
};

let map_dependencies = (~f) =>
  map_dependencies_at(~f=(~up as _, ~out, ~call, path, ty) =>
    f(~out, ~call, path, ty)
  );

/* Read on its own, an item can still depend on the signature that
   contains it. References bound inside a nested signature stay local. */
let find_dependency = (~f, ty) =>
  if (!needs_owner(ty)) {
    None;
  } else {
    let name = ref(None);
    ignore(
      map_dependencies(
        ~f=
          (~out, ~call, path, ty) => {
            Option.iter(f(~out, ~call, path), ~f=x => name := Some(x));
            ty;
          },
        ty,
      ),
    );
    name^;
  };
let dependency =
  find_dependency(~f=(~out as _, ~call, path) =>
    call ? List.last(path) : Some(String.concat(~sep=".", path))
  );

/* [ty], the type of an item of a signature, as it is read inside [by] more
   signatures. */
let further_in = (~by: int): (t => t) =>
  map_refs_out(
    ~after=(_, ty) => ty,
    ~f=
      (~out as _, member, ty) => {
        let (_, rewrap) = unwrap(ty);
        TypeMember({
          ...member,
          up: member.up + by,
        })
        |> rewrap;
      },
  );

/* A signature must be closed before substitution reads its members. */
let rec subst = (s: t, x: TPat.t): (t => t) => {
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
    let made = Known.made();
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
      /* With all that is known of the modules in it. */
      | Path(_) when !List.mem(mentioned_vars(ty), str, ~equal=TyVar.equal) => ty
      | Atom(_)
      | TypeMember(_) => ty
      | Label(name) => Grammar.Label(name) |> rewrap
      | Deferral => ty
      | Unknown(Hole(MultiHole([Typ(ty)]))) =>
        Unknown(Hole(MultiHole([Typ(go(ty))]))) |> rewrap
      | Unknown(prov) => Unknown(prov) |> rewrap
      | Arrow(ty1, ty2) => Arrow(go(ty1), go(ty2)) |> rewrap
      | TypParamAp(ty1, ty2) => TypParamAp(go(ty1), go(ty2)) |> rewrap
      | TypTuple(ts) => TypTuple(List.map(~f=go, ts)) |> rewrap
      | Prod(tys) => Prod(map_entries(go, tys)) |> rewrap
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
      | Path(_) => TypWalk.map_parts(~made, go, ty)
      | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
      | Sig(Open(_)) => raise(Sig.OpenSignature)
      /* The items bind nothing by name, but a member can be referred to in
         [s], by where it is, which is further out from in here. */
      | Sig(Closed(items)) =>
        let go = needs_owner(s) ? subst(further_in(~by=1, s), x) : go;
        Sig(Closed(ClosedSig.map(Sig.map_typ(go), items))) |> rewrap;
      | DrvQuoteTy(_) => ty
      };
    };
    go;
  | None => Fn.id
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

/* Make a module path from a resolved prefix. Its intermediate labels
   all name modules. */
let rec project =
        (~last: Grammar.selection=TypeStep, ty: t, labels: list(string)): t =>
  switch (labels) {
  | [] => ty
  /* `•.m = •`, and a type of it is `?`. */
  | [_, ..._] when Known.is_a_hole(ty) => temp(Unknown(Internal))
  | [name, ...more] =>
    let kind = List.is_empty(more) ? last : Grammar.ModuleStep;
    let step =
      Path(Select(ty, kind, Label.temp(Label(name))))
      |> temp
      |> IdTagged.checked_selection;
    project(~last, step, more);
  };

/* Equality and the join of names pair the same slots. The former
   compares opened types, the latter keeps each relative spelling. */
let corresponding = (others, item) =>
  switch (Sig.member_of_item(item)) {
  | Some(Val(x, ty)) => Some((ty, Sig.find_value(others, x)))
  | Some(TypeManifest(x, ty)) => Some((ty, Sig.find_type_def(others, x)))
  | Some(TypeAbstract(_))
  | None => None
  };

/* A single dot has its sort already. With .. on a signature,
   a concrete type takes precedence over a module's signature.
   The next selection can never change that decision. */
let signature_selection = (kind: option(Grammar.selection), members, name) =>
  switch (kind) {
  | Some(kind) => kind
  | None => Sig.has_type(members, name) ? Grammar.TypeStep : ModuleStep
  };

let member_as_written =
    (~id: option(Id.t)=?, { root, _ }: Grammar.member_ref): t => {
  let name =
    switch (root) {
    | ValueRoot(name)
    | TypeRoot(name) => name
    };
  let ty = Var(TyVar.of_written(name)) |> temp;
  Option.value_map(id, ~default=ty, ~f=id => IdTagged.fast_copy(id, ty));
};

/* [ty], the type of an item of a signature, with each mention of a member in
   [siblings], given as the name it is bound as and what it is called, made a
   reference to the member by where it is: the type `T` is `this.T`, and the
   path `I.T`, projected from the module `I`, `this.I.T`. Inside a signature in
   [ty] the member is as many signatures further out. */
let rec bind_members =
        (~up=0, ~siblings: Ctx.TyVarMap.t(Grammar.member_root), ()): (t => t) => {
  let mentions_one = ty =>
    List.exists(mentioned_vars(ty), ~f=Ctx.TyVarMap.mem(siblings));
  let visits_at = visits_by_depth();
  let rec at_depth = (~up: int): (t => t) => {
    let visits = visits_at(up);
    let rec go = (ty: t): t =>
      map_term(
        ~f_typ=
          (continue, ty) =>
            TypWalk.visit(visits, ty, ()
              /* One object stays one where no member is mentioned. */
              =>
                if (!mentions_one(ty)) {
                  ty;
                } else {
                  let ty = map_names(~paths=true, ~f=go, ty);
                  let (term, rewrap) = unwrap(ty);
                  switch (term) {
                  | Var(x) =>
                    switch (Ctx.TyVarMap.find(siblings, x)) {
                    | Some(root) =>
                      TypeMember({
                        up,
                        root,
                      })
                      |> rewrap
                    | None => ty
                    }
                  | Sig(Closed(items)) =>
                    let inside = at_depth(~up=up + 1);
                    Sig(Closed(ClosedSig.map(Sig.map_typ(inside), items)))
                    |> rewrap;
                  /* Inside the definition of a recursive member, its
                     own name refers to the rec binder at that same site. */
                  | Rec(tp, body) =>
                    switch (TPat.tyvar_of_utpat(tp)) {
                    | Some(x) when Ctx.TyVarMap.mem(siblings, x) =>
                      let close =
                        bind_members(
                          ~up,
                          ~siblings=Ctx.TyVarMap.remove(siblings, x),
                          (),
                        );
                      Rec(tp, close(body)) |> rewrap;
                    | _ => continue(ty)
                    }
                  /* A constructor is no type variable, though map_term walks it as
                     one. */
                  | Sum(sm) =>
                    Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
                  | Path(_)
                  | ProdProjection(_)
                  | Sig(Open(_))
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
                  | Poly(_)
                  | TypAbs(_)
                  | TypParamAp(_)
                  | TypTuple(_)
                  | ProdExtension(_) => continue(ty)
                  };
                }
              ),
        ty,
      );
    go;
  };
  ty => mentions_one(ty) ? at_depth(~up, ty) : ty;
};

let to_member_refs = (~siblings) => bind_members(~siblings, ());

/* An exported value can depend on a module exported alongside it.
   Keep a reference relative to this signature even inside another. */
let bind_paths = (~siblings, ty: t): t =>
  switch (ty.term) {
  | Sig(Closed(items)) =>
    let close = bind_members(~siblings, ());
    {
      ...ty,
      term: Sig(Closed(ClosedSig.map(Sig.map_typ(close), items))),
    };
  | _ => ty
  };

let of_member_refs =
    (~siblings: Ctx.TyVarMap.t(Grammar.member_root)): (t => t) => {
  let names = Hashtbl.Poly.create();
  Ctx.TyVarMap.iteri(siblings, ~f=(~key as x, ~data as root) =>
    Hashtbl.set(names, ~key=root, ~data=x)
  );
  map_member_refs(~f=({ root, _ }, ty) => {
    let (_, rewrap) = unwrap(ty);
    Hashtbl.find(names, root)
    |> Option.value_map(~default=ty, ~f=x => Var(x) |> rewrap);
  });
};

/* Read each member through its owner, or on its own against the closed
   prefix. A signature names types but supplies no module value. */
let leave_signature = (~here) =>
  map_refs_out(
    ~after=(_, t) => t,
    ~f=
      (~out, { up, root }, ty) =>
        if (out > 0) {
          {
            ...ty,
            term:
              TypeMember({
                up: up - 1,
                root,
              }),
          };
        } else {
          here(up, root, ty);
        },
  );

let through = self =>
  leave_signature(~here=(up, root, _) => {
    let self =
      up == 0 || !needs_owner(self) ? self : further_in(~by=up, self);
    switch (root) {
    | ValueRoot(name) => project(~last=ModuleStep, self, [name])
    | TypeRoot(name) => project(self, [name])
    };
  });

let at_args = (fn, args) =>
  List.fold(args, ~init=fn, ~f=(fn, arg) => TypParamAp(fn, arg) |> temp);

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
        | Unknown(Hole(MultiHole(_))) => ty
        | Unknown(Hole(EmptyHole) | SynSwitch | Erased(_) | Internal)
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
        | Path(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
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
      written_at: TPat.place_of_name(tp),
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
      known: Known.nothing,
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
  | SigType(tp, None) =>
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
    | _ => ctx
    }
  | SigType(_, Some(_))
  | SigHole(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => ctx
  };

let bind_local =
    (ctx: Ctx.t, ~name: string, ~binder: IdTagged.t('a), ~path_only, ~typ: t) => {
  /* An evaluated member and a pattern copied by the evaluator keep
     the original binding beside their fresh occurrence. A dependent
     path in a later annotation may still name that original. */
  let (id, source) =
    switch (IdTagged.ids(binder)) {
    | [id] => (id, id)
    | [id, ..._] => (id, Option.value(IdTagged.place(binder), ~default=id))
    | [] => assert(false)
    };
  bind_value(
    ctx,
    ~name=TyVar.at(name, path_only ? PathRoot(id) : Binder(id)),
    ~id=source,
    ~typ,
    ~custom_statics=None,
  );
};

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
  List.fold_left(TPat.binders_of(tp), ~init=ctx, ~f=(ctx, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(name) =>
      Ctx.extend_tvar(
        ctx,
        {
          kind: Abstract,
          typ_kind,
          name,
          in_term: name,
          id: Id.invalid,
          written_at: TPat.place_of_name(b),
        },
      )
    | None => ctx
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
          bind_tpat_abstract(~site=true, ~skip_base=true, ctx, param)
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
          written_at: TPat.place_of_name(b),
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
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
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
        known: Known.nothing,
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
    | ModType(tp, def) =>
      let (ctx, tp, def) = f_decl(ctx, tp, def);
      (ctx, (ModType(tp, def): TermBase.Mod.term) |> rewrap);
    | ModLet(p, def) =>
      let (below, p, def) = binding(ctx, p, def);
      (below, (ModLet(p, def): TermBase.Mod.term) |> rewrap);
    | ModRenamed(labels, p, def) =>
      let (below, p, def) = binding(ctx, p, def);
      (below, (ModRenamed(labels, p, def): TermBase.Mod.term) |> rewrap);
    | ModuleMod(mp, def) =>
      let (below, mp, def) = module_binding(ctx, mp, def);
      (below, (ModuleMod(mp, def): TermBase.Mod.term) |> rewrap);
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
      | Qualified(_)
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

let type_function = (params: list(TPat.t), body: t): t =>
  switch (params) {
  | [] => body
  | [param] => TypAbs(param, body) |> temp
  | [_, ..._] => TypAbs(TPat.fresh(Tuple(params)), body) |> temp
  };

/* A declaration in a malformed type can itself introduce constructors,
   hiding earlier module names. Only their names are needed here.
   Keep the sum in scope in case a later alias reintroduces them. */
let rec declared_sum = (ctx, ty) =>
  switch (term_of(strip_wrappers(ty))) {
  | Sum(ctrs) => Some(ctrs)
  | TypAbs(tp, body)
  | Rec(tp, body) => declared_sum(keep_written(ctx, tp), body)
  | Var(x) => Option.bind(Ctx.lookup_alias(ctx, x), ~f=declared_sum(ctx))
  | _ => None
  };

/* The variable a selection (`m.T`, `m.P.T`, `S(Int)..T`) is rooted at. */
let rec long_path_root = (ty: t): option(TyVar.t) =>
  switch (term_of(ty)) {
  | Var(root) => Some(root)
  /* What has ended is no name in a context. */
  | Path(Literal(_) | Hidden(_) | This) => None
  | Parens(ty)
  | Projector(_, ty)
  | TypParamAp(ty, _)
  | Path(
      Select(ty, _, _) | Call(ty, _) | Instantiate(ty, _) | Narrow(ty, _),
    )
  | ProdProjection(ty, _) => long_path_root(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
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

let at_this = (this: t, path: t): t =>
  switch (path.term) {
  | Path(This) => this
  | _ => path
  };
let resolved = (~this: t, k) =>
  Known.map_members(~f=TypWalk.map_roots(at_this(this)), k);

/* The places of a name that are other modules, itself first if it is one, each with
   that one's path. What is in a module that is at two of them is at the first. */
let aliases_of: Ctx.var_entry => list((t, t)) = {
  let found = ObjectTable.create();
  entry =>
    ObjectTable.find_or_add(
      found,
      entry,
      () => {
        let owner = temp(Var(entry.name));
        List.map(
          Known.first_places(resolved(~this=owner, entry.known)),
          ~f=((first, place)) =>
          (project(~last=ModuleStep, owner, place), first)
        );
      },
    );
};

/* The other module that is at the place [path] of a name. */
let alias_at = ({ name, known, _ }: Ctx.var_entry, path): option(t) => {
  let rec go = (path: t): option(Known.t) =>
    switch (path.term) {
    | Var(x) => Option.some_if(TyVar.equal(x, name), known)
    | Path(Select(p, ModuleStep, { term: Label(member), _ })) =>
      Option.map(go(p), ~f=Known.member(_, member))
    | Parens(p)
    | Projector(_, p) => go(p)
    /* No other path is a place of a name. */
    | _ => None
    };
  Option.bind(go(path), ~f=it => it.at)
  |> Option.map(~f=TypWalk.map_roots(at_this(temp(Var(name)))));
};

/* The name that a path was written by, where it can still be read. */
let written_spelling = (scope, alias) =>
  List.find_map(IdTagged.called(alias), ~f=({ name, _ }) =>
    Option.some_if(List.for_all(free_vars(name), ~f=is_bound(scope)), name)
  )
  |> Option.value(~default=alias);

/* VALID in the scope: the places there of each hidden name, the first one first. */
let places_in_scope: (Ctx.t, TyVar.t) => list(t) = {
  let by_scope = ObjectTable.create();
  (ctx, h) =>
    switch (Ctx.type_scope(ctx)) {
    | [] => []
    | [_, ..._] as scope =>
      Hashtbl.find_or_add(
        ObjectTable.find_or_add(by_scope, scope, Hashtbl.Poly.create),
        h,
        ~default=() =>
        List.fold(scope, ~init=[], ~f=(found, entry: Ctx.entry) =>
          switch (entry) {
          | VarEntry(entry) =>
            List.find_map(aliases_of(entry), ~f=((place, path)) =>
              switch (path.term) {
              | Path(Hidden({ name, _ })) when TyVar.equal(name, h) =>
                Some(place)
              | _ => None
              }
            )
            |> Option.value_map(~default=found, ~f=place => [place, ...found])
          | TVarEntry(_)
          | ConstructorEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_) => found
          }
        )
      )
    };
};
let place_in_scope = (ctx, h) => List.hd(places_in_scope(ctx, h));
let at_places = place_of =>
  TypWalk.map_roots(path =>
    switch (path.term) {
    | Path(Hidden({ name, _ })) =>
      Option.value(place_of(name), ~default=path)
    | _ => path
    }
  );
let hidden_in_scope = ctx => at_places(place_in_scope(ctx));

/* Give the first names of the modules selected by [resolve] and keep the
   views needed to pass the arguments. When leaving a scope, only names
   ending there need to be replaced. [place_of]: the place of a hidden name. */
let spell_path = (~at: Ctx.t, ~resolve, ~place_of, ctx: Ctx.t, path: t): t => {
  let by = (p, alias: option(t)) =>
    switch (alias) {
    /* A hole can stand for either of two different things. It gives neither
       another name, even if both M and M.x have it as their path. */
    | Some(alias) when Known.is_a_hole(alias) => p
    | Some({ term: Path(Call(_) | Instantiate(_)), _ } as alias) =>
      written_spelling(at, alias)
    | Some(alias) => alias
    | None => p
    };
  TypWalk.map_value_path(
    (below, p) => {
      let p = below(p);
      switch (p.term) {
      | Parens(p)
      | Projector(_, p) => p
      /* A view is required at an argument. Adding it at the root
         of an ordinary selection changes the preferred spelling
         and can keep inserting another view under the last one. */
      | Prod(_) => TypWalk.map_parts(written_spelling(at), p)
      | Path(Call(f, x)) =>
        let arg = written_spelling(at, x);
        phys_equal(x, arg)
          ? p
          : {
            ...p,
            term: Path(Call(f, arg)),
          };
      | Var(x) when resolve(x) =>
        Ctx.lookup_var_named(ctx, x)
        |> Option.bind(~f=(entry: Ctx.var_entry) => entry.known.at)
        |> by(p)
      | Path(Select(_, ModuleStep, _)) =>
        long_path_root(p)
        |> Option.filter(~f=resolve)
        |> Option.bind(~f=Ctx.lookup_var_named(ctx))
        |> Option.bind(~f=alias_at(_, p))
        |> by(p)
      /* No other step supplies a name to replace. */
      | _ => p
      };
    },
    path,
  )
  |> at_places(place_of)
  |> (spelled => equal(spelled, path) ? path : spelled);
};

let spelled_path = (~at, ctx, path) =>
  spell_path(
    ~at,
    ~resolve=_ => true,
    ~place_of=place_in_scope(ctx),
    ctx,
    path,
  );

type shown_var = {
  var: TyVar.t,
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
  /* Where to look its name up in the program, if anywhere. None for one that a
     `poly` in the type binds: its name is arbitrary, and stands for no place. */
  written_at: option(Id.t),
  /* Whether nothing in the type binds it. */
  from_outside: bool,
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
      if (TypWalk.member_depth(ty) < 0) {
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
                  | TypeMember({ up, root } as member) =>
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
                      |> Option.map(~f=x => Var(x) |> temp);
                    term_of(
                      Option.value_or_thunk(mention, ~default=() =>
                        member_as_written(~id=rep_id(ty), member)
                      ),
                    )
                    |> rewrap;
                  | Sig(Closed(items)) =>
                    let declared =
                      List.filter_map(
                        ClosedSig.items(items), ~f=(item: Sig.t) =>
                        switch (item.term) {
                        | SigType(tp, _) =>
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
                        | SigHole(_)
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
                  | Path(_)
                  | ProdProjection(_)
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

let members_as_written = (ty: t) => members_as_vars(ty);

let read_in = (~as_root: bool, ctx: Ctx.t, x: TyVar.t): option(TyVar.t) =>
  as_root
    ? Ctx.lookup_module_root(ctx, TyVar.written(x))
      |> Option.map(~f=(v: Ctx.var_entry) => v.name)
    : Ctx.lookup_tvar_as_written(ctx, TyVar.written(x));

let bind_alias =
    (ctx: Ctx.t, tp: TPat.t, ~params: list(TPat.t)): (Ctx.t, Ctx.t) => {
  let outer = bind_binders(ctx, TPat.binders_of(tp));
  (bind_binders(outer, List.concat_map(params, ~f=TPat.binders_of)), outer);
};

/* The type variables of a type that is shown together with [tys] where [ctx] is
   in scope, all in the form they are displayed in. */
let occurrences_among =
    (outside: Ctx.t, tys: list(t)): (t => list(var_occurrence)) => {
  let same_written = (x, y) =>
    String.equal(TyVar.written(x), TyVar.written(y));
  let unbound_in = ty =>
    List.filter(free_vars(ty), ~f=x => !is_bound(outside, x));
  /* The names that a written binder gives and nothing in scope does, in all the
     types. That of a `poly` which nobody wrote and which is left out is read
     in its own type alone: the `a` of another such type is another. */
  let unbound_in_all =
    List.concat_map(tys, ~f=unbound_in)
    |> List.filter(~f=x =>
         switch (TyVar.site(x)) {
         | Some(Binder(id) | PathRoot(id)) => !Id.is_implicit(id)
         | Some(Builtin)
         | None => false
         }
       );
  /* Whether x's written name, read where ctx is in scope, means x. Of the
     names nothing binds that share a written name, the one written as is
     means itself. */
  let reads_as_itself = (~as_root, ~unbound, ctx: Ctx.t, x) => {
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
             node: TPat.rep_id(TPat.unwrap_parens(b)),
             var,
             bound_at: Some(TPat.rep_id(b)),
             written_at: TPat.place_of_name(b),
             from_outside: false,
             shadowed: false,
           }
         )
    );
  let bind = (ctx, tp: TPat.t) => bind_binders(ctx, TPat.binders_of(tp));
  /* What the `poly` of these binders binds stands for no place. */
  let quantified = (tp: TPat.t, found: list(var_occurrence)) => {
    let ids = List.map(TPat.binders_of(tp), ~f=TPat.rep_id);
    List.map(found, ~f=occurrence =>
      !occurrence.from_outside
      && Option.exists(
           occurrence.bound_at,
           ~f=List.mem(ids, ~equal=Id.equal),
         )
        ? {
          ...occurrence,
          written_at: None,
        }
        : occurrence
    );
  };
  /* The type variables of [ty], read where ctx is in scope. */
  let rec occurrences =
          (~unbound: list(TyVar.t), ~as_root=false, ctx: Ctx.t, ty: t)
          : list(var_occurrence) => {
    let occurrences = occurrences(~unbound);
    let in_decl = in_decl(~unbound);
    switch (term_of(ty)) {
    | Var(var) =>
      let (bound_at, written_at, from_outside) =
        switch (Ctx.newest_tvar_or_var(ctx, var)) {
        | Some(`TVar(entry)) => (
            Some(entry.id),
            entry.written_at,
            Option.exists(
              Ctx.lookup_tvar_entry(outside, var),
              ~f=phys_equal(entry),
            ),
          )
        | Some(`Var(entry)) => (
            Some(entry.id),
            IdTagged.place_of_id(entry.id),
            Option.exists(
              Ctx.lookup_var_named(outside, var),
              ~f=phys_equal(entry),
            ),
          )
        | None => (None, None, true)
        };
      [
        {
          node: rep_id(ty),
          var,
          bound_at,
          written_at,
          from_outside,
          shadowed: !reads_as_itself(~unbound, ~as_root, ctx, var),
        },
      ];
    | TypeMember(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_) => []
    | Poly(tp, body) =>
      quantified(tp, binders(tp) @ occurrences(bind(ctx, tp), body))
    | Rec(tp, body)
    | TypAbs(tp, body) => binders(tp) @ occurrences(bind(ctx, tp), body)
    | Parens(ty)
    | Projector(_, ty) => occurrences(~as_root, ctx, ty)
    | Path(Select(ty, _, _)) => occurrences(~as_root=true, ctx, ty)
    | ProdProjection(ty, _) => occurrences(ctx, ty)
    | Path(Literal(_) | This) => []
    /* Shown as a shadowed name is: no one can write it. */
    | Path(Hidden({ name, thing, _ })) =>
      let bound_at =
        switch (TyVar.site(name)) {
        | Some(Binder(id)) => Some(id)
        | Some(Builtin | PathRoot(_))
        | None => None
        };
      [
        {
          node: rep_id(ty),
          var: name,
          bound_at,
          written_at: Option.bind(bound_at, ~f=IdTagged.place_of_id),
          from_outside: false,
          /* `[·]` is no name. */
          shadowed: !Thing.equal(thing, Some_hidden),
        },
      ];
    | Path(Call(p, x)) =>
      occurrences(~as_root=true, ctx, p) @ occurrences(~as_root=true, ctx, x)
    | Path(Instantiate(p, t) | Narrow(p, t)) =>
      occurrences(~as_root=true, ctx, p) @ occurrences(ctx, t)
    | List(ty) => occurrences(ctx, ty)
    | ProdExtension(t1, t2)
    | Arrow(t1, t2)
    | TypParamAp(t1, t2) => occurrences(ctx, t1) @ occurrences(ctx, t2)
    | Sum(sm) => ConstructorMap.free_variables(occurrences(ctx), sm)
    | Prod(tys) =>
      List.concat_map(tys, ~f=entry =>
        occurrences(~as_root, ctx, TupleEntry.value(entry))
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
          | SigType(tp, def) => in_decl(ctx, tp, def)
          | SigLet(_)
          | SigModule(_) => (
              bind_sig_item(ctx, item),
              List.concat_map(of_type, ~f=occurrences(ctx)),
            )
          | Invalid(_)
          | EmptyHole
          | SigHole(_)
          | MultiHole(_) => (
              ctx,
              List.concat_map(of_type, ~f=occurrences(ctx)),
            )
          };
        },
      )
      |> List.concat
    };
  }
  /* Those of `type tp = def`, and ctx below it. */
  and in_decl = (~unbound, ctx, tp, def) => {
    let (head, params) = head_and_params(tp);
    let (ctx_def, ctx) = bind_alias(ctx, head, ~params);
    (
      ctx,
      List.concat_map([head, ...params], ~f=binders)
      @ List.concat_map(
          Option.to_list(def),
          ~f=occurrences(~unbound, ctx_def),
        ),
    );
  };
  ty => {
    let ty = members_as_vars(ty);
    let found =
      occurrences(~unbound=unbound_in(ty) @ unbound_in_all, outside, ty);
    /* One that nothing binds is read as quantified around the type. Where a
       binder in it shadows it somewhere it has primes, and so it has them
       everywhere: `a' -> (poly a -> (a', a))`. */
    let shadowed =
      List.filter_map(found, ~f=({ var, bound_at, shadowed, _ }) =>
        Option.some_if(shadowed && Option.is_none(bound_at), var)
      );
    List.is_empty(shadowed)
      ? found
      : List.map(found, ~f=occurrence =>
          Option.is_none(occurrence.bound_at)
          && List.mem(shadowed, occurrence.var, ~equal=TyVar.equal)
            ? {
              ...occurrence,
              shadowed: true,
            }
            : occurrence
        );
  };
};

/* A variable, and the id that it is bound under. */
type binding = (TyVar.t, option(Id.t));

/* The tags of shadowed bindings that have no site. */
type primes = {
  /* By the written name of the variable. */
  tags: String.Map.t(list((binding, string))),
  /* The names with their tags. */
  given: String.Set.t,
};

/* What tells the variables apart in types that are shown near each other. Each
   part is found when it is first needed, and once for all of them. */
type names = {
  /* The names in the types and in ctx, which none with primes may be. */
  taken: Lazy.t(String.Set.t),
  /* The primes of what the types do not bind themselves. */
  primes: Lazy.t(primes),
  /* The variables with tags, by the places that the tags show. */
  tagged: Lazy.t(Id.Map.t(list(TyVar.t))),
  site_tag: Lazy.t((TyVar.t, Id.t) => string),
};

let binding_of = ({ var, bound_at, _ }: var_occurrence): binding => (
  var,
  bound_at,
);

let find_primes = (primes: primes, (x, id): binding): option(string) =>
  Option.bind(Map.find(primes.tags, TyVar.written(x)), ~f=tags =>
    List.Assoc.find(tags, (x, id), ~equal=((x, id), (x', id')) =>
      TyVar.equal(x, x') && Option.equal(Id.equal, id, id')
    )
  );

/* [primes], and those of each of these occurrences that has none yet and is
   shadowed and written nowhere, [site] giving the place of each. */
let add_primes =
    (
      ~taken: string => bool,
      ~site: Id.t => option(Id.t),
      primes: primes,
      occurrences: list(var_occurrence),
    )
    : primes =>
  List.fold(
    occurrences,
    ~init=primes,
    ~f=(primes, occurrence) => {
      let binding = binding_of(occurrence);
      if (!occurrence.shadowed
          || Option.is_some(Option.bind(occurrence.written_at, ~f=site))
          || Option.is_some(find_primes(primes, binding))) {
        primes;
      } else {
        let written = TyVar.written(occurrence.var);
        let rec free_tag = tag =>
          taken(written ++ tag) || Set.mem(primes.given, written ++ tag)
            ? free_tag(tag ++ "'") : tag;
        let tag = free_tag("'");
        {
          tags:
            Map.add_multi(primes.tags, ~key=written, ~data=(binding, tag)),
          given: Set.add(primes.given, written ++ tag),
        };
      };
    },
  );

let has_tag = (tagged: Id.Map.t(list(TyVar.t)), x: TyVar.t, id: Id.t): bool =>
  Id.Map.find(tagged, id)
  |> Option.exists(~f=List.mem(~equal=TyVar.equal, _, x));

/* A tag shows the start of its site's id: three characters, or as many
   more as tell apart the sites tagged under one written name. Two variables can
   have one site: those of two `typfun`s that were inserted for one `poly`, one
   in the other. The second has its number after the id, `a~441/2`. */
let tag_of_sites =
    (tagged: Id.Map.t(list(TyVar.t))): ((TyVar.t, Id.t) => string) => {
  let start = (len, id) => String.prefix(Id.to_string(id), len);
  let tells_apart = len =>
    !
      List.contains_dup(
        List.concat_map(Id.Map.to_alist(tagged), ~f=((id, xs)) =>
          List.map(xs, ~f=TyVar.written)
          |> List.dedup_and_sort(~compare=String.compare)
          |> List.map(~f=written => written ++ "~" ++ start(len, id))
        ),
        ~compare=String.compare,
      );
  let rec from = len => tells_apart(len) ? len : from(len + 1);
  let start = start(from(3));
  (x, id) => {
    let earlier =
      Id.Map.find(tagged, id)
      |> Option.bind(~f=List.findi(~f=(_, y) => TyVar.equal(x, y)))
      |> Option.value_map(~default=0, ~f=fst);
    start(id) ++ (earlier == 0 ? "" : "/" ++ Int.to_string(earlier + 1));
  };
};

let no_names: names = {
  taken: lazy(String.Set.empty),
  primes:
    lazy({
      tags: String.Map.empty,
      given: String.Set.empty,
    }),
  tagged: lazy(Id.Map.empty),
  site_tag: lazy(tag_of_sites(Id.Map.empty)),
};

/* The names of types with these occurrences where [ctx] is in scope, which are
   shown near those of [beside]. */
let names_of_occurrences =
    (~beside: names, ctx: Ctx.t, occurrences: Lazy.t(list(var_occurrence)))
    : names => {
  let taken =
    lazy({
      let of_ctx =
        List.filter_map(
          ctx.entries,
          ~f=
            fun
            | Ctx.TVarEntry({ name, _ }) => Some(TyVar.written(name))
            | VarEntry(_)
            | ConstructorEntry(_)
            | TheoremEntry(_)
            | LivelitEntry(_) => None,
        );
      let of_types =
        List.map(Lazy.force(occurrences), ~f=({ var, _ }) =>
          TyVar.written(var)
        );
      List.fold(
        of_ctx @ of_types,
        ~init=Lazy.force(beside.taken),
        ~f=Set.add,
      );
    });
  let own_tagged =
    lazy(
      List.filter_map(
        Lazy.force(occurrences), ~f=({ var, written_at, shadowed, _ }) =>
        Option.filter(written_at, ~f=_ => shadowed)
        |> Option.map(~f=id => (id, var))
      )
    );
  let tagged =
    lazy(
      List.fold(
        Lazy.force(own_tagged),
        ~init=Lazy.force(beside.tagged),
        ~f=(tagged, (id, x)) =>
        has_tag(tagged, x, id)
          ? tagged
          : Id.Map.update(tagged, id, ~f=xs =>
              Option.value(xs, ~default=[]) @ [x]
            )
      )
    );
  {
    taken,
    /* What a type does not bind itself is one variable in all the types. A
       binder in a type is not: its id can have been lost, and then differs each
       time it is shown (minted). What ctx binds before what nothing does. */
    primes:
      lazy({
        let (of_ctx, free) =
          List.filter(Lazy.force(occurrences), ~f=o => o.from_outside)
          |> List.partition_tf(~f=({ bound_at, _ }) =>
               Option.is_some(bound_at)
             );
        add_primes(
          ~taken=name => Set.mem(Lazy.force(taken), name),
          ~site=Option.some,
          Lazy.force(beside.primes),
          of_ctx @ free,
        );
      }),
    tagged,
    site_tag:
      lazy(
        List.for_all(Lazy.force(own_tagged), ~f=((id, x)) =>
          has_tag(Lazy.force(beside.tagged), x, id)
        )
          ? Lazy.force(beside.site_tag) : tag_of_sites(Lazy.force(tagged))
      ),
  };
};

/* show_vars_in, for types in the form they are displayed in. */
let show_vars_in_displayed =
    (~ctx: Ctx.t, ~beside: names, tys: list(t))
    : (t => (t, Id.Map.t(shown_var))) => {
  let occurrences = occurrences_among(ctx, tys);
  let names =
    names_of_occurrences(
      ~beside,
      ctx,
      lazy(List.concat_map(tys, ~f=occurrences)),
    );
  /* How each of a type's variables shows, [site] giving the place that an id in
     the type stands for. */
  let show =
      (~site: Id.t => option(Id.t), occurrences: list(var_occurrence))
      : list((Id.t, shown_var)) => {
    let taken = name =>
      Set.mem(Lazy.force(names.taken), name)
      || List.exists(occurrences, ~f=({ var, _ }) =>
           String.equal(TyVar.written(var), name)
         );
    /* First those that all the types share, so that they have the same tag in
       each and no two have one, and then those of this type's own binders. */
    let primes =
      lazy(add_primes(~taken, ~site, Lazy.force(names.primes), occurrences));
    List.map(
      occurrences,
      ~f=occurrence => {
        let site = Option.bind(occurrence.written_at, ~f=site);
        (
          occurrence.node,
          {
            var: occurrence.var,
            written: TyVar.written(occurrence.var),
            tag:
              switch (occurrence.shadowed, site) {
              | (false, Some(_) | None) => None
              | (true, Some(id)) =>
                Some("~" ++ Lazy.force(names.site_tag, occurrence.var, id))
              | (true, None) =>
                find_primes(Lazy.force(primes), binding_of(occurrence))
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
        ~f_hyp=f,
        ~f_label=f,
        ~f_eq=IdTagged.IdTag.replace_temp,
        ty,
      )
      /* Members are told apart by the ids of their names, and what a mention
         of one is made of has no ids. */
      |> members_as_vars
      |> map_term(
           ~f_typ=(go, t) => f(go, WrittenNames.projection(t)),
           ~f_label=f,
         )
      |> uniquify_ids;
    /* A repeated binder's site is that of the binder it repeats. */
    let site = id => {
      let id = Option.value(Id.Map.find(repeats, id), ~default=id);
      Option.some_if(!Id.Set.mem(minted^, id), id);
    };
    (ty, Id.Map.of_list(show(~site, occurrences(ty))));
  };
};

/* The variable a type is, if it is one. */
let var_of = (ty: t): option(TyVar.t) =>
  switch (term_of(ty)) {
  | Var(x) => Some(x)
  | TypeMember(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Sig(_) => None
  };

let written_apart = WrittenNames.typ;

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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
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
        /* An entry that takes no label shows none taken once reduced
           (map_entries, but with each part done once). */
        | Prod(entries) =>
          let done_ = continue(ty);
          switch (tuple_type(done_)) {
          | Entries(reduced) =>
            Prod(TupleEntry.close_types_as(entries, reduced)) |> rewrap
          /* Its parts are mapped, and it is what it was. */
          | MayBeTuple
          | NoTuple => done_
          };
        /* Terms as the user wrote them */
        | Unknown(Hole(MultiHole(_))) => ty
        | Unknown(
            Hole(EmptyHole | Invalid(_)) | SynSwitch | Erased(_) | Internal,
          )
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
        | Path(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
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
  | TypeMember(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | Sig(_)
  | Var(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Path(_)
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

/* Given [among], looks at those types once for all that it then cuts. */
let cut_outer = (~among: list(t)): (t => t) => {
  let fewest = lazy(fewest_levels(among));
  ty =>
    switch (shown_levels(ty)) {
    | None => ty
    | Some(levels) =>
      cut_below(
        Option.value_map(
          Lazy.force(fewest),
          ~default=levels,
          ~f=min(levels),
        ),
        ty,
      )
    };
};

/* Types nested inside non-type terms (Sig, MultiHole) are skipped by
   parts/cut_below; cut them too once the outer type itself is small. */
let cut_nested_terms = (ty: t): t =>
  TermBase.holds_other_terms(ty)
    ? map_term(
        ~f_typ=
          (continue, t) => {
            let t = phys_equal(t, ty) ? t : cut_outer(~among=[], t);
            TermBase.holds_other_terms(t) ? continue(t) : t;
          },
        ty,
      )
    : ty;

let cut_to_show = (~among: list(t)=[]): (t => t) => {
  let cut = cut_outer(~among);
  ty => cut_nested_terms(cut(ty));
};

/* A fold is how the editor shows a written type: a type shown in the
   inspector or a message is the one it hides (#2177). */
let as_displayed = (ty: t): t => ty |> forget_projectors |> apply_written_abs;

/* Put in the form they are displayed in first, as applying can put a variable
   under a binder that shadows it, and repeats nodes, each copy of which is to
   have ids of its own. */
let show_vars_in =
    (~ctx: Ctx.t=Ctx.empty, ~beside=no_names, tys: list(t))
    : (t => (t, Id.Map.t(shown_var))) => {
  let among = List.map(tys, ~f=as_displayed);
  let cut = cut_to_show(~among);
  let show = show_vars_in_displayed(~ctx, ~beside, List.map(among, ~f=cut));
  ty => show(cut(as_displayed(ty)));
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
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypTuple(_)
    | Sig(_)
    | TypeMember(_) => (ty, args)
    };
  go(ty, []);
};
let callee = (ty: t): t => fst(head_and_args(ty));

let selection = (ty: t) =>
  switch (ty.term) {
  | Path(Select(_, kind, _)) => Some(kind)
  | _ => None
  };

/* A module slot and a type slot of the same name are different demands. */
let reproject = (ty: t, operand, label): t => {
  ...ty,
  term:
    switch (selection(ty)) {
    | Some(kind) => Path(Select(operand, kind, label))
    | None => ProdProjection(operand, label)
    },
};

let fast_equal = Equality.semantic.typ;
/* Binder identity and literal value for the value parts of a path.
   Only explicit type arguments admit type equality, including aliases. */
let same_path = (~same_type, a, b) => {
  let comparisons = lazy(TypWalk.visits());
  let rec same = (a, b) =>
    phys_equal(a, b)
    || (
      switch (term_of(a), term_of(b)) {
      | (Path(Select(p, k, l)), Path(Select(q, j, r))) =>
        Grammar.equal_selection(k, j) && Label.equal(l, r) && same(p, q)
      | (Prod(xs), Prod(ys)) =>
        List.equal(
          (x, y) =>
            Option.value(TupleEntry.labels_agree(x, y), ~default=false)
            && same(TupleEntry.value(x), TupleEntry.value(y)),
          xs,
          ys,
        )
      | (Path(Call(f, x)), Path(Call(g, y))) =>
        TypWalk.visit_pair(Lazy.force(comparisons), a, b, () =>
          same(f, g) && same(x, y)
        )
      | (Path(Instantiate(f, x)), Path(Instantiate(g, y))) =>
        same(f, g) && same_type(x, y)
      | (Path(Hidden(h)), Path(Hidden(k))) => Thing.equal(h.thing, k.thing)
      | _ => fast_equal(a, b)
      }
    );
  same(a, b);
};

let fast_equal_with_annotations = Equality.semantic_with_annotations.typ;
let equal_with_annotations = Equality.syntactic_with_annotations.typ;

/* Looking up all the labels of one product, even missing ones, should
   take one pass. VALID for the lifetime of the immutable list. */
let lookup_entry:
  (list(TupleEntry.t(t)), string) =>
  (option((int, TupleEntry.t(t))), bool) = {
  let products = ObjectTable.create();
  let index = entries => {
    let by_name = Hashtbl.create((module String));
    let opened =
      List.foldi(entries, ~init=false, ~f=(i, opened, entry) =>
        switch (TupleEntry.known_label_name(entry)) {
        | Some(name) =>
          ignore(Hashtbl.add(by_name, ~key=name, ~data=(i, entry)));
          opened;
        | None => opened || is_open_entry(entry)
        }
      );
    (by_name, opened);
  };
  (entries, label) =>
    switch (entries) {
    | [] => (None, false)
    | [entry] => (
        LabeledTuple.find_label(TupleEntry.get_label, entries, label)
        |> Option.map(~f=e => (0, e)),
        is_open_entry(entry),
      )
    | [_, _, ..._] =>
      let (by_name, opened) =
        ObjectTable.find_or_add(products, entries, () => index(entries));
      (Hashtbl.find(by_name, label), opened);
    };
};

let project_entry = (entries, label) =>
  Option.map(fst(lookup_entry(entries, label)), ~f=snd);

/* One product is the head of each type that names it. VALID as above. */
let without_repeated_labels = {
  let kept = ObjectTable.create();
  (entries: list(TupleEntry.t(t))) =>
    switch (entries) {
    | [] => []
    | [_, ..._] =>
      ObjectTable.find_or_add(kept, entries, () =>
        TupleEntry.without_repeated_labels(entries)
      )
    };
};

let project_type_at = (tys, label) =>
  switch (lookup_entry(tys, label)) {
  | (Some((i, entry)), _) => Some((Some(i), TupleEntry.value(entry)))
  | (None, true) => Some((None, Unknown(Internal) |> temp))
  | (None, false) => None
  };

let project_type = (tys, label) =>
  Option.map(project_type_at(tys, label), ~f=snd);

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

[@deriving show({ with_path: false })]
type alias_def =
  | Plain
  | Recursive(t);

let recurs = (tp, body) =>
  Option.exists(TPat.tyvar_of_utpat(tp), ~f=name =>
    List.mem(free_vars(body), name, ~equal=TyVar.equal)
  );
let recursive_def = (tpat: TPat.t, def: t): alias_def =>
  recurs(tpat, def) ? Recursive(Rec(tpat, def) |> temp) : Plain;

let names_beside = (ctx: Ctx.t, tys: list(t)): names =>
  names_of_occurrences(
    ~beside=no_names,
    ctx,
    lazy(
      List.concat_map(
        tys,
        ~f=ty => {
          let ty = cut_to_show(as_displayed(ty));
          occurrences_among(ctx, [ty], ty);
        },
      )
    ),
  );

/* A name or a path as written (`T`, `M.T`), for what it stands for to be called
   by; None for any other type. */
let rec name_of = (ty: t): option(t) =>
  switch (term_of(ty)) {
  | Var(x) => Some(Var(x) |> temp)
  | Parens(ty)
  | Projector(_, ty) => name_of(ty)
  | Path(Select(ty, kind, { term: Label(label), _ })) =>
    prefix_name(ty) |> Option.map(~f=ty => project(~last=kind, ty, [label]))
  | ProdProjection(ty, { term: Label(label), _ }) =>
    prefix_name(ty)
    |> Option.map(~f=ty =>
         ProdProjection(ty, Label.temp(Label(label))) |> temp
       )
  /* A member of a type written out, or by where it is in a signature, has no
     name that could be shown further out. */
  | _ => None
  }
/* A final application has its arguments recorded separately. One below
   a projection, as in F(Int).T, is part of the name itself. */
and prefix_name = (ty: t): option(t) =>
  switch (term_of(ty)) {
  | Path(Call(_) | Instantiate(_) | Narrow(_)) => Some(ty)
  /* Nobody can read it: a place in scope is shown for it (spelled_path). */
  | Path(Hidden(_)) => Some(ty)
  | TypParamAp(f, arg) =>
    let+ f = prefix_name(f);
    TypParamAp(f, arg) |> temp;
  | Parens(t)
  | Projector(_, t) => prefix_name(t)
  | _ => name_of(ty)
  };

/* Replace a checked prefix. The suffix keeps its own steps and
   arguments, including any change of namespace. */
let rebase = (~find, path: t): option(t) => {
  let rebased =
    TypWalk.map_value_path(
      (below, p) => Option.value_or_thunk(find(p), ~default=() => below(p)),
      path,
    );
  Option.some_if(!phys_equal(path, rebased), rebased);
};

/* What a type is called that is written as [name] where ctx is in scope: that,
   and the path that stays where another name of the module ends. */
let called_by = (ctx: Ctx.t, name: t): list(IdTagged.IdTag.called) => {
  let canonical = spelled_path(~at=ctx, ctx, name);
  /* One that has no place in scope is no name to be shown. */
  let is_name =
    !phys_equal(canonical, name)
    && List.is_empty(TypWalk.hidden_in(canonical));
  List.map(is_name ? [name, canonical] : [name], ~f=name =>
    {
      IdTagged.IdTag.name,
      args: [],
    }
  );
};

/* The argument of a type application with these slots. */
let argument_group = (slots: list(t)): t =>
  switch (slots) {
  | [slot] => slot
  | _ => TypTuple(slots) |> temp
  };

/* [v] as one type again: the part as it is written, with what the names in it
   stand for put in their places. A definition that the scope has a name for goes
   by that name, and a path by the names that it was written with.

   VALID in the scope that it is kept with: another can have a name for a
   definition, or none, of which [v] has the text. */
let rec typ_of = (s: Definition.scope, v: Definition.value): t =>
  switch (v) {
  | Closure({ typ: Some((scope, ty)), _ })
      when phys_equal(scope, Ctx.normal_scope(s.ctx)) => ty
  | Closure(c) =>
    let ty = put_in(s, c);
    c.typ = Some((Ctx.normal_scope(s.ctx), ty));
    ty;
  | Unknown_type(_) => temp(Unknown(Internal))
  | Made(head) => typ_of_head(s, head)
  }
and put_in = (s, { part, env, _ }: Definition.closure): t => {
  let { depth, bound, signatures, this }: Part.named_around = part.names;
  let frame = (binder_depth): Definition.frame =>
    switch (List.nth(env, depth - binder_depth - 1)) {
    | Some(frame) => frame
    | None => Part.impossible("a name without its binder")
    };
  let further_in = (by, ty) =>
    by == 0 || !needs_owner(ty) ? ty : further_in(~by, ty);
  let stands_for = (binder_depth, named: Part.named) =>
    switch (named) {
    | A_param(i) =>
      switch (frame(binder_depth)) {
      | Args(args) => typ_of(s, args[i])
      | Self(_) => Part.impossible("a parameter without its binder")
      }
    | A_definition(d) =>
      typ_of_definition(s, d, List.drop(env, depth - binder_depth))
    };
  let (binders, args) =
    (Ctx.TyVarMap.is_empty(bound) ? [] : mentioned_vars(part.typ))
    |> List.filter_map(~f=x =>
         Ctx.TyVarMap.find(bound, x)
         |> Option.map(~f=((binder_depth, named)) =>
              (
                TPat.temp(Var(x)),
                stands_for(binder_depth, named)
                |> further_in(List.length(signatures)),
              )
            )
       )
    |> List.unzip;
  let ty =
    List.is_empty(args) ? part.typ : subst_many(args, binders, part.typ);
  let ty =
    switch (Option.map(this, ~f=frame)) {
    | Some(Self(p)) when TypWalk.holds_this(ty) =>
      let this =
        further_in(List.length(signatures), typ_of_path(s, p.called));
      TypWalk.map_roots(at_this(this), ty);
    | Some(Self(_))
    | None => ty
    | Some(Args(_)) => Part.impossible("a thing that is no module")
    };
  if (List.is_empty(signatures) || !needs_owner(ty)) {
    ty;
  } else {
    map_refs_out(
      ~after=(_, t) => t,
      ~f=
        (~out, { up, root }, ty) =>
          switch (List.nth(signatures, out)) {
          | None => {
              ...ty,
              term:
                TypeMember({
                  up: up - List.length(signatures),
                  root,
                }),
            }
          | Some(binder_depth) =>
            switch (frame(binder_depth)) {
            | Self(p) =>
              switch (owner(s, p)) {
              | Some((kind, owner)) =>
                let owner = further_in(up - out, owner);
                switch (kind, root) {
                | (`Module, TypeRoot(name)) => project(owner, [name])
                | (`Module, ValueRoot(name)) =>
                  project(~last=ModuleStep, owner, [name])
                | (`Signature, TypeRoot(name) | ValueRoot(name)) =>
                  ProdProjection(owner, Label.temp(Label(name))) |> temp
                };
              | None => ty
              }
            | Args(_) => Part.impossible("a member without its signature")
            }
          },
      ty,
    );
  };
}
/* The module that a member is of, or the signature, where it is of no module.
   None for one that is only thought of. */
and owner = (s, p: Definition.path) =>
  switch (p.called) {
  | Itself(Nobody) =>
    Option.map(Lazy.force(p.typ), ~f=v => (`Signature, typ_of(s, v)))
  | Itself(The(_)) => None
  | called => Some((`Module, typ_of_path(s, called)))
  }
and typ_of_path = (s, called: Definition.called): t =>
  switch (called) {
  | Itself(Module(x)) => temp(Var(x))
  | Itself(Literal(a)) => temp(Path(Literal(a)))
  | Itself(Tuple(es)) =>
    temp(
      Prod(
        List.map(
          es,
          ~f=
            TupleEntry.map((p: Definition.path) => typ_of_path(s, p.called)),
        ),
      ),
    )
  | Itself(Ended(it)) => temp(Path(Hidden(it)))
  | Itself(Unfinished(p)) => temp(Unknown(p))
  | Field_of(Itself(The(Self_outside(up))), name) =>
    temp(
      TypeMember({
        up,
        root: ValueRoot(name),
      }),
    )
  | Itself(The(_) | Nobody) => temp(Unknown(Internal))
  | Field_of(p, name) =>
    project(~last=ModuleStep, typ_of_path(s, p), [name])
  | Call_of(f, x) =>
    temp(Path(Call(typ_of_path(s, f), typ_of_path(s, x))))
  | Types_of(p, args) =>
    let args = argument_group(List.map(args, ~f=typ_of(s)));
    temp(Path(Instantiate(typ_of_path(s, p), args)));
  | View_of(p, signature) =>
    temp(Path(Narrow(typ_of_path(s, p), typ_of(s, signature))))
  }
and typ_of_definition = (s, d: Part.definition, env): t =>
  switch (TPat.tyvar_of_utpat(d.binder), d.whole) {
  | (_, None) => Part.impossible("a member that goes by its name")
  | (name, Some(whole)) =>
    let whole = Lazy.force(whole);
    switch (name) {
    | Some(x)
        when
          Option.exists(Ctx.lookup_alias(s.ctx, x), ~f=ty =>
            phys_equal(Part.of_typ(ty), whole)
          ) =>
      temp(Var(x))
    | Some(_)
    | None => typ_of(s, Definition.value(s, whole, env))
    };
  }
/* What no part is. */
and typ_of_head = (s, head: Definition.head): t => {
  let of_value = typ_of(s);
  switch (head) {
  | Unknown(p) => temp(Unknown(p))
  | Atom(c) => temp(Atom(c))
  | DrvQuoteTy(q) => temp(DrvQuoteTy(q))
  | Label(l) => temp(Label(l))
  | Variable(Named(x)) => temp(Var(x))
  | Variable(Unknown_var(_)) => temp(Unknown(Internal))
  | List(v) => temp(List(of_value(v)))
  | Arrow(a, b) => temp(Arrow(of_value(a), of_value(b)))
  | Prod({ entries, _ }) =>
    let entry = ({ value, closed }: Part.entry(Definition.value)) =>
      closed_if(closed, TupleEntry.map(of_value, value));
    temp(Prod(List.map(Lazy.force(entries), ~f=entry)));
  | Sum(ctrs) => temp(Sum(ConstructorMap.map_preserving(of_value, ctrs)))
  | Hidden(p, name) =>
    switch (owner(s, p)) {
    | Some((`Module, owner)) => project(owner, [name])
    | Some((`Signature, _)) => temp(Unknown(Internal))
    | None =>
      switch (p) {
      | { root: The(Self_outside(up)), steps: [], _ } =>
        temp(
          TypeMember({
            up,
            root: TypeRoot(name),
          }),
        )
      | _ => temp(Unknown(Internal))
      }
    }
  | Applied(fn, args) =>
    temp(
      TypParamAp(
        typ_of_head(s, fn),
        argument_group(List.map(args, ~f=of_value)),
      ),
    )
  /* They stand where they are written. */
  | Abs(_)
  | Poly(_)
  | Sig(_) => Part.impossible("a binder that is not written")
  };
};

/* A call can need the view that was written on an argument to be read back. */
let has_arguments_or_view = ty =>
  switch (term_of(ty)) {
  | Path(Call(_) | Instantiate(_) | Narrow(_)) => true
  /* A root or a selection has no arguments of its own. */
  | _ => false
  };

/* The one path to a thing (Definition.path), whatever names lead to it. */
let canonical_path = {
  let is_first = (s, path) =>
    Option.is_some(ObjectTable.find(Definition.first_names(s, path), path));
  let first = (s, path) => {
    ObjectTable.set(Definition.first_names(s, path), path, ());
    path;
  };
  /* A path can have one argument in many places, as `f(p, p)` for p that is such a
     call too. It stays one object, here and in what is known by it. */
  let written = s => {
    let paths = ObjectTable.create();
    let rec written = ({ root, steps, known_as, _ } as p: Definition.path) =>
      ObjectTable.find_or_add(paths, p, () =>
        switch (Option.filter(known_as, ~f=is_first(s))) {
        | Some(path) => path
        | None =>
          let start =
            switch (root) {
            | Tuple(es) =>
              temp(Prod(List.map(es, ~f=TupleEntry.map(written))))
            | _ => typ_of_path(s, Itself(root))
            };
          List.fold_right(steps, ~init=start, ~f=(step, p) =>
            switch (step) {
            | Field(name) => project(~last=ModuleStep, p, [name])
            | Argument(x, _) => temp(Path(Call(p, written(x))))
            | Types(args) =>
              let ty = argument_group(List.map(args, ~f=typ_of(s)));
              temp(Path(Instantiate(p, ty)));
            }
          )
          |> first(s);
        }
      );
    written;
  };
  let canonical = (s, path: t): t =>
    switch (
      Definition.path_of_typ(s, path)
      |> Option.map(~f=p =>
           Definition.is_open(s, p)
             ? temp(Unknown(Internal)) : written(s, p)
         )
    ) {
    | Some(it) when !equal(it, path) =>
      if (has_arguments_or_view(path)) {
        let called: IdTagged.IdTag.called = {
          name: path,
          args: [],
        };
        first(s, IdTagged.with_called([called], it));
      } else {
        it;
      }
    | Some(_) => first(s, path)
    | None => path
    };
  (ctx: Ctx.t, path) => {
    let s = Definition.scope(ctx);
    is_first(s, path) ? path : canonical(s, path);
  };
};

let look = (ctx: Ctx.t, ty: t): (Definition.scope, Definition.seen) => {
  let s = Definition.scope(ctx);
  (s, Definition.look(s, Definition.of_typ(s, ty)));
};

/* RULE. `τ ⇓ ω`, the only normal form: [ty] reduced until no rule applies at the
   head (Definition.look), with its parts as they are. A type whose definition is
   not contractive, or an operand of `..l` that is no tuple and no signature, is
   an error where it is written, and `?`. */
let head = (ctx: Ctx.t, ty: t): t =>
  switch (term_of(ty)) {
  /* A program that runs has type variables that no context binds. */
  | Var(x) when !is_bound(ctx, x) => ty
  | _ =>
    let (s, seen) = look(ctx, ty);
    let head = typ_of(s, seen.at);
    switch (term_of(head)) {
    /* A malformed path or a projection by a hole can be read as `?`. */
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypParamAp(_)
        when
          switch (seen.head) {
          | Unknown(_) => true
          | _ => false
          } =>
      typ_of_head(s, seen.head)
    | Prod(ts) =>
      let kept = without_repeated_labels(ts);
      phys_equal(kept, ts)
        ? head
        : {
          ...head,
          term: Prod(kept),
        };
    | _ => head
    };
  };

/* What a reduced part was: whether it calls a definition, and not only stands for
   another type, or for two that are put together. */
let is_call = (c: Definition.closure): bool =>
  switch (c.part.form) {
  | Rec(_)
  | Again(_)
  | Apply(_)
  | Project(_)
  | Member(_)
  | Own(_) => true
  | Name(_)
  | Param(_)
  | Type_of(_)
  | Extend(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Outside(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Abs(_)
  | Poly(_)
  | Sig(_) => false
  };

/* The last call `D(σ̄)` on the way to the head of [ty], by which constructors are
   looked up, or the head if there is none. */
let last_call = (ctx: Ctx.t, ty: t): t => {
  let (s, seen) = look(ctx, ty);
  switch (List.filter(List.rev(seen.calls), ~f=is_call)) {
  /* The definition of a member, which the path calls. */
  | [
      { part: { form: Rec(_), _ }, _ },
      { part: { form: Member(_), _ }, _ } as c,
      ..._,
    ]
  | [c, ..._] => typ_of(s, Closure(c))
  | [] => typ_of(s, seen.at)
  };
};

/* The calls on the way to the head of [ty], the first first. */
let calls = (ctx, ty): list(t) => {
  let (s, seen) = look(ctx, ty);
  List.map(seen.calls, ~f=c => typ_of(s, Closure(c)));
};

/* The first call that comes back to itself is what a type is written as
   (normalize). The first, as a later one can be another at each step: `T(Int)` is
   last called an S for `type T = rec R -> abs a -> rec S -> + One(R([a])) + Two(S)`. */
let recursive_call = Question.recursive_call;
let folded = (ctx: Ctx.t, ty: t): option(t) => {
  let (s, seen) = look(ctx, ty);
  recursive_call(s, seen) |> Option.map(~f=c => typ_of(s, Closure(c)));
};

/* The head, but for a type that comes back to itself the call that does. */
let folded_head = (ctx: Ctx.t, ty: t): t =>
  Option.value_or_thunk(folded(ctx, ty), ~default=() => head(ctx, ty));

/* Where the definition is written that [ty] comes back to, None if it does not.
   The same at whatever arguments, so a walk down a type meets it again. */
let recursive_site = (ctx: Ctx.t, ty: t): option(Id.t) => {
  let (s, seen) = look(ctx, ty);
  recursive_call(s, seen)
  |> Option.map(~f=(call: Definition.closure) =>
       switch (seen.at) {
       | Closure(c) => rep_id(c.part.typ)
       /* Two types put together: no place has it. */
       | Unknown_type(_)
       | Made(_) => rep_id(call.part.typ)
       }
     );
};

/* The recursive types that paths on the way to the head of [ty] name, `M.Tree` for
   that of `type Tree(a) = …` in M. Its definition calls it by a name that means it
   there only, and it is written out for that. */
let named_by_path = (ctx, ty): list((t, list(IdTagged.IdTag.called))) => {
  let (s, seen) = look(ctx, ty);
  let rec go = (calls: list(Definition.closure)) =>
    switch (calls) {
    | [{ part: { form: Member(_), _ }, _ } as by, ...rest] =>
      switch (rest, name_of(typ_of(s, Closure(by)))) {
      | ([{ part: { form: Rec(_), _ }, _ } as it, ..._], Some(name)) => [
          (typ_of(s, Closure(it)), called_by(ctx, name)),
          ...go(rest),
        ]
      | _ => go(rest)
      }
    | [{ part: { form: Apply(fn, _), _ }, env, _ }, ...rest] =>
      go(Definition.look(s, Definition.value(s, fn, env)).calls) @ go(rest)
    | [_, ...rest] => go(rest)
    | [] => []
    };
  go(seen.calls);
};
/* The head, with the names that these have. */
let head_by_path = (ctx, ty): t => {
  let ty' = head(ctx, ty);
  switch (named_by_path(ctx, ty)) {
  | [] => ty'
  | [_, ..._] as by_path =>
    map_term(
      ~f_typ=
        TypWalk.once((continue, ty) =>
          switch (ty.term) {
          | Rec(_) =>
            switch (List.find(by_path, ~f=((it, _)) => fast_equal(it, ty))) {
            | Some((_, names)) => also_called(names, ty)
            | None => continue(ty)
            }
          | _ => continue(ty)
          }
        ),
      ty',
    )
  };
};

/* The head as the definition of [ty] writes it, through names and projections:
   None if a type function is applied on the way, also to what an entry is of. */
let written_head = (ctx: Ctx.t, ty: t): option(t) => {
  let (s, seen) = look(ctx, ty);
  let is_applied =
    List.exists(Definition.on_the_way(s, seen), ~f=({ part, _ }) =>
      switch (part.form) {
      | Apply(_) => true
      | _ => false
      }
    );
  Option.some_if(!is_applied, head_by_path(ctx, ty));
};

/* The uses of the type variable [x], or of an application of it, that an operand of
   `..l` or of an extension on the way to the head of [ty] comes to, and that head.
   Each as it is found, and as the operand is written: one that takes the rest of a
   deferral, `A(s, _)(t)`, is written nowhere else. */
let operands_of_variable =
    (ctx: Ctx.t, x: TyVar.t, ty: t): (list(list(t)), t) => {
  let (s, seen) = look(ctx, ty);
  let rec is_of_x: Definition.head => bool =
    fun
    | Variable(Named(y)) => TyVar.equal(x, y)
    | Applied(fn, _) => is_of_x(fn)
    /* No other head is a variable's. */
    | _ => false;
  let operands = ({ part, env, _ }: Definition.closure) =>
    switch (part.form) {
    | Project(_)
    | Extend(_) =>
      List.filter_map(
        Part.operands(part),
        ~f=operand => {
          let { head, at, _ }: Definition.seen =
            Definition.look(s, Definition.value(s, operand, env));
          let found =
            switch (at) {
            | Closure({ part, _ }) => [part.typ]
            | Unknown_type(_)
            | Made(_) => []
            };
          Option.some_if(is_of_x(head), found @ [operand.typ]);
        },
      )
    /* No other form needs a tuple or a signature. */
    | _ => []
    };
  (
    List.concat_map(Definition.on_the_way(s, seen), ~f=operands),
    typ_of(s, seen.at),
  );
};

/* What [normalize] has made of each type.

   VALID by the type names in scope, and what has a name of [own] by [own].

   HELD no longer than the types, as the scope without names and that of the
   builtins last as long as the page. The tables by object let go of a type that
   nothing else holds. Those by name or hash do not. So [named] has only names of
   the scope, and the others are for one call ([for_one_call]). */
type normal_forms = {
  /* The names that recursive types on the way have for themselves, which stay. */
  own: list(TyVar.t),
  made: TypWalk.visits(t),
  /* By the names of the scope. */
  named: Hashtbl.t(TyVar.t, t),
  /* Applications, entries and members, by their hash: one is another object for
     each way to it. Those that have a name of [own] are of that one alone. */
  applied: Hashtbl.Poly.t(TypHash.t, t),
  applied_to_own: Hashtbl.Poly.t(TypHash.t, t),
  /* Recursive types that are a call. */
  recursive: TypWalk.visits(t),
  /* For the arguments of a name that a type was called by, None in there: the
     types that these are called by keep theirs as written. Else
     `type T = F(T)` would have a name in a name without an end. */
  in_names: option(Lazy.t(normal_forms)),
  /* Inside of an ill-kinded type, which a `?` holds ([ill_kinded]). */
  is_held: bool,
};
let new_normal_forms = (~is_held=false, own) => {
  let tables = in_names => {
    is_held,
    own,
    made: TypWalk.visits_keeping(~after=0),
    named: Hashtbl.create((module TyVar)),
    applied: Hashtbl.Poly.create(),
    applied_to_own: Hashtbl.Poly.create(),
    recursive: TypWalk.visits_keeping(~after=0),
    in_names,
  };
  tables(Some(lazy(tables(None))));
};
/* Applications are local to one call. Replace both roots together
   so live objects and fresh copies still share a normal form after a reset. */
let of_empty_scope = TypHash.global_cache(() => new_normal_forms([]));
let normal_forms_in: Ctx.t => normal_forms = {
  let of_scope = TypHash.global_cache(ObjectTable.create);
  ctx =>
    switch (Ctx.normal_scope(ctx)) {
    | [] => of_empty_scope^
    | [_, ..._] as scope =>
      ObjectTable.find_or_add(of_scope^, scope, () => new_normal_forms([]))
    };
};
let forms_held = (ctx: Ctx.t): int => {
  let held = ({ named, applied, applied_to_own, _ }: normal_forms) =>
    Hashtbl.length(named)
    + Hashtbl.length(applied)
    + Hashtbl.length(applied_to_own);
  let forms = normal_forms_in(ctx);
  held(forms)
  + Option.value_map(forms.in_names, ~default=0, ~f=forms =>
      held(Lazy.force(forms))
    );
};
/* The same change of scope or lifetime applies to arguments in display
   names. Those arguments keep their own arguments as written. */
let map_forms = (forms: normal_forms, ~f) => {
  ...f(forms),
  in_names:
    Option.map(forms.in_names, ~f=inner => lazy(f(Lazy.force(inner)))),
};
let for_one_call = forms =>
  map_forms(forms, ~f=forms =>
    {
      ...forms,
      applied: Hashtbl.Poly.create(),
      applied_to_own: Hashtbl.Poly.create(),
    }
  );
/* A type that names nothing is the same in every scope, so it is made once for all
   (as Definition.facts). Not one that is held, or inside a recursive type, which it
   can have written out in it. */
let forms_for = (forms: normal_forms, ty: t): normal_forms =>
  !forms.is_held
  && List.is_empty(forms.own)
  && List.is_empty(mentioned_vars(ty))
  && List.is_empty(TypWalk.hidden_in(ty))
  && !needs_owner(ty)
    ? switch (forms.in_names, of_empty_scope^.in_names) {
      | (None, Some(in_names)) => for_one_call(Lazy.force(in_names))
      | (None, None)
      | (Some(_), None | Some(_)) => for_one_call(of_empty_scope^)
      }
    : forms;

/* [map(f)] where [f] takes steps (Trampoline), one type after the other. What [map] asks
   [f] of may not depend on what [f] says: all that it asks for is made first, and put in
   if any of it is another type. */
let map_in_steps =
    (map: (t => t) => 'a, f: t => Trampoline.t(t)): Trampoline.t('a) => {
  let asked = ref([]);
  let as_it_is =
    map(ty => {
      asked := [ty, ...asked^];
      ty;
    });
  let put_in = made => {
    let rest = ref(made);
    map(ty =>
      switch (rest^) {
      | [made, ...others] =>
        rest := others;
        made;
      /* It asks for as many as before. */
      | [] => ty
      }
    );
  };
  let rec go = (~is_other=false, made, tys) =>
    switch (tys) {
    | [] => Trampoline.return(is_other ? put_in(List.rev(made)) : as_it_is)
    | [ty, ...tys] =>
      Trampoline.Syntax.(
        let.trampoline ty' = Trampoline.Next(() => f(ty));
        go(~is_other=is_other || !phys_equal(ty, ty'), [ty', ...made], tys);
      )
    };
  go([], List.rev(asked^));
};
let concat_in_steps = (f: 'a => Trampoline.t(list('b)), xs: list('a)) => {
  let rec go = (made, xs) =>
    switch (xs) {
    | [] => Trampoline.return(List.concat(List.rev(made)))
    | [x, ...xs] =>
      Trampoline.Syntax.(
        let.trampoline ys = Trampoline.Next(() => f(x));
        go([ys, ...made], xs);
      )
    };
  go([], xs);
};
/* TypWalk.visit, and what a table has of a key, for what is found in steps. */
let visit_in_steps =
    (visits: TypWalk.visits(t), ty: t, find: unit => Trampoline.t(t))
    : Trampoline.t(t) =>
  if (TypWalk.is_long(visits)) {
    let table = TypWalk.table_for([ty], visits);
    switch (ObjectTable.find(table, ty)) {
    | Some(found) => Trampoline.return(found)
    | None =>
      Trampoline.Syntax.(
        let.trampoline found = find();
        ObjectTable.set(table, ty, found);
        Trampoline.return(found);
      )
    };
  } else {
    find();
  };
let find_or_add_in_steps = (table, key, find: unit => Trampoline.t('a)) =>
  switch (Hashtbl.find(table, key)) {
  | Some(found) => Trampoline.return(found)
  | None =>
    Trampoline.Syntax.(
      let.trampoline found = find();
      Hashtbl.set(table, ~key, ~data=found);
      Trampoline.return(found);
    )
  };

/* RULE. [ty] written out, with no name of ctx for a type: by its head, with its
   parts written out, unless a call of it comes back to itself
   (Question.recursive_call). Then it stays the first that does, with its arguments
   and its definition written out. An abstract type `P.T` stays, and so does what a
   signature says of its own members.

   It ends: nothing is gone into below a call that comes back but the text of its
   definition, where its name stays (`own`), and its arguments; and what does not
   come back is a finite tree. No judgment asks for this form. It is for a program
   that runs, which has no names of types, and for what is shown.

   What it was called on the way, it still is (IdTagged.called).

   A type can be as deep as a program is long, and this is asked for where statics is
   as deep in the program already. So it goes in steps (Trampoline), with nothing on
   the stack for a type that waits for its parts. */
let normalize = (scope: Ctx.t, ty: t): t => {
  open Trampoline.Syntax;
  let return = Trampoline.return;
  let typ = (ty: t) => return(ty);
  let rec out = (forms, ctx, ty: t): Trampoline.t(t) =>
    switch (ty.term) {
    | Parens(ty)
    | Projector(_, ty) => out(forms, ctx, ty)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | TypeMember(_)
    | Unknown(Internal | SynSwitch | Erased(_)) => return(ty)
    | _ =>
      visit_in_steps(
        forms.made,
        ty,
        () => {
          let.trampoline made = by_term(forms, ctx, ty);
          /* It is written out already. */
          ObjectTable.set(
            TypWalk.table_for([made], forms.made),
            made,
            made,
          );
          return(made);
        },
      )
    }
  and by_term = (forms, ctx, ty: t): Trampoline.t(t) =>
    switch (ty.term) {
    | Var(x)
        when List.mem(forms.own, x, ~equal=TyVar.equal) || !is_bound(ctx, x) =>
      return(ty)
    /* Only type bindings belong here. A value can root a path, but a
       non-module value need not even be in Ctx.normal_scope. */
    | Var(x) when Option.is_some(Ctx.lookup_tvar(scope, x)) =>
      find_or_add_in_steps(forms.named, x, () => by_head(forms, ctx, ty))
    /* A binder inside the type has a fresh name on each reading. */
    | Var(_) => by_head(forms, ctx, ty)
    /* Held (ill_kinded), so its names leave their scope as others do. Once: in
       `type F(a) = {let x : F}` the F that has no argument holds itself. */
    | Unknown(Hole(MultiHole([Typ(_)]))) when forms.is_held =>
      return(temp(Unknown(Internal)))
    | Unknown(Hole(MultiHole([Typ(held)]))) =>
      let forms = new_normal_forms(~is_held=true, forms.own);
      let.trampoline held = Trampoline.Next(() => out(forms, ctx, held));
      typ({
        ...ty,
        term: Unknown(Hole(MultiHole([Typ(held)]))),
      });
    | Unknown(_) => return(ty)
    | TypTuple(_) => out_parts(forms, ctx, ty)
    /* What it is of is said by the signature around it. */
    | Path(_) when needs_owner(ty) =>
      map_in_steps(TypWalk.map_path_types(_, ty), out(forms, ctx))
    | TypParamAp(_)
    | ProdProjection(_)
    | ProdExtension(_) when needs_owner(ty) => out_parts(forms, ctx, ty)
    | TypParamAp(_)
    | Path(_)
    | ProdProjection(_) =>
      switch (TypHash.hash(ty)) {
      | Some(hash) =>
        let has_own =
          !List.is_empty(forms.own)
          && List.exists(
               free_vars(ty),
               ~f=List.mem(forms.own, ~equal=TyVar.equal),
             );
        let table = has_own ? forms.applied_to_own : forms.applied;
        find_or_add_in_steps(table, hash, () => by_head(forms, ctx, ty));
      | None => by_head(forms, ctx, ty)
      }
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_)
    | TypAbs(_)
    | Deferral
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => by_head(forms, ctx, ty)
    }
  and out_parts = (forms, ctx, ty: t): Trampoline.t(t) =>
    map_in_steps(TypWalk.map_parts(_, ty), out(forms, ctx))
  and by_head = (forms, ctx, ty: t): Trampoline.t(t) => {
    let (s, seen) = look(ctx, ty);
    let.trampoline made =
      switch (own_name(forms, ctx, seen), recursive_call(s, seen)) {
      | (Some(x), _) => return(temp(Var(x)))
      | (None, Some(c)) => call(forms, ctx, typ_of(s, Closure(c)))
      | (None, None) =>
        /* One object, whatever led to it. */
        let head = head(ctx, ty);
        visit_in_steps(forms.made, head, () => parts(forms, ctx, head));
      };
    let.trampoline names =
      concat_in_steps(called(forms, ctx, s), seen.calls);
    return(also_called(IdTagged.called(ty) @ names, made));
  }
  /* The names of what was reduced, at the arguments that they are given there. A
     type function has those of all that it stands for: `C(Int)` is also `A(Int)`
     for `type B = A in type C = B`. */
  and called =
      (forms, ctx, s, ~args=[], c: Definition.closure)
      : Trampoline.t(list(IdTagged.IdTag.called)) => {
    switch (c.part.form) {
    | Apply(fn, xs) =>
      /* Ask the callee at its arguments. Writing it out and reading it back
         loses its head, so a chain of calls through entries is followed from
         the start again for every name on the way. */
      let fn = Definition.value(s, fn, c.env);
      let uses =
        Definition.uses_of_parameters(
          s,
          ~params=List.length(xs),
          ~entry=[],
          fn,
        );
      /* An argument that is not needed is not gone through. */
      let arg = (i, x) => {
        let ty = typ_of(s, Definition.value(s, x, c.env));
        switch (forms.in_names, List.nth(uses, i)) {
        | (Some(forms), Some(Compatible | Exact)) =>
          Trampoline.Next(() => out(Lazy.force(forms), ctx, ty))
        | (Some(_), Some(Idle) | None)
        | (None, _) => return(ty)
        };
      };
      let.trampoline xs =
        concat_in_steps(
          ((i, x)) => {
            let.trampoline x = arg(i, x);
            return([x]);
          },
          List.mapi(xs, ~f=Tuple2.create),
        );
      let args = [argument_group(xs), ...args];
      let { calls, at, _ }: Definition.seen = Definition.look(s, fn);
      let itself =
        switch (at) {
        | Closure(at) => [at]
        | Unknown_type(_)
        | Made(_) => []
        };
      concat_in_steps(called(forms, ctx, s, ~args), calls @ itself);
    | _ =>
      switch (name_of(typ_of(s, Closure(c)))) {
      | None => return([])
      /* It has no such name further out. */
      | Some({ term: Var(x), _ })
          when List.mem(forms.own, x, ~equal=TyVar.equal) =>
        return([])
      | Some(name) =>
        List.map(called_by(ctx, name), ~f=called =>
          {
            ...called,
            args,
          }
        )
        |> return
      }
    };
  }
  /* A call that comes back to itself. */
  and call = (forms, ctx, ty: t): Trampoline.t(t) =>
    switch (ty.term) {
    | Parens(ty)
    | Projector(_, ty) => call(forms, ctx, ty)
    | Var(x) =>
      Ctx.lookup_alias(ctx, x)
      |> Option.value_map(~default=return(ty), ~f=call(forms, ctx))
    | Rec(tp, body) =>
      let forms = forms_for(forms, ty);
      visit_in_steps(forms.recursive, ty, () =>
        recursive(forms, ctx, ty, tp, body)
      );
    | TypParamAp(fn, arg) =>
      let.trampoline fn = Trampoline.Next(() => out(forms, ctx, fn));
      let.trampoline arg =
        map_in_steps(f => TypDeferral.map_slots(~f, arg), out(forms, ctx));
      return(
        apply_written_abs({
          ...ty,
          term: TypParamAp(fn, arg),
        }),
      );
    | ProdProjection(of_, label) =>
      let.trampoline of_ = Trampoline.Next(() => out(forms, ctx, of_));
      typ({
        ...ty,
        term: ProdProjection(of_, label),
      });
    | ProdExtension(_) => out_parts(forms, ctx, ty)
    /* A member that comes back to itself through its module. */
    | _ => return(ty)
    }
  /* The name of a recursive type around this one that it is, by any call. */
  and own_name = (forms, ctx, { calls, _ }: Definition.seen) =>
    List.find(forms.own, ~f=x =>
      Option.exists(Ctx.lookup_alias(ctx, x), ~f=ty =>
        List.exists(calls, ~f=c => phys_equal(c.part, Part.of_typ(ty)))
      )
    )
  and recursive = (forms, ctx, ty: t, tp, body): Trampoline.t(t) => {
    let (_, tp, body) = under_binder(ctx, tp, body);
    /* Its body is read where the name is its own, so that `T..a` is an entry
       and not one of a variable. */
    let ctx =
      List.fold(TPat.tyvars_of(tp), ~init=ctx, ~f=(ctx, name) =>
        Ctx.extend_alias(ctx, name, TPat.rep_id(tp), temp(Rec(tp, body)))
      );
    let names = TPat.tyvars_of(tp);
    let inside = forms => {
      ...forms,
      own: names @ forms.own,
      made: TypWalk.under(names, forms.made),
      applied_to_own: Hashtbl.Poly.create(),
      recursive: TypWalk.under(names, forms.recursive),
    };
    let forms = map_forms(forms, ~f=inside);
    let.trampoline body = Trampoline.Next(() => out(forms, ctx, body));
    let is_used =
      List.exists(names, ~f=x =>
        List.mem(free_vars(body), x, ~equal=TyVar.equal)
      );
    /* Question.recursive_call can say yes where no part has the name in the end. */
    typ(
      is_used
        ? {
          ...ty,
          term: Rec(tp, body),
        }
        : body,
    );
  }
  /* The parts of a head. */
  and parts = (forms, ctx, ty: t): Trampoline.t(t) => {
    let under = (tp, body) => {
      let (inner, tp, body) = under_binder(ctx, tp, body);
      let names = TPat.tyvars_of(tp);
      let under = forms => {
        ...forms,
        made: TypWalk.under(names, forms.made),
        recursive: TypWalk.under(names, forms.recursive),
      };
      let forms = map_forms(forms, ~f=under);
      let.trampoline body = Trampoline.Next(() => out(forms, inner, body));
      return((tp, body));
    };
    switch (ty.term) {
    | TypAbs(tp, body) =>
      let.trampoline (tp, body) = under(tp, body);
      typ({
        ...ty,
        term: TypAbs(tp, body),
      });
    | Poly(tp, body) =>
      let.trampoline (tp, body) = under(tp, body);
      typ({
        ...ty,
        term: Poly(tp, body),
      });
    /* An item that declares no member is dropped, except a hole, which could
       declare any. A reference to a sibling stays, so this shows `let x : T` as
       written. */
    | Sig(s) =>
      let kept =
        Sig.closed(s)
        |> ClosedSig.filter(item =>
             Option.is_some(Sig.member_of_item(item)) || Sig.is_hole(item)
           );
      let.trampoline items =
        map_in_steps(
          f => ClosedSig.map(Sig.map_typ(f), kept),
          out(forms, ctx),
        );
      typ({
        ...ty,
        term: Sig(Closed(items)),
      });
    /* An abstract type, by the name of its module. */
    | Path(_)
    | Var(_)
    | Unknown(_) => return(ty)
    | _ => out_parts(forms, ctx, ty)
    };
  };
  Trampoline.run(out(for_one_call(normal_forms_in(scope)), scope, ty));
};

/* The type of the module at a path, unreduced. A maker is never run to find it:
   the result that it declares says it. None if [path] is no module's. */
let path_value_type = (ctx: Ctx.t, path: t): option(t) => {
  let s = Definition.scope(ctx);
  let* p = Definition.path_of_typ(s, path);
  Option.map(Lazy.force(p.typ), ~f=typ_of(s));
};

/* The head of the type of a module, where a path stands for one, and else of the
   type itself. */
let projection_head = (ctx: Ctx.t, path: t): t =>
  switch (path_value_type(ctx, path)) {
  | Some(ty) => head(ctx, ty)
  | None => head(ctx, path)
  };

let hidden_by = (~through=?, ctx, ty) =>
  Definition.hidden_by(~through?, Definition.scope(ctx), ty);

/* The one way to a signature, and whether it comes back to itself. */
let signature_head =
    (ctx, ty): option((bool, Grammar.signature(IdTagged.IdTag.t))) =>
  if (!Ctx.may_be_module(ty)) {
    None;
  } else {
    let (s, seen) = look(ctx, ty);
    switch (seen.head) {
    | Sig(_) =>
      switch (term_of(typ_of(s, seen.at))) {
      | Sig(signature) =>
        Some((Option.is_some(recursive_call(s, seen)), signature))
      | _ => None
      }
    /* No other type is a module's. */
    | _ => None
    };
  };

let hides_members = (~by_a_hole=?, ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.hides(~by_a_hole?, s, Definition.of_typ(s, ty));
};
let labels_end = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.labels_end(s, Definition.of_typ(s, ty));
};
let is_function = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.is_function(s, Definition.of_typ(s, ty));
};
let grows = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Question.grows(s, Definition.of_typ(s, ty));
};
let may_have_module = (ctx, ty) => {
  let s = Definition.scope(ctx);
  Definition.may_have_module(s, Definition.of_typ(s, ty));
};

/* Reading a prefix substitutes its own earlier type definitions. Only
   selecting through a sibling module (K.S) asks the surrounding scope
   what a name stands for. In that case the same items can read differently
   under shadowing. Inspecting what a signature hides always takes a scope. */
let has_module_ref =
  somewhere(~in_names=true, ty =>
    switch (ty.term) {
    | TypeMember({ root: ValueRoot(_), _ }) => true
    | _ => false
    }
  );
let shared_readings: ObjectTable.t(list(Sig.t), option(Sig.prefix)) =
  ObjectTable.create();
let signatures_in: Ctx.t => ObjectTable.t(list(Sig.t), Sig.prefix) = {
  let of_scope = ObjectTable.create();
  let of_empty_scope = ObjectTable.create();
  ctx =>
    switch (Ctx.normal_scope(ctx)) {
    | [] => of_empty_scope
    | [_, ..._] as scope =>
      ObjectTable.find_or_add(of_scope, scope, ObjectTable.create)
    };
};

let rec signature_reading = (ctx, s): Sig.prefix => {
  let items = ClosedSig.items(Sig.closed(s));
  switch (items) {
  | [] => {
      Sig.items: lazy([]),
      lookup: _ => Sig.Missing,
    }
  | _ =>
    let read = scope =>
      Sig.read_in_order(items, ~f=read_item(scope, `Alone));
    switch (
      ObjectTable.find_or_add(
        shared_readings,
        items,
        () => {
          let any = f =>
            List.exists(items, ~f=item =>
              Option.exists(Sig.typ_of_item(item), ~f)
            );
          if (!any(needs_owner)) {
            /* Without sibling references the items are already read. */
            Some({
              Sig.items: Lazy.from_val(items),
              lookup: root => Sig.lookup(Sig.members(items), root),
            });
          } else {
            any(has_module_ref) ? None : Some(read(Ctx.empty));
          };
        },
      )
    ) {
    | Some(prefix) => prefix
    | None =>
      ObjectTable.find_or_add(signatures_in(ctx), items, () => read(ctx))
    };
  };
}
and read_item = (ctx, owner, lookup, item): Sig.t => {
  let lookup =
    switch (owner) {
    | `Supplied(members) => Sig.lookup(members)
    | _ => lookup
    };
  let read = (~up, ~out, ~call, path, source: t) => {
    /* A sibling's definition is in the prefix. Move its free references
       under the signatures at the use, just as in substitution. Otherwise
       in {type T; type A=T; module K:{type T=Int; type B=A}} the inner
       T captures the outer T when A is replaced. */
    let here = t => up == 0 || !needs_owner(t) ? t : further_in(~by=up, t);
    /* A sibling supplies a definition, never an identity for a
       hidden member. Leave a recursive selection folded at its owner
       or, if independent of that owner, at the signature itself. */
    let rec select = (parent, left: t, path): t => {
      let projection = (): t =>
        switch (source.term) {
        | Path(Select(_, TypeStep, label)) =>
          let parent =
            project(~last=ModuleStep, left, List.drop_last_exn(path));
          {
            ...source,
            term: ProdProjection(parent, label),
          };
        | _ => source
        };
      switch (path) {
      | [] => left
      | [name, ...more] =>
        switch (signature_head(ctx, left)) {
        | None => projection()
        | Some((is_recursive, s)) =>
          /* Following a module consumes a step even through a recursive
             signature. Select it as a value here. Projecting from the
             signature instead could pick a type of the same name, or
             display a type application as a call. Only the final type
             can need its recursive name. */
          switch (is_recursive, more) {
          | (true, []) => hides_members(ctx, left) ? source : projection()
          | _ =>
            let root =
              List.is_empty(more)
                ? Grammar.TypeRoot(name) : ValueRoot(name);
            switch (signature_reading(ctx, s).lookup(root)) {
            | Manifest(def) =>
              /* Each step leaves one signature. In K.L.S even L can
                 refer to a sibling. Give those references their owner
                 and continue to S, which can be independent of them. */
              let def =
                needs_owner(def) ? through(Lazy.force(parent), def) : def;
              switch (more) {
              | [] => def
              | _ =>
                let child =
                  lazy(
                    project(~last=ModuleStep, Lazy.force(parent), [name])
                  );
                select(child, def, more);
              };
            | Abstract(_) => source
            | Missing => Unknown(Internal) |> temp
            };
          }
        }
      };
    };
    switch (path) {
    | [] => source
    | _ when out > 0 || call => source
    | [name] =>
      switch (owner) {
      | `Signature(self) =>
        ProdProjection(here(self), Label.temp(Label(name))) |> temp
      | `Alone
      | `Supplied(_) =>
        switch (lookup(TypeRoot(name))) {
        | Abstract(_)
        | Missing => source
        | Manifest({ term: ProdProjection(_), _ } as ty)
            when IdTagged.is_temp(ty) => {
            ...here(ty),
            annotation: source.annotation,
          }
        | Manifest(ty) => here(ty)
        }
      }
    | [name, ...path] =>
      switch (lookup(ValueRoot(name))) {
      | Manifest(ty) =>
        let parent =
          lazy(
            temp(
              TypeMember({
                up,
                root: ValueRoot(name),
              }),
            )
          );
        select(parent, here(ty), path);
      | Abstract(_)
      | Missing => source
      }
    };
  };
  Sig.map_typ(map_dependencies_at(~f=read), item);
}
and read_items = (~owner, ctx, s): list(Sig.t) =>
  switch (owner) {
  | `Alone => Lazy.force(signature_reading(ctx, s).items)
  | `Module(self) =>
    List.map(
      ClosedSig.items(Sig.closed(s)),
      ~f=Sig.map_typ(through(self)),
    )
  | (`Supplied(_) | `Signature(_)) as view =>
    Lazy.force(
      Sig.read_in_order(
        ClosedSig.items(Sig.closed(s)),
        ~f=read_item(ctx, view),
      ).
        items,
    )
  }
and resolved_items = (~ctx=Ctx.empty, ~self: option(t)=?, s): list(Sig.t) =>
  read_items(
    ~owner=Option.value_map(self, ~default=`Alone, ~f=x => `Module(x)),
    ctx,
    s,
  )
and sig_members = (~ctx=Ctx.empty, ~self: option(t)=?, s): list(Sig.member) =>
  Sig.members(resolved_items(~ctx, ~self?, s))
and sig_member = (~ctx=Ctx.empty, ~self=?, s, root): Sig.meaning =>
  switch (self) {
  | None => signature_reading(ctx, s).lookup(root)
  | Some(path) =>
    switch (
      Sig.lookup(
        ~owner=path,
        Sig.members(ClosedSig.items(Sig.closed(s))),
        root,
      )
    ) {
    | Manifest(def) => Sig.Manifest(through(path, def))
    | other => other
    }
  }
and at_owner = (~owner=?, s, root, member: Sig.meaning): Sig.meaning =>
  switch (member, owner) {
  | (Abstract(_, label, params), _) => Abstract(owner, label, params)
  | (Manifest(def), Some(path)) when Option.is_some(dependency(def)) =>
    sig_member(~self=path, s, root)
  | (member, _) => member
  }
and member_at = (~owner=?, ctx, kind: Grammar.selection, s, name): Sig.meaning => {
  let root = Sig.root(kind, name);
  at_owner(~owner?, s, root, sig_member(~ctx, s, root));
};

let supplied_members = (~ctx, ~by, s) =>
  Sig.members(read_items(~owner=`Supplied(by), ctx, s));

let as_sig = (ctx: Ctx.t, ty: t): option(ClosedSig.t(Sig.t)) =>
  switch (signature_head(ctx, ty)) {
  | Some((_, s)) => Some(ClosedSig.of_items(resolved_items(~ctx, s)))
  /* No other type has members. */
  | _ => None
  };

let path_sig = (ctx: Ctx.t, path: t): option(ClosedSig.t(Sig.t)) =>
  as_sig(ctx, Option.value(path_value_type(ctx, path), ~default=path));

/* A path and a signature use the same member lookup. Only a path
   supplies an owner for abstract members and their dependants. */
let type_member = (ctx: Ctx.t, ty: t) => {
  let read = (~owner=?, signature, label) =>
    switch (signature) {
    | Some(items) => member_at(~owner?, ctx, TypeStep, Closed(items), label)
    | None => Sig.Missing
    };
  switch (term_of(ty)) {
  | Path(Select(owner, TypeStep, { term: Label(label), _ })) =>
    read(~owner, path_sig(ctx, owner), label)
  | ProdProjection(path, { term: Label(label), _ }) =>
    read(as_sig(ctx, path), label)
  | _ => Sig.Missing
  };
};

/* An abstract type function has an arity, and its parameters have no names
   outside of the signature. */
let hidden_path = (ctx, ty): option((t, string, int)) =>
  switch (term_of(ty)) {
  | Path(Select(_, TypeStep, _)) =>
    switch (type_member(ctx, ty)) {
    | Abstract(Some(owner), label, params) =>
      Some((owner, label, List.length(params)))
    | Abstract(None, _, _)
    | Manifest(_)
    | Missing => None
    }
  | _ => None
  };

/* A type of a module that comes back to itself and that needs the module, for a
   type that it hides, as `M.T` does in `module M : R` for
   `type R = {type U; module N : R; type T = (U, [N.T])}`: the module, its
   signature and the name. */
let folded_member = (ctx, ty): option((t, t, string)) =>
  switch (term_of(ty)) {
  | Path(Select(owner, TypeStep, { term: Label(label), _ })) =>
    let (s, seen) = look(ctx, ty);
    let is_of_owner = ({ what, _ }: Definition.need) =>
      switch (what) {
      | A_name(x) => List.mem(free_vars(owner), x, ~equal=TyVar.equal)
      | An_unknown(Self_outside(_)) => true
      | An_unknown(Around(_) | Self_around(_) | New(_))
      | Of_nobody => false
      };
    if (Option.is_some(recursive_call(s, seen))
        && List.exists(
             Definition.needs(s, Definition.of_typ(s, ty)),
             ~f=is_of_owner,
           )) {
      path_value_type(ctx, owner)
      |> Option.map(~f=signature => (owner, signature, label));
    } else {
      None;
    };
  | _ => None
  };

/* Only paths in annotations can read a value name. Look through nested
   holes, which can contain expressions with annotations of their own.
   VALID for good: this depends only on the written type. */
let may_read_root = {
  let table = ObjectTable.create();
  ty => {
    let found = ref(false);
    let visit = (continue, t: t) => {
      found :=
        found^
        || ObjectTable.find_or_add(table, t, () =>
             switch (t.term) {
             | Path(_)
             | Unknown(Erased(_)) => true
             | _ =>
               ignore(continue(t));
               found^;
             }
           );
      t;
    };
    ignore(map_term(~f_typ=visit, ty));
    found^;
  };
};

let annotation_scope = (ctx, paths) => {
  let scope = Ctx.type_scope(ctx);
  paths
    ? scope
    : List.drop_while(
        scope,
        ~f=
          fun
          | Ctx.TVarEntry(_) => false
          | VarEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_)
          | ConstructorEntry(_) => true,
      );
};

/* Expressions in malformed types. VALID only in the scope of their
   annotations, so only the latest answer is kept. */
let resolved_exps:
  ObjectTable.t(TermBase.Exp.t, (bool, list(Ctx.entry), TermBase.Exp.t)) =
  ObjectTable.create();

let entry_of_arg = (ty: t): TupleEntry.t(t) =>
  switch (ty) {
  | { term: Prod([Labeled(_, l, value)]), annotation } =>
    Labeled(annotation, l, value)
  /* Only the shape above comes from a labeled entry (`arg_of_entry`). */
  | _ => Unlabeled(ty)
  };

let rec resolve_vars =
        (~in_hole=false, ~on_line=(_, p) => p, ctx: Ctx.t, ty: t): t => {
  /* Only a value can root a module path. All selections in its
     receiver are submodules, whether parenthesized or bare. */
  let module_prefix = p =>
    TypWalk.map_value_path(
      ~written=true,
      ~in_type=resolve_vars(~in_hole, ~on_line, ctx),
      (go, p) => {
        let (term, wrap) = unwrap(p);
        switch (term) {
        | Path(Select(q, _, l)) =>
          go(Path(Select(q, ModuleStep, l)) |> wrap)
        | TypParamAp(f, a) => go(Path(Call(f, a)) |> wrap)
        /* In a value call a comma list is one tuple, with its labels. */
        | TypTuple(ts) => go(Prod(List.map(ts, ~f=entry_of_arg)) |> wrap)
        | Prod(_)
        | Path(_)
        | Parens(_)
        | Projector(_) => go(p)
        | _ =>
          switch (name_token(term)) {
          | None => resolve_vars(~in_hole, ~on_line, ctx, p)
          | Some(x) =>
            switch (Ctx.lookup_root_in_term(ctx, x)) {
            | Some(name) when !TyVar.equal(x, name) => Var(name) |> wrap
            | _ => p
            }
          }
        };
      },
      p,
    );
  let under = (tp, body) => {
    let (ctx, tp) = bind_tpat_abstract(~site=false, ctx, tp);
    (tp, resolve_vars(~in_hole, ~on_line, ctx, body));
  };
  /* In steps, as a written type can be deep ([normalize]). */
  let visits = TypWalk.visits();
  let rec go = (ty: t): Trampoline.t(t) =>
    visit_in_steps(visits, ty, () => step(ty))
  and step = (ty: t): Trampoline.t(t) => {
    let return = (ty: t) => Trampoline.return(ty);
    let (term, rewrap) = unwrap(ty);
    switch (term) {
    /* An elaborated part can be checked again in its own context.
       A value outside that scope has only the erased type. */
    | Unknown(Erased(path)) =>
      return(
        Option.is_some(hidden_path(ctx, fst(head_and_args(path))))
          ? path : ty,
      )
    | Var(x) =>
      return(
        switch (Ctx.lookup_in_term(ctx, x)) {
        | Some(name) => Var(name) |> rewrap
        | None => ty
        },
      )
    | Path(Select(left, kind, label)) =>
      return(Path(Select(module_prefix(left), kind, label)) |> rewrap)
    | Poly(tp, body) =>
      let (tp, body) = under(tp, body);
      return(Poly(tp, body) |> rewrap);
    | TypAbs(tp, body) =>
      let (tp, body) = under(tp, body);
      return(TypAbs(tp, body) |> rewrap);
    | Rec(tp, body) =>
      let (tp, body) = under(tp, body);
      return(Rec(tp, body) |> rewrap);
    | Sig(Open(items)) =>
      return(
        Sig(Open(resolve_vars_in_items(~in_hole, ~on_line, ctx, items)))
        |> rewrap,
      )
    /* Leaves: no type variables in them. */
    | Deferral
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | TypeMember(_) => return(ty)
    /* A multihole may hold types, and expressions, which may bind names of
       their own. */
    | Unknown(_)
    | Path(_) =>
      return(
        map_term(
          ~f_exp=(_, e) => resolve_vars_in_exp(ctx, e),
          ~f_typ=
            (continue, part) =>
              phys_equal(part, ty)
                ? continue(part) : Trampoline.run(go(part)),
          ty,
        ),
      )
    /* No item of a closed signature is in scope in another, so all are in this one. */
    | Sig(Closed(_))
    | ProdProjection(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Parens(_)
    | Projector(_)
    | ProdExtension(_)
    | TypParamAp(_)
    | TypTuple(_) => map_in_steps(TypWalk.map_parts(_, ty), go)
    };
  };
  Trampoline.run(go(ty));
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
  let def = resolve_vars(~in_hole=true, ~on_line, def_ctx, def);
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
  let below =
    switch (TPat.tyvar_of_utpat(head), declared_sum(def_ctx, def)) {
    | (Some(name), Some(ctrs)) =>
      let ctx =
        bound_as(Singleton(type_function(params, Sum(ctrs) |> temp)));
      Ctx.add_ctrs_with_params(ctx, name, [params], ctrs);
    | _ => bound_as(Abstract)
    };
  (below, with_params(tp), def);
}
/* Written items scope sequentially. A type member is in scope in its own
   definition; a value member roots the paths after it. Each is bound by its
   site, as a declaration in the program is, which is how closing the
   signature knows its mentions (to_member_refs). In a type hole the
   signature is still source. Like the other local binders, its items
   must still work when a step copies them with fresh ids. */
and resolve_vars_in_items =
    (~in_hole, ~on_line, ctx: Ctx.t, items: list(Sig.t)): list(Sig.t) =>
  Sig.declarations(items)
  |> List.folding_map(~init=ctx, ~f=(ctx, (item: Sig.t, declares)) =>
       switch (item.term) {
       | SigType(tp, Some(def)) when in_hole && Option.is_some(declares) =>
         let (ctx, tp, def) = resolve_vars_in_decl(~on_line, ctx, tp, def);
         (
           ctx,
           {
             ...item,
             term: SigType(tp, Some(def)),
           }: Sig.t,
         );
       | SigType(tp, def) =>
         let outer =
           switch (declares) {
           | Some((_, name)) => bind_named(ctx, ~name, tp, Abstract)
           | None => ctx
           };
         let (ctx_def, tp') = bind_member_params(outer, tp);
         let def =
           Option.map(def, ~f=resolve_vars(~in_hole, ~on_line, ctx_def));
         let item: Sig.t = {
           ...item,
           term: SigType(tp', def),
         };
         (outer, item);
       | SigLet(_)
       | SigModule(_)
       | SigHole(_)
       | Invalid(_)
       | EmptyHole
       | MultiHole(_) =>
         let item: Sig.t =
           switch (item.term) {
           | SigLet(p) => {
               ...item,
               term: SigLet(on_line(ctx, p)),
             }
           | SigModule(_)
           | SigType(_)
           | SigHole(_)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => item
           };
         let item' =
           TermBase.Sig.map_term(
             ~f_typ=(_, ty) => resolve_vars(~in_hole, ~on_line, ctx, ty),
             item,
           );
         /* TypeDecl closes the signature before any projection can inspect it. */
         let below =
           switch (declares, Sig.declared_value(item')) {
           | (Some(_), Some((name, _))) when in_hole =>
             keep_values_written(ctx, [name])
           | (Some(_), Some((name, id))) =>
             bind_var(ctx, ~name, ~id, ~typ=temp(Unknown(Internal)), ())
             |> fst
           | _ => ctx
           };
         (below, item');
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
  switch (ObjectTable.find(resolved_exps, exp)) {
  | Some((paths, known, resolved))
      when phys_equal(known, annotation_scope(ctx, paths)) => resolved
  | Some(_)
  | None =>
    let paths = ref(false);
    let note = ty => paths := paths^ || may_read_root(ty);
    let resolved =
      map_types_in_exp(
        {
          f_typ: (ctx, ty) => {
            note(ty);
            resolve_vars(~in_hole=true, ctx, ty);
          },
          f_binder: (ctx, tp) => keep_written(ctx, tp),
          f_decl: (ctx, tp, def) => {
            note(def);
            resolve_vars_in_decl(ctx, tp, def);
          },
        },
        ctx,
        exp,
      );
    let answer = (paths^, annotation_scope(ctx, paths^), resolved);
    ObjectTable.set(resolved_exps, exp, answer);
    ObjectTable.set(resolved_exps, resolved, answer);
    resolved;
  };
};

let resolve_vars = (~on_line=?, ctx, ty) => resolve_vars(~on_line?, ctx, ty);

let is_module = (ctx, ty) => Option.is_some(signature_head(ctx, ty));

/* A call through a sibling can have a manifest result. Read it
   while the sibling still has its binding. Abstract selections retain
   the call and close relative to the same signature. */
let has_call =
  TypWalk.somewhere(t =>
    switch (term_of(t)) {
    | Path(Call(_)) => true
    | _ => false
    }
  );
let signature_member = (ctx, ty) => has_call(ty) ? normalize(ctx, ty) : ty;

let head_sig = (ctx, ty) => Option.map(signature_head(ctx, ty), ~f=snd);

/* An explicit view can be required to pass a wider module. Keep it
   in the spelling. It installs no new identity (canonical_path). */
let value_view = (ctx, path, ty) =>
  is_module(ctx, ty) ? temp(Path(Narrow(path, ty))) : path;

/* The definition of the type member the path [ty] names, as its signature
   gives it; None if it is no path to one. */
let member_definition = (ctx: Ctx.t, ty: t): option(t) =>
  switch (type_member(ctx, ty)) {
  | Manifest(def)
      when Option.is_some(selection(ty)) || Option.is_none(dependency(def)) =>
    Some(def)
  | _ => None
  };

let path_definition = (ctx: Ctx.t, ty: t): t =>
  Option.value_or_thunk(member_definition(ctx, ty), ~default=() =>
    head(ctx, ty)
  );

/* Whether a projection (`m.T`) occurs in [ty], or in the argument of a name
   that it was written by, as in `Tag(m.T)` where `type Tag(a) = Int`. leave_scope runs at the end of
   every scope: for a type that has none, as most do, this saves comparing the
   contexts, which showed in the scaling check. */
let has_projection: t => bool = {
  let anywhere =
    TypWalk.somewhere(~in_names=true, ty =>
      switch (term_of(ty)) {
      | Path(_)
      | ProdProjection(_) => true
      /* No other form is one. */
      | _ => false
      }
    );
  ty =>
    switch (ty.term, ty.annotation.called) {
    /* These leaves have no parts or arguments. A hole can hold a type. */
    | (
        Atom(_) | Unknown(Internal | SynSwitch | Erased(_)) | Var(_) | Deferral |
        Label(_),
        Names([]),
      ) =>
      false
    | _ => anywhere(ty)
    };
};

let type_member_name = name =>
  temp(
    TypeMember({
      up: 0,
      root: TypeRoot(name),
    }),
  );

/* [ty] of a signature of its own, `Σ..T` for a T that comes back to itself
   through the module, with `?` for the types that the signature hides. Those that
   an evaluated program keeps still describe a cast. */
let erased_member = (ctx, signature, name, args) => {
  let erased =
    map_term(
      ~f_typ=
        TypWalk.once((continue, ty) =>
          switch (term_of(ty)) {
          | Sig(Closed(items)) =>
            let items =
              Sig.realize(ClosedSig.items(items), ~by=(name, params) =>
                Some(
                  type_function(
                    params,
                    temp(Unknown(Erased(type_member_name(name)))),
                  ),
                )
              );
            continue({
              ...ty,
              term: Sig(Closed(ClosedSig.of_items(items))),
            });
          | _ => continue(ty)
          }
        ),
      normalize(ctx, signature),
    );
  let ty = temp(ProdProjection(erased, Label.temp(Label(name))));
  normalize(ctx, at_args(ty, args));
};

/* A path to an abstract type has no binding in the evaluator. Erase
   its entire application. A projection in a display name alone has
   nothing to erase. Keep one object per normal form here too, for as
   long as the same bindings determine what the paths denote. */
let erase_hidden = {
  let by_scope = ObjectTable.create();
  let has_selection =
    TypWalk.somewhere(ty =>
      switch (term_of(ty)) {
      | Path(Select(_, TypeStep, _)) => true
      | _ => false
      }
    );
  (ctx, ty) =>
    switch (term_of(ty)) {
    | Atom(_)
    | Unknown(_)
    | Var(_)
    | Deferral
    | Label(_) => ty
    | _ when !has_selection(ty) => ty
    | _ =>
      let erased =
        ObjectTable.find_or_add(
          by_scope,
          normal_forms_in(ctx),
          ObjectTable.create,
        );
      map_term(
        ~f_typ=
          (continue, t) =>
            !has_selection(t)
              ? t
              : ObjectTable.find_or_add(erased, t, () =>
                  switch (term_of(t)) {
                  | Path(Select(_, TypeStep, _))
                  | TypParamAp(_) =>
                    let (head, args) = head_and_args(t);
                    switch (hidden_path(ctx, head)) {
                    | Some((_, _, arity))
                        when arity > 0 && List.is_empty(args) =>
                      /* A sharing equation can name a whole family.
                         Erase A.T(a) under its binders so both the arity
                         and the selection can be recovered on rechecking. */
                      let names =
                        List.init(arity, ~f=i =>
                          TyVar.at("a" ++ Int.to_string(i), Binder(Id.mk()))
                        );
                      let params =
                        List.map(names, ~f=x => TPat.temp(Var(x)));
                      let slots = List.map(names, ~f=x => temp(Var(x)));
                      let applied =
                        temp(TypParamAp(t, argument_group(slots)));
                      type_function(
                        params,
                        temp(Unknown(Erased(applied))),
                      );
                    | Some(_) => temp(Unknown(Erased(t)))
                    | None =>
                      switch (folded_member(ctx, head)) {
                      | Some((_, signature, name)) =>
                        continue(erased_member(ctx, signature, name, args))
                      | None => continue(t)
                      }
                    };
                  | _ => continue(t)
                  }
                ),
        ty,
      );
    };
};

let sig_module_member_names =
    (~allow_unknown=true, ctx: Ctx.t, items: list(Sig.t)): list(Var.t) => {
  let members = Sig.members(items);
  List.filter(Sig.value_names(members), ~f=name =>
    Option.exists(Sig.find_value(members, name), ~f=ty =>
      switch (term_of(head(ctx, ty))) {
      | Sig(_) => true
      | Unknown(_) => allow_unknown
      | _ => false
      }
    )
  );
};

/* [written_out]: what puts the definition of a name in its place, for those that have
   one to be put in. */
let rec spell_out = (~written_out: TyVar.t => option(t => t), ty: t): t =>
  switch (List.find_map(TypWalk.substitution_vars(ty), ~f=written_out)) {
  | Some(write_out) => spell_out(~written_out, write_out(ty))
  | None => ty
  };

type leaving = {
  typ: t => t,
  known: Known.t => Known.t,
};

/* RULE (the page, §6, let). `let x = e in e′ ⇒ H, x : σ, H′; τ`: what x was lives
   on by a name that nobody can write, which carries its entry `x : σ`. A path is
   written by its first name, so an x that is another thing as well is called by
   that, and leaves no entry. An entry stays while its name is in a type, as it is
   nowhere else. A type that x defines is written out, like an alias that ends,
   but for one that comes back to itself: that stays a member of x.

   [keep]: the members of a module that ends here, which its signature binds. In
   an entry they are named as any other thing that has ended, since no signature
   is around it, and so they are in what is known. */
let leave_scope =
    (~keep: TyVar.t => bool=_ => false, ~inner: Ctx.t, ~outer: Ctx.t, ())
    : leaving => {
  let ended_value = x =>
    Ctx.lookup_var_named(inner, x)
    |> Option.filter(~f=({ id, _ }: Ctx.var_entry) =>
         switch (Ctx.lookup_var_named(outer, x)) {
         | Some(entry) => !Id.equal(entry.id, id)
         | None => true
         }
       );
  let ended_type = x =>
    switch (Ctx.lookup_tvar(outer, x), Ctx.lookup_tvar(inner, x)) {
    | (None, Some(Singleton(def))) => Some(def)
    | (Some(_), _)
    | (None, Some(Abstract | Called(_)) | None) => None
    };
  let is_ended_value = x => Option.is_some(ended_value(x));
  let has_ended = x => is_ended_value(x) || Option.is_some(ended_type(x));
  let changes = ty => List.exists(mentioned_vars(ty), ~f=has_ended);
  /* A member of what has ended, a module or a type. One that is read inside of a
     signature, of a module that this binds, stays as it is. */
  let is_member = (~keep, ty) => {
    let is_root = x =>
      !keep(x)
      && (
        is_ended_value(x)
        || Option.exists(ended_type(x), ~f=definition =>
             Option.is_none(folded(inner, definition))
           )
      );
    switch (term_of(ty)) {
    | Path(Select(_, TypeStep, _))
    | ProdProjection(_) =>
      Option.is_some(TypWalk.find_root(~f=is_root, ty)) && !needs_owner(ty)
    /* No other form names one. */
    | _ => false
    };
  };
  /* [ty] is by first names, which can start at a hidden name. */
  let is_defined = (~keep, ~inner, ty) =>
    (is_member(~keep, ty) || !List.is_empty(TypWalk.hidden_in(ty)))
    && Option.is_none(hidden_path(inner, ty))
    && Option.is_none(folded_member(inner, ty));
  let is_bound = (inner, x) =>
    Option.is_some(Ctx.newest_tvar_or_var(inner, x));
  /* One object for each name, whatever types it is in. */
  let hidden = Hashtbl.Poly.create();
  let first_names = Hashtbl.Poly.create();
  /* A path by its first names, at the front of a type. */
  let rec by_first_names = (~inner, ty: t): t => {
    let with_ = (term): t => {
      ...ty,
      term,
    };
    switch (term_of(ty)) {
    | Path(Select(owner, TypeStep, name)) =>
      let owner = canonical_path(inner, owner);
      /* `(Σ@•).T(τ̄) = ?` */
      Known.is_a_hole(owner)
        ? owner : with_(Path(Select(owner, TypeStep, name)));
    | ProdProjection(owner, name) =>
      with_(ProdProjection(by_first_names(~inner, owner), name))
    | TypParamAp(fn, arg) =>
      switch (by_first_names(~inner, fn)) {
      | { term: Unknown(_), _ } as unknown => unknown
      | fn => with_(TypParamAp(fn, arg))
      }
    /* Nothing else starts with the name of a module. */
    | _ => ty
    };
  };
  /* What was found of each type, and what puts the definition of each name in its place.
     A type that is in many places stays one object: what is known of a module is in
     each that holds the module. */
  let once = () => (TypWalk.visits(), Hashtbl.Poly.create());
  let in_entries = once();
  let entries = ObjectTable.create();
  let known_in_entries = Known.made();
  /* [bound]: the type variables that binders around [ty] have, which are so in
     [inner] too. Where `type Q = {type F = S(Q)..F}` ends together with S, `Q` is
     a name of the variable below `rec Q -> …`, and no longer that type. */
  let rec leave = (~keep, ~bound, ~inner, (visits, substs) as found, ty) => {
    let go = leave(~keep, ~bound, ~inner, found);
    let shadows = tp => List.exists(TPat.tyvars_of(tp), ~f=is_bound(inner));
    let below = tp => {
      let names = TPat.tyvars_of(tp);
      leave(
        ~keep=x => keep(x) || List.mem(names, x, ~equal=TyVar.equal),
        ~bound=names @ bound,
        ~inner=bind_binders(inner, TPat.binders_of(tp)),
        once(),
      );
    };
    /* Whether a type variable is in it that a binder around it has. */
    let is_open = ty =>
      List.exists(mentioned_vars(ty), ~f=x =>
        List.mem(bound, x, ~equal=TyVar.equal) || !is_bound(inner, x)
      );
    let one = (continue, ty) => {
      /* A simple alias ends with its name. A call can keep its spelling
         by replacing just the names that end, including in its views. */
      let ends = x => !keep(x) && has_ended(x);
      /* RULE. What has ended is called only by what does not end here. A module that
         ends can hold it: with `module Q = {module R = …; let r = p(R.q)}`, what is
         known of Q has `p(R.q)` for an R that has ended, and to call that `Q.R` where
         Q ends asks what is known of Q again. */
      let place_of = h =>
        List.find(places_in_scope(inner, h), ~f=place =>
          !List.exists(free_vars(place), ~f=ends)
        );
      let spelled = name =>
        has_arguments_or_view(name) && changes(name)
          ? spell_path(~at=inner, ~resolve=ends, ~place_of, inner, name)
          : name;
      let ty =
        map_names(
          ~paths=true,
          ~keep=
            (name, _) =>
              has_arguments_or_view(name)
              || !List.exists(free_vars(name), ~f=ends),
          ~f=name => go(spelled(name)),
          ty,
        );
      let written_out = (ty, definition) =>
        fast_equal(definition, ty) ? continue(ty) : go(definition);
      switch (term_of(ty)) {
      | Var(x) =>
        switch (ended_value(x)) {
        | Some({ id, known: { at: Some(_), _ }, _ }) =>
          go(
            /* It can be called by a view of x, as `(x : S)`. That ends with x, and
               would lead back here. */
            Hashtbl.find_or_add(first_names, id, ~default=() =>
              map_names(
                ~paths=true,
                ~keep=
                  (name, _) =>
                    !
                      List.mem(
                        free_vars(spelled(name)),
                        x,
                        ~equal=TyVar.equal,
                      ),
                ~f=Fn.id,
                canonical_path(inner, ty),
              )
            ),
          )
        | Some(entry) => keep(x) ? ty : by_hidden_name(entry)
        | None => ty
        }
      | Path(Select(_, TypeStep, _))
      | ProdProjection(_)
      | TypParamAp(_) when is_member(~keep, fst(head_and_args(ty))) =>
        let ty = by_first_names(~inner, ty);
        let (front, args) = head_and_args(ty);
        let in_scope = hidden_in_scope(outer, ty);
        if (Known.is_a_hole(ty)) {
          /* It is called by its path, whose names can end too. */
          go(ty);
        } else if (!is_defined(~keep, ~inner, front)) {
          continue(ty);
        } else if (List.is_empty(TypWalk.hidden_in(in_scope))
                   && !changes(in_scope)) {
          /* A thing that has a name outside is called by it there. */
          in_scope;
        } else if (List.is_empty(args)) {
          let it = head(inner, ty);
          let definition = path_definition(inner, ty);
          switch (term_of(it), term_of(definition), folded(inner, ty)) {
          /* It is asked of a variable, as `S(Q)..J..F` is in `rec Q -> …` for
             `type S(a) = {module J : a; …}`: it is what the
             last call asks, `Q..F`, and not `?`. */
          | (Unknown(_), _, _) when is_open(ty) =>
            written_out(
              ty,
              Option.value(List.last(calls(inner, ty)), ~default=ty),
            )
          /* What comes back to itself by names alone is `?` (§3), and has no
             definition that ends. */
          | (Unknown(_), _, _) => written_out(ty, it)
          | (_, Rec(_), _)
          | (_, _, None) => written_out(ty, definition)
          /* RULE (the page, §2, showing). The first call that comes back to itself
             stays, and what it takes an entry of is written out with it. With
             `type S(a) = {module J : a; type F = [S(a)..J..F]}` and
             `type Q = {type F = S(Q)..F}`, `S(Q)..J..F` is `Q..F`, which is
             `S(Q)..F`, a list of the first again. */
          | (_, _, Some(call)) => written_out(ty, call)
          };
        } else {
          written_out(ty, folded_head(inner, ty));
        };
      | Prod(entries) => {
          ...ty,
          term: Prod(map_entries(go, entries)),
        }
      /* A name that is bound here is no name of [inner], as the `B` below `rec B -> …`,
         which is what `type B = (A, [B])` stands for where `A` ends. */
      | Rec(tp, body) when shadows(tp) => {
          ...ty,
          term: Rec(tp, below(tp, body)),
        }
      | Poly(tp, body) when shadows(tp) => {
          ...ty,
          term: Poly(tp, below(tp, body)),
        }
      | TypAbs(tp, body) when shadows(tp) => {
          ...ty,
          term: TypAbs(tp, below(tp, body)),
        }
      /* It is an entry, wherever it is written. */
      | Path(Hidden({ name, thing, typ, known })) =>
        ObjectTable.find_or_add(entries, ty, (): t =>
          {
            ...ty,
            term:
              Path(
                Hidden({
                  name,
                  thing,
                  typ: in_an_entry(typ),
                  known: in_what_is_known(known),
                }),
              ),
          }
        )
      | _ => continue(ty)
      };
    };
    map_term(
      ~f_typ=
        (continue, ty) =>
          !changes(ty)
            ? ty : TypWalk.visit(visits, ty, () => one(continue, ty)),
      ty,
    )
    |> spell_out(~written_out=x =>
         keep(x)
           ? None
           : Option.map(ended_type(x), ~f=definition =>
               Hashtbl.find_or_add(substs, x, ~default=() =>
                 subst(go(definition), Var(x) |> TPat.fresh)
               )
             )
       );
  }
  and by_hidden_name = ({ name, id, typ, known, _ }: Ctx.var_entry) =>
    Hashtbl.find_or_add(
      hidden,
      id,
      ~default=() => {
        let name =
          Option.is_some(TyVar.site(name))
            ? name : TyVar.at(TyVar.written(name), Binder(id));
        temp(
          Path(
            Hidden({
              name,
              thing: One(name),
              typ: in_an_entry(typ),
              known: in_what_is_known(known),
            }),
          ),
        );
      },
    )
  and in_an_entry = ty =>
    leave(~keep=_ => false, ~bound=[], ~inner, in_entries, ty)
  and in_what_is_known = known =>
    Known.map(
      known,
      ~through=
        parts =>
          List.exists(TypWalk.mentioned_vars_in_parts(parts), ~f=has_ended),
      ~made=known_in_entries,
      ~f=
        path =>
          Some(
            changes(path) ? in_an_entry(canonical_path(inner, path)) : path,
          ),
    );
  {
    typ: leave(~keep, ~bound=[], ~inner, once()),
    known: in_what_is_known,
  };
};

/* Where in a type a function is: under the value members [members], at [ty]. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

type comparison_error =
  | FunctionValue(fun_in)
  | HiddenPath(t)
  | AbstractMember(string);

/* Executing a comparison at ? still asks just about functions.
   Checking a written comparison also rules out hidden types. A
   manifest type is evidence used by module equality, but a function
   in that definition alone need never be compared as a value. */
let find_comparison_error =
    (~asked, ctx: Ctx.t, ty: t): option(comparison_error) => {
  let s = Definition.scope(ctx);
  Definition.obstacle(s, asked, Definition.of_typ(s, ty))
  |> Option.map(~f=((members, found: Definition.obstacle)) =>
       switch (found) {
       /* By what it is, as where a name is unfolded. */
       | A_function(v) =>
         FunctionValue({
           members,
           ty: IdTagged.with_called([], typ_of(s, v)),
         })
       | A_hidden(v) => HiddenPath(typ_of(s, v))
       | An_abstract(name) => AbstractMember(name)
       }
     );
};
let comparison_error = find_comparison_error(~asked=`Equality);

let fun_in = (ctx, ty) =>
  switch (find_comparison_error(~asked=`Functions, ctx, ty)) {
  | Some(FunctionValue(found)) => Some(found)
  | _ => None
  };

let has_fun_up_to_aliases = (ctx: Ctx.t, ty: t): bool =>
  Option.is_some(fun_in(ctx, ty));

let has_fun = has_fun_up_to_aliases(Ctx.empty_post_elaboration);

let is_unknown = (ty: t): bool =>
  switch (term_of(ty)) {
  | Unknown(_) => true
  /* Only a hole is unknown. */
  | _ => false
  };

/* Whether [ty] is its own [head] whatever the ctx. */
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
  | TypAbs(_) => true
  | Var(_)
  | Prod(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* For [meet_of]. Two orders of three parameters take 1 of these, of four 6, and of
   five 266. */
let max_orders = 50;

/* A pair whose meet is being made: its question, the names in it, a self by its
   signature, and how many of these were bound on the way to it. What came back to it
   calls it [name]. */
type making = {
  question: string,
  names: list(Definition.needed),
  bound: list(TyVar.t),
  /* What the two are uses of, whatever the arguments. */
  definitions: option(string),
  name: TyVar.t,
  mutable came_back: bool,
};

let member_application = ty => {
  let (head, _) = head_and_args(ty);
  switch (term_of(head)) {
  | TypeMember(_) => true
  | Path(Select(_, TypeStep, _)) => Option.is_some(dependency(head))
  | _ => false
  };
};

/* [ty], an item of a signature, with [f] of each type in it that speaks of this
   signature or of one further out, and of none inside [ty] and no name bound there:
   `ζ.T`, `f(ζ.a).T` and `ζ.F(Int)`. [f] is given it as it is read outside [ty]. */
let map_owned = (~f: t => t): (t => t) => {
  /* Of the signatures inside, [up]. */
  let is_from_outside = (~up, ty) => {
    let is = ref(true);
    let look =
      map_refs_out(
        ~after=(_, ty) => ty,
        ~f=
          (~out, _, ty) => {
            if (out < up) {
              is := false;
            };
            ty;
          },
      );
    ignore(look(ty): t);
    is^;
  };
  let rec go = (~visits_at, ~bound, ~up, ty) =>
    if (TypWalk.member_depth(ty) <= up) {
      ty;
    } else {
      TypWalk.visit(visits_at(up), ty, () =>
        within(~visits_at, ~bound, ~up, ty)
      );
    }
  and within = (~visits_at, ~bound, ~up, ty) => {
    let under = tp => {
      let names = TPat.tyvars_of(tp);
      let visits_at =
        visits_by_depth_from(up => TypWalk.under(names, visits_at(up)));
      go(~visits_at, ~bound=names @ bound, ~up);
    };
    let is_owned =
      member_application(ty)
      && Option.is_some(dependency(fst(head_and_args(ty))))
      && is_from_outside(~up, ty)
      && !List.exists(free_vars(ty), ~f=List.mem(bound, ~equal=TyVar.equal));
    let (term, rewrap) = unwrap(ty);
    switch (term) {
    | _ when is_owned => further_in(~by=up, f(further_in(~by=- up, ty)))
    | Rec(tp, body) => Rec(tp, under(tp, body)) |> rewrap
    | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
    | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
    | Sig(Closed(_)) =>
      TypWalk.map_parts(go(~visits_at, ~bound, ~up=up + 1), ty)
    /* Nothing else binds a name or has a self. */
    | _ => TypWalk.map_parts(go(~visits_at, ~bound, ~up), ty)
    };
  };
  let visits_at = visits_by_depth();
  go(~visits_at, ~bound=[], ~up=0);
};

let has_synswitch =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Unknown(SynSwitch) => true
    /* Any other form is what it says. */
    | _ => false
    }
  );

/* What two things that agree are joined to ([Thing.union]), and None for others. */
type hidden = Grammar.hidden(IdTagged.IdTag.t);
type joining = {
  /* Where they come from, if they are of the branches of one. */
  branching: option(Id.t),
  union: (hidden, hidden) => option(hidden),
};

let has_a_gap = (~of_other=?, path) =>
  List.exists(TypWalk.hidden_in(path), ~f=(it: hidden) =>
    Thing.has_a_gap(~of_other?, it.thing)
  );
let is_some_hidden = path =>
  switch (term_of(path)) {
  | Path(Hidden({ thing, _ })) => Thing.equal(thing, Some_hidden)
  | _ => false
  };
/* `[·]` for the thing at [path], with the type that it has there, of which [ended] is
   what is left. */
let some_hidden = (~ended=Fn.id, ctx, path): t => {
  let typ =
    path_value_type(ctx, path)
    |> Option.value_map(~default=temp(Unknown(Internal)), ~f=ended);
  temp(
    Path(
      Hidden({
        name: Thing.name(Some_hidden),
        thing: Some_hidden,
        typ,
        known: Known.nothing,
      }),
    ),
  );
};

/* RULE (the page, §6, branches). Two paths that are joined, step by step from
   their first names: `h, k` to z, `P, Q to R ⟹ P.m, Q.m to R.m`, and calls
   likewise. What is the same in both stays. `[·]` is joined to any other. Two that
   are one by a gap only, but for two vectors, as `F([h|·])` and `[h|·]`, are joined
   to `[·]`: so with these it can matter which two of three are joined first. */
let join_paths = (~part, ~joining, ctx, p, q) => {
  exception No_union;
  let has_a_gap = has_a_gap(~of_other=?joining.branching);
  let by_a_gap = has_a_gap(p) || has_a_gap(q);
  let the_same = p => by_a_gap ? raise(No_union) : p;
  let visits = TypWalk.visits();
  let rec go = (p: t, q: t): t =>
    TypWalk.visit_pair(
      visits,
      p,
      q,
      () => {
        let made = (step): t => temp(Path(step));
        switch (p.term, q.term) {
        | _ when phys_equal(p, q) => p
        | (Path(Hidden(h)), Path(Hidden(k))) =>
          switch (joining.union(h, k)) {
          | Some(z) => phys_equal(z, h) ? p : made(Hidden(z))
          | None => the_same(p)
          }
        | (Path(Select(p, kind, name)), Path(Select(q, _, other)))
            when !by_a_gap || Label.equal(name, other) =>
          made(Select(go(p, q), kind, name))
        | (Prod(xs), Prod(ys)) =>
          switch (
            List.map2(xs, ys, ~f=(x, y) =>
              TupleEntry.map(a => go(a, TupleEntry.value(y)), x)
            )
          ) {
          | Ok(entries) => temp(Prod(entries))
          /* Of types with one value, whatever they are made of. */
          | Unequal_lengths => the_same(p)
          }
        | (Path(Call(f, x)), Path(Call(g, y))) =>
          let f = go(f, g);
          made(Call(f, go(x, y)));
        | (Path(Instantiate(p, a)), Path(Instantiate(q, b))) =>
          let p = go(p, q);
          made(Instantiate(p, part(a, b)));
        /* The same root, as they are joined. */
        | _ => fast_equal(p, q) ? p : the_same(p)
        };
      },
    );
  let first = (path: t): t =>
    switch (path.term) {
    | Path(Select(owner, TypeStep, name)) => {
        ...path,
        term: Path(Select(canonical_path(ctx, owner), TypeStep, name)),
      }
    | _ => canonical_path(ctx, path)
    };
  let speaks_of_a_thing = path => !List.is_empty(TypWalk.hidden_in(path));
  let is_any = path =>
    is_some_hidden(path)
    || (
      switch (term_of(path)) {
      | Path(Select(owner, TypeStep, _)) => is_some_hidden(owner)
      | _ => false
      }
    );
  if (is_any(p)) {
    q;
  } else if (is_any(q)) {
    p;
  } else if (by_a_gap || speaks_of_a_thing(p) && speaks_of_a_thing(q)) {
    let (p, q) = (first(p), first(q));
    try(go(p, q)) {
    | No_union =>
      switch (term_of(p)) {
      | Path(Select(owner, TypeStep, name)) =>
        temp(Path(Select(some_hidden(ctx, owner), TypeStep, name)))
      | _ => some_hidden(ctx, p)
      }
    };
  } else {
    p;
  };
};

type meet_purpose =
  | Common
  | Refine_member
  | Guard_payload;

/* RULE. `σ ⊓ τ`, for types that are consistent, stands for the trees that both
   stand for. It is the one that says more, if one does, by the names it has.
   Otherwise it is made of the meets of the parts: of the arguments, if both are
   uses of one definition, or else of what is below the two heads. A question
   that comes back is a new recursive type, named where it was asked first.

   Two consistent types lead to finitely many questions (Compare.run), and this
   asks the same ones, so it would end. But a question that comes back is one type
   only for what is below where it was asked first, so it is made again beside that,
   and a definition that calls itself with its parameters in other orders leads to
   more types than there is room for. So None after [max_orders] uses of two
   definitions inside a use of the same two at other arguments.

   With [Refine_member], [a] is a definition in a signature and [b] what a module
   has for it: each `?` of the first is filled from the second, and a type that
   the signature hides stays hidden.

   `τ ⊓ ?` is τ, whatever τ speaks of: so what a branch hides stays hidden beside a `?`
   of another. [beside_a_hole]: what is left of τ there, for who asks something else. */
let meet_of =
    (
      ~labels_known,
      ~purpose,
      ~joining,
      ~beside_a_hole: t => t=Fn.id,
      ctx: Ctx.t,
      a: t,
      b: t,
    )
    : option(t) => {
  exception Too_many_orders;
  let orders = ref(0);
  /* The meets that speak of none that was being made around them, by their questions,
     each with the two types. Two that are written alike, by the same names, have the
     same one wherever they are. */
  let made_before = Hashtbl.create((module String));
  let is = (judgment, ctx, a, b) =>
    switch (
      Compare.types(
        ~casts=labels_known,
        ~branching=?joining.branching,
        judgment,
        ctx,
        a,
        b,
      )
    ) {
    | Yes(_) => true
    | No
    | Stopped => false
    };
  let rec without_parens = ty =>
    switch (term_of(ty)) {
    | Parens(ty)
    | Projector(_, ty) => without_parens(ty)
    | _ => ty
    };
  let name: Definition.needed => option(TyVar.t) =
    fun
    | A_name(x) => Some(x)
    /* A self is no type: what is said of it is a parameter ([at_parameters]). */
    | An_unknown(_)
    | Of_nobody => None;
  let is_bound_in = (bound, what) =>
    Option.exists(name(what), ~f=List.mem(bound, ~equal=TyVar.equal));
  /* What was made for [it], a function of the names bound around that, at these. */
  let at_names = (fn, it, names) =>
    switch (
      List.filter_map(List.zip_exn(it.names, names), ~f=((x, y)) =>
        is_bound_in(it.bound, x) ? name(y) : None
      )
    ) {
    | [] => fn
    | [_, ..._] as names =>
      let args = List.map(names, ~f=x => Var(x) |> temp);
      TypParamAp(fn, argument_group(args)) |> temp;
    };
  /* [depth]: how many signatures of the two types are around. */
  let rec meet = (~making: list(making), ~bound, ~depth: int, ctx, a, b): t => {
    /* What says all of the other is their meet, but for what is left of it beside a hole
       of the other. */
    let says_all = (a, b) =>
      switch (Compare.types(~casts=labels_known, More_precise, ctx, a, b)) {
      | Yes(by_a_hole) =>
        phys_equal(beside_a_hole(a), a) || !Lazy.force(by_a_hole)
      | No
      | Stopped => false
      };
    let (a, b) = (without_parens(a), without_parens(b));
    switch (purpose, term_of(a), term_of(b)) {
    | (_, Unknown(p1), Unknown(p2)) =>
      let ty = Unknown(meet_type_provenance(p1, p2)) |> temp;
      equal(ty, a) ? a : equal(ty, b) ? b : ty;
    | (_, Unknown(_), _) => beside_a_hole(b)
    | (_, _, Unknown(_)) => beside_a_hole(a)
    /* The payload has already been checked. Keep that meet except
       where the requested signature itself must still guard a hole. */
    | (Guard_payload, _, _) =>
      has_hole_item(a) ? by_parts(~making, ~bound, ~depth, ctx, a, b) : b
    | (Refine_member, _, _) =>
      member_application(a) || !has_unknown(a)
        ? a : by_parts(~making, ~bound, ~depth, ctx, a, b)
    | (Common, _, _) when says_all(a, b) =>
      /* What an expression still has to synthesize is not forgotten. */
      has_synswitch(b) && !has_synswitch(a) && says_all(b, a) ? b : a
    | (Common, _, _) when says_all(b, a) => b
    | (Common, _, _) =>
      switch (by_arguments(~making, ~bound, ~depth, ctx, a, b)) {
      | Some(ty) => ty
      | None => by_parts(~making, ~bound, ~depth, ctx, a, b)
      }
    };
  }
  /* Only a definition can come back to itself. */
  and by_parts = (~making, ~bound, ~depth, ctx, a, b) =>
    (is_own_head(a) && is_own_head(b) ? by_heads : by_question)(
      ~making,
      ~bound,
      ~depth,
      ctx,
      a,
      b,
    )
  /* `D(σ̄) ⊓ D(τ̄)` is `D(σ̄ ⊓ τ̄)`, unless an argument that goes into a path is
     not the same. */
  and by_arguments = (~making, ~bound, ~depth, ~through=true, ctx, a, b) =>
    switch (term_of(a), term_of(b)) {
    | (TypParamAp(f, xs), TypParamAp(g, ys)) when is(Equal, ctx, f, g) =>
      let s = Definition.scope(~casts=labels_known, ctx);
      let uses =
        Definition.uses_of_parameters(
          s,
          ~params=0,
          ~entry=[],
          Definition.of_typ(s, f),
        );
      let argument = (i, (x, y)) =>
        switch (List.nth(uses, i)) {
        | Some(Compatible) =>
          is(Consistent, ctx, x, y)
            ? Some(meet(~making, ~bound, ~depth, ctx, x, y)) : None
        | Some(Exact) => is(Equal, ctx, x, y) ? Some(x) : None
        | Some(Idle)
        | None => Some(x)
        };
      switch (List.zip(TypDeferral.slots(xs), TypDeferral.slots(ys))) {
      | Ok(pairs) =>
        Option.all(List.mapi(pairs, ~f=argument))
        |> Option.map(~f=args => at_args(f, [argument_group(args)]))
      | Unequal_lengths => None
      };
    /* Compare can see one family through projections and aliases.
       Take its arguments there too, before unfolding a growing call. */
    | _ when through && !is_own_head(a) && !is_own_head(b) =>
      by_arguments(
        ~making,
        ~bound,
        ~depth,
        ~through=false,
        ctx,
        last_call(ctx, a),
        last_call(ctx, b),
      )
    /* No common application. The heads have to meet by parts. */
    | _ => None
    }
  /* The two definitions of which these are uses, without the arguments, and None if
     there are none. */
  and definitions = (ctx, a, b) => {
    let rec without_arguments = (~labels=[], ~applied=false, ty) =>
      switch (term_of(ty)) {
      | TypParamAp(f, _) => without_arguments(~labels, ~applied=true, f)
      | ProdProjection(ty, label) =>
        without_arguments(
          ~labels=[
            Option.value(Label.name(label), ~default="?"),
            ...labels,
          ],
          ~applied,
          ty,
        )
      | Parens(ty)
      | Projector(_, ty) => without_arguments(~labels, ~applied, ty)
      | _ => (ty, labels, applied)
      };
    let (f, labels1, applied1) = without_arguments(a);
    let (g, labels2, applied2) = without_arguments(b);
    applied1 || applied2
      ? Some(
          String.concat(
            ~sep="|",
            [
              fst(Compare.question(~casts=labels_known, ctx, f, g)),
              String.concat(~sep=".", labels1),
              String.concat(~sep=".", labels2),
            ],
          ),
        )
      : None;
  }
  and by_question = (~making, ~bound, ~depth, ctx, a, b) => {
    let (question, names) = Compare.question(~casts=labels_known, ctx, a, b);
    /* `Self_outside(n)` says how many signatures out from here a self is. One
       signature further in another self is called so. */
    let by_signature =
      List.map(
        names,
        ~f=
          fun
          | Definition.An_unknown(Self_outside(n)) =>
            Definition.An_unknown(Self_outside(n - depth))
          | (
              An_unknown(Around(_) | Self_around(_) | New(_)) | A_name(_) |
              Of_nobody
            ) as it => it,
      );
    /* The names that were bound around the first can be others now. */
    let comes_back = it =>
      String.equal(it.question, question)
      && List.for_all2_exn(it.names, by_signature, ~f=(x, y) =>
           is_bound_in(it.bound, x)
             ? Option.is_some(name(y)) : Definition.equal_needed(x, y)
         );
    let before =
      Hashtbl.find_multi(made_before, question)
      |> List.find_map(~f=((others, x, y, ty)) =>
           List.equal(Definition.equal_needed, others, names)
           && fast_equal_with_annotations(a, x)
           && fast_equal_with_annotations(b, y)
             ? Some(ty) : None
         );
    let keep = ty => {
      let is_free = ({ name, _ }: making) =>
        List.mem(free_vars(ty), name, ~equal=TyVar.equal);
      if (!List.exists(making, ~f=is_free)) {
        Hashtbl.add_multi(
          made_before,
          ~key=question,
          ~data=(names, a, b, ty),
        );
      };
      ty;
    };
    switch (List.find(making, ~f=comes_back), before) {
    | (Some(it), _) =>
      it.came_back = true;
      at_names(Var(it.name) |> temp, it, names);
    | (None, Some(ty)) => ty
    | (None, None) =>
      switch (at_parameters(ctx, a, b)) {
      | Some((params, args, a, b)) =>
        by_question(
          ~making,
          ~bound=List.concat_map(params, ~f=TPat.tyvars_of) @ bound,
          ~depth,
          List.fold(params, ~init=ctx, ~f=bind_apart),
          a,
          b,
        )
        |> subst_many(args, params)
        |> keep
      | None =>
        by_new_question(
          ~making,
          ~bound,
          ~depth,
          ctx,
          (question, names, by_signature),
          a,
          b,
        )
        |> keep
      }
    };
  }
  /* RULE. What a question says of a self is a parameter of it. A recursive type is one
     question at every depth, `D(ζ.T) ⊓ E(ζ.T)`, but each ζ is another module: so
     its meet is `X(ζ.T)`, for the `X(t)` that is `D(t) ⊓ E(t)`. None if it says
     nothing of one. */
  and at_parameters = (ctx, a, b) => {
    let found = ref([]);
    let parameter = ty =>
      switch (List.find(found^, ~f=((_, arg)) => is(Equal, ctx, arg, ty))) {
      | Some((x, _)) => Var(x) |> temp
      | None =>
        let taken = x =>
          is_bound(ctx, x)
          || List.exists(found^, ~f=((y, _)) => TyVar.equal(x, y));
        let x = TyVar.fresh(~taken, TyVar.of_written("t"));
        found := [(x, ty), ...found^];
        Var(x) |> temp;
      };
    let a = map_owned(~f=parameter, a);
    let b = map_owned(~f=parameter, b);
    switch (List.rev(found^)) {
    | [] => None
    | [_, ..._] as found =>
      let (names, args) = List.unzip(found);
      let params = List.map(names, ~f=x => (Var(x): TPat.term) |> TPat.temp);
      Some((params, args, a, b));
    };
  }
  and by_new_question =
      (~making, ~bound, ~depth, ctx, (question, names, by_signature), a, b) => {
    let definitions = definitions(ctx, a, b);
    if (Option.is_some(definitions)
        && List.exists(making, ~f=it =>
             Option.equal(String.equal, it.definitions, definitions)
           )) {
      incr(orders);
      if (orders^ > max_orders) {
        raise(Too_many_orders);
      };
    };
    let own_name =
      List.find_map([a, b], ~f=ty =>
        switch (term_of(fst(head_and_args(ty)))) {
        | Rec(tp, _) => TPat.tyvar_of_utpat(tp)
        /* It has another name, or none. */
        | _ => None
        }
      )
      |> Option.value(~default=TyVar.of_written("X"));
    let it = {
      question,
      names: by_signature,
      bound,
      definitions,
      name: TyVar.fresh(~taken=is_bound(ctx), own_name),
      came_back: false,
    };
    let tp: TPat.t = Var(it.name) |> TPat.temp;
    let ty =
      by_heads(
        ~making=[it, ...making],
        ~bound,
        ~depth,
        bind_apart(ctx, tp),
        a,
        b,
      );
    if (!it.came_back) {
      ty;
    } else {
      let params =
        List.filter(names, ~f=is_bound_in(bound))
        |> List.filter_map(~f=name)
        |> List.map(~f=x => (Var(x): TPat.term) |> TPat.temp);
      at_names(Rec(tp, type_function(params, ty)) |> temp, it, names);
    };
  }
  and by_heads = (~making, ~bound, ~depth, ctx, a, b) => {
    let (a, b) = (head(ctx, a), head(ctx, b));
    let part = meet(~making, ~bound, ~depth, ctx);
    let part_under = tp =>
      meet(
        ~making,
        ~bound=TPat.tyvars_of(tp) @ bound,
        ~depth,
        bind_apart(ctx, tp),
      );
    let made = (term: term) => temp(term);
    switch (term_of(a), term_of(b)) {
    | (Unknown(_), _) => beside_a_hole(b)
    | (_, Unknown(_)) => beside_a_hole(a)
    | (List(x), List(y)) => made(List(part(x, y)))
    | (Arrow(x1, y1), Arrow(x2, y2)) =>
      made(Arrow(part(x1, x2), part(y1, y2)))
    | (Prod(xs), Prod(ys)) => entries(~part, a, xs, ys)
    | (Sum(xs), Sum(ys)) =>
      ConstructorMap.meet(equal, (x, y) => Some(part(x, y)), xs, ys)
      |> Option.value_map(~default=a, ~f=ctrs => made(Sum(ctrs)))
    | (Poly(tp1, x), Poly(tp2, y)) =>
      switch (shared_binders(ctx, tp1, x, tp2, y)) {
      | Some((tp, x, y)) => made(Poly(tp, part_under(tp, x, y)))
      | None => a
      }
    | (TypAbs(tp1, x), TypAbs(tp2, y)) =>
      switch (shared_binders(ctx, tp1, x, tp2, y)) {
      | Some((tp, x, y)) => made(TypAbs(tp, part_under(tp, x, y)))
      | None => a
      }
    | (TypParamAp(f, x), TypParamAp(g, y)) =>
      switch (part(f, g)) {
      | { term: Unknown(_), _ } as unknown => unknown
      | fn => made(TypParamAp(fn, part(x, y)))
      }
    | (TypTuple(xs), TypTuple(ys)) when List.length(xs) == List.length(ys) =>
      made(TypTuple(List.map2_exn(xs, ys, ~f=part)))
    /* `h.T, k.T` give `z.T`. */
    | (Path(_), Path(_)) =>
      Poly.equal(purpose, Common) && is(Consistent, ctx, a, b)
        ? join_paths(~part, ~joining, ctx, a, b) : a
    | (Sig(s), _)
        when
          Poly.equal(purpose, Guard_payload)
          && Sig.has_hole_item(Sig.items(s)) => a
    | (Sig(Closed(xs)), Sig(Closed(ys))) =>
      let part = meet(~making, ~bound, ~depth=depth + 1, ctx);
      items(~part, ~same=is(Equal, ctx), ctx, xs, ys);
    /* No other two heads have parts, or they are no two that are consistent. A
       definition with another form than the module's is refused by the seal. */
    | _ => a
    };
  }
  /* A label that one of the two has, and none if one says that there is none. */
  and entries = (~part, a, xs, ys) => {
    let (xs, ys) =
      TupleEntry.(without_repeated_labels(xs), without_repeated_labels(ys));
    let claims = List.map(~f=label_claim);
    switch (
      TupleEntry.line_up_all(
        ~shared_holes=labels_known,
        claims(xs),
        claims(ys),
      )
    ) {
    | Misfit => a
    | Fit(slots)
    | MayFit(slots) =>
      let entry = (slot, x, y) =>
        TupleEntry.(
          combined_type_entry(slot, x, y, part(value(x), value(y)))
        );
      Prod(List.map3_exn(slots, xs, ys, ~f=entry)) |> temp;
    };
  }
  /* The items of the first, then the members that only the second has, then a hole
     for the kinds of members that both still allow. Each is read on its own, with
     a sibling's definition for the sibling, so the order of the items does not
     tell. */
  and items = (~part, ~same, ctx, xs, ys) => {
    let read1 = resolved_items(~ctx, Closed(xs));
    let read2 = resolved_items(~ctx, Closed(ys));
    let (members1, members2) = (Sig.members(read1), Sig.members(read2));
    let only2 =
      List.filter(members2, ~f=m => !Sig.contains(members1, m))
      |> List.map(~f=Sig.item_of_member);
    let shared_hole = (x, y) =>
      switch (Sig.typ_of_item(x), Sig.typ_of_item(y)) {
      | (Some(t), Some(u)) when !same(t, u) =>
        let ty = part(t, u);
        Sig.map_typ(_ => ty, x);
      | _ => x
      };
    let holes =
      if (labels_known) {
        switch (
          List.map2(item_holes(read1), item_holes(read2), ~f=shared_hole)
        ) {
        | Ok(holes) => holes
        | Unequal_lengths => []
        };
      } else {
        Sig.common_holes(
          Sig.holes(ClosedSig.items(xs)),
          Sig.holes(ClosedSig.items(ys)),
        );
      };
    /* An item stays as written while those before it do: what it says of them is
       then the same. */
    let (_, items) =
      List.fold_map(
        List.zip_exn(ClosedSig.items(xs), read1),
        ~init=true,
        ~f=(as_before, (written, item)) =>
        switch (corresponding(members2, item)) {
        | Some((ty, Some(other))) =>
          let met = part(ty, other);
          let as_before = as_before && phys_equal(met, ty);
          (
            as_before,
            Some(as_before ? written : Sig.map_typ(_ => met, item)),
          );
        | Some((_, None)) => (as_before, Some(as_before ? written : item))
        | None => (
            as_before,
            Option.some_if(
              Option.is_some(Sig.member_of_item(item)),
              written,
            ),
          )
        }
      );
    Sig(Closed(ClosedSig.of_items(List.filter_opt(items) @ only2 @ holes)))
    |> temp;
  };
  switch (meet(~making=[], ~bound=[], ~depth=0, ctx, a, b)) {
  | ty => Some(ty)
  | exception Too_many_orders => None
  };
};

/* Whether two types are consistent, and their meet if they are. One without the
   other is of no use, so where the meet is stopped the answer is too. */
let rec compare_and_meet =
        (
          ~labels_known=false,
          ~joining=?,
          ~beside_a_hole=?,
          ctx: Ctx.t,
          a: t,
          b: t,
        ) => {
  let joining =
    switch (joining) {
    | Some(joining) => joining
    | None => joining_of(ctx)
    };
  switch (
    Compare.types(
      ~casts=labels_known,
      ~branching=?joining.branching,
      Consistent,
      ctx,
      a,
      b,
    )
  ) {
  | Yes(_) as yes =>
    switch (
      meet_of(
        ~labels_known,
        ~purpose=Common,
        ~joining,
        ~beside_a_hole?,
        ctx,
        a,
        b,
      )
    ) {
    | Some(_) as met => (yes, met)
    | None => (Compare.Stopped, None)
    }
  | (No | Stopped) as answer => (answer, None)
  };
}
/* RULE (the page, §6, branches). The entry of a vector has the join of the two.
   The same two give one object. */
and joining_of =
    (~branching=?, ~known=(~joining as _, _, _, _, _) => Known.nothing, ctx) => {
  let made = Hashtbl.Poly.create();
  let rec joining = {
    branching,
    union: (h, k) => union(h, k),
  }
  and union = (h: hidden, k: hidden) =>
    switch (Thing.union(h.thing, k.thing)) {
    | None => None
    | Some(z) when Thing.equal(z, h.thing) => Some(h)
    | Some(z) when Thing.equal(z, k.thing) => Some(k)
    | Some(thing) =>
      Hashtbl.find_or_add(
        made,
        (h.name, k.name),
        ~default=() => {
          let typ =
            snd(compare_and_meet(~joining, ctx, h.typ, k.typ))
            |> Option.value(~default=h.typ);
          (
            {
              name: Thing.name(thing),
              thing,
              typ,
              known: known(~joining, ctx, typ, h.known, k.known),
            }: hidden
          );
        },
      )
      |> Option.some
    };
  joining;
};
let joining = joining_of;
let compare = (~labels_known=?, ctx, a, b) =>
  fst(compare_and_meet(~labels_known?, ctx, a, b));
let meet = (~labels_known=?, ~joining=?, ~beside_a_hole=?, ctx, a, b) =>
  snd(
    compare_and_meet(~labels_known?, ~joining?, ~beside_a_hole?, ctx, a, b),
  );

/* [checked] is such a meet, with `?` for what the signature hides. Where there are
   too many orders, the holes of [declared] stay. */
let refine_member = (ctx, declared, checked) =>
  meet_of(
    ~labels_known=true,
    ~purpose=Refine_member,
    ~joining=joining(ctx),
    ctx,
    declared,
    checked,
  )
  |> Option.value(~default=declared);

let guarded_payload = (ctx, written, stored) =>
  meet_of(
    ~labels_known=true,
    ~purpose=Guard_payload,
    ~joining=joining(ctx),
    ctx,
    written,
    stored,
  );

/* Two types that are written alike need no reduction. */
let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool =>
  fast_equal(a, b)
  || (
    switch (Compare.types(Equal, ctx, a, b)) {
    | Yes(_) => true
    | No
    | Stopped => false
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
        (~ctx, ~filled: TypWalk.visits(list((t, t))), t1: t, t2: t): t =>
  if (!is_to_fill(t1)) {
    t1;
  } else {
    TypWalk.visit_pair(filled, t1, t2, () =>
      match_within(~ctx, ~filled, t1, t2)
    );
  }
and match_within = (~ctx, ~filled, t1, t2) => {
  let match_synswitch = match_with(~ctx, ~filled);
  /* Expose only the structure needed to match a pattern. A synthesis
     request takes the original type, including its name. */
  let t2 =
    switch (ctx) {
    | Some(ctx) when !is_syn(t1) && !is_own_head(t2) => head(ctx, t2)
    | Some(_)
    | None => t2
    };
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
  | (TypeMember(_), _)
  | (TypAbs(_), _)
  | (Path(_), _)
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
      /* A label hole can also stand for no label. */
      | (
          Labeled(
            eq,
            {
              term: ExplicitNonlabel | Invalid(_) | EmptyHole | MultiHole(_),
              _,
            } as l1,
            ty1,
          ),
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
        | Some(Internal | Erased(_) | Hole(_)) => e1
        /* Only a label hole lines up with it, and stands for no label. */
        | None => Unlabeled(match_synswitch(ty1, ty2))
        }
      | (Labeled(_, { term: Label(_), _ }, _), Unlabeled(_)) => e1
      };
    let aligned =
      TupleEntry.arrange(~place=label_claim, ~entry=label_claim, tys1, tys2);
    Prod(
      List.map2_exn(tys1, aligned, ~f=(e1, e2) =>
        may_line_up(e1, e2) ? match_entry(e1, e2) : e1
      ),
    )
    |> rewrap1;
  | (Prod(_), _) => t1
  | (Sum(sm1), Sum(sm2)) =>
    let sm' =
      ConstructorMap.match_synswitch(match_synswitch, equal, sm1, sm2);
    Sum(sm') |> rewrap1;
  | (Sum(_), _) => t1
  /* A written poly can leave a tuple label open. Only a synthetic
     body asks for the whole poly, including its binder. */
  | (Poly(_, body), Poly(_)) => is_syn(body) ? t2 : t1
  | (Sig(_), Poly(_))
  | (
      Poly(_) | Sig(_),
      Unknown(_) | Atom(_) | DrvQuoteTy(_) | Deferral | Label(_) | Var(_) |
      Rec(_) |
      TypAbs(_) |
      Path(_) |
      ProdProjection(_) |
      ProdExtension(_) |
      List(_) |
      TypParamAp(_) |
      TypTuple(_) |
      Arrow(_) |
      Prod(_) |
      Sum(_) |
      TypeMember(_) |
      Sig(_) |
      Parens(_) |
      Projector(_),
    ) => t1
  };
};
let match_synswitch = (~ctx=?, t1: t, t2: t): t =>
  match_with(~ctx, ~filled=TypWalk.visits(), t1, t2);

let all_consistent = (ctx: Ctx.t, tys: list(t)): bool =>
  List.fold(tys, ~init=Some(temp(Unknown(Internal))), ~f=(met, ty) =>
    Option.bind(met, ~f=meet(ctx, ty))
  )
  |> Option.is_some;

let is_meet_stopped = (ctx: Ctx.t, tys: list(t)): bool =>
  List.fold_until(
    tys,
    ~init=temp(Unknown(Internal)),
    ~finish=_ => false,
    ~f=
      (met, ty) =>
        switch (compare_and_meet(ctx, ty, met)) {
        | (_, Some(met)) => Continue(met)
        | (Stopped, None) => Stop(true)
        | (Yes(_) | No, None) => Stop(false)
        },
  );

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  switch (compare(ctx, ty1, ty2)) {
  | Yes(_) => true
  | No
  | Stopped => false
  };

let is_more_precise = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  switch (Compare.types(More_precise, ctx, ty1, ty2)) {
  | Yes(_) => true
  | No
  | Stopped => false
  };

/* A constructor's arguments are those of the family that declares it: of [ty], as
   it is called on the way to its head. That is [owner] or, where the family goes
   by another name, what has its definition. */
let called_by_family = (ctx, ~owner, ty): option(list(t)) =>
  List.find_map(
    calls(ctx, ty),
    ~f=call => {
      let (fn, args) = head_and_args(call);
      Option.some_if(
        equal(fn, owner) || equal_up_to_aliases(ctx, fn, owner),
        args,
      );
    },
  );
let unfold_sum = (ctx, ty) => {
  let head_of = head_by_path(ctx);
  switch (head_of(ty)) {
  | { term: Unknown(Hole(MultiHole([Typ(held)]))), _ } => head_of(held)
  /* Only unknown_with_constructors holds another type. */
  | other => other
  };
};

/* The first family on the way to the head of [ty] that [f] finds something of,
   before its arguments are put in. */
let find_family = (ctx, ty, ~f) => {
  let in_calls = ty =>
    List.find_map(calls(ctx, ty), ~f=call => f(fst(head_and_args(call))));
  switch (in_calls(ty), head(ctx, ty)) {
  | (None, { term: Unknown(Hole(MultiHole([Typ(held)]))), _ }) =>
    in_calls(held)
  | (found, _) => found
  };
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
   `M`'s constructors are found by the expected type alone. A disputed
   type member holds its constructors in the same way. Only once, as
   `type T(a) = T(a, a)` holds itself. */
let get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) =>
  switch (term_of(unfold_sum(ctx, ty))) {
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => None
  };

/* Exactly a synthetic unknown, with no look-through (cf. is_syn). */
let is_syn_switch = (ty: t): bool =>
  switch (ty |> term_of) {
  | Unknown(SynSwitch) => true
  | Unknown(Hole(_) | Internal | Erased(_))
  | Parens(_)
  | Projector(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Prod(_)
  | Sum(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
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
  | Var(_)
  | TypeMember(_) => false
  | Path(_)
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
  | Path(Call(t1, { term: Prod([_, ..._] as entries), _ })) =>
    print_head(t1)
    ++ "("
    ++ String.concat(~sep=", ", List.map(entries, ~f=print_written_entry))
    ++ ")"
  | Path(Call(t1, t2))
  | TypParamAp(t1, t2) =>
    /* A single tuple argument has its own parentheses, `T((a, b))`, and several
       arguments have none, `T(a, b)`. */
    print_head(t1) ++ "(" ++ print_written(t2) ++ ")"
  | TypTuple(ts) =>
    /* As in ExpToSegment, write a labeled argument bare, including
       before a call in a path has been resolved. */
    String.concat(
      ~sep=", ",
      List.map(ts, ~f=t => print_written_entry(entry_of_arg(t))),
    )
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
  | Path(Literal(a)) => Atom.to_literal(a)
  | Path(Hidden({ name, _ })) => TyVar.written(name)
  | Path(This) => "this"
  | Path(Instantiate(p, t)) =>
    print_head(p) ++ "@<" ++ print_written(t) ++ ">"
  | Path(Narrow(p, t)) =>
    "(" ++ print_written(p) ++ " : " ++ print_written(t) ++ ")"
  | Path(Select(t, _, label)) =>
    print_head(t) ++ "." ++ print_written_label(label)
  | ProdProjection(t, label) =>
    print_head(t) ++ ".." ++ print_written_label(label)
  | ProdExtension(t, label) =>
    print_written(t) ++ " + " ++ print_written(label)
  | Label(name) => name
  | Rec(tv, t) =>
    "rec " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | Poly(tv, t) =>
    "poly " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | Sig(s) =>
    let sig_item_str = (item: Sig.t) =>
      switch (item.term) {
      | SigHole(_) => "?"
      | SigLet(p) => "let " ++ signature_pattern(p)
      | SigType(tp, t) =>
        "type "
        ++ pretty_print_tvar(tp)
        ++ Option.value_map(t, ~default="", ~f=t => " = " ++ print_written(t))
      | SigModule(mp) => "module " ++ signature_pattern(MPat.to_pat(mp))
      | EmptyHole => "?"
      | Invalid(s) => s
      | MultiHole(_) => "?"
      };
    "{ "
    ++ String.concat(~sep="; ", List.map(~f=sig_item_str, Sig.items(s)))
    ++ " }";
  }
/* In a let or module declaration with two annotations, the inner type
   is the head of a postfix form and may need parentheses. */
and signature_pattern = (~print_type=print_written, pat: Pat.t) =>
  switch (Pat.strip_wrappers(pat).term) {
  | Var(x) => x
  | Asc(inner, t) =>
    signature_pattern(~print_type=print_head, inner)
    ++ " : "
    ++ print_type(t)
  /* Only a variable declares a field. */
  | _ => "?"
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
  | Path(_)
  | ProdProjection(_)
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

/* There is no first branch in a common type or in a comparison.
   Show the declarations other items use first, and peers by name.
   A sibling can occur under another signature or in a call. Only
   references bound by this signature constrain its order. */
let item_root = item => Option.map(Sig.member_of_item(item), ~f=Sig.key);
let ordered_signature = s => {
  module Table = Stdlib.Hashtbl;
  let uses = Table.create(8);
  let items = ClosedSig.items(s);
  List.iter(items, ~f=item =>
    Option.iter(Sig.typ_of_item(item), ~f=ty =>
      if (needs_owner(ty)) {
        ignore(
          map_member_refs(
            ty,
            ~f=(r, t) => {
              Table.add(uses, r.root, item_root(item));
              t;
            },
          ),
        );
      }
    )
  );
  /* The length of the longest chain using a member. Count each
     once, stopping also on a cycle in a malformed signature. */
  let ranks = Table.create(8);
  let rec rank = key =>
    switch (Table.find_opt(ranks, key)) {
    | Some(n) => n
    | None =>
      Table.add(ranks, key, 0);
      let n =
        List.fold(Table.find_all(uses, key), ~init=0, ~f=(n, user) =>
          Option.value_map(user, ~default=n, ~f=x => max(n, 1 + rank(x)))
        );
      Table.replace(ranks, key, n);
      n;
    };
  let key = item =>
    switch (item_root(item)) {
    /* Names are the visible key. Resolve a tie in keyword order
       (let or module before type). Leave incomplete items last. */
    | Some(ValueRoot(x) as root) => (- rank(root), x, 0)
    | Some(TypeRoot(x) as root) => (- rank(root), x, 1)
    | None => (1, "", 0)
    };
  ClosedSig.stable_sort(s, ~compare=(a, b) =>
    Poly.compare(key(a), key(b))
  );
};

/* Also for a comparison that failed before the two types could
   meet. Written (open) signatures still use their source order. */
let contains_signature = somewhere(is_sig);
let in_message_order = ty =>
  !contains_signature(ty)
    ? ty
    : map_term(
        ~f_typ=
          TypWalk.once((go, t) => {
            let t: t = go(t);
            switch (term_of(t)) {
            | Sig(Closed(s)) => {
                ...t,
                term: Sig(Closed(ordered_signature(s))),
              }
            | _ => t
            };
          }),
        ty,
      );

/* [met], the meet of [a] and [b], by the names that both were written by. [args]:
   what the arguments of names have been found to share. As in
   normal_forms.in_names, names inside those arguments keep their own
   arguments as written. An unused argument can name the type itself. */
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
    let is_as_met = ty =>
      equal_up_to_aliases(ctx, ty, met)
      || is_more_precise(ctx, ty, met)
      && is_more_precise(ctx, met, ty);
    /* A name that nothing binds is compared as `?`. One that is in neither of the two
       is the parameter of a definition, taken out of it. */
    let is_met = ty => {
      let known = lazy(free_vars(a) @ free_vars(b));
      List.for_all(
        free_vars(ty),
        ~f=List.mem(Lazy.force(known), ~equal=TyVar.equal),
      )
      && is_as_met(ty);
    };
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
    | (
        Rec(tp, _) | Poly(tp, _) | TypAbs(tp, _),
        Rec(tp', _) | Poly(tp', _) | TypAbs(tp', _),
      )
        when Poly.compare(written_binders(tp'), written_binders(tp)) < 0 =>
      together(~visits, ~args, ctx, b, a)
    | (
        Rec(tp, x) | Poly(tp, x) | TypAbs(tp, x),
        Rec(tp', y) | Poly(tp', y) | TypAbs(tp', y),
      ) =>
      /* The binder of [a], whatever is called like it around it. */
      let (_, tp, x) = under_binder(ctx, tp, x);
      switch (shared_binders(ctx, tp', y, tp, x)) {
      | Some((shared, y, x)) =>
        let xs = TPat.tyvars_of(shared);
        let visits = TypWalk.under(xs, visits);
        let args = Option.map(args, ~f=TypWalk.under(xs));
        let body = together(~visits, ~args, bind_apart(ctx, shared), x, y);
        let (term, rewrap) = unwrap(a);
        switch (term) {
        | Rec(_) => rewrap(Rec(shared, body))
        | TypAbs(_) => rewrap(TypAbs(shared, body))
        /* The only other form with a binder here. */
        | _ => rewrap(Poly(shared, body))
        };
      | None => a
      };
    | (Sig(Closed(xs)), Sig(Closed(ys))) =>
      let others = Sig.members(ClosedSig.items(ys));
      let join = item =>
        switch (corresponding(others, item)) {
        | Some((x, Some(y))) =>
          let ty = together(~visits, ~args, ctx, x, y);
          Sig.map_typ(_ => ty, item);
        | Some((_, None))
        | None => item
        };
      let common = ClosedSig.map(join, xs);
      let agree =
        List.equal(
          (x, y) =>
            Option.equal(
              Grammar.equal_member_root,
              item_root(x),
              item_root(y),
            ),
          ClosedSig.items(xs),
          ClosedSig.items(ys),
        );
      {
        ...a,
        term: Sig(Closed(agree ? common : ordered_signature(common))),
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
      switch (args) {
      | None =>
        /* Stop at the written arguments. The meet alone takes the first
           of two equal types, so reversing a list could change its name. */
        let+ met = meet(ctx, x, y);
        Option.value(written_shorter(ctx, x, y), ~default=met);
      | Some(visits) =>
        TypWalk.visit_pair(visits, x, y, () =>
          meet(ctx, x, y)
          |> Option.map(~f=met =>
               shared_names_with(~args=None, ctx, ~met, x, y)
             )
        )
      };
    if (!fast_equal(x.name, y.name)) {
      None;
    } else {
      switch (List.map2(x.args, y.args, ~f=arg)) {
      | Ok(args) => Option.all(args) |> Option.map(~f=called(x.name))
      | Unequal_lengths => None
      };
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
  /* Compare paths as written. A hash depends on which labels were
     interned first, and two paths need not even have one. Only equally
     spelled paths need their binding sites to tell them apart. */
  let key = path => (
    print_written(path),
    long_path_root(path),
    switch (term_of(path)) {
    | TypeMember(r) => Some(r)
    | _ => None
    },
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

let shared_names = (ctx, ~met, a, b) =>
  shared_names_with(~args=Some(TypWalk.visits()), ctx, ~met, a, b);

let meet_all = (~joining=?, ~empty: t, ctx: Ctx.t, ts: list(t)): option(t) => {
  let with_ = (~joining=?, acc, ty) => {
    let* acc = acc;
    let+ met = meet(~joining?, ctx, ty, acc);
    shared_names(ctx, ~met, ty, acc);
  };
  switch (ts) {
  | [] => Some(empty)
  /* [empty] is a `?`, but no branch has it. */
  | [first, ...rest] =>
    List.fold_left(
      ~f=with_(~joining?),
      ~init=with_(Some(empty), first),
      rest,
    )
  };
};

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
     also inside a malformed label, a hole or a signature. */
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

let diff =
    (
      ~ctx: option(Ctx.t)=?,
      ~unknown_matches=false,
      ~expanded_aliases: list(TyVar.t)=[],
      ty: t,
      ty': t,
    )
    : list(Id.t) => {
  let rec go =
          (
            ~ctx_left=ctx,
            ~ctx_right=ctx,
            ~bound: list((option(TyVar.t), option(TyVar.t)))=[],
            ~expanded_left: list(TyVar.t)=[],
            ~expanded_right: list(TyVar.t)=[],
            ty: t,
            ty': t,
          )
          : list(Id.t) => {
    let get_ids = () => all_ids(ty');
    let bound_level_left = v =>
      List.findi(bound, ~f=(_, (l, _)) =>
        Option.exists(l, ~f=TyVar.equal(v))
      )
      |> Option.map(~f=fst);
    let bound_level_right = v =>
      List.findi(bound, ~f=(_, (_, r)) =>
        Option.exists(r, ~f=TyVar.equal(v))
      )
      |> Option.map(~f=fst);
    let is_bound_left = v => Option.is_some(bound_level_left(v));
    let is_bound_right = v => Option.is_some(bound_level_right(v));
    /* Only expand actual Singleton aliases: Ctx.lookup_alias turns unbound
       or Called variables into Unknown(Hole(Invalid(_))), which under
       ~unknown_matches=true would falsely match any type. */
    let expand = (~ctx, ~expanded, ~is_bound, name) =>
      if (is_bound(name) || List.mem(expanded, name, ~equal=TyVar.equal)) {
        None;
      } else {
        switch (ctx |> Option.bind(~f=Ctx.lookup_tvar(_, name))) {
        | Some(Ctx.Singleton(ty)) => Some(ty)
        | Some(Abstract | Called(_))
        | None => None
        };
      };
    let expand_left =
      expand(~ctx=ctx_left, ~expanded=expanded_left, ~is_bound=is_bound_left);
    let expand_right =
      expand(
        ~ctx=ctx_right,
        ~expanded=expanded_right,
        ~is_bound=is_bound_right,
      );
    /* Whether [ty] can stand for a type made of parts: a compound type, an
       abstract type variable, an unknown, or an alias that expands to one. */
    let rec may_have_parts = (~ctx, ~seen, ~is_bound, ty: t): bool => {
      let ty = strip_wrappers(ty);
      switch (term_of(ty)) {
      | Unknown(_)
      | TypeMember(_) => true
      | Var(name) =>
        if (is_bound(name) || List.mem(seen, name, ~equal=TyVar.equal)) {
          true;
        } else {
          switch (ctx |> Option.bind(~f=Ctx.lookup_tvar(_, name))) {
          | Some(Ctx.Singleton(expanded)) =>
            may_have_parts(~ctx, ~seen=[name, ...seen], ~is_bound, expanded)
          | Some(Abstract | Called(_))
          | None => true
          };
        }
      | Atom(_)
      | DrvQuoteTy(_)
      | Label(_)
      | Deferral
      | Sig(_) => false
      | List(_)
      | Arrow(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | Rec(_)
      | Poly(_)
      | Path(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Parens(_)
      | Projector(_)
      | Prod(_)
      | Sum(_) => !List.is_empty(parts(ty))
      };
    };
    let recur = (t1, t2) => go(~ctx_left, ~ctx_right, ~bound, t1, t2);
    let bind_pair = (tp1: TPat.t, tp2: TPat.t) =>
      if (Equality.syntactic.tpat(tp1, tp2)) {
        let bs =
          TPat.binders_of(tp1)
          |> List.filter_map(~f=b =>
               TPat.tyvar_of_utpat(b)
               |> Option.map(~f=v => (Some(v), Some(v)))
             );
        Some(List.rev(bs) @ bound);
      } else if (unknown_matches) {
        let bs1 = TPat.binders_of(tp1);
        let bs2 = TPat.binders_of(tp2);
        if (List.length(bs1) == List.length(bs2)) {
          List.fold2_exn(bs1, bs2, ~init=Some(bound), ~f=(acc, b1, b2) =>
            Option.bind(acc, ~f=bound =>
              switch (TPat.tyvar_of_utpat(b1), TPat.tyvar_of_utpat(b2)) {
              | (Some(v1), Some(v2)) =>
                Some([(Some(v1), Some(v2)), ...bound])
              | (None, None) when Equality.syntactic.tpat(b1, b2) =>
                Some(bound)
              | (Some(_) | None, Some(_) | None) => None
              }
            )
          );
        } else {
          None;
        };
      } else {
        None;
      };
    /* A tagged view has already written its projections. Its static
       counterpart still has the selection that opened to a type. */
    let printed = t => term_of(WrittenNames.projection(t));
    switch (printed(ty), printed(ty')) {
    | (Parens(t1), _) =>
      go(
        ~ctx_left,
        ~ctx_right,
        ~bound,
        ~expanded_left,
        ~expanded_right,
        t1,
        ty',
      )
    | (_, Projector(_, t2)) =>
      go(
        ~ctx_left,
        ~ctx_right,
        ~bound,
        ~expanded_left,
        ~expanded_right,
        ty,
        t2,
      )
    | (Projector(_, t1), _) =>
      go(
        ~ctx_left,
        ~ctx_right,
        ~bound,
        ~expanded_left,
        ~expanded_right,
        t1,
        ty',
      )
    /* Parens carry no meaning of their own, so they take the verdict of the
       node they wrap: marked when that node is itself replaced, unmarked when
       it merely contains something that changed. `(Int, ?)` vs `(Int, String)`
       leaves the parens alone -- still the same tuple, one component differs --
       while `?` vs `(a=Int)` marks them, the tuple being wholly new. */
    | (_, Parens(t2)) =>
      let inner =
        go(
          ~ctx_left,
          ~ctx_right,
          ~bound,
          ~expanded_left,
          ~expanded_right,
          ty,
          t2,
        );
      let wrapped_replaced =
        IdTagged.ids(t2)
        |> List.exists(~f=id => List.mem(inner, id, ~equal=Id.equal));
      wrapped_replaced ? IdTagged.ids(ty') @ inner : inner;
    /* Runtime knowing less than statics is not something runtime supplied:
       `?` on the right is unmarked whatever stands on the left. When
       comparing static types for a mismatch, `?` on either side matches. */
    | (_, Unknown(_)) => []
    | (Unknown(_), _) => unknown_matches ? [] : get_ids()
    | (Var(v1), Var(v2)) =>
      switch (bound_level_left(v1), bound_level_right(v2)) {
      | (Some(i), Some(j)) when i == j => []
      | (Some(_), Some(_)) => get_ids()
      | (None, None) when TyVar.equal(v1, v2) => []
      | (Some(_) | None, Some(_) | None) =>
        if (TyVar.equal(v1, cut_mark)) {
          may_have_parts(
            ~ctx=ctx_right,
            ~seen=expanded_right,
            ~is_bound=is_bound_right,
            ty',
          )
            ? [] : get_ids();
        } else if (TyVar.equal(v2, cut_mark)) {
          may_have_parts(
            ~ctx=ctx_left,
            ~seen=expanded_left,
            ~is_bound=is_bound_left,
            ty,
          )
            ? [] : get_ids();
        } else {
          switch (expand_left(v1)) {
          | Some(expanded) =>
            go(
              ~ctx_left,
              ~ctx_right,
              ~bound,
              ~expanded_left=[v1, ...expanded_left],
              ~expanded_right,
              expanded,
              ty',
            )
          | None =>
            switch (expand_right(v2)) {
            | Some(expanded) =>
              List.is_empty(
                go(
                  ~ctx_left,
                  ~ctx_right,
                  ~bound,
                  ~expanded_left,
                  ~expanded_right=[v2, ...expanded_right],
                  ty,
                  expanded,
                ),
              )
                ? [] : get_ids()
            | None => get_ids()
            }
          };
        }
      }
    /* What is cut is made of parts. Whether it differs from a compound type, an
       abstract type variable, or an alias for one is not known; an atom or other
       partless type definitely differs. */
    | (Var(cut), _) when TyVar.equal(cut, cut_mark) =>
      may_have_parts(
        ~ctx=ctx_right,
        ~seen=expanded_right,
        ~is_bound=is_bound_right,
        ty',
      )
        ? [] : get_ids()
    | (_, Var(cut)) when TyVar.equal(cut, cut_mark) =>
      may_have_parts(
        ~ctx=ctx_left,
        ~seen=expanded_left,
        ~is_bound=is_bound_left,
        ty,
      )
        ? [] : get_ids()
    | (Var(name), _) =>
      switch (expand_left(name)) {
      | Some(expanded) =>
        go(
          ~ctx_left,
          ~ctx_right,
          ~bound,
          ~expanded_left=[name, ...expanded_left],
          ~expanded_right,
          expanded,
          ty',
        )
      | None => get_ids()
      }
    /* An alias prints as one token carrying the Var node's own ids, so the
       expansion decides only WHETHER it differs; the ids returned are the
       Var's, and the verdict is all-or-nothing. */
    | (_, Var(name)) =>
      switch (expand_right(name)) {
      | Some(expanded) =>
        List.is_empty(
          go(
            ~ctx_left,
            ~ctx_right,
            ~bound,
            ~expanded_left,
            ~expanded_right=[name, ...expanded_right],
            ty,
            expanded,
          ),
        )
          ? [] : get_ids()
      | None => get_ids()
      }
    | (Atom(c1), Atom(c2)) when Atom.equal_cls(c1, c2) => []
    | (Atom(_), _) => get_ids()
    | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => []
    | (DrvQuoteTy(_), _) => get_ids()
    | (Label(l1), Label(l2)) when String.equal(l1, l2) => []
    | (Label(_), _) => get_ids()
    | (Deferral, Deferral) => []
    | (Deferral, _) => get_ids()
    | (TypeMember(r1), TypeMember(r2)) when Grammar.equal_member_ref(r1, r2) =>
      []
    | (TypeMember(_), _) => get_ids()
    | (Rec(tp1, t1), Rec(tp2, t2)) =>
      switch (bind_pair(tp1, tp2)) {
      | Some(bound) => go(~ctx_left, ~ctx_right, ~bound, t1, t2)
      | None => get_ids()
      }
    | (Rec(_), _) => get_ids()
    | (Poly(tp1, t1), Poly(tp2, t2)) =>
      switch (bind_pair(tp1, tp2)) {
      | Some(bound) => go(~ctx_left, ~ctx_right, ~bound, t1, t2)
      | None => get_ids()
      }
    | (Poly(_), _) => get_ids()
    | (TypAbs(tp1, t1), TypAbs(tp2, t2)) =>
      switch (bind_pair(tp1, tp2)) {
      | Some(bound) => go(~ctx_left, ~ctx_right, ~bound, t1, t2)
      | None => get_ids()
      }
    /* A type of another form differs as a whole. */
    | (TypAbs(_), _) => get_ids()
    | (Path(Literal(a)), Path(Literal(b))) when Atom.equal(a, b) => []
    | (Path(Call(t1a, t1b)), Path(Call(t2a, t2b)))
    | (Path(Instantiate(t1a, t1b)), Path(Instantiate(t2a, t2b)))
    | (Path(Narrow(t1a, t1b)), Path(Narrow(t2a, t2b)))
    | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
      recur(t1a, t2a) @ recur(t1b, t2b)
    /* A type of another form differs as a whole. */
    | (TypParamAp(_), _) => get_ids()
    | (TypTuple(tys1), TypTuple(tys2))
        when List.length(tys1) == List.length(tys2) =>
      List.map2_exn(tys1, tys2, ~f=recur) |> List.concat
    /* A type of another form, or a tuple of another width, differs as a whole. */
    | (TypTuple(_), _) => get_ids()
    | (Arrow(t1a, t1b), Arrow(t2a, t2b)) =>
      recur(t1a, t2a) @ recur(t1b, t2b)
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
            recur(TupleEntry.value(e1), TupleEntry.value(e2));
          /* As with a printed `?` above, a printed entry knowing less than
             statics is not marked: its label is unknown, or it is `?` */
          let entry_knows_less = e =>
            switch (TupleEntry.label_status(e), e) {
            | (UnknownLabel, _) => true
            | (Named(_) | NoLabel, Unlabeled(v)) =>
              Option.is_some(entry_unknown(v))
            | (Named(_) | NoLabel, Labeled(_)) => false
            };
          if (entry_knows_less(e2)
              || unknown_matches
              && entry_knows_less(e1)
              || same_label) {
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
    | (List(t1), List(t2)) => recur(t1, t2)
    | (List(_), _) => get_ids()
    /* As with a printed `?`, a printed unknown label is not marked */
    | (Path(Select(t1, TypeStep, l1)), Path(Select(t2, TypeStep, l2)))
    | (Path(Select(t1, ModuleStep, l1)), Path(Select(t2, ModuleStep, l2)))
    | (ProdProjection(t1, l1), ProdProjection(t2, l2)) =>
      recur(t1, t2)
      @ (
        switch (Label.status(l1), Label.status(l2)) {
        | (Named(_) | NoLabel | UnknownLabel, UnknownLabel)
        | (NoLabel, NoLabel) => []
        | (UnknownLabel, Named(_) | NoLabel) when unknown_matches => []
        | (Named(n1), Named(n2)) when String.equal(n1, n2) => []
        | (Named(_) | NoLabel | UnknownLabel, Named(_) | NoLabel) =>
          Label.ids(l2)
        }
      )
    | (Path(_), _)
    | (ProdProjection(_, _), _) => get_ids()
    | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
      recur(t1, t1') @ recur(t2, t2')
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
                  recur(t1, t2)
                | (
                    ConstructorMap.Variant(_, _, None),
                    ConstructorMap.Variant(_, _, None),
                  ) =>
                  []
                | (ConstructorMap.BadEntry(t1), ConstructorMap.BadEntry(t2)) =>
                  recur(t1, t2)
                | (_, v2) => variant_all_ids(v2)
                },
            inter,
          );
        let right_ids = List.concat_map(~f=variant_all_ids, right);
        matched_ids @ right_ids;
      };
    | (Sum(_), _) => get_ids()
    | (Sig(before), Sig(after)) =>
      /* Pair repeated members in order within their namespace. A type
         can change from hidden to defined or back at the same slot.
         Track each signature's own local type declarations so sibling
         references opened by Typ.members_as_written resolve in scope. */
      module Index = Stdlib.Hashtbl;
      let field = (m: Sig.member) =>
        switch (m) {
        | Val(name, ty) => (Grammar.ValueRoot(name), `Defined(ty))
        | TypeManifest(name, ty) => (Grammar.TypeRoot(name), `Defined(ty))
        | TypeAbstract(name, params) => (
            Grammar.TypeRoot(name),
            `Hidden(List.length(params)),
          )
        };
      let extend_sig = ((ctx, shadowed, abstracts), item: Sig.t) =>
        switch (item.term) {
        | SigType(tp, Some(definition)) =>
          switch (TPat.alias_head(tp)) {
          | Some((name, head, [])) => (
              Option.map(ctx, ~f=ctx =>
                bind_named(ctx, ~name, head, Singleton(definition))
              ),
              [name, ...shadowed],
              List.filter(abstracts, ~f=((w, _)) =>
                !String.equal(w, TyVar.written(name))
              ),
            )
          | Some((name, head, params)) => (
              Option.map(ctx, ~f=ctx =>
                bind_named(
                  ctx,
                  ~name,
                  ~typ_kind=Sig.hidden_kind(params),
                  head,
                  Abstract,
                )
              ),
              [name, ...shadowed],
              List.filter(abstracts, ~f=((w, _)) =>
                !String.equal(w, TyVar.written(name))
              ),
            )
          | None => (ctx, shadowed, abstracts)
          }
        | SigType(tp, None) =>
          switch (TPat.alias_head(tp)) {
          | Some((name, head, params)) => (
              Option.map(ctx, ~f=ctx =>
                bind_named(
                  ctx,
                  ~name,
                  ~typ_kind=Sig.hidden_kind(params),
                  head,
                  Abstract,
                )
              ),
              [name, ...shadowed],
              [(TyVar.written(name), name), ...abstracts],
            )
          | None => (ctx, shadowed, abstracts)
          }
        | SigLet(_)
        | SigModule(_)
        | SigHole(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => (ctx, shadowed, abstracts)
        };
      let scope_items = (init_ctx, items) =>
        List.folding_map(items, ~init=(init_ctx, [], []), ~f=(scope, item) =>
          (extend_sig(scope, item), (item, scope))
        );
      let before_scoped = scope_items(ctx_left, Sig.items(before));
      let after_scoped = scope_items(ctx_right, Sig.items(after));
      let known = Index.create(8);
      List.iter(List.rev(before_scoped), ~f=((item, scope)) =>
        Option.iter(
          Sig.member_of_item(item),
          ~f=m => {
            let (key, shown) = field(m);
            Index.add(known, key, (shown, scope));
          },
        )
      );
      let combine_bound = (shadowed_l, abs_l, shadowed_r, abs_r) => {
        let base =
          List.map(bound, ~f=((l, r)) =>
            (
              Option.filter(l, ~f=v =>
                !List.mem(shadowed_l, v, ~equal=TyVar.equal)
              ),
              Option.filter(r, ~f=v =>
                !List.mem(shadowed_r, v, ~equal=TyVar.equal)
              ),
            )
          );
        let paired_abstracts =
          List.filter_map(abs_l, ~f=((w, nl)) =>
            List.Assoc.find(abs_r, w, ~equal=String.equal)
            |> Option.map(~f=nr => (Some(nl), Some(nr)))
          );
        paired_abstracts @ base;
      };
      List.concat_map(
        after_scoped, ~f=((item, (right_ctx, shadowed_r, abs_r))) =>
        switch (Sig.member_of_item(item)) {
        | None => []
        | Some(member) =>
          let (key, shown) = field(member);
          let previous = Index.find_opt(known, key);
          Index.remove(known, key);
          switch (previous, shown) {
          | (
              Some((`Defined(ty), (left_ctx, shadowed_l, abs_l))),
              `Defined(t),
            ) =>
            go(
              ~ctx_left=left_ctx,
              ~ctx_right=right_ctx,
              ~bound=combine_bound(shadowed_l, abs_l, shadowed_r, abs_r),
              ty,
              t,
            )
          | (Some((`Hidden(n), _)), `Hidden(m)) when n == m => []
          | _ =>
            all_ids({
              annotation: item.annotation,
              term: Sig(Open([item])),
            })
          };
        }
      );
    | (Sig(_), _) => get_ids()
    };
  };
  go(
    ~expanded_left=expanded_aliases,
    ~expanded_right=expanded_aliases,
    ty,
    ty',
  );
};
