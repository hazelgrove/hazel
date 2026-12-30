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

/* With a module to its left, a dot reads a value spelling.
   The parser may already have recognized `Int` or `Void` as a
   type token. That reading still applies in a type position. */
let module_root_name = (term: term) =>
  switch (term) {
  | Var(name) => Some(name)
  | Atom(cls) => Some(TyVar.of_written(BaseAtom.atom_token(cls)))
  | Sum([]) => Some(TyVar.of_written(BaseAtom.void_token))
  | DrvQuoteTy(s) => Some(TyVar.of_written(DrvSort.to_string(s)))
  | _ => None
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
              switch (
                Option.bind(module_root_name(term), ~f=TyVar.as_written)
              ) {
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

/* Two occurrences of one signature hole have the same possible
   fillings. Two separately written holes can be filled independently.
   Only casts need to distinguish the sites. Their memoized comparisons
   must make the same distinction, even inside another type. */
let item_holes = items => List.filter(items, ~f=Sig.is_hole);

let hole_site = item =>
  Option.value(IdTagged.place(item), ~default=Sig.rep_id(item));

let hash_for_cast = {
  let table = ObjectTable.create();
  let rec go = (ty: t) =>
    !has_hole_item(ty)
      ? TypHash.hash(ty)
      : ObjectTable.find_or_add(
          table,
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
              TypWalk.visit(
                visits,
                ty,
                () => {
                  let ty = map_names(~paths=true, ~f=go, ty);
                  let (term, rewrap) = unwrap(ty);
                  switch (term) {
                  | TypeMember(member) =>
                    member.up >= up ? f(~out=member.up - up, member, ty) : ty
                  | Sig(Closed(items)) =>
                    let inside = at_depth(~up=up + 1);
                    Sig(Closed(ClosedSig.map(Sig.map_typ(inside), items)))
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
      | Path(_) => TypWalk.map_parts(go, ty)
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
            TypWalk.visit(
              visits,
              ty,
              () => {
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
              },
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

/* F(a) = {type S = a} puts the argument under one more signature.
   F(a)..S takes it back out. Only references bound by F itself need an
   owner that this projection cannot supply. On the way to a further
   selection a module can still have other, dependent declarations. */
let projected_member = (written, step: Grammar.selection, def, unknown) =>
  if (!needs_owner(written)) {
    /* A dependency of a closed operand can only belong to the
       signature itself or one crossed by an earlier selection. */
    switch (step) {
    | TypeStep => unknown()
    | ModuleStep => def
    };
  } else {
    let local = ref(false);
    let lifted =
      leave_signature(
        ~here=
          (_, _, ty) => {
            local := true;
            ty;
          },
        def,
      );
    local^ && Poly.(step == TypeStep) ? unknown() : lifted;
  };

let at_args = (fn, args) =>
  List.fold(args, ~init=fn, ~f=(fn, arg) => TypParamAp(fn, arg) |> temp);

/* A type selection through a signature has no owner to give to
   an abstract member, even indirectly through a visible definition. */
let projection_dependency = (~through=false, step, members, name) => {
  /* A private cast remembers the name of the representation as
     evidence. That spelling is not a free reference in the type. */
  let dependency = ty => needs_owner(ty) ? dependency(nameless(ty)) : None;
  switch (signature_selection(step, members, name)) {
  | TypeStep =>
    switch (Sig.lookup(members, TypeRoot(name))) {
    | Abstract(_, label, _) => Some(label)
    | Manifest(def) => dependency(def)
    | Missing => None
    }
  /* On the way to R..B..U the enclosing signature can still bind
     other members of B. Only a final selection must stand alone. */
  | ModuleStep when through => None
  | ModuleStep => Option.bind(Sig.find_value(members, name), ~f=dependency)
  };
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
      member_aliases: [],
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
        member_aliases: [],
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
  | Path(Literal(_)) => None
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

/* Whether it is a path from a module, as `A.E` and `A.E.T` are. */
let is_of_a_value = (ctx: Ctx.t, path: t): bool =>
  Option.exists(long_path_root(path), ~f=root =>
    Option.is_some(Ctx.lookup_var_named(ctx, root))
  );

let member_aliases = (ctx, path) =>
  long_path_root(path)
  |> Option.bind(~f=Ctx.lookup_var_named(ctx))
  |> Option.value_map(~default=[], ~f=(entry: Ctx.var_entry) =>
       entry.member_aliases
     );

/* Identity of a stable expression in a type. Each binder already
   holds its first name. A transparent signature view only changes
   the spelling needed when checking the expression. */
let alias_spelling = (scope, alias) =>
  List.find_map(IdTagged.called(alias), ~f=({ name, _ }) =>
    Option.some_if(List.for_all(free_vars(name), ~f=is_bound(scope)), name)
  )
  |> Option.value(~default=alias);

let path_by_aliases = (~spelling, ctx: Ctx.t, path: t): t => {
  let by = (p, alias: option(t)) =>
    switch (alias, spelling) {
    | (
        Some({ term: Path(Call(_) | Instantiate(_)), _ } as alias),
        Some(scope),
      ) =>
      alias_spelling(scope, alias)
    | (Some(alias), _) => alias
    | (None, _) => p
    };
  TypWalk.map_value_path(
    (below, p) => {
      let p = below(p);
      switch (p.term) {
      | Parens(p)
      | Projector(_, p) => p
      | Path(Narrow(p, _)) when Option.is_none(spelling) => p
      /* A view is required at an argument. Adding it at the root
         of an ordinary selection changes the preferred spelling
         and can keep inserting another view under the last one. */
      | Path(Call(f, x)) =>
        switch (spelling) {
        | None => p
        | Some(scope) =>
          let arg = alias_spelling(scope, x);
          phys_equal(x, arg)
            ? p
            : {
              ...p,
              term: Path(Call(f, arg)),
            };
        }
      | Var(x) =>
        Ctx.lookup_var_named(ctx, x)
        |> Option.bind(~f=(entry: Ctx.var_entry) => entry.stands_for)
        |> by(p)
      | Path(Select(_, ModuleStep, _)) =>
        List.Assoc.find(member_aliases(ctx, p), p, ~equal) |> by(p)
      | _ => p
      };
    },
    path,
  );
};
let canonical_path = path_by_aliases(~spelling=None);
let spelled_path = (ctx, path) =>
  path_by_aliases(~spelling=Some(ctx), ctx, path);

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
    | Path(Literal(_)) => []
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

/* A label with the ids of the projection that takes it. */
/* Both projection forms use the same demands and cycle guard. A module
   slot and a type slot of the same name are different demands. */
type step = (IdTagged.IdTag.t, option(Grammar.selection), Label.t);
[@deriving eq]
type entry_key = list((option(Grammar.selection), string));

let selection = (ty: t) =>
  switch (ty.term) {
  | Path(Select(_, kind, _)) => Some(kind)
  | _ => None
  };

let project_at = (operand, (annotation, kind, label): step): t => {
  let term: term =
    switch (kind) {
    | Some(kind) => Path(Select(operand, kind, label))
    | None => ProdProjection(operand, label)
    };
  {
    term,
    annotation,
  };
};

let reproject = (ty: t, operand, label) =>
  project_at(operand, (ty.annotation, selection(ty), label));

/* What entries are taken from, under all the projections, and these, the first
   taken first: `T(a)` and `[x, y]` for `T(a).x.y`. */
let operand_and_path = (ty: t): (t, list(step)) => {
  let rec go = (ty: t, path) =>
    switch (term_of(ty)) {
    | Path(Select(operand, _, label))
    | ProdProjection(operand, label) =>
      go(operand, [(ty.annotation, selection(ty), label), ...path])
    | Path(_) => (ty, path)
    | Parens(ty)
    | Projector(_, ty) => go(ty, path)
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
    | ProdExtension(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | TypeMember(_)
    | Sig(_) => (ty, path)
    };
  go(ty, []);
};
let take_path = (operand: t, path: list(step)): t =>
  List.fold(path, ~init=operand, ~f=project_at);

/* A recursive type or a recursive family at arguments, or with a [path] an entry
   of one. An entry is a recursive type itself where its type needs itself below
   a constructor, as `T.a` does in `type T = (a=(T.a, T.a))`. Reducing leaves such
   an entry as it is, and any other is reduced to what it stands for
   (weak_head_normalize). So of a type that has been reduced, one with a path is
   recursive. */
type recursive_spine = {
  head: t,
  binder: TPat.t,
  body: t,
  args: list(t),
  path: list(step),
};

let recursive_spine = (ty: t): option(recursive_spine) => {
  let (operand, path) = operand_and_path(ty);
  let (head, args) = head_and_args(operand);
  switch (term_of(head)) {
  /* Deferred slots make a type function, not a family instance. */
  | Rec(binder, body) when !List.exists(args, ~f=TypDeferral.has_deferral) =>
    Some({
      head,
      binder,
      body,
      args,
      path,
    })
  /* Only a recursive type is one, applied or not. */
  | _ => None
  };
};

/* A recursive entry can itself be a family. In R(a)..F(b)..T
   only a is an argument of R. Keep every application and selection
   after the first entry to replay after one unfolding. */
let recursive_instance = ty => {
  let rec go = (ty, after) =>
    switch (recursive_spine(ty)) {
    | Some(spine) => Some((spine, after))
    | None =>
      let (operand, path) = operand_and_path(ty);
      switch (head_and_args(operand)) {
      | (
          { term: Path(Select(_)) | ProdProjection(_), _ } as fn,
          [_, ..._] as args,
        )
          when !List.exists(args, ~f=TypDeferral.has_deferral) =>
        go(fn, [(args, path), ...after])
      | _ => None
      };
    };
  go(ty, []);
};

let entry_after = (fn, after) =>
  List.fold(after, ~init=fn, ~f=(ty, (args, path)) =>
    take_path(at_args(ty, args), path)
  );
/* The arguments of a recursive instance, one for each parameter however
   the parameters are grouped, and the instance at others.

   RULE. No selection or application goes through a type parameter, so an
   argument adds only itself to an unfolding. A question about the instance
   can thus be asked of the arguments first and then of the family with
   stand-ins for them. Do not look for an argument in the unfolded body: an
   alias, a name or a sibling reference moved one signature further in
   changes it, and a missed one looks like the family calling itself. */
let instance_params = (({ args, _ }: recursive_spine, after)) =>
  List.concat_map(
    args @ List.concat_map(after, ~f=fst),
    ~f=TypDeferral.slots,
  );
let instance_at =
    (({ head, args, path, _ }: recursive_spine, after), params) => {
  let rest = ref(params);
  let next = arg =>
    switch (rest^) {
    | [param, ...others] =>
      rest := others;
      param;
    | [] => arg
    };
  let at = List.map(~f=TypDeferral.map_slots(~f=next));
  let first = take_path(at_args(head, at(args)), path);
  entry_after(
    first,
    List.map(after, ~f=((args, path)) => (at(args), path)),
  );
};
/* Keep applications separate from selections when comparing
   families, even where only the presence of an argument matters. */
let entry_name = (fn, after) => {
  let key =
    List.map(after, ~f=((args, path)) =>
      (
        List.map(args, ~f=TypDeferral.map_slots(~f=_ => temp(Deferral))),
        path,
      )
    );
  entry_after(fn, key);
};
let recursive_head = ty =>
  Option.map(recursive_instance(ty), ~f=((s, after)) =>
    entry_name(take_path(s.head, s.path), after)
  );

let recursive_binder = ty =>
  Option.map(recursive_instance(ty), ~f=((s, _)) => s.binder);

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
      | (Path(Call(f, x)), Path(Call(g, y))) =>
        TypWalk.visit_pair(Lazy.force(comparisons), a, b, () =>
          same(f, g) && same(x, y)
        )
      | (Path(Instantiate(f, x)), Path(Instantiate(g, y))) =>
        same(f, g) && same_type(x, y)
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
  (list(TupleEntry.t(t)), string) => (option(TupleEntry.t(t)), bool) = {
  let products = ObjectTable.create();
  let index = entries => {
    let by_name = Hashtbl.create((module String));
    let opened =
      List.fold(entries, ~init=false, ~f=(opened, entry) =>
        switch (TupleEntry.known_label_name(entry)) {
        | Some(name) =>
          ignore(Hashtbl.add(by_name, ~key=name, ~data=entry));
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
        LabeledTuple.find_label(TupleEntry.get_label, entries, label),
        is_open_entry(entry),
      )
    | [_, _, ..._] =>
      let (by_name, opened) =
        ObjectTable.find_or_add(products, entries, () => index(entries));
      (Hashtbl.find(by_name, label), opened);
    };
};

let project_entry = (entries, label) => fst(lookup_entry(entries, label));

let project_type = (tys: list(TupleEntry.t(t)), label: string): option(t) =>
  switch (lookup_entry(tys, label)) {
  | (Some(entry), _) => Some(TupleEntry.value(entry))
  | (None, true) => Some(Unknown(Internal) |> temp)
  | (None, false) => None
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
  /* A family left abstract to read the arguments a constructor gets.
     Opening its definition would consume them. */
  name_of_family: t => t,
  /* The recursive types whose definitions are being read, innermost first, and
     those that were (opened). */
  within: list(opened),
  opened: TypWalk.visits(list(opened)),
  /* The entries whose definitions [normalize] is inside, innermost first. */
  unfolding: list(found),
  /* The [rec_counter] of normalize at the last of them. */
  level: int,
  /* Whether every name is expanded, as where an entry is taken
     (find_entry), which then keeps what it finds here too. */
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
}
/* A recursive type whose entries are taken, by its definition: [body], under the
   type's own name, [own], and its parameters, the binders of each group of
   arguments. Both are named apart, and abstract in [scope].

   What is [found] of an entry is so on every path to it. It is said in terms of
   [own] and the parameters, and an entry that it refers to stays a reference,
   `own(args).l`. So each entry is worked out once, whoever asks for it. */
and opened = {
  /* The same definition with a group of parameters for each group of
     arguments. A recursive function may be used both bare and applied. */
  arities: list(int),
  at_arguments: list(t) => opened,
  own: TyVar.t,
  params: list(TPat.t),
  body: t,
  scope: Ctx.t,
  forms: normal_forms,
  found: Hashtbl.t(entry_key, entry),
  /* The entries whose heads are being looked for, the latest first, each with
     the id of the projection that asks for it. The type itself (the
     empty path) has no projection. A loop such as rec X -> X(Int)
     adds an application at every step, so outstanding demands belong
     to the definition across all arities. */
  asked: ref(list((entry_key, option(Id.t)))),
  /* Whether the other entries named in the normal form lead back here. */
  recursive: Hashtbl.t(entry_key, bool),
  /* Whether unfolding it, at any arguments, has come to the limit. */
  reached: Unfolding.reached,
  /* The arguments at which its normal form has been found or is being looked
     for, which shows for certain that it is not recursive there, or corrects
     it. At other arguments one of these can lead back. */
  unfolds: Hashtbl.t(entry_key, list(list(t))),
  /* Each as a function of the parameters, with a type for [own]. */
  closed: t => Hashtbl.t(entry_key, t),
}
and entry =
  /* The type of this entry, reduced to its head. */
  | Head(t)
  /* The entry it is another name of, as an entry of [own]. */
  | SameAs(t)
  /* Finding its head comes back to an entry on the way: the projections on
     that circle. An empty list is a loop of recursive types alone. */
  | Circle(list(Id.t))
/* An entry of a recursive type: the entry [key] of [of_], which is not another
   name of one, and the type it is, `self(args).l`. */
and found = {
  of_: opened,
  key: entry_key,
  self: t,
  args: list(t),
  head: t,
  ty: t,
  /* The entry and the type that it was looked for as. */
  asked: entry_key,
  asked_ty: t,
};
let steps_to_keep = 50;
let new_normal_forms =
    (~all_names=true, ~name_of_family=Fn.id, ()): normal_forms => {
  name_of_family,
  all_names,
  within: [],
  opened: TypWalk.visits(),
  unfolding: [],
  level: 0,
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

/* Finding the kinds of all the labels offered at a dot, and embedding
   types in elaborated terms, can ask for the same entries many times.
   VALID by the type names in scope. Both the scope and the recursive
   types in it are weak keys. */
let normal_forms_in: Ctx.t => normal_forms = {
  let of_scope = ObjectTable.create();
  let create = () => new_normal_forms();
  let of_empty_scope = create();
  ctx =>
    switch (Ctx.normal_scope(ctx)) {
    | [] => of_empty_scope
    | [_, ..._] as scope => ObjectTable.find_or_add(of_scope, scope, create)
    };
};

let in_scope = ctx => for_one_call(normal_forms_in(ctx));

/* In the scope of a binder of these names. */
let under_names = (names: list(TyVar.t), forms: normal_forms): normal_forms => {
  ...forms,
  opened: TypWalk.under(names, forms.opened),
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
    | Path(_)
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
    | Sig(_)
    | TypeMember(_) => false
    }
  );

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

/* An entry without a label, by its place. No program writes this label: a
   backquote ends a quoted one. */
let position_mark = "`";

/* A name or a path as written (`T`, `M.T`), for what it stands for to be called
   by; None for any other type. */
let rec name_of = (ty: t): option(t) =>
  switch (term_of(ty)) {
  | Var(x) => Some(Var(x) |> temp)
  | Parens(ty)
  | Projector(_, ty) => name_of(ty)
  | Path(Select(ty, kind, { term: Label(label), _ })) =>
    prefix_name(ty) |> Option.map(~f=ty => project(~last=kind, ty, [label]))
  | ProdProjection(ty, { term: Label(label), _ })
      when !String.is_prefix(label, ~prefix=position_mark) =>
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
  | TypParamAp(f, arg) =>
    let+ f = prefix_name(f);
    TypParamAp(f, arg) |> temp;
  | Parens(t)
  | Projector(_, t) => prefix_name(t)
  | _ => name_of(ty)
  };

/* Replace a checked prefix. The suffix keeps its own steps and
   arguments, including any change of namespace. */
let rebase = (~find, ~in_type=Fn.id, path: t): option(t) => {
  let rebased =
    TypWalk.map_value_path(
      ~in_type,
      (below, p) => Option.value_or_thunk(find(p), ~default=() => below(p)),
      path,
    );
  Option.some_if(!phys_equal(path, rebased), rebased);
};

/* What a type is called that is written as [name] where ctx is in scope: that,
   and the path that stays where another name of the module ends. */
let called_by = (ctx: Ctx.t, name: t): list(IdTagged.IdTag.called) => {
  let canonical = spelled_path(ctx, name);
  List.map(
    phys_equal(canonical, name) ? [name] : [name, canonical], ~f=name =>
    {
      IdTagged.IdTag.name,
      args: [],
    }
  );
};

let position_label = (i: int): Label.t =>
  Label.temp(Label(position_mark ++ Int.to_string(i)));
let entry_at = (tys: list(TupleEntry.t(t)), label: string): option(t) =>
  switch (String.chop_prefix(label, ~prefix=position_mark)) {
  | Some(i) =>
    let* i = Stdlib.int_of_string_opt(i);
    Option.map(List.nth(tys, i), ~f=TupleEntry.value);
  | None => project_type(tys, label)
  };

/* The entry [label] of a tuple type, for the projection with ids [annotation].
   entries_of refers to an entry by a projection without a site: what asks for it is
   the written dot. An entry that is written keeps its own. */
let take_entry =
    (tys: list(TupleEntry.t(t)), (annotation, _, label): step): option(t) => {
  let* label = Label.name(label);
  let+ entry = entry_at(tys, label);
  switch (term_of(entry)) {
  | ProdProjection(_) when IdTagged.is_temp(entry) => {
      ...entry,
      annotation,
    }
  /* Only a projection asks for an entry. */
  | _ => entry
  };
};

/* How far a projection from a recursive type is reduced. */
type entries =
  /* To the head of the entry. */
  | Reduced
  /* To the definition of the entry, at the arguments. */
  | Defined
  /* The head that an application needs while finding an entry. */
  | Callee
  /* Not at all, and no more is one from a type variable. */
  | Kept;

/* What the entries of a type are taken from, once it is reduced with its entries
   [Kept]. */
type operand =
  | Tuple(list(TupleEntry.t(t)))
  /* A recursive type, or an entry of one. */
  | Recursive
  /* The same, inside its own definition. */
  | Own(opened)
  /* A type variable, or a member outside its signature (no variable
     in scope). Either can provide entries when substituted. */
  | Variable(option(TyVar.t))
  | NoEntries;

let rec operand_of = (within: list(opened), ctx: Ctx.t, ty: t): operand => {
  let (operand, _) = operand_and_path(ty);
  let head = callee(operand);
  switch (term_of(head)) {
  | Prod(tys) => Tuple(tys)
  | Rec(_) => Recursive
  | Var(x) =>
    switch (List.find(within, ~f=({ own, _ }) => TyVar.equal(own, x))) {
    | Some(opened) => Own(opened)
    /* The one name that is left is that of a recursive type. */
    | None => Ctx.is_alias(ctx, x) ? Recursive : Variable(Some(x))
    }
  | TypeMember(_) => Variable(None)
  /* A maker bound by the signature has no value binding until
     selection supplies an owner. Keep the relative call intact. */
  | Path(Call(_) | Instantiate(_) | Narrow(_)) when needs_owner(head) =>
    Variable(None)
  /* The function in this.M.F(Int) may be bound by the signature too.
     A projection from its result must wait until the owner is known. */
  | Path(Select(_))
  | ProdProjection(_) =>
    switch (operand_of(within, ctx, head)) {
    | Variable(x) => Variable(x)
    /* A folded recursive entry applied to arguments has its own
       projections. These wait for one unfolding of that entry. */
    | Recursive
    | Own(_) => Variable(None)
    | _ => NoEntries
    }
  /* It has not been reduced, as one of the two is a variable's. */
  | ProdExtension(left, right) =>
    switch (operand_of(within, ctx, left), operand_of(within, ctx, right)) {
    | (Variable(x), _)
    | (_, Variable(x)) => Variable(x)
    | (Tuple(_) | Recursive | Own(_) | NoEntries, _) => NoEntries
    }
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Path(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_) => NoEntries
  };
};

/* Whether [x] is a parameter of a recursive type whose definition is being
   read, for which its arguments will be put. */
let is_parameter = (within: list(opened), x: TyVar.t): bool =>
  List.exists(within, ~f=({ params, _ }) =>
    List.concat_map(params, ~f=TPat.binders_of)
    |> List.filter_map(~f=TPat.tyvar_of_utpat)
    |> List.mem(_, x, ~equal=TyVar.equal)
  );

/* Substitution cannot change a constructor. A variable or an open
   reference, even one captured by a nested binder, can get its head
   from the arguments. Follow those with the demand still active. */
let has_head = (of_: opened, ty: t): bool =>
  switch (operand_of(of_.forms.within, of_.scope, ty)) {
  | Tuple(_)
  | Recursive
  | NoEntries => true
  | Own(_)
  | Variable(_) => false
  };

let key_of = (path: list(step)): entry_key =>
  List.map(path, ~f=((_, kind, label)) =>
    (kind, Option.value(Label.name(label), ~default=""))
  );

/* The argument of a type application with these slots. */
let argument_group = (slots: list(t)): t =>
  switch (slots) {
  | [slot] => slot
  | _ => TypTuple(slots) |> temp
  };

/* Entries of one definition by the name put back for [own], or by the
   recursive type itself where it was written inline. VALID in one opening. */
let closed_entries = () => {
  let named = lazy(Hashtbl.create((module TyVar)));
  let inline = ObjectTable.create();
  let empty = () => Hashtbl.Poly.create();
  self =>
    switch (var_of(self)) {
    | Some(x) => Hashtbl.find_or_add(Lazy.force(named), x, ~default=empty)
    | None => ObjectTable.find_or_add(inline, self, empty)
    };
};

/* An entry as a function of the recursive type's parameters. */
let abstract_entry = (of_: opened, head) =>
  List.fold_right(of_.params, ~init=head, ~f=(tp, body) =>
    TypAbs(tp, body) |> temp
  );

let arities_of = args =>
  List.map(args, ~f=arg => List.length(TypDeferral.slots(arg)));

/* What [found] is of, by its definition, [self] put back for the type's own name.
   One object as a function of the arguments, for all that ask. */
let entry_function = (of_: opened, key, self, head) => {
  let make = () =>
    abstract_entry(of_, head) |> subst(self, TPat.temp(Var(of_.own)));
  /* An entry that is not kept (resolve_entry) is not kept here either. */
  Hashtbl.mem(of_.found, key)
    ? Hashtbl.find_or_add(of_.closed(self), key, ~default=make) : make();
};

let defined = ({ of_, key, self, args, head, _ }: found): t =>
  at_args(entry_function(of_, key, self, head), args);

/* Whether an application is all that keeps [ty] from being reduced, where they
   are left as they are. */
let rests_on_application = (ty: t): bool => {
  let (operand, _) = operand_and_path(ty);
  switch (term_of(operand)) {
  | TypParamAp(_)
  | ProdExtension(_) => true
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
  | Deferral
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | Path(_)
  | ProdProjection(_)
  | TypeMember(_)
  | Sig(_) => false
  };
};

/* Bound on nested unfoldings of recursive families, whose arguments may
   grow without end, so that no two unfoldings need be equal. */
let max_family_unfoldings = 64;

/* How often one entry can be met inside its own definition, at arguments that
   differ each time, before it is taken for a recursive one. A type nested so
   deeply by itself, as Box(Box(...)), only stays folded. */
let max_nested_entries = 10;

/* Whether unfolding [found] inside the entries [unfolding] would not end: it
   is met again at the same arguments, or so often that they seem to grow. Then
   all of them are taken for recursive from now on, whatever [is_recursive] made
   of their definitions. An entry on the way that is not would be right by its
   definition too. But the same type can have been opened more than once, as
   written and as normalized, and each of these has to know. */
let comes_back = (unfolding: list(found), found: found): bool => {
  let earlier =
    List.filter(unfolding, ~f=other =>
      equal_entry_key(other.key, found.key)
      && (
        phys_equal(other.of_, found.of_)
        || fast_equal(other.self, found.self)
      )
    );
  let comes_back =
    List.length(earlier) >= max_nested_entries
    || List.exists(earlier, ~f=other =>
         List.equal(fast_equal, other.args, found.args)
       );
  if (comes_back) {
    List.iter([found, ...unfolding], ~f=({ of_, key, _ }) =>
      Hashtbl.set(of_.recursive, ~key, ~data=true)
    );
  };
  comes_back;
};

/* Whether the normal form of an entry is known at its arguments, and that it is
   from now on. One that uses no parameter is the same at any. */
let arguments_used = ({ of_, args, head, _ }: found): list(t) => {
  let free = free_vars(head);
  let is_used = tp =>
    List.exists(TPat.tyvars_of(tp), ~f=List.mem(free, ~equal=TyVar.equal));
  List.exists(of_.params, ~f=is_used) ? args : [];
};
let is_unfolded = (found: found): bool =>
  Hashtbl.find_multi(found.of_.unfolds, found.key)
  |> List.exists(~f=List.equal(fast_equal, arguments_used(found)));
let set_unfolded = (found: found) =>
  if (!is_unfolded(found)) {
    Hashtbl.add_multi(
      found.of_.unfolds,
      ~key=found.key,
      ~data=arguments_used(found),
    );
  };

/* What an argument of a recursive family stands for where only
   whether it hides something matters. */
let hiding_signature =
  temp(
    Sig(
      Closed(
        ClosedSig.of_items([Sig.item_of_member(TypeAbstract("T", []))]),
      ),
    ),
  );
let no_signature = temp(Unknown(Internal));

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
let shared_readings: unit => ObjectTable.t(list(Sig.t), option(Sig.prefix)) =
  Unfolding.kept_until_refused(ObjectTable.create);

/* A step of unfolding a type, which is unknown past the limit. */
let one_more_unfolding = (~levels=?, { of_, _ }: found, step) =>
  Unfolding.one_more(
    ~levels?,
    ~of_=of_.reached,
    ~otherwise=() => temp(Unknown(Internal)),
    step,
  );
type signature_scope = {
  readings: ObjectTable.t(list(Sig.t), Sig.prefix),
  hidden: ObjectTable.t(t, bool),
};
let signatures_in = {
  let table = Unfolding.kept_until_refused(ObjectTable.create);
  ctx =>
    ObjectTable.find_or_add(table(), normal_forms_in(ctx), () =>
      {
        readings: ObjectTable.create(),
        hidden: ObjectTable.create(),
      }
    );
};

/* ENTRIES OF RECURSIVE TYPES. An entry of a recursive type is that of its
   definition, with the type itself for its name.

   RULE. An entry is worked out once for each recursive type, under the type's own
   name, where an entry that it refers to stays a reference. So what is found of it
   depends on no path that leads to it, and the work for a type grows with what is
   written. Two questions are asked of the references:

   - Finding the head of an entry follows those that the head needs, and no
     others. If that comes back to an entry on the way, neither has a head: the
     entry depends on itself, which is an error ([Circle]).
   - If an entry leads back to itself by those below its constructors, it is a
     recursive type. It is a normal form as it is, `T.a`, like the recursive type
     `T`, and is unfolded one step at a time ([unfold]). Any other entry is what
     its definition says.

   So reducing ends: a type has only so many entries. */
let rec weak_head_normalize =
        (
          ~within_path=false,
          ~rec_counter=0,
          ~apply=true,
          ~recursive_names=false,
          ~entries=Reduced,
          ~positions=false,
          ~on_variable=ignore,
          ~on_cycle=ignore,
          /* Each entry replaced by its definition, as not recursive. */
          ~on_unfold=ignore,
          /* The normal forms found so far, in ctx, for those that taking an
             entry needs. */
          ~forms: option(normal_forms)=?,
          ctx: Ctx.t,
          ty: t,
        )
        : t => {
  let reduce = (~recursive_names, ~entries, ~forms, ty) =>
    weak_head_normalize(
      ~rec_counter=rec_counter + 1,
      ~apply,
      ~recursive_names,
      ~entries,
      ~positions,
      ~on_variable,
      ~on_cycle,
      ~on_unfold,
      ~forms?,
      ctx,
      ty,
    );
  let go = ty => reduce(~recursive_names, ~entries, ~forms, ty);
  switch (ty.term) {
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
  /* Read the signature of every module receiver as we do for a
     variable. Unfolding an entry after selecting it would replace
     the owner of a hidden member by its recursive definition. */
  | Path(Select(_, ModuleStep, _) | Call(_) | Instantiate(_) | Narrow(_))
      when within_path =>
    let head = go(ty);
    Option.value(
      module_head(~rec_counter, ~forms?, ctx, head),
      ~default=head,
    );
  | Var(x) when within_path =>
    switch (Ctx.lookup_var_named(ctx, x)) {
    | Some({ typ, _ }) when is_sig(typ) => typ
    | Some({ typ, _ }) =>
      let head =
        weak_head_normalize(~rec_counter=rec_counter + 1, ~forms?, ctx, typ);
      module_head(~rec_counter, ~forms?, ctx, head)
      |> Option.value_or_thunk(~default=() => temp(Unknown(Internal)));
    /* Opening a sibling module replaces its root with the signature
       it was given. This can be a bound recursive type, as in Self:R.
       The site was resolved already. Never look up a spelling here. */
    | None => go(ty)
    }
  | Var(_) when recursive_names =>
    let head =
      weak_head_normalize(
        ~entries,
        ~positions,
        ~on_variable,
        ~on_cycle,
        ~forms?,
        ctx,
        ty,
      );
    switch (recursive_spine(head), entries) {
    | (Some({ args: [], path: [], _ }), _) => ty
    /* With entries [Kept] this may be an entry that is not recursive. */
    | (Some({ args: [], _ }), Reduced | Defined) => ty
    | (None, _) when apply => head
    | (Some(_) | None, _) =>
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
    /* To find the head of an application we need the head of its
       callee, even when just finding which entries a type has. For
       A = (x=A.x(Int)) this is a demand for x while finding x. */
    let fn_whnf =
      switch (entries) {
      | Kept => reduce(~recursive_names, ~entries=Callee, ~forms, fn)
      | Callee
      | Reduced
      | Defined => go(fn)
      };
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
      | Path(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_)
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
  | Path(Call(_) | Instantiate(_) | Narrow(_)) =>
    switch (path_value_type(~rec_counter, ~forms?, ~go, ctx, ty)) {
    | Some(out) => go(out)
    | None => ty
    }
  | Path(Literal(_)) => ty
  | Path(Select(_))
  | ProdProjection(_)
  | ProdExtension(_) =>
    let forms = Option.value_or_thunk(forms, ~default=() => in_scope(ctx));
    /* What entries are taken from, by its name if it is recursive, which then
       stands for it in them. */
    let (is_kept, callee) =
      switch (entries) {
      | Kept => (true, false)
      | Callee => (true, true)
      | Reduced
      | Defined => (false, false)
      };
    /* Keep the same normal forms down the whole projection, including
       a chain of transparent members such as M2.T = M1.T = M0.T. */
    let go = reduce(~recursive_names, ~entries, ~forms=Some(forms));
    let operand =
      reduce(~recursive_names=true, ~entries=Kept, ~forms=Some(forms));
    let operand_of = operand_of(forms.within, ctx);
    let entries_of = entries_of(~positions, ~on_cycle, forms, ctx);
    /* A variable stands for the tuple [written], or for one that it needs. */
    let report = written => {
      let rec go = ty => {
        let ty =
          reduce(
            ~recursive_names=true,
            ~entries=Reduced,
            ~forms=Some(forms),
            ty,
          );
        switch (operand_of(ty)) {
        | Variable(Some(x)) => on_variable((x, ty, written))
        | Variable(None) => ()
        | Recursive
        | Own(_) =>
          switch (entries_of(ty)) {
          | (Variable(_), definition) => go(definition)
          | (Tuple(_) | Recursive | Own(_) | NoEntries, _) => ()
          }
        | Tuple(_)
        | NoEntries => ()
        };
      };
      go(written);
    };
    switch (term_of(ty)) {
    | ProdExtension(left, right) =>
      let (_, rewrap) = unwrap(ty);
      let (t1, t2) = (operand(left), operand(right));
      let blocked = (~keep=is_kept, t1, t2) =>
        if (keep) {
          phys_equal(t1, left) && phys_equal(t2, right)
            ? ty : ProdExtension(t1, t2) |> rewrap;
        } else {
          List.iter([left, right], ~f=report);
          Unknown(Internal) |> rewrap;
        };
      if (!apply && (rests_on_application(t1) || rests_on_application(t2))) {
        ty;
      } else {
        /* Keep the operand at which the extension is blocked. A
           variable can be hidden in another recursive type's entry.
           A later projection must still see what is blocking it. */
        switch (entries_of(t1), entries_of(t2)) {
        | ((Variable(None), a), _) => blocked(~keep=true, a, t2)
        | (_, (Variable(None), b)) => blocked(~keep=true, t1, b)
        | ((Variable(_), a), (Variable(_), b)) => blocked(a, b)
        | ((Variable(_), a), _) => blocked(a, t2)
        | (_, (Variable(_), b)) => blocked(t1, b)
        | ((Tuple(tys1), _), (Tuple(tys2), _)) =>
          product_extension(tys1, tys2)
          |> Option.value_map(~default=Unknown(Internal): term, ~f=term_of)
          |> rewrap
        /* Only products extend each other. It would be better to do this via a
           more direct error recovery mechanism in statics. */
        | ((Tuple(_) | Recursive | Own(_) | NoEntries, _), _) =>
          Unknown(Internal) |> rewrap
        };
      };
    | Path(Select(written, _, label))
    | ProdProjection(written, label) =>
      let kind = selection(ty);
      let (_, rewrap) = unwrap(written);
      let unknown = () => Unknown(Internal) |> rewrap;
      let tuple =
        weak_head_normalize(
          ~within_path=Option.is_some(kind),
          ~rec_counter=rec_counter + 1,
          ~apply,
          ~recursive_names=true,
          ~entries=within_path && !is_kept ? Reduced : Kept,
          ~positions,
          ~on_variable,
          ~on_cycle,
          ~forms,
          ctx,
          strip_wrappers(written),
        );
      let kept = () =>
        phys_equal(tuple, written) ? ty : reproject(ty, tuple, label);
      if (!apply && rests_on_application(tuple)) {
        ty;
      } else {
        /* Return to a recursive module's signature before asking for
           its next entry. R..Self..T then has the demand of R..T.
           When entries are kept, so is a module step: find_entry asks
           for the whole path, and sees where R..P..F needs itself. */
        let source = (operand_of(tuple), Label.name(label));
        let submodule =
          switch (source, kind) {
          | ((Recursive, Some(name)), Some(ModuleStep) | None)
              when !is_kept =>
            let* head = module_head(~rec_counter, ~forms, ctx, tuple);
            let+ value =
              through_module(
                ~rec_counter,
                forms,
                ctx,
                kind,
                members_of(ctx, head),
                name,
              );
            /* A module can lead back to itself just as a type does, as in
               module M:{module N:R..M}. */
            switch (find_entry(forms, ctx, kept())) {
            | Error(_) => value
            | Ok(found) =>
              switch (recursive_entry(~recursive_names, ~forms, ctx, found)) {
              | Some(entry) => entry
              | None =>
                on_unfold(found);
                value;
              }
            };
          | _ => None
          };
        switch (submodule, source) {
        | (Some(value), _) => value
        | (None, (Tuple(_), _)) when Option.is_some(kind) => unknown()
        | (None, (Tuple(tys), _)) =>
          switch (take_entry(tys, (ty.annotation, kind, label))) {
          | Some(entry) => go(entry)
          | None => unknown()
          }
        | (None, (NoEntries, Some(name))) when is_sig(tuple) =>
          let signature =
            switch (term_of(tuple)) {
            | Sig(s) => s
            | _ => assert(false)
            };
          let step =
            switch (kind) {
            | Some(step) => step
            | None =>
              signature_selection(kind, sig_members(~ctx, signature), name)
            };
          let owner = Option.map(kind, ~f=_ => written);
          let root = Sig.root(step, name);
          let member = sig_member(~ctx, signature, root);
          switch (at_owner(~owner?, signature, root, member)) {
          | Abstract(Some(_), _, _) =>
            /* An abstract projection keeps the identity of its owner. */
            List.for_all(free_vars(written), ~f=is_bound(ctx))
              ? ty : unknown()
          | Missing
          | Abstract(None, _, _) => unknown()
          | Manifest(_)
              when
                Option.is_some(owner)
                && Poly.(step == TypeStep)
                && recursive_path(ctx, tuple, name, member) => ty
          | Manifest(definition) =>
            let definition =
              Option.is_none(kind) && needs_owner(definition)
                ? projected_member(written, step, definition, unknown)
                : definition;
            let definition =
              switch (step) {
              | ModuleStep =>
                as_path_module(~rec_counter, forms, ctx, definition)
                |> Option.value_or_thunk(~default=unknown)
              | TypeStep => definition
              };
            let head = go(definition);
            /* Only an unnamed recursive head keeps this path. Avoid
               rebuilding every name on a chain of transparent members. */
            switch (term_of(head)) {
            | Rec(_) when List.is_empty(IdTagged.called(head)) =>
              Option.value_map(name_of(ty), ~default=head, ~f=name =>
                also_called(called_by(ctx, name), head)
              )
            | _ => head
            };
          };
        | (None, (NoEntries, _)) => unknown()
        /* A closed signature retains sibling references. F(Int).x
           cannot reduce until F is read from that signature. */
        | (None, (Variable(None), _)) =>
          if (recursive_names || is_kept) {
            kept();
          } else {
            let closed = go(tuple);
            phys_equal(closed, tuple)
              ? kept() : reproject(ty, closed, label);
          }
        | (None, (Variable(_), _)) when is_kept => kept()
        /* A label that is missing selects nothing, but the operand still needs
           entries. */
        | (None, (Variable(_), _))
        | (None, (Recursive | Own(_), None)) =>
          report(written);
          unknown();
        | (None, (Own(opened), Some(_)))
            when !callee || List.is_empty(opened.asked^) =>
          kept()
        | (None, (Recursive, Some(_))) when is_kept && !callee => kept()
        | (None, (Recursive | Own(_), Some(_))) =>
          switch (find_entry(forms, ctx, kept())) {
          | Error(sites) =>
            on_cycle(sites);
            unknown();
          | Ok(found) =>
            /* While finding a head a callee needs its definition, even
               if that leads to a circle. Under a constructor the head
               is known. Keep a recursive callee folded there too. */
            let recursive =
              callee && !List.is_empty(found.of_.asked^)
                ? None : recursive_entry(~recursive_names, ~forms, ctx, found);
            switch (recursive) {
            | None =>
              switch (entries) {
              | Defined
              | Kept =>
                on_unfold(found);
                let definition = defined(found);
                /* A definition can itself select an entry of another
                   recursive type. Only leave a projection for normalize
                   when it really is a recursive entry. */
                switch (term_of(definition)) {
                | Path(Select(_))
                | ProdProjection(_) =>
                  one_more_unfolding(found, () => go(definition))
                | _ => definition
                };
              | Callee
              | Reduced =>
                one_more_unfolding(found, () => go(defined(found)))
              }
            /* What its head is, it is at any arguments. */
            | Some(entry) when has_head(found.of_, found.head) => entry
            /* An argument has its head, which a variable can block. */
            | Some(entry) =>
              let blocked = ref(false);
              let head =
                one_more_unfolding(found, () =>
                  weak_head_normalize(
                    ~rec_counter=rec_counter + 1,
                    ~apply,
                    ~on_variable=
                      operand => {
                        blocked := true;
                        on_variable(operand);
                      },
                    ~on_cycle,
                    ~forms,
                    ctx,
                    defined(found),
                  )
                );
              blocked^ ? head : entry;
            };
          }
        };
      };
    /* Only these two are looked at here. */
    | _ => ty
    };
  | Prod(ts) =>
    let (_, rewrap) = unwrap(ty);
    let kept = TupleEntry.without_repeated_labels(ts);
    phys_equal(kept, ts) ? ty : Prod(kept) |> rewrap;
  | Rec(_)
  | TypAbs(_) =>
    switch (forms) {
    | None => ty
    | Some(forms) => forms.name_of_family(ty)
    }
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Poly(_)
  | TypTuple(_)
  | TypeMember(_)
  | Sig(_) => ty
  };
}
/* The entries of [ty] for an extension, and the definition that has them.
   Traversals that go on into the fields need references even to unnamed
   fields, or `A ... B` repeats inside itself in `type A = (A ... B, Int)`.
   At a use only a labeled field can be named. Keep the others as written,
   with the arguments substituted. */
and entries_of =
    (~positions, ~on_cycle, forms, ctx: Ctx.t, ty: t): (operand, t) =>
  switch (operand_of(forms.within, ctx, ty)) {
  | (Tuple(_) | Variable(_) | NoEntries) as operand => (operand, ty)
  | Recursive
  | Own(_) =>
    switch (find_entry(forms, ctx, ty)) {
    | Error(sites) =>
      on_cycle(sites);
      (NoEntries, ty);
    | Ok({ of_: { own, _ }, head, ty: tuple, _ } as found) =>
      let definition =
        weak_head_normalize(
          ~recursive_names=true,
          ~entries=Kept,
          ~on_cycle,
          ~forms,
          ctx,
          defined(found),
        );
      switch (term_of(head), term_of(definition)) {
      | (Prod(written), Prod(tys)) =>
        let refers = entry => {
          let ty = TupleEntry.value(entry);
          may_project(ty)
          && List.mem(free_vars(ty), own, ~equal=TyVar.equal);
        };
        let reference = (i, entry: TupleEntry.t(t)) => {
          let at = label =>
            TupleEntry.map(_ => ProdProjection(tuple, label) |> temp, entry);
          switch (entry) {
          | Labeled(_, { term: Label(_), _ } as label, _) => at(label)
          | Labeled(_)
          | Unlabeled(_) =>
            if (positions) {
              /* A private position stands for the field as written.
                 Carry its name through normalization, just as a
                 projection written out in the extension would. */
              let position = at(position_label(i));
              switch (name_of(TupleEntry.value(entry))) {
              | Some(name) =>
                TupleEntry.map(also_called(called_by(ctx, name)), position)
              | None => position
              };
            } else {
              entry;
            }
          };
        };
        let entries =
          List.mapi(List.zip_exn(written, tys), ~f=(i, (written, entry)) =>
            refers(written) ? reference(i, entry) : entry
          );
        (Tuple(entries), definition);
      /* The tuple of another recursive type, or of an argument. */
      | _ => entries_of(~positions, ~on_cycle, forms, ctx, definition)
      };
    }
  }
/* The definition of a recursive type, to take entries from: opened once for each
   type object. */
and open_type =
    (forms, ctx: Ctx.t, { head, binder, body, args, _ }: recursive_spine)
    : opened => {
  let arities = arities_of(args);
  let table = TypWalk.table_for([head], forms.opened);
  let known = Option.value(ObjectTable.find(table, head), ~default=[]);
  let has_arity = opened => List.equal(Int.equal, arities, opened.arities);
  switch (List.find(known, ~f=has_arity)) {
  | Some(opened) => opened
  | None =>
    /* Keep the definition, never the first actual arguments. */
    let at = args =>
      open_type(
        forms,
        ctx,
        {
          head,
          binder,
          body,
          args,
          path: [],
        },
      );
    let own = {
      let free = free_vars(body);
      TPat.tyvar_of_utpat(binder)
      |> Option.value(~default=TyVar.of_written("X"))
      |> TyVar.fresh(~taken=x =>
           is_bound(ctx, x) || List.mem(free, x, ~equal=TyVar.equal)
         );
    };
    /* Each slot is made a parameter as in `F(_, _)`: the parameters can be behind
       another binder, as in `rec R -> abs t -> ...`. */
    let rec at_parameters = (ctx, params, fn, args) =>
      switch (args) {
      | [] => (ctx, List.rev(params), fn)
      | [arg, ...rest] =>
        let slots = TypDeferral.map_slots(~f=_ => temp(Deferral), arg);
        let abs =
          TypDeferral.expand(~annotation=IdTagged.IdTag.temp(), fn, slots);
        switch (Option.map(abs, ~f=term_of)) {
        | Some(TypAbs(tp, body)) =>
          let (ctx, tp, body) = under_binder(ctx, tp, body);
          at_parameters(ctx, [tp, ...params], body, rest);
        /* expand makes an abstraction of every group with a deferred slot. */
        | _ => (ctx, List.rev(params), at_args(fn, args))
        };
      };
    let (scope, params, body) =
      at_parameters(
        bind_apart(ctx, TPat.temp(Var(own))),
        [],
        subst(Var(own) |> temp, binder, body),
        args,
      );
    let asked =
      switch (known) {
      | [] => ref([])
      | [opened, ..._] => opened.asked
      };
    let rec opened = {
      arities,
      at_arguments: args =>
        List.equal(Int.equal, arities, arities_of(args))
          ? opened : at(args),
      own,
      params,
      body,
      scope,
      forms: {
        ...forms,
        within: [opened, ...forms.within],
        unfolding: [],
        level: 0,
        /* By the text of arguments, in which [own] may mean another type. */
        applied: ObjectTable.create(),
      },
      found: Hashtbl.Poly.create(),
      asked,
      recursive: Hashtbl.Poly.create(),
      reached: Unfolding.reached_none(),
      unfolds: Hashtbl.Poly.create(),
      closed: closed_entries(),
    };
    ObjectTable.set(table, head, [opened, ...known]);
    opened;
  };
}
/* The entry that [ty] is, a recursive type or an entry of one: its own name for
   that entry, and the head. Or the circle that finding the head runs into. */
and find_entry = (forms, ctx: Ctx.t, ty: t): Result.t(found, list(Id.t)) => {
  let (operand, path) = operand_and_path(ty);
  let (self, args) = head_and_args(operand);
  let (of_, self, args, path) =
    switch (operand_of(forms.within, ctx, operand)) {
    | Own(opened) => (opened.at_arguments(args), self, args, path)
    | Tuple(_)
    | Recursive
    | Variable(_)
    | NoEntries =>
      let recursive =
        weak_head_normalize(~forms, ctx, operand) |> recursive_spine;
      switch (recursive) {
      | Some({ path: [], _ } as spine) => (
          open_type(forms, ctx, spine),
          self,
          args,
          path,
        )
      /* A name for an entry of another type. */
      | Some(spine) => (
          open_type(forms, ctx, spine),
          spine.head,
          spine.args,
          spine.path @ path,
        )
      /* It is only asked of a recursive type. */
      | None => failwith("Typ.find_entry: not a recursive type")
      };
    };
  let (asked_self, asked_args, asked_path) = (self, args, path);
  let found = (args, path, head) => {
    of_,
    key: key_of(path),
    self,
    args,
    head,
    ty: take_path(at_args(self, args), path),
    asked: key_of(asked_path),
    asked_ty: take_path(at_args(asked_self, asked_args), asked_path),
  };
  switch (resolve_entry(of_, path)) {
  | Circle(sites) => Error(sites)
  | Head(head) => Ok(found(args, path, head))
  | SameAs(entry) =>
    /* All at once, as the arguments can name [self]. */
    let entry =
      subst_many(
        [self, ...List.concat_map(args, ~f=TypDeferral.slots)],
        [
          TPat.temp(Var(of_.own)),
          ...List.concat_map(of_.params, ~f=TPat.binders_of),
        ],
        entry,
      );
    let (operand, path) = operand_and_path(entry);
    switch (resolve_entry(of_, path)) {
    | Head(head) => Ok(found(snd(head_and_args(operand)), path, head))
    | Circle(sites) => Error(sites)
    /* It is the last on the way. */
    | SameAs(_) => failwith("Typ.find_entry: two names on the way")
    };
  };
}
/* What the entry [path] of a type is, by the type's definition. */
and resolve_entry = (of_: opened, path: list(step)): entry => {
  let key = key_of(path);
  incr(TypWalk.work);
  switch (Hashtbl.find(of_.found, key)) {
  | Some(entry) => entry
  | None =>
    let site =
      List.last(path)
      |> Option.map(~f=((annotation, _, _)) =>
           IdTagged.IdTag.rep_id(annotation)
         );
    let is_this = ((asked, _)) => equal_entry_key(asked, key);
    let before = of_.asked^;
    if (List.exists(before, ~f=is_this)) {
      let since = List.take_while(before, ~f=asked => !is_this(asked));
      Circle(List.filter_opt([site, ...List.map(since, ~f=snd)]));
    } else {
      of_.asked := [(key, site), ...before];
      /* Only a traversal can have asked for a position. Keep its
         references when following it through further extensions. */
      let positions =
        List.exists(key, ~f=((_, name)) =>
          String.is_prefix(name, ~prefix=position_mark)
        );
      let (entry, is_refused) =
        Unfolding.or_refused(() =>
          Unfolding.one_more(
            ~of_=of_.reached,
            ~otherwise=() => Head(temp(Unknown(Internal))),
            () => work_out_entry(~positions, of_, path),
          )
        );
      of_.asked := before;
      if (!is_refused) {
        Hashtbl.set(of_.found, ~key, ~data=entry);
      };
      entry;
    };
  };
}
and work_out_entry =
    (~positions, { own, params, body, scope, forms, _ } as of_, path) => {
  let circle = ref(None);
  let find = find_entry(forms, scope);
  let rec settle_unfolded = found =>
    Unfolding.one_more(
      ~of_=found.of_.reached,
      ~otherwise=() => Head(temp(Unknown(Internal))),
      () => settle(defined(found)),
    )
  and settle = (ty: t): entry => {
    let ty =
      weak_head_normalize(
        ~recursive_names=true,
        ~entries=Kept,
        ~positions,
        ~on_cycle=sites => circle := Some(sites),
        ~forms,
        scope,
        ty,
      );
    let (_, taken) = operand_and_path(ty);
    let is_type = List.is_empty(taken);
    switch (circle^, operand_of(forms.within, scope, ty)) {
    | (Some(sites), _) => Circle(sites)
    /* The type itself shows its head, except to its own definition. */
    | (None, Own(opened))
        when phys_equal(opened, of_) && (!is_type || List.is_empty(path)) =>
      switch (find(ty)) {
      | Error(sites) => Circle(sites)
      | Ok({ of_: target, head, ty, _ }) when has_head(target, head) =>
        SameAs(ty)
      /* What an argument is taken from can be known here. */
      | Ok(found) => settle_unfolded(found)
      }
    /* A closed recursive type by itself cannot depend on this demand.
       Follow a projection or an open type before closing the binder.
       In `rec R -> rec S -> R`, closing R before entering S would keep
       reopening the two forever to look for a tuple. */
    | (None, Recursive) when !is_type || !List.is_empty(free_vars(ty)) =>
      switch (find(ty)) {
      /* A loop within this type needs no entry. It remains the type
         of the field, just as `rec S -> S` does when written alone. */
      | Error([]) when is_type => Head(ty)
      | Error(sites) => Circle(sites)
      | Ok({ of_, head, ty, _ }) when !is_type && has_head(of_, head) =>
        Head(ty)
      | Ok(found) =>
        switch (settle_unfolded(found)) {
        /* Checking that a field has a head does not unroll its type.
           In particular the arguments of a recursive application are
           still present when the field is closed. Its references must
           include them here too, even if one unfolding discards them. */
        | Head(head)
            when is_type && !List.is_empty(path) && has_head(of_, head) =>
          Head(ty)
        | (Head(_) | SameAs(_) | Circle(_)) as entry => entry
        }
      }
    | (None, Tuple(_) | Recursive | Own(_) | Variable(_) | NoEntries) =>
      Head(ty)
    };
  };
  switch (List.rev(path)) {
  | [] => settle(body)
  | [last, ...before] =>
    let before = List.rev(before);
    let at_parameters =
      at_args(
        Var(own) |> temp,
        List.map(params, ~f=tp =>
          TPat.binders_of(tp)
          |> List.filter_map(~f=TPat.tyvar_of_utpat)
          |> List.map(~f=x => Var(x) |> temp)
          |> argument_group
        ),
      );
    /* Keep the full path on the stack. A cycle wholly inside
       a nested module must still return to this entry. */
    let rec select = (taken, steps: list(step)) => {
      let prefix = List.rev(taken);
      switch (find(take_path(at_parameters, prefix))) {
      | Error(sites) => Circle(sites)
      | Ok({ key, head, ty, _ }) =>
        switch (steps) {
        | [(_, kind, label) as step, ...more] =>
          let through = {
            let* name = Label.name(label);
            through_module(
              ~rec_counter=0,
              forms,
              scope,
              kind,
              members_of(scope, head),
              name,
            );
          };
          switch (through) {
          | Some(value) => settle(take_path(value, more @ [last]))
          | None => select([step, ...taken], more)
          };
        | [] when !equal_entry_key(key, key_of(prefix)) =>
          settle(take_path(ty, [last]))
        | [] =>
          switch (term_of(head)) {
          | Prod(tys) =>
            take_entry(tys, last)
            |> Option.value_map(
                 ~default=Head(Unknown(Internal) |> temp),
                 ~f=settle,
               )
          | _ => settle(take_path(head, [last]))
          }
        }
      };
    };
    select([], before);
  };
}
/* A reference under a constructor is recursive just when it leads back.
   Find the strongly connected components on demand (Tarjan). The entries
   from [start] to the top of the stack are one component when none can
   reach an earlier entry still on it. A singleton needs an edge to itself.
   Every entry is then settled once, even if all the others name it. */
and is_recursive = (of_: opened, key: entry_key): bool =>
  switch (Hashtbl.find(of_.recursive, key)) {
  | Some(answer) => answer
  | None =>
    let seen = Hashtbl.Poly.create();
    let stack = ref([]);
    let rec finish = (start, recursive) =>
      switch (stack^) {
      | [(i, key), ...rest] =>
        stack := rest;
        Hashtbl.set(of_.recursive, ~key, ~data=recursive || i != start);
        if (i != start) {
          finish(start, true);
        };
      | [] => failwith("Typ.is_recursive: missing component")
      };
    let rec visit = key => {
      incr(TypWalk.work);
      if (Hashtbl.mem(of_.recursive, key)) {
        Int.max_value;
      } else {
        switch (Hashtbl.find(seen, key)) {
        | Some(index) => index
        | None =>
          let start = Hashtbl.length(seen);
          Hashtbl.set(seen, ~key, ~data=start);
          stack := [(start, key), ...stack^];
          let low = ref(start);
          let self = ref(false);
          /* All of them before any is followed, which takes less of the stack
             than from within the type that they are in. */
          let next = ref([]);
          references(of_, key, key => next := [key, ...next^]);
          List.iter(List.rev(next^), ~f=next =>
            if (equal_entry_key(next, key)) {
              self := true;
            } else {
              let other = visit(next);
              low := min(low^, other);
            }
          );
          if (low^ == start) {
            finish(start, self^);
          };
          low^;
        };
      };
    };
    let (_, is_refused) = Unfolding.or_refused(() => visit(key));
    let answer = Hashtbl.find_exn(of_.recursive, key);
    /* A way back can have been missed. */
    if (is_refused) {
      Hashtbl.filter_inplace(of_.recursive, ~f=Fn.id);
    };
    answer;
  }
/* Visit the entries named by the reduced type in the definition's scope. */
and references = (of_: opened, key: entry_key, f) => {
  let refers = ty =>
    may_project(ty) && List.mem(free_vars(ty), of_.own, ~equal=TyVar.equal);
  /* How many more entries to follow into their arguments, as those can
     grow without end. */
  let left = ref(max_family_unfoldings);
  let rec collect = ty =>
    if (refers(ty)) {
      switch (operand_and_path(ty)) {
      | (operand, [_, ..._] as path)
          when
            Option.exists(var_of(callee(operand)), ~f=TyVar.equal(of_.own)) =>
        /* Ask by the written path before asking by the key, so that a
           circle found on the way is reported at a written dot. */
        let found = find_entry(of_.forms, of_.scope, ty);
        f(key_of(path));
        List.iter(snd(head_and_args(operand)), ~f=once);
        switch (found) {
        /* An entry can be one of its argument: R(R(a))..J..F is R(a)..F
           where J is a. That is an edge too, seen at the arguments. */
        | Ok(found) when left^ > 0 && !has_head(found.of_, found.head) =>
          decr(left);
          once(normalize(~forms=of_.forms, of_.scope, defined(found)));
        | Ok(_)
        | Error(_) => ()
        };
      /* Only a projection from this definition is an edge. */
      | _ => List.iter(parts(ty), ~f=once)
      };
    }
  and once = {
    let seen = ObjectTable.create();
    ty => ObjectTable.find_or_add(seen, ty, () => collect(ty));
  };
  let path =
    List.map(key, ~f=((kind, l)) =>
      (IdTagged.IdTag.temp(), kind, Label.temp(Label(l)))
    );
  switch (resolve_entry(of_, path)) {
  | Circle(_) => ()
  | Head(ty)
  | SameAs(ty) =>
    if (refers(ty)) {
      once(normalize(~forms=of_.forms, of_.scope, ty));
    }
  };
}
/* The normal form of an entry that is recursive.

   RULE. An entry is taken for one that is not recursive only once its normal
   form is found at the arguments it has here, without coming back to it
   ([comes_back]). [is_recursive] reads the definition, and can miss a way back.
   Whoever then unfolds the entry step by step, as [meet] does, would never end.
   Inside [normalize] this is found out anyway, and while the head of an entry
   is looked for (within a definition) no other question may be asked. */
and recursive_entry =
    (
      ~recursive_names,
      ~forms,
      ctx: Ctx.t,
      { of_, key, ty, asked, asked_ty, _ } as found: found,
    )
    : option(t) => {
  if (List.is_empty(forms.within)
      && List.is_empty(forms.unfolding)
      && !is_recursive(of_, key)
      && !is_recursive(of_, asked)
      && !is_unfolded(found)) {
    set_unfolded(found);
    let forms = {
      ...forms,
      unfolding: [found],
      level: 0,
    };
    let (_, is_refused) =
      Unfolding.or_refused(() => normalize(~forms, ctx, defined(found)));
    if (is_refused) {
      Hashtbl.remove(of_.unfolds, key);
    };
  };
  let entry =
    is_recursive(of_, key)
      ? Some(ty)
      /* In `(a=T(T.a).b, b=(t,))` it is `a` that leads back to itself, by the
         argument that it gives `b`. */
      : is_recursive(of_, asked) ? Some(asked_ty) : None;
  let+ entry = entry;
  let (operand, path) = operand_and_path(entry);
  let (self, args) = head_and_args(operand);
  switch (var_of(self)) {
  | Some(x) when !recursive_names =>
    let self =
      Option.value_map(Ctx.lookup_alias(ctx, x), ~default=self, ~f=ty =>
        weak_head_normalize(ctx, ty)
      );
    take_path(at_args(self, args), path);
  | Some(_)
  | None => entry
  };
}
and through_module = (~rec_counter, forms, ctx, kind, members, name) =>
  switch (signature_selection(kind, members, name)) {
  | ModuleStep => path_module(~rec_counter, forms, ctx, members, name)
  | TypeStep => None
  }
/* A step inside a path selects a value only if that value is
   a module, or a parameter of the definition being read can still
   make it one: in R(a)..J..T the signature of J can be a itself, and
   a..T waits for the argument.
   Keep a recursive signature under its name so another projection
   can reach the same entry. */
and path_module = (~rec_counter, forms, ctx, members, name) => {
  let* value = Sig.find_value(members, name);
  as_path_module(~rec_counter, forms, ctx, value);
}
and as_path_module = (~rec_counter, forms, ctx, value) => {
  let value =
    weak_head_normalize(
      ~rec_counter=rec_counter + 1,
      ~forms,
      ~entries=Kept,
      ~recursive_names=true,
      ctx,
      value,
    );
  let blocked = ref(false);
  let head =
    module_head(
      ~rec_counter,
      ~on_variable=
        x =>
          if (is_parameter(forms.within, x)) {
            blocked := true;
          },
      ~forms,
      ctx,
      value,
    );
  Option.some_if(Option.is_some(head) || blocked^, value);
}
and path_value_type = (~rec_counter=0, ~forms=?, ~go, ctx, path) => {
  /* Never execute a call to find its signature. Read the arrow or
     polymorphic result declared by the maker. The expression checker
     checks each argument at the written occurrence. */
  let rec result = p =>
    switch (term_of(strip_wrappers(p))) {
    | Var(x) => Option.map(Ctx.lookup_var_named(ctx, x), ~f=v => v.typ)
    | Path(Narrow(_, s)) => Some(s)
    | Path(Select(m, ModuleStep, { term: Label(name), _ })) =>
      let head =
        weak_head_normalize(
          ~within_path=true,
          ~rec_counter=rec_counter + 1,
          ~forms?,
          ctx,
          strip_wrappers(m),
        );
      let* signature = module_head(~rec_counter, ~forms?, ctx, head);
      switch (term_of(signature)) {
      | Sig(s) =>
        member_at(~owner=m, ctx, ModuleStep, s, name) |> Sig.definition
      | _ => None
      };
    | Path(Call(f, _)) =>
      let* fn = result(f);
      switch (term_of(go(fn))) {
      | Arrow(_, out) => Some(out)
      | _ => None
      };
    | Path(Instantiate(f, arg)) =>
      let* fn = result(f);
      switch (term_of(go(fn))) {
      | Poly(tp, body) => beta(temp(TypAbs(tp, body)), arg)
      | _ => None
      };
    | _ => None
    };
  result(path);
}
/* A value at the root or in the middle of a path must expose a
   signature. find_entry may return another recursive type, for
   instance at the outer X of rec X -> rec Y -> {type T=Int}.
   Follow these definitions in the same scope, so a return to an
   outstanding entry still finds the circle. */
and module_head = (~rec_counter, ~on_variable=ignore, ~forms=?, ctx, head) => {
  let rec go = (forms, left, head) =>
    if (is_sig(head)) {
      Some(head);
    } else if (left == 0 || rec_counter >= 1000) {
      None;
    } else {
      let forms = Option.value_or_thunk(forms, ~default=() => in_scope(ctx));
      let* (entry, after) =
        switch (operand_of(forms.within, ctx, head)) {
        | Own(_)
        | Recursive => Some((head, []))
        | Variable(None) =>
          /* R..F(Int) first selects F. Its application and any
             following projections belong to the entry, not to R. */
          /* In the middle of Q.A.J the recursive callee can
             still be the name R. Resolve it before finding its entry. */
          let closed =
            weak_head_normalize(
              ~forms,
              ~rec_counter=rec_counter + 1,
              ctx,
              head,
            );
          let+ ({ head, args, path, _ }, after) =
            recursive_instance(closed);
          (take_path(at_args(head, args), path), after);
        | Variable(Some(x)) =>
          on_variable(x);
          None;
        | Tuple(_)
        | NoEntries => None
        };
      let* found = Result.ok(find_entry(forms, ctx, entry));
      /* An entry's head is known before applying its arguments.
         In particular a tuple stays a tuple. Instantiate its fields
         only if a further selection asks for one. */
      let* () =
        Option.some_if(
          !List.is_empty(after) || Ctx.may_be_module(found.head),
          (),
        );
      let next =
        weak_head_normalize(
          ~rec_counter=rec_counter + 1,
          ~forms,
          ~entries=Kept,
          ~recursive_names=true,
          ctx,
          entry_after(defined(found), after),
        );
      go(Some(forms), left - 1, next);
    };
  go(forms, max_family_unfoldings, head);
}
/* The single entry to a signature. Reduce the written type first,
   including applications and projections. Keep its recursive entry
   alongside the exposed declarations. [module_head] puts the binder
   back in every reference before a member can leave its definition. */
and signature_head =
    (ctx, ty): option((t, Grammar.signature(IdTagged.IdTag.t))) =>
  if (!Ctx.may_be_module(ty)) {
    None;
  } else {
    let head = weak_head_normalize(ctx, ty);
    let* signature = module_head(~rec_counter=0, ctx, head);
    switch (signature.term) {
    | Sig(s) => Some((head, s))
    | _ => None
    };
  }
/* With no particular path, look for a representation supplied by
   a value declaration. A type declaration alone supplies none. With a
   path, follow its value declarations up to the selected type, then
   every sibling on which its definition depends. Read the definition
   itself there, before resolving siblings could erase a back edge. */
and inspect_signature = (ctx, ty, path): (bool, bool) => {
  let recursive = ref(false);
  /* The signatures, and the families at their arguments, already asked
     whether they hide anything. "Nothing" can rest on a question still
     open. If that one finds something, all such answers are dropped. */
  let signatures = ref(ObjectTable.create());
  let families = ref([]);
  let answer = (~remember, hidden) => {
    if (hidden) {
      signatures := ObjectTable.create();
      families := [];
    };
    remember(hidden);
    hidden;
  };
  let same_family = ((family, flags), (other, previous)) =>
    fast_equal(family, other) && List.equal(Bool.equal, flags, previous);
  let is_open = (active, (family, path)) =>
    List.exists(active, ~f=((other, query)) =>
      List.equal(String.equal, path, query) && same_family(family, other)
    );
  let rec visit = (active, ty, path) =>
    Unfolding.one_more(
      ~otherwise=() => false,
      () => visit_unfolded(active, ty, path),
    )
  and visit_unfolded = (active, ty, path) =>
    switch (signature_head(ctx, ty)) {
    | None => false
    | Some((head, s)) =>
      let items = Sig.items(s);
      switch (recursive_instance(head), items, path) {
      | (None, [], _) => false
      | (None, _, []) =>
        switch (ObjectTable.find(signatures^, items)) {
        | Some(hidden) => hidden
        | None =>
          /* A signature that is not recursive by its name can still come
             back, through an argument: {module N:S(Q)..J..M} where J is Q. */
          let question = ((head, []), path);
          if (is_open(active, question)) {
            recursive := true;
            false;
          } else {
            members([question, ...active], head, s, path)
            |> answer(~remember=hidden =>
                 ObjectTable.set(signatures^, items, hidden)
               );
          };
        }
      | (None, _, _) => members(active, head, s, path)
      | (Some(({ head: fn, path: entry, _ }, after) as instance), _, _) =>
        /* Keep a separate question for each entry, and for every
           remaining suffix of an explicit selection. Arguments may grow
           forever. As in find_comparison_error, only whether a parameter
           supplies a representation matters, and only an occurrence in a
           value slot counts. Thus R(a,b) = {module I:a;module N:R(b,H)}
           can reach H without mistaking a phantom parameter for a member. */
        let flags =
          List.map(instance_params(instance), ~f=arg =>
            visit(active, arg, [])
          );
        let family = (entry_name(take_path(fn, entry), after), flags);
        let question = (family, path);
        let was_open = is_open(active, question);
        let active = [question, ...active];
        if (was_open) {
          recursive := true;
          false;
        } else if (!List.is_empty(path)) {
          members(active, head, s, path);
        } else {
          switch (List.Assoc.find(families^, family, ~equal=same_family)) {
          | Some(hidden) => hidden
          | None =>
            ask_family(active, instance, flags)
            |> answer(~remember=hidden =>
                 families := [(family, hidden), ...families^]
               )
          };
        };
      };
    }
  and ask_family = (active, instance, flags) => {
    let stand_ins =
      List.map(flags, ~f=hidden => hidden ? hiding_signature : no_signature);
    switch (signature_head(ctx, instance_at(instance, stand_ins))) {
    | None => false
    | Some((head, s)) => members(active, head, s, [])
    };
  }
  and members = (active, head, s, path) => {
    let items = Sig.items(s);
    let member = name =>
      Sig.definition(signature_reading(ctx, s).lookup(ValueRoot(name)));
    switch (path) {
    | [] =>
      List.exists(items, ~f=item =>
        switch (Sig.member_of_item(item)) {
        | Some(TypeAbstract(_)) => true
        | Some(Val(name, _)) =>
          Option.exists(member(name), ~f=inner => visit(active, inner, []))
        | _ => false
        }
      )
    | [name] =>
      switch (Sig.lookup(Sig.members(items), TypeRoot(name))) {
      | Abstract(_) => true
      | Missing => false
      | Manifest(def) =>
        Option.is_some(
          find_dependency(def, ~f=(~out, ~call, path) =>
            Option.some_if(out > 0 || call || visit(active, head, path), ())
          ),
        )
      }
    | [name, ...rest] =>
      Option.exists(member(name), ~f=inner => visit(active, inner, rest))
    };
  };
  let hidden = visit([], ty, path);
  (hidden, recursive^);
}
and hides_members = (ctx, ty) =>
  Ctx.may_be_module(ty)
  && ObjectTable.find_or_add(signatures_in(ctx).hidden, ty, () =>
       fst(inspect_signature(ctx, ty, []))
     )
and signature_reading = (ctx, s): Sig.prefix => {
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
        shared_readings(),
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
      ObjectTable.find_or_add(signatures_in(ctx).readings, items, () =>
        read(ctx)
      )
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
        | Some((head, s)) =>
          /* Following a module consumes a step even through a recursive
             signature. Select it as a value here. Projecting from the
             signature instead could pick a type of the same name, or
             display a type application as a call. Only the final type
             can need its recursive name. */
          switch (recursive_instance(head), more) {
          | (Some(_), []) =>
            fst(inspect_signature(ctx, head, path)) ? source : projection()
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
and members_of = (ctx, ty): list(Sig.member) =>
  switch (term_of(ty)) {
  | Sig(s) => sig_members(~ctx, s)
  | _ => []
  }
and at_owner = (~owner=?, s, root, member): Sig.meaning =>
  switch (member, owner) {
  | (Abstract(_, label, params), _) => Abstract(owner, label, params)
  | (Manifest(def), Some(path)) when Option.is_some(dependency(def)) =>
    sig_member(~self=path, s, root)
  | (member, _) => member
  }
and member_at = (~owner=?, ctx, kind: Grammar.selection, s, name): Sig.meaning => {
  let root = Sig.root(kind, name);
  at_owner(~owner?, s, root, sig_member(~ctx, s, root));
}
and recursive_path = (ctx, signature, name, member: Sig.meaning) =>
  switch (member) {
  | Manifest(def) when needs_owner(def) =>
    let (hidden, recursive) = inspect_signature(ctx, signature, [name]);
    hidden && recursive;
  | _ => false
  }
/* An alias of a sibling has every name on the way to its definition.
   Only follow another type member of this same owner. A recursive
   signature can otherwise keep adding projections to that owner. */
and sibling_names = (ctx, selection, owner, signature, label) => {
  let through =
    Option.is_some(selection) ? `Module(owner) : `Signature(owner);
  /* The normal form of an external definition already carries its
     name. Only a reference to a sibling has a different name through
     this owner. Open the signature that way only at such a reference. */
  let members = Sig.members(ClosedSig.items(Sig.closed(signature)));
  let through_owner =
    lazy(Sig.members(read_items(~owner=through, ctx, signature)));
  let sibling = label => {
    let* raw = Sig.find_type_def(members, label);
    needs_owner(raw)
      ? Sig.find_type_def(Lazy.force(through_owner), label) : None;
  };
  let rec follow = (seen, label, args) =>
    switch (sibling(label)) {
    | Some(def) when !Set.mem(seen, label) =>
      let (head, given) = head_and_args(def);
      let args = given @ args;
      let names =
        name_of(head)
        |> Option.value_map(~default=[], ~f=name =>
             List.map(called_by(ctx, name), ~f=called =>
               {
                 ...called,
                 args,
               }
             )
           );
      switch (term_of(head)) {
      | Path(Select(left, TypeStep, { term: Label(next), _ }))
      | ProdProjection(left, { term: Label(next), _ })
          when fast_equal(left, owner) =>
        names @ follow(Set.add(seen, label), next, args)
      | _ => names
      };
    | Some(_)
    | None => []
    };
  follow(Set.empty((module String)), label, []);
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
  | Path(_)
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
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
    Prod(
      map_entries(normalize(ctx), TupleEntry.without_repeated_labels(ts)),
    )
    |> rewrap
  /* An entry that is recursive is a normal form, but for the type that it is of.
     One of a type variable is kept for when that is known, as a recursive type is
     to its own definition, if that is not being read for its entries. */
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_) =>
    let blocked = ref(false);
    let unfolded = ref([]);
    let head = entries =>
      weak_head_normalize(
        ~apply,
        ~recursive_names=true,
        ~entries,
        ~positions=true,
        ~forms=?shared,
        ~on_variable=_ => blocked := true,
        ~on_cycle=_ => blocked := true,
        ~on_unfold=found => unfolded := [found, ...unfolded^],
        ctx,
        ty,
      );
    /* A sibling's path is a name for the definition. Following the
       path itself can keep lengthening it in a recursive signature:
       Self.T, Self.Self.T, ... . Resolve in the signature first, so
       recursive entries go through find_entry like other projections. */
    let member =
      switch (term) {
      | Path(Select(tuple, TypeStep, { term: Label(name), _ }))
      | ProdProjection(tuple, { term: Label(name), _ }) =>
        let operand =
          weak_head_normalize(
            ~within_path=Option.is_some(selection(ty)),
            ~entries=Kept,
            ~recursive_names=true,
            ~apply,
            ~forms=?shared,
            ctx,
            strip_wrappers(tuple),
          );
        switch (operand.term) {
        | Sig(s) =>
          let root = Grammar.TypeRoot(name);
          let member = sig_member(~ctx, s, root);
          let owner = Option.map(selection(ty), ~f=_ => tuple);
          if (Option.is_some(owner)
              && recursive_path(ctx, operand, name, member)) {
            Some(`Fold);
          } else {
            let* definition =
              Sig.definition(at_owner(~owner?, s, root, member))
              |> Option.filter(~f=ty => Option.is_none(dependency(ty)));
            let names = sibling_names(ctx, selection(ty), tuple, s, name);
            Some(`Open((definition, names)));
          };
        | _ => None
        };
      | _ => None
      };
    switch (member) {
    | Some(`Fold) => ty
    | Some(`Open(definition, names)) =>
      normalize(ctx, definition) |> named(~by=by_itself() @ names)
    | None =>
      let refused = Unfolding.refused^;
      let rec reduced = (~tries) => {
        blocked := false;
        unfolded := [];
        /* A type that is another object each time it is looked up forgets
           what was found out about its entries. Fold those by their path. */
        let reduct = head(tries > 0 ? Defined : Kept);
        /* Preserve the blocked path, including all of its labels, but
           do not bring back fields discarded on the way to it. In
           (x=A.b, y=A.a).x, A.b might be circular while A.a is the
           very definition being normalized. */
        let reduct = blocked^ ? head(Kept) : reduct;
        let entries = unfolded^;
        let normalize =
          normalize_naming(
            ~forms={
              ...forms,
              unfolding: entries @ forms.unfolding,
              level: List.is_empty(entries) ? forms.level : rec_counter,
            },
            ~apply,
          );
        let normal = () =>
          switch (term_of(reduct)) {
          | Path(Literal(_) | Call(_) | Instantiate(_) | Narrow(_)) => reduct
          /* An abstract type is already in normal form. Its root is a
             module value. Normalizing that root as a type loses its site. */
          | Path(Select(_, TypeStep, _)) when is_of_a_value(ctx, reduct) => reduct
          | Path(Select(_))
          | ProdProjection(_) =>
            let (operand, path) = operand_and_path(reduct);
            take_path(normalize(ctx, operand), path);
          /* An application in it is left as it is. */
          | ProdExtension(_) => TypWalk.map_parts(normalize(ctx), reduct)
          /* Reduced to another form, so normalizing it does not re-enter here. */
          | _ => normalize(ctx, reduct) |> named(~by=by_itself())
          };
        /* An entry that turns out to be recursive, here or below, is folded:
           it is a normal form by its name, and not by its definition. */
        let is_known = ({ of_, key, _ }) =>
          Hashtbl.find(of_.recursive, key) |> Option.value(~default=false);
        if (List.exists(entries, ~f=comes_back(forms.unfolding))) {
          reduced(~tries=tries - 1);
        } else {
          let normal =
            switch (entries) {
            | [] => normal()
            | [entry, ..._] =>
              one_more_unfolding(
                ~levels=max(1, rec_counter - forms.level),
                entry,
                normal,
              )
            };
          if (List.exists(entries, ~f=is_known)) {
            reduced(~tries=tries - 1);
          } else {
            if (Option.is_some(shared)
                && apply
                && refused == Unfolding.refused^) {
              List.iter(entries, ~f=set_unfolded);
            };
            normal;
          };
        };
      };
      let normal = reduced(~tries=2);
      if (refused != Unfolding.refused^) {
        incr(forms.cuts);
      };
      normal;
    };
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

let supplied_members = (~ctx, ~by, s) =>
  Sig.members(read_items(~owner=`Supplied(by), ctx, s));

/* At an abstract parameter the head cannot be found. The same
   projection from that parameter will agree at every argument. */
let with_entries_kept = (~recursive_names=?, ~forms=?, ctx, ty) =>
  weak_head_normalize(~entries=Kept, ~recursive_names?, ~forms?, ctx, ty);

let weak_head =
    (
      ~positions,
      ~rec_counter=?,
      ~apply=?,
      ~recursive_names=?,
      ~on_variable=?,
      ~on_cycle=?,
      ~forms=?,
      ctx: Ctx.t,
      ty: t,
    )
    : t =>
  weak_head_normalize(
    ~positions,
    ~rec_counter?,
    ~apply?,
    ~recursive_names?,
    ~on_variable?,
    ~on_cycle?,
    ~forms=?Option.map(forms, ~f=for_one_call),
    ctx,
    ty,
  );

let in_path = weak_head_normalize(~within_path=true);
let weak_head_normalize = weak_head(~positions=false);
let head_for_traversal = weak_head(~positions=true);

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
let for_family = f => new_normal_forms(~name_of_family=f, ());
let new_normal_forms = () => new_normal_forms();

/* Rewrite applications, projections and extensions in their own scopes.
   Shared subtrees need only one visit while their bindings stay the same. */
let map_reductions = (contains, at_head, ctx: Ctx.t, ty: t): t => {
  let rec reduce = (visits, ctx, ty) =>
    !contains(ty)
      ? ty
      : TypWalk.visit(
          visits,
          ty,
          () => {
            let go = reduce(visits, ctx);
            let under = (tp, body, form) => {
              let (ctx, tp', body') = under_binder(ctx, tp, body);
              let body' =
                reduce(
                  TypWalk.under(TPat.tyvars_of(tp'), visits),
                  ctx,
                  body',
                );
              phys_equal(tp, tp') && phys_equal(body, body')
                ? ty
                : {
                  ...ty,
                  term: form(tp', body'),
                };
            };
            switch (term_of(ty)) {
            | TypParamAp(_)
            | Path(_)
            | ProdProjection(_)
            | ProdExtension(_) => at_head(ctx, go, ty)
            | Rec(tp, body) => under(tp, body, (tp, body) => Rec(tp, body))
            | Poly(tp, body) =>
              under(tp, body, (tp, body) => Poly(tp, body))
            | TypAbs(tp, body) =>
              under(tp, body, (tp, body) => TypAbs(tp, body))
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
            | TypeMember(_)
            | Sig(_) => TypWalk.map_parts(go, ty)
            };
          },
        );
  contains(ty) ? reduce(TypWalk.visits(), ctx, ty) : ty;
};

/* [ty] with every application, projection and extension in it reduced that can
   be, and names left: `T([Id(a)])` is `T([a])`. A type is written in many ways,
   and a recursive call that writes its parameter as `Id(a)` hands on another
   text at each step but no other type.

   A type variable can block a reduction. Leave it then, and keep the
   function of a recursive call. Reduce under binders in their own scope:
   `poly p -> Drop(a)` need not grow when `a` does. */
let reduce_within = {
  let reduce = (ctx, go, ty) => {
    let blocked = ref(false);
    let ty' =
      head_for_traversal(
        ~recursive_names=true,
        ~on_variable=_ => blocked := true,
        ctx,
        ty,
      );
    switch (term_of(ty')) {
    | _ when blocked^ => TypWalk.map_parts(go, ty)
    /* Of the path `A.E.T` to an abstract type, `A.E` is a module. As a type it
       would be its signature, which has a T of its own. */
    | Path(Select(_, TypeStep, _)) when is_of_a_value(ctx, ty') => ty'
    | TypParamAp(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_) => TypWalk.map_parts(go, ty')
    /* Reduced to another form, whose parts are not yet. */
    | _ => go(ty')
    };
  };
  map_reductions(may_project, reduce);
};

/* Recursive comparisons need positions for fields a user cannot name.
   Return the actual field at the boundary of meet. Do not continue into
   it: in A = (A ... (b=Int), x=Int) it contains that extension again. */
let without_positions = {
  let position = ty =>
    switch (term_of(ty)) {
    | ProdProjection(tuple, { term: Label(name), _ })
        when String.is_prefix(name, ~prefix=position_mark) =>
      Some((tuple, name))
    /* Only an internal projection refers to a field by position. */
    | _ => None
    };
  let contains = somewhere(ty => Option.is_some(position(ty)));
  let replace = (ctx, go, ty) =>
    switch (position(ty)) {
    | None => TypWalk.map_parts(go, ty)
    | Some((tuple, name)) =>
      let forms = in_scope(ctx);
      let tuple =
        with_entries_kept(~recursive_names=true, ~forms, ctx, go(tuple));
      switch (
        entries_of(~positions=false, ~on_cycle=ignore, forms, ctx, tuple)
      ) {
      | (Tuple(entries), _) =>
        Option.value(entry_at(entries, name), ~default=ty)
      | (Variable(_) | Recursive | Own(_) | NoEntries, _) => ty
      };
    };
  map_reductions(contains, replace);
};

/* A recursive type, or a recursive family at arguments, as it is defined: its
   body at the arguments, reduced to its head. The type's own name is abstract
   there, bound in the ctx returned, as the variable returned. */
let definition =
    (ctx: Ctx.t, { binder, body, args, _ }: recursive_spine)
    : (Ctx.t, TPat.t, t) => {
  /* The arguments are outside the binder's scope and may mention its name, as
     in `C(C(Int))`, so it is renamed apart from them. */
  let (tp, body) =
    switch (args, TPat.tyvar_of_utpat(binder)) {
    | ([_, ..._], Some(name)) =>
      let free = List.concat_map([body, ...args], ~f=free_vars(~bound=[]));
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
  (ctx, tp, weak_head_normalize(ctx, at_args(body, args)));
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
          path: [],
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
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => None
    };
  };
  go(~unfoldings=0, ~bound=[], ctx, ty);
};

/* A recursive type, or a recursive family at arguments, by its definition,
   which has the type itself, as [self], for its name. The arguments are put
   back as they were: the definition may take them one by one, and need
   unfolding in between, as `F(T(Int))(Bool)` does where `T = F(T(Int))`. An entry
   that is a recursive type is what its definition says of it. */
let by_definition =
    (
      ~forms=?,
      ~self: t,
      ctx: Ctx.t,
      { binder, body, args, path, _ }: recursive_spine,
    )
    : t =>
  if (List.is_empty(path)) {
    at_args(subst(self, binder, body), args);
  } else {
    let entry = take_path(at_args(self, args), path);
    find_entry(
      Option.value_or_thunk(forms, ~default=() => in_scope(ctx)),
      ctx,
      entry,
    )
    /* One that depends on itself is no type. */
    |> Result.map(~f=defined)
    |> Result.ok
    |> Option.value(~default=Unknown(Internal) |> temp);
  };

let unroll = (ctx: Ctx.t, ty: t): option(t) =>
  switch (recursive_spine(ty)) {
  | Some({ head, _ }) when Option.is_some(non_contractive(ctx, head)) =>
    None
  | Some({ head, _ } as spine) =>
    Some(by_definition(~self=head, ctx, spine))
  | None => Some(ty)
  };

let folded_path = (ctx, ty) =>
  switch (term_of(ty)) {
  | Path(Select(owner, TypeStep, { term: Label(label), _ })) =>
    let signature = in_path(ctx, strip_wrappers(owner));
    switch (term_of(signature)) {
    | Sig(s)
        when
          recursive_path(
            ctx,
            signature,
            label,
            sig_member(~ctx, s, TypeRoot(label)),
          ) =>
      Some((owner, s, label))
    | _ => None
    };
  | _ => None
  };

/* One step of looking through a recursive type. [unroll] gives only its
   definition, as written. Whatever has to see through a recursive type takes
   this step, or repeats it (unfold_recursive). Its result is reduced to its
   head, and may be recursive again. */
type unfolding =
  | Unfolded(t)
  | Loop(t)
  | NotRecursive(t);

let unfold = (~forms=?, ~on_variable=?, ctx: Ctx.t, ty: t): unfolding => {
  let head = weak_head_normalize(~forms?, ~on_variable?);
  let named = head(~recursive_names=true, ctx, ty);
  switch (named.term) {
  | Var(_)
  | TypParamAp(_)
  | Path(_)
  | ProdProjection(_)
  | Rec(_) =>
    let (operand, path) = operand_and_path(named);
    let name = callee(operand);
    /* Only a name is left to follow. */
    let ty =
      switch (term_of(name)) {
      | Var(_)
      | Path(Select(_))
      | ProdProjection(_) => head(ctx, named)
      | _ => named
      };
    switch (recursive_instance(ty)) {
    | None =>
      let def = {
        let* (owner, s, label) = folded_path(ctx, callee(ty));
        Sig.definition(sig_member(~ctx, ~self=owner, s, TypeRoot(label)));
      };
      switch (def) {
      | Some(def) =>
        Unfolded(head(ctx, at_args(def, snd(head_and_args(ty)))))
      | None => NotRecursive(ty)
      };
    | Some(({ head, _ }, _))
        when Option.is_some(non_contractive(ctx, head)) =>
      Loop(ty)
    | Some((spine, after)) =>
      /* A name can belong to an entry. A recursive sibling of an
         abstract signature also needs the binder itself to distinguish
         a closed definition from one that still needs its owner. */
      let self =
        List.is_empty(after)
        && List.length(path) == List.length(spine.path)
        && !hides_members(ctx, spine.head)
          ? name : spine.head;
      let body = by_definition(~forms?, ~self, ctx, spine);
      Unfolded(head(ctx, entry_after(body, after)));
    };
  /* No other reduced head can be a recursive type or name one. */
  | _ => NotRecursive(named)
  };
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
let unfold_recursive =
    (~forms=?, ~on_variable=?, ctx: Ctx.t, ty: t): option(t) => {
  let rec go = (~unfoldings, ty: t) =>
    switch (var_of(ty)) {
    /* A type variable of the evaluated program, which no context binds. */
    | Some(x) when !is_bound(ctx, x) => Some(ty)
    | Some(_)
    | None =>
      switch (unfold(~forms?, ~on_variable?, ctx, ty)) {
      | NotRecursive(ty) => Some(ty)
      | Loop(_) => None
      | Unfolded(ty) =>
        unfoldings < max_family_unfoldings
          ? go(~unfoldings=unfoldings + 1, ty) : None
      }
    };
  go(~unfoldings=0, ty);
};

let unfold_once = (ctx: Ctx.t, ty: t): option(t) =>
  switch (unfold(ctx, ty)) {
  | Unfolded(ty) => Some(ty)
  | Loop(_)
  | NotRecursive(_) => None
  };

/* The head of a folded projection is already known. A constructor
   remains a proper type at every argument. Reopening the whole family
   to check the kind of each such field repeats its definition at every
   reference. A type function or a head that depends on the arguments
   can still need one unfolding. */
let folded_function = (~forms, ctx, projection) => {
  switch (recursive_instance(projection)) {
  | None => unfold_once(ctx, projection)
  | Some((_, [_, ..._])) => unfold_recursive(~forms, ctx, projection)
  | Some((_, [])) =>
    let* found =
      Result.ok(find_entry(for_one_call(forms), ctx, projection));
    switch (term_of(found.head)) {
    | Prod(_)
    | Sum(_)
    | Arrow(_)
    | List(_)
    | Poly(_)
    | Sig(_) => None
    | _ => unfold_once(ctx, projection)
    };
  };
};

let head_type = (ctx: Ctx.t, ty: t): t =>
  unfold_recursive(ctx, ty)
  |> Option.value_or_thunk(~default=() => weak_head_normalize(ctx, ty));

let path_value_type = (ctx, p) =>
  path_value_type(~go=head_type(ctx), ctx, p);

/* At a module root [in_path] reads the value's signature. */
let projection_head = (ctx: Ctx.t, path: t): t =>
  head_type(ctx, in_path(ctx, strip_wrappers(path)));

let as_sig = (ctx: Ctx.t, ty: t): option(ClosedSig.t(Sig.t)) =>
  switch (signature_head(ctx, ty)) {
  | Some((_, s)) => Some(ClosedSig.of_items(resolved_items(~ctx, s)))
  /* No other type has members. */
  | _ => None
  };

let path_sig = (ctx: Ctx.t, path: t): option(ClosedSig.t(Sig.t)) =>
  as_sig(ctx, in_path(ctx, strip_wrappers(path)));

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

let hidden_path = (ctx, ty) =>
  switch (term_of(ty)) {
  | Path(Select(_, TypeStep, _)) =>
    switch (type_member(ctx, ty)) {
    | Abstract(Some(owner), label, params) => Some((owner, label, params))
    | _ => None
    }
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
        | Path(_)
        | Parens(_)
        | Projector(_) => go(p)
        | _ =>
          switch (module_root_name(term)) {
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
  map_term(
    /* An expression in a malformed type may bind its own names. */
    ~f_exp=(_, e) => resolve_vars_in_exp(ctx, e),
    ~f_typ=
      TypWalk.once((continue, ty) => {
        let (term, rewrap) = unwrap(ty);
        switch (term) {
        /* An elaborated part can be checked again in its own context.
           A value outside that scope has only the erased type. */
        | Unknown(Erased(path)) =>
          Option.is_some(hidden_path(ctx, fst(head_and_args(path))))
            ? path : ty
        | Var(x) =>
          switch (Ctx.lookup_in_term(ctx, x)) {
          | Some(name) => Var(name) |> rewrap
          | None => ty
          }
        | Path(Select(left, kind, label)) =>
          Path(Select(module_prefix(left), kind, label)) |> rewrap
        | Path(_) => continue(ty)
        | ProdProjection(_) => continue(ty)
        | Poly(tp, body) =>
          let (tp, body) = under(tp, body);
          Poly(tp, body) |> rewrap;
        | TypAbs(tp, body) =>
          let (tp, body) = under(tp, body);
          TypAbs(tp, body) |> rewrap;
        | Rec(tp, body) =>
          let (tp, body) = under(tp, body);
          Rec(tp, body) |> rewrap;
        | Sig(Open(items)) =>
          Sig(Open(resolve_vars_in_items(~in_hole, ~on_line, ctx, items)))
          |> rewrap
        /* No item of a closed signature is in scope in another. */
        | Sig(Closed(items)) =>
          Sig(
            Closed(
              ClosedSig.map(
                Sig.map_typ(resolve_vars(~in_hole, ~on_line, ctx)),
                items,
              ),
            ),
          )
          |> rewrap
        /* Leaves: no type variables in them. */
        | Deferral
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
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
    weak_head_normalize(ctx, ty)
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

/* A recursive entry with a hidden dependency stays a path in
   statics. At evaluation the leaf is erased at every depth, but
   its enclosing tuple, function or sum still describes a cast.
   Specialize the same definition with unknown representations. */
let erased_entry = (ctx, s, name, args) => {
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
      temp(Sig(s)),
    );
  let ty = temp(ProdProjection(erased, Label.temp(Label(name))));
  normalize(ctx, at_args(ty, args));
};

/* A path to an abstract type has no binding in the evaluator. Erase
   its entire application. A projection in a display name alone has
   nothing to erase. Keep one object per normal form here too, for as
   long as the same bindings determine what the paths denote. */
let erase_hidden = {
  let by_scope = Unfolding.kept_until_refused(ObjectTable.create);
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
          by_scope(),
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
                    | Some((_, _, [_, ..._] as params))
                        when List.is_empty(args) =>
                      /* A sharing equation can name a whole family.
                         Erase A.T(a) under its binders so both the arity
                         and the selection can be recovered on rechecking. */
                      let slots =
                        List.map(params, ~f=param =>
                          switch (TPat.tyvar_of_utpat(param)) {
                          | Some(x) => temp(Var(x))
                          | None => temp(Unknown(Internal))
                          }
                        );
                      let applied =
                        temp(TypParamAp(t, argument_group(slots)));
                      type_function(
                        params,
                        temp(Unknown(Erased(applied))),
                      );
                    | Some(_) => temp(Unknown(Erased(t)))
                    | None =>
                      switch (folded_path(ctx, head)) {
                      | Some((_, s, name)) =>
                        continue(erased_entry(ctx, s, name, args))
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

let close_paths =
    (~on_hidden, ~keep: TyVar.t => bool, ~inner: Ctx.t, ~outer: Ctx.t, ty: t)
    : t =>
  if (!has_projection(ty)) {
    ty;
  } else {
    /* Looked up, as there can be many bindings between the two, and this is
       asked for each member of a module. */
    let bound_in = (ctx: Ctx.t, root: TyVar.t): option(Id.t) =>
      switch (Ctx.newest_tvar_or_var(ctx, root)) {
      | Some(`Var({ id, _ })) => Some(id)
      /* A recursive alias is substituted as a whole by the caller.
         Walking its definition here could chase an entry back into
         itself. Other aliases can be read at once, e.g. P.a as Int. */
      | Some(`TVar({ id, kind: Singleton(ty), _ }))
          when Option.is_none(recursive_head(ty)) =>
        Some(id)
      | Some(`TVar(_))
      | None => None
      };
    /* All value roots of an expression in a type have to survive.
       The ordinary type traversal spells out departing type aliases. */
    let escaping =
      TypWalk.find_root(~f=root => {
        let bound = bound_in(inner, root);
        Option.is_some(bound)
        && !Option.equal(Id.equal, bound, bound_in(outer, root))
        && !keep(root);
      });
    let escapes = path => Option.is_some(escaping(path));
    /* Rebase only names that are leaving. A surviving name in
       g(tmp), with tmp = g(B), still spells g(g(B)). */
    let outward = path => {
      let find = p =>
        switch (term_of(p)) {
        | Var(x) when escapes(p) =>
          let* v = Ctx.lookup_var_named(inner, x);
          let+ alias = v.stands_for;
          alias_spelling(outer, alias);
        | _ => None
        };
      switch (rebase(~find, path)) {
      | Some(p) when !escapes(p) => p
      | _ => path_by_aliases(~spelling=Some(outer), inner, path)
      };
    };
    let leaves = path =>
      switch (term_of(path)) {
      | Path(_)
      | ProdProjection(_) =>
        escapes(path) && escapes(canonical_path(inner, path))
      /* No other form is a path. */
      | _ => false
      };
    let is_applied_there = ty => leaves(fst(head_and_args(ty)));
    /* An argument may occur only in the spelling of a type. A local
       owner is needed only if the type function uses that argument. */
    let leaving_hidden =
      lazy(
        TypWalk.somewhere(t =>
          leaves(t) && Option.is_some(hidden_path(inner, t))
        )
      );
    let loses = t => has_projection(t) && Lazy.force(leaving_hidden, t);
    /* A signature can already bind the maker or an argument of a
       call while a different argument is leaving. Read these names
       at their declaration sites to ask what the application hides.
       Keep the references relative in the signature itself. */
    let within = (scope, items) =>
      lazy({
        let (ctx, outer) = Lazy.force(scope);
        let names =
          List.fold(items, ~init=String.Map.empty, ~f=(names, item) =>
            switch (Sig.declared_value(item)) {
            | None => names
            | Some((x, id)) =>
              Map.set(names, ~key=x, ~data=TyVar.at(x, Binder(id)))
            }
          );
        (List.fold(items, ~init=ctx, ~f=bind_sig_item), [names, ...outer]);
      });
    let read = (scope, t) =>
      if (!needs_owner(t)) {
        (inner, Fn.id);
      } else {
        let (ctx, scopes) = Lazy.force(scope);
        let reopen =
          map_refs_out(
            ~after=(_, t) => t,
            ~f=
              (~out, member, t) =>
                switch (member.root, List.nth(scopes, out)) {
                | (ValueRoot(x), Some(names)) =>
                  Map.find(names, x)
                  |> Option.value_map(~default=t, ~f=name =>
                       {
                         ...t,
                         term: Var(name),
                       }
                     )
                | _ => t
                },
          );
        (ctx, reopen);
      };
    /* A shared path can appear under different numbers of signatures.
       The relative reference chosen at one depth only works there. */
    let nested = lazy(visits_by_depth());
    let root_visits = TypWalk.visits();
    /* Keep the occurrence that led to an expansion. An equation
       a.V = [a.T] can first expose the hidden path at a synthetic
       node, but the use of a.V has a place in the program. */
    let rec go = (~site=?, (depth, lexical) as scope, ty: t): t => {
      let visits = depth == 0 ? root_visits : Lazy.force(nested, depth);
      map_term(
        ~f_typ=
          (continue, ty) =>
            TypWalk.visit(
              visits,
              ty,
              () => {
                let visit = go(~site?);
                let below = visit(scope);
                /* A spelling must survive as a whole. The owner can
                   occur in the path (F(m.U)..T) or only in an argument
                   (Tag(m.U)). Reading a lost spelling here can expand
                   a recursive entry back to itself, or report an
                   escape even when the definition ignores its argument. */
                let ty =
                  map_names(
                    ~paths=true,
                    ~keep=
                      (name, args) =>
                        !leaves(name)
                        && !loses(name)
                        && !List.exists(args, ~f=loses),
                    ~f=below,
                    ty,
                  );
                let site = Option.value(site, ~default=ty.annotation);
                switch (term_of(ty)) {
                | Sig(Closed(items)) =>
                  let lexical =
                    has_call(ty)
                      ? within(lexical, ClosedSig.items(items)) : lexical;
                  let inside = visit((depth + 1, lexical));
                  let (_, wrap) = unwrap(ty);
                  wrap(
                    Sig(Closed(ClosedSig.map(Sig.map_typ(inside), items))),
                  );
                /* An application, projection or override can discard the
                   only reference to a departing owner. Read the
                   result before requiring a path out for that owner. */
                | TypParamAp(_)
                | ProdProjection(_)
                | ProdExtension(_) when is_applied_there(ty) || loses(ty) =>
                  let given = weak_head_normalize(inner, ty);
                  is_applied_there(given) || fast_equal(given, ty)
                    ? continue(ty) : go(~site, scope, given);
                /* A value prefix names an owner, even if its type
                   happens to be a signature. Reducing M.I in M.I.T
                   would replace it by that signature before leaving
                   could find a surviving name for M.I. */
                | Path(
                    Select(_, ModuleStep, _) | Call(_) | Instantiate(_) |
                    Narrow(_),
                  ) =>
                  TypWalk.map_path_types(below, ty)
                | Path(Select(_))
                | ProdProjection(_) when escapes(ty) =>
                  let canonical = outward(ty);
                  switch (escaping(canonical)) {
                  /* A final result can outlive the maker before it
                     leaves the argument. Its abstract path is still
                     the name of the result, with no definition here. */
                  | Some(_)
                      when !List.for_all(free_vars(ty), ~f=is_bound(inner)) =>
                    continue(ty)
                  | Some(root) =>
                    let folded = Option.is_some(folded_path(inner, ty));
                    let definition = folded ? ty : path_definition(inner, ty);
                    if (!fast_equal(ty, definition)) {
                      go(~site, scope, definition);
                    } else {
                      let (ctx, reopen) = read(lexical, ty);
                      let result =
                        if (folded
                            || Option.is_some(hidden_path(ctx, reopen(ty)))) {
                          on_hidden(
                            ~depth,
                            ~scope=ctx,
                            ~reopen,
                            {
                              ...ty,
                              annotation: site,
                            },
                            root,
                          );
                        } else {
                          None;
                        };
                      continue(Option.value(result, ~default=ty));
                    };
                  | None =>
                    /* There can be escaping arguments below a surviving root. */
                    go(~site, scope, canonical)
                  };
                | Path(_)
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
                | ProdExtension(_)
                | Sig(_)
                | TypeMember(_) => continue(ty)
                };
              },
            ),
        ty,
      );
    };
    go((0, lazy((inner, []))), ty);
  };

let sig_module_member_names =
    (~allow_unknown=true, ctx: Ctx.t, items: list(Sig.t)): list(Var.t) => {
  let members = Sig.members(items);
  List.filter(Sig.value_names(members), ~f=name =>
    Option.exists(Sig.find_value(members, name), ~f=ty =>
      switch (term_of(head_type(ctx, ty))) {
      | Sig(_) => true
      | Unknown(_) => allow_unknown
      | _ => false
      }
    )
  );
};

let rec spell_out = (~def: TyVar.t => option(t), ty: t): t =>
  switch (
    List.find_map(TypWalk.substitution_vars(ty), ~f=x =>
      Option.map(def(x), ~f=defined => (x, defined))
    )
  ) {
  | Some((x, defined)) =>
    spell_out(~def, subst(defined, Var(x) |> TPat.fresh, ty))
  | None => ty
  };

/* Every scope exit first rebases the paths. A bare or recursive
   alias that leaves is then substituted as a whole. A value binder
   alone does not require a walk of the type's free variables. */
let leave_scope =
    (
      ~on_hidden=(~depth as _, ~scope as _, ~reopen as _, _, _) => None,
      ~keep: TyVar.t => bool=_ => false,
      ~inner: Ctx.t,
      ~outer: Ctx.t,
      ty: t,
    ) => {
  let leave = close_paths(~on_hidden, ~keep, ~inner, ~outer);
  let ty = leave(ty);
  let rec has_alias = entries =>
    !phys_equal(entries, outer.entries)
    && (
      switch (entries) {
      | [Ctx.TVarEntry({ kind: Singleton(_), _ }), ..._] => true
      | [_, ...rest] => has_alias(rest)
      | [] => false
      }
    );
  if (has_alias(inner.entries)) {
    spell_out(ty, ~def=x =>
      keep(x) || Option.is_some(Ctx.lookup_tvar(outer, x))
        ? None
        : (
          switch (Ctx.lookup_tvar(inner, x)) {
          | Some(Singleton(def)) => Some(leave(def))
          | Some(Abstract | Called(_))
          | None => None
          }
        )
    );
  } else {
    ty;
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
let find_comparison_error = (~on_visit=ignore, ~mode, ctx: Ctx.t, ty: t) => {
  /* An object in many places is gone through once: [visits] has the answers. A
     recursive call already in [seen], or an alias on the current path, adds
     nothing to the enclosing search. That answer holds only inside the same
     unfolding. Keep those answers in [resting], counted by [rested]. */
  let rested = ref(0);
  let rec go =
          (
            ~level,
            ~mode,
            ~aliases,
            ~seen,
            ~known,
            ~visits,
            ~resting,
            ctx: Ctx.t,
            ty: t,
          )
          : option(comparison_error) => {
    on_visit(ty);
    let is_long = TypWalk.is_long(visits);
    let inspect = () =>
      inspect(
        ~level,
        ~mode,
        ~aliases,
        ~seen,
        ~known,
        ~visits,
        ~resting,
        ctx,
        ty,
      );
    let supplied =
      Option.bind(
        var_of(ty),
        ~f=List.Assoc.find(known, ~equal=TyVar.equal),
      );
    switch (supplied) {
    | Some(found) => found(mode)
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
  and inspect =
      (~level, ~mode, ~aliases, ~seen, ~known, ~visits, ~resting, ctx, ty) => {
    let go_inside = go(~level=level + 1);
    let visit =
      go_inside(~mode, ~aliases, ~seen, ~known, ~visits, ~resting, ctx);
    let under = (tp, t) => {
      let (ctx, tp, t) = under_binder(ctx, tp, t);
      go_inside(
        ~mode,
        ~aliases,
        ~seen,
        ~known,
        ~visits=TypWalk.under(TPat.tyvars_of(tp), visits),
        ~resting=ObjectTable.create(),
        ctx,
        t,
      );
    };
    switch (term_of(ty)) {
    | Parens(t)
    | Projector(_, t)
    | List(t) => visit(t)
    | Poly(tp, t) when Poly.(mode == `Equation) => under(tp, t)
    | Arrow(_) when Poly.(mode == `Equation) =>
      List.find_map(parts(ty), ~f=visit)
    | Arrow(_)
    | Poly(_) =>
      /* By what it is, as where a name is unfolded. */
      Some(
        FunctionValue({
          members: [],
          ty: IdTagged.with_called([], ty),
        }),
      )
    /* Without a selection, looking under a recursive binder once
       exposes every possible function and keeps shared bodies shared. */
    | Rec(tp, t) when !has_projection(t) => under(tp, t)
    | TypAbs(tp, t) => under(tp, t)
    | Var(x) =>
      Option.bind(Ctx.lookup_alias(ctx, x), ~f=def =>
        if (Ctx.TyVarMap.mem(aliases, x)) {
          incr(rested);
          None;
        } else {
          go_inside(
            ~mode,
            ~aliases=Ctx.TyVarMap.set(aliases, ~key=x, ~data=()),
            ~seen,
            ~known,
            ~visits,
            ~resting,
            ctx,
            def,
          );
        }
      )
    /* What the projection names and the extension leaves, not the fields
       either drops. */
    | Rec(_)
    | TypParamAp(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_) =>
      let app = head_for_traversal(ctx, ty);
      switch (term_of(app)) {
      | Path(_)
      | TypParamAp(_) when Option.is_some(folded_path(ctx, callee(app))) =>
        Poly.(mode == `Functions)
          ? visit(erase_hidden(ctx, app)) : Some(HiddenPath(app))
      | Path(Select(_, TypeStep, _))
      | TypParamAp(_)
          when
            Poly.(mode != `Functions)
            && Option.is_some(hidden_path(ctx, fst(head_and_args(app)))) =>
        Some(HiddenPath(app))
      | Path(_)
      | Rec(_)
      | TypParamAp(_)
      | ProdProjection(_)
      | ProdExtension(_) =>
        /* A self selection in the body needs the definition, just as
           one in a recursive family does. Keep the same cycle guard. */
        let stuck = () => List.find_map(parts(app), ~f=visit);
        switch (recursive_instance(app)) {
        | None => stuck()
        | Some(({ head, path, _ }, after) as instance) =>
          let head = entry_name(take_path(head, path), after);
          /* R([a]) can grow forever without changing these flags,
             while R(a -> a) can expose a function on the next unfolding.
             Only the presence of an obstacle in an argument matters. */
          let params = instance_params(instance);
          let found = List.map(params, ~f=visit);
          let flags = List.map(found, ~f=Option.is_some);
          if (List.exists(seen, ~f=((r, previous)) =>
                fast_equal(head, r)
                && List.equal(Bool.equal, flags, previous)
              )) {
            incr(rested);
            None;
          } else {
            /* A variable for each argument answers with what was found
               in it wherever it is used, both in payloads and in
               recursive calls. Only an occurrence in the body counts,
               so phantom parameters stay harmless. */
            let ((inner, known), stand_ins) =
              List.fold_map(
                List.zip_exn(params, found),
                ~init=(ctx, known),
                ~f=((inner, known), (arg, found)) => {
                  let x = TyVar.at("argument", Binder(Id.mk()));
                  let in_equation =
                    lazy(
                      go_inside(
                        ~mode=`Equation,
                        ~aliases,
                        ~seen=[],
                        ~known,
                        ~visits=TypWalk.visits(),
                        ~resting=ObjectTable.create(),
                        ctx,
                        arg,
                      )
                    );
                  let answer = asked =>
                    Poly.(asked == mode) ? found : Lazy.force(in_equation);
                  (
                    (
                      bind_apart(inner, TPat.temp(Var(x))),
                      [(x, answer), ...known],
                    ),
                    (x, arg),
                  );
                },
              );
            let at_arguments = ty =>
              List.fold(stand_ins, ~init=ty, ~f=(ty, (x, arg)) =>
                subst(arg, TPat.temp(Var(x)), ty)
              );
            let vars = List.map(stand_ins, ~f=((x, _)) => temp(Var(x)));
            switch (unfold_once(inner, instance_at(instance, vars))) {
            | Some(body) =>
              Unfolding.one_more(
                /* Three of them take as much of the stack as two of a normal
                   form. */
                ~levels=max(1, (2 * level + 2) / 3),
                ~otherwise=() => None,
                () =>
                  go(
                    ~level=0,
                    ~mode,
                    ~aliases,
                    ~seen=[(head, flags), ...seen],
                    ~known,
                    ~visits,
                    ~resting=ObjectTable.create(),
                    inner,
                    body,
                  ),
              )
              |> Option.map(
                   ~f=
                     fun
                     | FunctionValue({ members, ty }) =>
                       FunctionValue({
                         members,
                         ty: at_arguments(ty),
                       })
                     | HiddenPath(ty) => HiddenPath(at_arguments(ty))
                     | AbstractMember(_) as found => found,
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
      | Poly(_)
      | TypAbs(_)
      | TypTuple(_)
      | Sig(_)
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
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | TypeMember(_)
    | Deferral => None
    | Sig(_) =>
      List.find_map(members_of(ctx, ty), ~f=(member: Sig.member) =>
        switch (member) {
        | Val(x, ty) =>
          visit(ty)
          |> Option.map(
               ~f=
                 fun
                 | FunctionValue({ members, ty }) =>
                   FunctionValue({
                     members: [x, ...members],
                     ty,
                   })
                 | other => other,
             )
        | TypeAbstract(name, _) =>
          /* A package carries a representation. A signature mentioned
             in a manifest equation only binds a type there. References
             to an outside hidden path still count in both modes. */
          Option.some_if(Poly.(mode == `Equality), AbstractMember(name))
        | TypeManifest(_, def) =>
          switch (mode) {
          | `Functions => None
          | `Equation => visit(def)
          | `Equality =>
            /* In a declaration the predicate on an argument changes.
               Start its own cache and recursive call history. */
            go_inside(
              ~mode=`Equation,
              ~aliases,
              ~seen=[],
              ~known,
              ~visits=TypWalk.visits(),
              ~resting=ObjectTable.create(),
              ctx,
              def,
            )
          }
        }
      )
    };
  };
  go(
    ~level=0,
    ~mode,
    ~aliases=Ctx.TyVarMap.empty,
    ~seen=[],
    ~known=[],
    ~visits=TypWalk.visits(),
    ~resting=ObjectTable.create(),
    ctx,
    ty,
  );
};

let comparison_error =
  find_comparison_error(~mode=`Equality, ~on_visit=ignore);

let fun_in = (~on_visit=?, ctx, ty) =>
  switch (find_comparison_error(~mode=`Functions, ~on_visit?, ctx, ty)) {
  | Some(FunctionValue(found)) => Some(found)
  | _ => None
  };

let has_fun_up_to_aliases = (~on_visit=?, ctx: Ctx.t, ty: t): bool =>
  Option.is_some(fun_in(~on_visit?, ctx, ty));

let has_fun = has_fun_up_to_aliases(Ctx.empty_post_elaboration);

/* The head [ty] reduces to, and whether that rests on a projection from a type
   variable, which is taken for `?`. */
let reduce_head = (~forms=?, ctx: Ctx.t, ty: t): (t, bool) => {
  let blocked = ref(false);
  let ty =
    head_for_traversal(~forms?, ~on_variable=_ => blocked := true, ctx, ty);
  (ty, blocked^);
};

/* A shared signature hole requires exact type arguments at a cast.
   Other parameters need only be compatible unless their use imposes more. */
[@deriving eq]
type observation =
  | Idle
  | Compatible
  | Exact;

/* [exact] is the subset of [vars] whose uses require equality.
   [rest] answers for the parameters past those listed. */
type usage = {
  vars: list(TyVar.t),
  exact: list(TyVar.t),
  params: list(observation),
  rest: observation,
};

/* A recursive definition or one of its entries. The answer to a call
   that comes back to this one in the same round is what was known at
   the start of the round. A loop has no further rounds (-1). */
type demand = {
  definition: t,
  mutable used: usage,
  mutable round: int,
  /* How often it was found to have other parameters than before. */
  mutable grown: int,
};
/* How many calls are gone through inside one another, in what a browser's stack
   has left below a long meet. */
let max_calls_inside = 20;

/* Which parameters of a recursive type or one of its entries matter.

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

   Each entry is a separate function of the same parameters. For
   `T(a) = (x=[T([a]).x], y=a)`, only the whole and y depend on a. An
   extension uses only its surviving entries. A projection blocked on an
   abstract parameter counts the operand whole. */
let usage = (~labels_known, ctx: Ctx.t, spine: recursive_spine): usage => {
  let none = {
    vars: [],
    exact: [],
    params: [],
    rest: Idle,
  };
  let mem = (xs, x) => List.mem(xs, x, ~equal=TyVar.equal);
  let without = (xs, ys) => List.filter(xs, ~f=x => !mem(ys, x));
  let add = (~strict=false, used, to_) => {
    ...to_,
    vars: union(used.vars, to_.vars),
    exact: union(strict ? used.vars : used.exact, to_.exact),
  };
  let outside = (used, names) => {
    ...used,
    vars: without(used.vars, names),
    exact: without(used.exact, names),
  };
  let observed = (body, name) =>
    mem(body.exact, name) ? Exact : mem(body.vars, name) ? Compatible : Idle;
  /* An alias has no variables bound on the way. Read it once in the
     original context. Under binders [scope] keeps those names abstract
     when reducing a projection, just as they are when inspecting a variable. */
  let aliases: Hashtbl.t(TyVar.t, usage) = Hashtbl.create((module TyVar));
  let forms = (scope, calls) => {
    ...in_scope(scope),
    within: List.map(calls, ~f=fst),
  };
  /* [bound]: the parameters and other variables bound on the way, innermost
     first; [calls]: the recursive functions around [ty], as far as their
     usage is known; [visits]: what each type was found to use, as far. */
  let rec go =
          (
            ~scope,
            ~bound,
            ~calls: list((opened, (list(step), list(t)) => usage)),
            ~visits,
            ty: t,
          )
          : usage =>
    TypWalk.visit(visits, ty, () =>
      within(~scope, ~bound, ~calls, ~visits, ty)
    )
  and within = (~scope, ~bound, ~calls, ~visits, ty) => {
    let here = go(~scope, ~bound, ~calls, ~visits);
    let under = (tp, ty) => {
      let (scope, tp, ty) = under_binder(scope, tp, ty);
      let names = TPat.tyvars_of(tp);
      (
        tp,
        go(
          ~scope,
          ~bound=names @ bound,
          ~calls,
          ~visits=TypWalk.under(names, visits),
          ty,
        ),
      );
    };
    /* A part with none of the variables in it needs no look. */
    let part = (~strict=false, acc, ty) =>
      List.exists(free_vars(ty), ~f=mem(bound))
        ? add(~strict, here(ty), acc) : acc;
    let all = tys => List.fold(tys, ~init=none, ~f=part(~strict=false));
    let all_entries = entries => all(List.map(entries, ~f=TupleEntry.value));
    let whole = (): usage => {
      ...none,
      vars: List.filter(free_vars(ty), ~f=mem(bound)),
      rest: Compatible,
    };
    let apply = (fn, arg) => {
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
          } else {
            switch (matters) {
            | Idle => (fn, deferred)
            | Compatible
            | Exact => (
                add(
                  ~strict=equal_observation(matters, Exact),
                  here(slot),
                  fn,
                ),
                deferred,
              )
            };
          };
        },
      )
      |> (
        ((fn, deferred)) => {
          ...fn,
          params: List.rev_append(deferred, fn.params),
        }
      );
    };
    let call = x =>
      List.find_map(calls, ~f=((of_, use)) =>
        TyVar.equal(of_.own, x) ? Some(use) : None
      );
    switch (term_of(ty)) {
    | Var(x) =>
      switch (call(x)) {
      | Some(use) => use([], [])
      | None when mem(bound, x) || !Ctx.is_alias(ctx, x) => whole()
      | None =>
        Hashtbl.find_or_add(aliases, x, ~default=() =>
          Option.value_map(
            Ctx.lookup_alias(ctx, x),
            ~default=none,
            ~f=go(~scope=ctx, ~bound=[], ~calls=[], ~visits=TypWalk.visits()),
          )
        )
      }
    | TypAbs(tp, body) =>
      let (tp, body) = under(tp, body);
      {
        ...outside(body, TPat.tyvars_of(tp)),
        params:
          List.map(TPat.binders_of(tp), ~f=b =>
            Option.value_map(
              TPat.tyvar_of_utpat(b),
              ~default=Idle,
              ~f=observed(body),
            )
          )
          @ body.params,
      };
    | TypParamAp(fn, arg) => apply(here(fn), arg)
    | Rec(binder, body) =>
      family(
        ~scope,
        ~bound,
        ~calls,
        ~visits,
        {
          head: ty,
          binder,
          body,
          path: [],
          args: [],
        },
      )
    | Poly(tp, body) =>
      let (tp, used) = under(tp, body);
      add(outside(used, TPat.tyvars_of(tp)), none);
    | Parens(ty)
    | Projector(_, ty) => here(ty)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_) =>
      let (head, blocked) =
        reduce_head(~forms=forms(scope, calls), scope, ty);
      switch (term_of(head)) {
      | _ when blocked => whole()
      | Path(Select(_))
      | ProdProjection(_) =>
        let (operand, path) = operand_and_path(head);
        let (fn, args) = head_and_args(operand);
        let used =
          switch (Option.bind(var_of(fn), ~f=call), recursive_spine(head)) {
          | (Some(use), _) => Some(use(path, args))
          | (None, Some(spine)) =>
            Some(family(~scope, ~bound, ~calls, ~visits, spine))
          | (None, None) => None
          };
        switch (used) {
        | Some(used) => List.fold(args, ~init=used, ~f=apply)
        | None => whole()
        };
      | ProdExtension(_) => whole()
      /* A reduced projection or extension has exposed another type. */
      | _ => here(head)
      };
    | List(ty) => all([ty])
    | Arrow(t1, t2) => all([t1, t2])
    | Prod(tys) => all_entries(TupleEntry.without_repeated_labels(tys))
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
      List.fold(resolved_items(~ctx, s), ~init=none, ~f=(acc, item) =>
        switch (Sig.typ_of_item(item)) {
        | None => acc
        /* As in of_signatures, only casts compare the types of
           unfinished items. A recursive call must observe exactly
           the same parameters as one unfolding of its body. */
        | Some(_) when !labels_known && Sig.is_hole(item) => acc
        | Some(t) => part(~strict=Sig.is_whole_hole(item), acc, t)
        }
      )
    | Sig(Open(_)) => raise(Sig.OpenSignature)
    /* Items are read on their own, with none. */
    | TypeMember(_) => none
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_) => none
    };
  }
  /* Solve the least fixed point for the entries reached from the one
     requested. The arguments only select an arity. Always read the
     definition under its parameters, even on a call at larger arguments.
     After the first round only an unused parameter or variable can come
     to matter, and there are finitely many entries and variables. */
  and family =
      (
        ~scope,
        ~bound,
        ~calls,
        ~visits,
        { path, args, _ } as spine: recursive_spine,
      ) => {
    let root =
      open_type(
        forms(scope, calls),
        scope,
        {
          ...spine,
          args: [],
        },
      );
    let name = root.own;
    let demand = definition => {
      definition,
      used: none,
      round: 0,
      grown: 0,
    };
    let whole = demand(root.body);
    let entries = lazy(Hashtbl.Poly.create());
    let ask = (path, args) =>
      if (List.is_empty(path)) {
        whole;
      } else {
        let key = key_of(path);
        Hashtbl.find_or_add(
          Lazy.force(entries),
          (key, arities_of(args)),
          ~default=() => {
            let of_ = root.at_arguments(args);
            let head =
              switch (resolve_entry(of_, path)) {
              | Head(head)
              | SameAs(head) => head
              | Circle(_) => Unknown(Internal) |> temp
              };
            demand(abstract_entry(of_, head));
          },
        );
      };
    let round = ref(0);
    let changed = ref(false);
    /* How many calls this one is inside of, and those too deep for the stack:
       they are read from the top, in the same round. If one is found to use
       more than was said, that is a change like any other. */
    let depth = ref(0);
    let too_deep = ref([]);
    /* How many of those nothing was known of yet. */
    let unread = ref(0);
    let rec use = (path, args) => {
      let d = ask(path, args);
      if (d.round >= 0 && d.round != round^ && depth^ >= max_calls_inside) {
        too_deep := [(path, args), ...too_deep^];
        if (d.round == 0) {
          incr(unread);
        };
      } else if (d.round >= 0 && d.round != round^) {
        let first = d.round == 0;
        d.round = round^;
        let before = d.used;
        incr(depth);
        let found =
          go(
            ~scope=root.scope,
            ~bound=[name, ...bound],
            ~calls=[(root, use), ...calls],
            ~visits=TypWalk.under([name], visits),
            d.definition,
          );
        decr(depth);
        let found = outside(found, [name]);
        if (!first && List.length(before.params) != List.length(found.params)) {
          d.grown = d.grown + 1;
        };
        /* A function that acquires more parameters on the next
           round is a loop such as `rec T -> abs a -> T`, unless they are of a
           call that was not read before. */
        if (d.grown > unread^) {
          d.round = (-1);
          d.used = none;
          changed := true;
        } else if (!List.equal(equal_observation, before.params, found.params)
                   || !equal_observation(before.rest, found.rest)
                   || List.exists(found.exact, ~f=v => !mem(before.exact, v))
                   || List.exists(found.vars, ~f=v => !mem(before.vars, v))) {
          d.used = found;
          changed := true;
        };
      };
      d.used;
    };
    let rec last = () => {
      incr(round);
      changed := false;
      let used = use(path, args);
      let rec use_rest = () =>
        switch (too_deep^) {
        | [] => ()
        | [(path, args), ...rest] =>
          too_deep := rest;
          ignore(use(path, args): usage);
          use_rest();
        };
      use_rest();
      changed^ ? last() : used;
    };
    last();
  };
  family(~scope=ctx, ~bound=[], ~calls=[], ~visits=TypWalk.visits(), spine);
};

let is_unknown = (ty: t): bool =>
  switch (term_of(ty)) {
  | Unknown(_) => true
  /* Only a hole is unknown. */
  | _ => false
  };

let observation = (used: usage, i: int): observation =>
  List.nth(used.params, i) |> Option.value(~default=used.rest);
let parameter_matters = (used, i): bool =>
  !equal_observation(observation(used, i), Idle);

/* [ty] with `?` for each argument that is [idle], by its place, of a call of the
   variable [name]. */
let without_idle_arguments = (~idle: int => bool, name: TyVar.t, ty: t): t => {
  let visits = TypWalk.visits();
  let none = _ => false;
  let rec go = ty => fst(call(ty))
  /* Which arguments of the result go to idle slots of [name]. A binder
     of that name hides it, and then it is not free. */
  and call = (ty: t): (t, int => bool) =>
    !List.mem(free_vars(ty), name, ~equal=TyVar.equal)
      ? (ty, none) : TypWalk.visit(visits, ty, () => within(ty))
  and within = ty =>
    switch (unwrap(strip_wrappers(ty))) {
    | (Var(x), _) when TyVar.equal(x, name) => (ty, idle)
    /* In (abs c -> F)(Bool)(Int), only Int goes to F. A rec binder
       takes no arguments of its own. */
    | (TypAbs(tp, body), rewrap) =>
      let (body, result) = call(body);
      let n = List.length(TPat.binders_of(tp));
      (TypAbs(tp, body) |> rewrap, (i => i >= n && result(i - n)));
    | (Rec(tp, body), rewrap) =>
      let (body, result) = call(body);
      (Rec(tp, body) |> rewrap, result);
    /* A deferred slot keeps its place ahead of any later groups. */
    | (TypParamAp(fn, arg), rewrap) =>
      let (fn, before) = call(fn);
      let slots = TypDeferral.slots(arg);
      let pending =
        List.filter_mapi(slots, ~f=(i, slot) =>
          TypDeferral.is_deferral(slot) ? Some(i) : None
        );
      let filled = List.length(slots) - List.length(pending);
      let after = i =>
        before(Option.value(List.nth(pending, i), ~default=filled + i));
      let slots' =
        List.mapi(slots, ~f=(i, slot) =>
          before(i) && !TypDeferral.is_deferral(slot)
            ? Unknown(Internal) |> temp : go(slot)
        );
      (TypParamAp(fn, argument_group(slots')) |> rewrap, after);
    /* No other form can return the recursive function. */
    | _ => (TypWalk.map_parts(go, ty), none)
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

let is_both = ({ is1, is2, blocked, _ }: met) =>
  !blocked && Lazy.force(is1) && Lazy.force(is2);

/* A hole can be the result of unfolding, even at a family argument.
   A projection waiting on a variable only stands for a hole until the
   variable is known. */
let is_hole = (ctx: Ctx.t, ty: t): bool =>
  is_unknown(ty)
  || {
    let blocked = ref(false);
    let head = unfold_recursive(~on_variable=_ => blocked := true, ctx, ty);
    ! blocked^ && Option.exists(head, ~f=is_unknown);
  };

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
    | Rec(_)
    | TypParamAp(_)
    | Path(_)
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
    | Poly(_)
    | TypAbs(_)
    | TypTuple(_)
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
  /* A recursive member also has a value path and a declaration
     instantiated at this step. */
  owner: option((t, t)),
  fn: t,
  at: t,
  with_args: bool,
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

/* An instance stands for a single pair of types. A family compares
   two functions at every argument group of the given arities. */
type hypothesis =
  | Instance(assumed)
  | Family(t, t, list(int));

/* A recursive path unfolds at a longer owner each time, e.g. m.Self.V.
   When comparing two such entries, retain their declarations, arguments
   and the suffix separating the owners. Distinct roots stay distinct.
   When comparing against a closed type, no part of the owner matters. */
let call_pair = (ctx, calls, ty1, ty2) =>
  switch (calls) {
  | (Some({ owner: Some((p, s)), _ }), Some({ owner: Some((q, t)), _ })) =>
    let (a, l) = operand_and_path(canonical_path(ctx, p));
    let (b, r) = operand_and_path(canonical_path(ctx, q));
    let rec relative = (l: list(step), r: list(step)) =>
      switch (l, r) {
      | (
          [(_, Some(ModuleStep), x), ...l],
          [(_, Some(ModuleStep), y), ...r],
        )
          when Option.equal(String.equal, Label.name(x), Label.name(y)) =>
        relative(l, r)
      | _ => [take_path(s, l), take_path(t, r)]
      };
    fast_equal(a, b)
      ? relative(l, r) : [temp(TypTuple([a, s])), temp(TypTuple([b, t]))];
  | (a, b) =>
    let side = (call, ty, other) =>
      switch (call) {
      | Some({ owner: Some((_, entry)), _ })
          when List.is_empty(free_vars(other)) => entry
      | Some(c) => c.at
      | None => ty
      };
    [side(a, ty1, ty2), side(b, ty2, ty1)];
  };

/* A question about two types or their definitions, by hash (TypHash),
   so that each copy of the pair finds what is known of it. */
type question =
  | Meet((TypHash.t, TypHash.t))
  | By_definitions((TypHash.t, TypHash.t))
  | At_parameters((TypHash.t, TypHash.t), list(int));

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
  /* When filling a public equation from a checked implementation,
     keep references to its abstract siblings on the left. */
  keep_members: bool,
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
  usages:
    Lazy.t(Hashtbl.t((TypHash.t, entry_key, list(int)), (usage, t))),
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

/* A binder inside a call can have been renamed on the way down.
   [anonymous] accounts for the variables around the pair, [fast_equal]
   for the names bound in it. A hash alone would miss the recurrence. */
let same_call = (a, b) => same(a, b) || fast_equal(a, b);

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
    Sig.equal_holes(Sig.holes(side), Sig.holes(met))
    && List.for_all(Sig.members(met), ~f=member =>
         Sig.contains(Sig.members(side), member)
       );
  | (Poly(tp, _), Poly(tp_met, _))
  | (TypAbs(tp, _), TypAbs(tp_met, _)) =>
    !TPat.binds_any_number(tp) || TPat.binds_any_number(tp_met)
  /* No other form has more than its parts. */
  | _ => true
  };

let member_application = ty => {
  let (head, _) = head_and_args(ty);
  switch (term_of(head)) {
  | TypeMember(_) => true
  | Path(Select(_, TypeStep, _)) => Option.is_some(dependency(head))
  | _ => false
  };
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
   leaves a cast in place at run time. The comparison at arbitrary arguments
   ([at_parameters]) can decide two presentations of one growing family.
   Other pairs can still reach the limit (issue #3384).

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

   [level]: how many types it is inside of since the last step of unfolding.
   [at_top]: nothing recursive has been looked into yet. [bound]: the variables
   bound on the way, those that ctx grew by.

   INVARIANT: ctx grows only by abstract variables, named apart from it and
   from both types, so a name free in either type means the same all along, and
   what is [known] holds all along. */
let rec meet_within =
        (
          ~work: ref(int),
          ~known: known,
          ~assumed: list(hypothesis),
          ~growing: int,
          ~level: int,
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
  /* The implementation has already met the private instances.
     An abstract family application is one such instance, including
     its arguments. It contributes no public refinement. */
  | (TypeMember(_) | Path(_) | TypParamAp(_), _)
      when known.keep_members && member_application(ty1) =>
    Some(with_unknown(~flipped=true, ~bound, ctx, ty1))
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
      ~level,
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
      ~assumed: list(hypothesis),
      ~growing: int,
      ~level: int,
      ~at_top: bool,
      ~as_both: bool,
      ~bound: list(TyVar.t),
      ctx: Ctx.t,
      ty1: t,
      ty2: t,
    )
    : option(met) => {
  let meet_under =
    meet_within(
      ~work,
      ~known,
      ~assumed,
      ~growing,
      ~level=level + 1,
      ~at_top,
      ~as_both,
    );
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
  let hash = known.labels_known ? hash_for_cast : TypHash.hash;
  let settle = (question, (ty1, ty2), answer) => {
    let hashed = !long ? None : Option.both(hash(ty1), hash(ty2));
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
        /* A failed proof at arbitrary arguments only sends us on to
           the actual arguments. Remember that the proof was tried, even
           if a step depended on an unproved assumption. Otherwise every
           permutation of the arguments retries the very same proof. */
        let settled =
          switch (question) {
          | Meet(_) => Option.is_some(met) || known.given_up == given_up
          | By_definitions(_)
          | At_parameters(_) => true
          };
        if (settled) {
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
  let usage_and_calls =
      ({ head: fn, args, path, _ } as call: recursive_spine) => {
    let find = () => {
      let used = usage(~labels_known=known.labels_known, ctx, call);
      /* A parameter idle in one entry can still matter to a sibling. */
      (used, List.is_empty(path) ? without_idle_calls(used, fn) : fn);
    };
    switch (hash(fn)) {
    | Some(hash) =>
      let key = (
        hash,
        key_of(path),
        List.is_empty(path) ? [] : arities_of(args),
      );
      Hashtbl.find_or_add(Lazy.force(known.usages), key, ~default=find);
    | None => find()
    };
  };
  let usage = call => fst(usage_and_calls(call));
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
  let recursive_call = (ty: t): option(call) => {
    let+ ({ head, args, path, _ } as call, after) = recursive_instance(ty);
    if (!List.is_empty(after)) {
      {
        owner: None,
        fn: entry_name(take_path(head, path), after),
        at: ty,
        with_args: true,
      };
    } else {
      let used = lazy(usage_and_calls(call));
      let fn = List.is_empty(args) ? head : snd(Lazy.force(used));
      let (_, args) =
        List.fold_map(
          args,
          ~init=0,
          ~f=(i, arg) => {
            let slots = TypDeferral.slots(arg);
            let slots' =
              List.mapi(slots, ~f=(j, slot) =>
                parameter_matters(fst(Lazy.force(used)), i + j)
                  ? reduce_within(ctx, slot) : Unknown(Internal) |> temp
              );
            (i + List.length(slots), argument_group(slots'));
          },
        );
      {
        owner: None,
        fn: take_path(fn, path),
        at: take_path(at_args(fn, args), path),
        with_args: !List.is_empty(args),
      };
    };
  };
  /* An owner can grow just like an argument, e.g. m.Self.V
     unfolds at m.Self.Self.V. Reuse the recursive call guard. */
  let owner_call = ty =>
    switch (term_of(ty)) {
    | Path(Select(_, TypeStep, _))
    | TypParamAp(_) =>
      let (head, args) = head_and_args(ty);
      let+ (owner, s, name) = folded_path(ctx, head);
      let entry =
        temp(ProdProjection(temp(Sig(s)), Label.temp(Label(name))));
      {
        owner: Some((owner, at_args(entry, args))),
        fn: type_member_name(name),
        at: ty,
        with_args: true,
      };
    | _ => None
    };
  let call_of = ty =>
    switch (recursive_call(ty)) {
    | Some(_) as call => call
    | None => owner_call(ty)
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
    let (sides, variables) = anonymous(call_pair(ctx, calls, ty1, ty2));
    let met_before = (i, h) =>
      switch (h) {
      | Instance(pair)
          when List.for_all2_exn(pair.sides, sides, ~f=same_call) =>
        Some((i, pair))
      | Instance(_)
      | Family(_) => None
      };
    switch (List.find_mapi(assumed, ~f=met_before)) {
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
          call.with_args && same_call(call.fn, before.fn)
        | (Some(_) | None, Some(_) | None) => false
        };
      let grows =
        List.exists(
          assumed,
          ~f=
            fun
            | Instance({ calls: (c1, c2), _ }) =>
              again(fst(calls), c1) || again(snd(calls), c2)
            | Family(_) => false,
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
          | Some({ at, _ }) =>
            /* An entry applied to arguments can itself have a cycle
               before the first constructor, even though its enclosing
               signature is contractive. Such a cycle is no evidence
               for the coinductive hypothesis. */
            switch (recursive_spine(at)) {
            | Some(_) => unfold_once(ctx, at)
            | None => unfold_recursive(ctx, at)
            }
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
          let meet_definitions = () =>
            meet_within(
              ~work,
              ~known,
              ~at_top=false,
              ~as_both,
              ~assumed=[Instance(pair), ...assumed],
              ~growing,
              ~level=0,
              ~bound,
              bind_apart(ctx, tp),
              ty1',
              ty2',
            );
          let met =
            (
              /* Arguments that grow have a limit of their own. */
              growing > 0
                ? meet_definitions()
                : Unfolding.one_more(
                    /* Each with one for the step: a meet of two types takes
                       more of the stack than the normal form of one. */
                    ~levels=level + 1,
                    /* The two are taken to agree. */
                    ~otherwise=
                      () => Some(is_first(temp(Unknown(Internal)))),
                    meet_definitions,
                  )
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
  let by_definitions =
      (call1: recursive_spine, call2: recursive_spine): option(met) => {
    let { head: ty1, binder: tp1, body: body1, _ } = call1;
    let { head: ty2, binder: tp2, body: body2, _ } = call2;
    let used = call =>
      usage({
        ...call,
        path: [],
      });
    let (used1, used2) = (used(call1), used(call2));
    let (tp, body1, body2) =
      shared_binder(~apart=true, ctx, tp1, body1, tp2, body2);
    /* What the two hand on that matters to neither tells nothing of them. */
    let (body1, body2) = {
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
        ~level=level + 1,
        ~at_top=false,
        ~as_both,
        ~bound=TPat.tyvars_of(tp) @ bound,
        bind_apart(
          ~typ_kind=TypKind.of_param_count(List.length(used1.params)),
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
  let part_of_args =
      (call1: recursive_spine, call2: recursive_spine): option(list(t)) => {
    let (used1, used2) = (lazy(usage(call1)), lazy(usage(call2)));
    let rec go = (i, args1, args2) =>
      switch (args1, args2) {
      | ([], []) => Some([])
      | ([arg1, ...args1], [arg2, ...args2]) =>
        let slot = (i, slot1, slot2) => {
          let+ met =
            switch (
              observation(Lazy.force(used1), i),
              observation(Lazy.force(used2), i),
            ) {
            | (Exact, Exact) =>
              Option.filter(meet(ctx, slot1, slot2), ~f=is_both)
            | (Compatible, Compatible | Exact)
            | (Exact, Compatible) => meet(ctx, slot1, slot2)
            | (Exact | Compatible, Idle) =>
              let is_same = same(slot1, slot2);
              Some({
                ...is_first(slot1),
                right: is_same,
                is2: is_same ? yes : no,
                unmatched: among(bound, slot1),
              });
            | (Idle, Exact | Compatible) =>
              let is_same = same(slot1, slot2);
              Some({
                ...is_first(slot2),
                left: is_same,
                is1: is_same ? yes : no,
                unmatched: among(bound, slot2),
              });
            | (Idle, Idle) =>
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
        let slots = (a, b) => (TypDeferral.slots(a), TypDeferral.slots(b));
        let (slots1, slots2) = slots(arg1, arg2);
        /* An alias in a raw context can stand for the whole group. */
        let (slots1, slots2) =
          List.length(slots1) == List.length(slots2)
            ? (slots1, slots2)
            : slots(
                weak_head_normalize(ctx, arg1),
                weak_head_normalize(ctx, arg2),
              );
        let* slots =
          ListUtil.map2_opt(
            ((j, slot1), slot2) => slot(i + j, slot1, slot2),
            List.mapi(slots1, ~f=(j, slot) => (j, slot)),
            slots2,
          );
        let* slots = Option.all(slots);
        let+ args = go(i + List.length(slots), args1, args2);
        [argument_group(slots), ...args];
      | ([], [_, ..._])
      | ([_, ..._], []) => None
      };
    go(0, call1.args, call2.args);
  };
  /* One unfolding at arbitrary arguments. Only a constructor guards
     the assumption below. In particular a loop cannot prove anything
     by referring straight back to itself. */
  let guarded = ty =>
    switch (term_of(ty)) {
    | Prod(_)
    | Sum(_)
    | Arrow(_)
    | List(_)
    | Poly(_)
    | Sig(_) => Some(ty)
    | _ => None
    };
  let owner_family = (spine: recursive_spine) => {
    let under = () => {
      let of_ = open_type(in_scope(ctx), ctx, spine);
      switch (resolve_entry(of_, spine.path)) {
      | Head(body) =>
        let+ body = guarded(body);
        entry_function(of_, key_of(spine.path), spine.head, body);
      | SameAs(_)
      | Circle(_) => None
      };
    };
    (take_path(spine.head, spine.path), spine.args, under);
  };
  /* In R(a)..F(b)..T the family being compared can be F. Hold the
     owner fixed and look under F's parameters. Keep each application
     in the key, so R(a)..F(_)..T and R(a)..F..T(_) cannot coincide. */
  let entry_family = (spine: recursive_spine, after) => {
    let fn = take_path(at_args(spine.head, spine.args), spine.path);
    let rec under = (ctx, ty, steps) =>
      switch (steps) {
      | [] => guarded(weak_head_normalize(ctx, ty))
      | [([], path), ...rest] => under(ctx, take_path(ty, path), rest)
      | [([arg, ...args], path), ...rest] =>
        switch (term_of(weak_head_normalize(ctx, ty))) {
        | TypAbs(tp, body)
            when
              List.length(TPat.binders_of(tp))
              == List.length(TypDeferral.slots(arg)) =>
          let (ctx, tp, body) = under_binder(ctx, tp, body);
          let+ body = under(ctx, body, [(args, path), ...rest]);
          temp(TypAbs(tp, body));
        | _ => None
        }
      };
    (
      entry_name(fn, after),
      List.concat_map(after, ~f=fst),
      () => under(ctx, by_definition(~self=spine.head, ctx, spine), after),
    );
  };
  /* `F(a) = (a, F([a]))` and `G(a) = (a, ([a], G([[a]])))`. Taking
     the recursive names to be one variable cannot show the bodies
     equal, and unfolding at Int never repeats an argument.

     Assume the functions agree at all arguments. Compare one unfolding
     under their parameters. A call on one side can still unfold further.
     Where both are called, even at larger arguments, [part_of_args]
     compares those arguments. Since both unfoldings start with a
     constructor, this proves equality at every finite depth. The same
     argument works in just one direction when one unfolding says less.
     Then only that direction can be used at the arguments, as for
     [by_definitions] above.

     As for any assumed pair, [settle_resting] withdraws the answers
     that depended on the assumption if the comparison fails. */
  let at_parameters = ((fn1, args1, under1), (fn2, args2, under2)) => {
    let arities = arities_of(args1);
    let place = List.length(assumed);
    let given = (_, h) =>
      switch (h) {
      | Family(l, r, args) =>
        List.equal(Int.equal, arities, args)
        && same_call(fn1, l)
        && same_call(fn2, r)
      | Instance(_) => false
      };
    let both = on => {
      ...is_first(fn1),
      on,
    };
    if (List.is_empty(arities)
        || !List.equal(Int.equal, arities, arities_of(args2))) {
      None;
    } else {
      switch (List.findi(assumed, ~f=given)) {
      | Some((i, _)) => Some(both(place - 1 - i))
      | None =>
        settle(
          hashes => At_parameters(hashes, arities),
          (fn1, fn2),
          () => {
            let* def1 = under1();
            let* def2 = under2();
            let before = known.resting;
            let met =
              meet_within(
                ~work,
                ~known,
                ~at_top=false,
                ~as_both,
                ~assumed=[Family(fn1, fn2, arities), ...assumed],
                ~growing,
                ~level=level + 1,
                ~bound,
                ctx,
                def1,
                def2,
              );
            let answer =
              switch (met) {
              | Some({ blocked: false, _ } as met) =>
                let on = met.on >= place ? on_nothing : met.on;
                if (is_both(met)) {
                  Some(both(on));
                } else if (met.left || met.right) {
                  Some({
                    ...met,
                    ty: met.left ? fn1 : fn2,
                    on,
                  });
                } else {
                  None;
                };
              | Some(_)
              | None => None
              };
            settle_resting(~before, ~place, answer);
            answer;
          },
        )
      };
    };
  };
  /* A definition that only meets the other can be used at the
     arguments where [holds_at] says so. For a projection, compare
     the entries themselves unless the whole definitions are equal. */
  let definitions = (call1: recursive_spine, call2: recursive_spine) => {
    let same_entry =
      equal_entry_key(key_of(call1.path), key_of(call2.path));
    if (same_entry && same(call1.head, call2.head)) {
      Some(is_first(call1.head));
    } else if (!known.by_definitions) {
      None;
    } else {
      let met =
        same_entry
          ? settle(
              hashes => By_definitions(hashes),
              (call1.head, call2.head),
              () => by_definitions(call1, call2),
            )
          : None;
      switch (met) {
      | Some({ blocked: false, _ } as fn)
          when List.is_empty(call1.path) || is_both(fn) =>
        Some(fn)
      | Some(_)
      | None =>
        let+ fn = at_parameters(owner_family(call1), owner_family(call2));
        {
          ...fn,
          ty: fn.left ? call1.head : call2.head,
        };
      };
    };
  };
  let of_calls = (call1: recursive_spine, call2: recursive_spine) =>
    switch (definitions(call1, call2)) {
    | Some(fn) =>
      switch (part_of_args(call1, call2)) {
      | Some(args) when holds_at(fn, call1.args, call2.args) =>
        let path = fn.right && !fn.left ? call2.path : call1.path;
        Some(whole(take_path(at_args(fn.ty, args), path)));
      | None when is_both(fn) =>
        /* Different arguments rule out a meet only if these are indeed
           two uses of the same function. */
        fn.on < on_nothing ? give_up() : None
      | Some(_)
      | None => through_recursion()
      }
    | None => through_recursion()
    };
  let is_call = ty => Option.is_some(recursive_instance(ty));
  /* A side as it is compared: the head it reduces to, and whether that rests on
     a projection from a type variable (reduce_head). */
  let side = (ty: t): (t, bool) =>
    switch (term_of(ty)) {
    /* As for an alias, a binder whose name is unused introduces no
       recursion. See the call under it before comparing two families
       at parameters, even as their arguments grow. */
    | Rec(tp, body) when !recurs(tp, body) => (body, false)
    | TypParamAp(_) when is_call(ty) => (ty, false)
    | Path(_)
    | ProdProjection(_)
    | TypParamAp(_) =>
      let (head, blocked) = reduce_head(ctx, ty);
      /* One that is stuck, its callee a type variable, is its own head, and so is
         an entry that is recursive. */
      (same(head, ty) ? ty : head, blocked);
    | Var(_)
    | Parens(_)
    | Projector(_)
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
    /* And so are its members. */
    | Sig(_)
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
    } else if (blocked1
               && blocked2
               && fast_equal(
                    with_entries_kept(ctx, ty1),
                    with_entries_kept(ctx, ty2),
                  )) {
      Some(first);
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
     of the first, then the members only the second has, then a hole for the
     kinds of members that both still allow.

     Every member is paired by its name before any two are compared, and then
     each is read on its own, with a sibling's definition for the sibling. So
     what a member's type says of a sibling does not depend on the order of the
     items, or on which pairs were compared before. */
  let of_signatures = (xs, ys): option(met) => {
    let items1 = ClosedSig.items(xs);
    let holes1 = Sig.holes(items1);
    let items2 = ClosedSig.items(ys);
    let holes2 = Sig.holes(items2);
    let read1 = resolved_items(~ctx, Closed(xs));
    let members1 = Sig.members(read1);
    let read2 = resolved_items(~ctx, Closed(ys));
    let members2 = Sig.members(read2);
    let lacks = members => List.filter(~f=m => !Sig.contains(members, m));
    let only1 = lacks(members2, members1);
    let only2 = lacks(members1, members2);
    if (!List.for_all(only1, ~f=Sig.covers_member(holes2))
        || !List.for_all(only2, ~f=Sig.covers_member(holes1))
        || known.labels_known
        && (!List.is_empty(only1) || !List.is_empty(only2))) {
      None;
    } else {
      /* A cast can rely on a shared hole only at agreeing arguments.
         These are explicit in `{let ?:a}`. A whole hole in `S(a)={?}`
         carries the arguments that a filling can depend on. */
      let shared = (a, b) =>
        if (!Id.equal(hole_site(a), hole_site(b))) {
          None;
        } else {
          switch (Sig.typ_of_item(a), Sig.typ_of_item(b)) {
          | (Some(t), Some(u)) =>
            let strict =
              switch (a.term) {
              | SigHole(_) => true
              | _ => false
              };
            let+ met =
              Option.filter(meet(ctx, t, u), ~f=m => !strict || is_both(m));
            note(met);
            let ty = met.ty;
            Sig.map_typ(_ => ty, a);
          | (None, None) => Some(a)
          | (None, Some(_))
          | (Some(_), None) => None
          };
        };
      let* hole =
        if (!known.labels_known) {
          Some(Sig.common_holes(holes1, holes2));
        } else {
          switch (
            List.map2(item_holes(read1), item_holes(read2), ~f=shared)
          ) {
          | Ok(items) => Option.all(items)
          | Unequal_lengths => None
          };
        };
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
        | Some(TypeAbstract(x, params)) =>
          switch (Sig.lookup(members2, TypeRoot(x))) {
          | Abstract(_, _, other)
              when List.length(params) != List.length(other) =>
            None
          | Manifest(_) => None
          | _ => Some((written, item, None))
          }
        | Some(TypeManifest(x, ty)) =>
          switch (Sig.lookup(members2, TypeRoot(x))) {
          | Abstract(_) => None
          | other => compared(ty, Sig.definition(other))
          }
        | _ =>
          switch (corresponding(members2, item)) {
          | None => Some((written, item, None))
          | Some((ty, other)) => compared(ty, other)
          }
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
                | (Invalid(_) | SigHole(_) | EmptyHole | MultiHole(_), _) =>
                  true
                }
              );
            let out =
              switch (met) {
              | None
                  when
                    Option.exists(
                      Sig.member_of_item(item),
                      ~f=
                        fun
                        | TypeAbstract(_) => true
                        | _ => false,
                    ) =>
                Some(written)
              | None => None
              | Some({ left: true, _ }) when same_before => Some(written)
              | Some({ ty, _ }) => Some(Sig.map_typ(_ => ty, item))
              };
            (same_after, out);
          },
        );
      let items = List.filter_opt(items);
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
  /* Rechecking can compare a recursive entry to its own erasure.
     It refines precisely those hidden leaves at every depth, even
     for a family whose arguments keep growing. */
  let meet_entry = (~flipped, entry, other) =>
    has_unknown(other) && fast_equal(erase_hidden(ctx, entry), other)
      ? Some(with_unknown(~flipped, ~bound, ctx, entry))
      : through_recursion();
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
            : Equality.syntactic.typ(ty1, ty2)
              && !(known.labels_known && has_hole_item(ty1)) => first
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
    /* A hidden path is already in head form. Compare binding sites,
       following second names of the owner but never its contents. */
    | (Path(Select(_, TypeStep, _)), Path(Select(_, TypeStep, _)))
        when
          same_path(
            ~same_type=
              (a, b) =>
                fast_equal(a, b)
                || Option.exists(meet(ctx, a, b), ~f=is_both),
            canonical_path(ctx, ty1),
            canonical_path(ctx, ty2),
          ) => first
    | _ when Option.is_some(owner_call(ty1)) =>
      meet_entry(~flipped=true, ty1, ty2)
    | _ when Option.is_some(owner_call(ty2)) =>
      meet_entry(~flipped=false, ty2, ty1)
    /* A sharing equation can name a hidden family either as A.F
       or by applying it to its formal parameters. Compare both bodies
       under the very same binders, at the declared arity. */
    | (TypAbs(tp, body), Path(Select(_, TypeStep, _)))
    | (Path(Select(_, TypeStep, _)), TypAbs(tp, body)) =>
      let left =
        switch (ty1.term) {
        | TypAbs(_) => true
        | _ => false
        };
      let path = left ? ty2 : ty1;
      let* (_, _, params) = hidden_path(ctx, path);
      let args = List.map(TPat.tyvars_of(tp), ~f=x => temp(Var(x)));
      let* () =
        Option.some_if(
          !List.is_empty(args) && List.length(args) == List.length(params),
          (),
        );
      let application = temp(TypParamAp(path, argument_group(args)));
      let+ met =
        left
          ? part_under(tp, body, application)
          : part_under(tp, application, body);
      whole(temp(TypAbs(tp, met)));
    /* A recursive application, including a recursive entry. */
    | (
        Path(Select(_)) | ProdProjection(_) | TypParamAp(_),
        Path(Select(_)) | ProdProjection(_) | TypParamAp(_),
      )
        when is_call(ty1) && is_call(ty2) =>
      switch (recursive_instance(ty1), recursive_instance(ty2)) {
      | (Some((call1, [])), Some((call2, []))) => of_calls(call1, call2)
      | (Some((call1, after1)), Some((call2, after2)))
          when known.by_definitions =>
        let family = (call, after) =>
          List.is_empty(after)
            ? owner_family(call) : entry_family(call, after);
        let ((_, args1, _) as a, (_, args2, _) as b) = (
          family(call1, after1),
          family(call2, after2),
        );
        /* An applied entry's arguments have the same equality as
           arguments to the enclosing family. In R..A(F(S)), F can be
           a sibling whose application reduces to S. Mere compatibility
           is not enough to assume the entries equal at these arguments. */
        let agree = (a, b) =>
          !(known.labels_known && (has_hole_item(a) || has_hole_item(b)))
          && (
            same_call(a, b)
            || (
              switch (meet(ctx, a, b)) {
              | Some(met) when is_both(met) =>
                note(met);
                true;
              | _ => false
              }
            )
          );
        switch (List.equal(agree, args1, args2) ? at_parameters(a, b) : None) {
        | Some(fn) when is_both(fn) =>
          note(fn);
          Some(whole(ty1));
        | _ => through_recursion()
        };
      | (Some(_), Some(_)) => through_recursion()
      | _ => assert(false)
      }
    | (Path(Select(_)) | ProdProjection(_), _) when is_call(ty1) =>
      through_recursion()
    | (_, Path(Select(_)) | ProdProjection(_)) when is_call(ty2) =>
      through_recursion()
    | (
        Unknown(_) | Parens(_) | Projector(_) | ProdProjection(_) | Path(_) |
        ProdExtension(_),
        _,
      )
    | (
        _,
        Unknown(_) | Parens(_) | Projector(_) | ProdProjection(_) | Path(_) |
        ProdExtension(_),
      ) =>
      /* None of these is a head to be compared. */
      None
    | (Var(n1), Var(n2)) when TyVar.equal(n1, n2) => first
    /* Tried only once on the way, or types in types would be compared twice at
       every step inwards. */
    | (Rec(_), Rec(_)) when at_top && known.by_definitions =>
      let* call1 = recursive_spine(ty1);
      let* call2 = recursive_spine(ty2);
      switch (by_definitions(call1, call2)) {
      | Some({ blocked: false, _ } as met) when holds_at(met, [], []) =>
        Some(whole(met.ty))
      | Some(_)
      | None => through_recursion()
      };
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
      let (entries1, entries2) =
        TupleEntry.(
          without_repeated_labels(entries1),
          without_repeated_labels(entries2),
        );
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
        let+ rev =
          List.fold2_exn(
            entries1,
            entries2,
            ~init=Some([]),
            ~f=(rev, e1, e2) => {
              let* rev = rev;
              let+ ty = part(TupleEntry.value(e1), TupleEntry.value(e2));
              [ty, ...rev];
            },
          );
        let tys = List.rev(rev);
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
    /* An application with a deferred slot is met as the type function it is
       (TypDeferral.expand), so no slot comes here. */
    | (Deferral, _) => None
    | (Sig(Closed(xs)), Sig(Closed(ys))) => of_signatures(xs, ys)
    | (Sig(Open(_)), _)
    | (_, Sig(Open(_))) => raise(Sig.OpenSignature)
    | (Sig(_), _) => None
    /* Signatures meet by their members read on their own, so a reference to a
       sibling meets only itself. */
    | (TypeMember(_), _) => None
    };
  is_unknown(ty1) || is_unknown(ty2)
    ? answer() : settle(hashes => Meet(hashes), (ty1, ty2), answer);
};

let found_meet =
    (~labels_known=false, ~keep_members=false, ctx: Ctx.t, ty1: t, ty2: t)
    : option(met) => {
  let find = (~by_definitions) => {
    let known = {
      keep_members,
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
        ~level=0,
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
/* Equality asks that the meet be both types. In particular this follows
   exactly the same recursive calls, projections and uses of arguments as
   precision. Identical syntax up to binder names needs no reduction. */
let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool =>
  fast_equal(a, b) || Option.exists(found_meet(ctx, a, b), ~f=is_both);

let combine =
    (~labels_known=?, ~keep_members=false, ctx: Ctx.t, ty1: t, ty2: t)
    : option(t) =>
  switch (found_meet(~labels_known?, ~keep_members, ctx, ty1, ty2)) {
  | None => None
  | Some({ ty, _ }) =>
    /* Only a type built by the comparison can contain its private
       projections. A returned operand needs no traversal. */
    Some(
      phys_equal(ty, ty1) || phys_equal(ty, ty2)
        ? ty : without_positions(ctx, ty),
    )
  };

let meet = (~labels_known=?, ctx, a, b) =>
  combine(~labels_known?, ctx, a, b);

let refine_member = (ctx, declared, checked) =>
  combine(~labels_known=true, ~keep_members=true, ctx, declared, checked)
  |> Option.value(~default=declared);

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
        | Some(Internal | Erased(_) | Hole(_))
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

/* A constructor's arguments are those of the family that declares it.
   Leave that family abstract, including where it has a different name
   or has already been expanded (e.g. a payload of an unrolling). */
let unfold_to_family = (ctx, ~owner as name, ty) => {
  let definition = lazy(weak_head_normalize(ctx, name));
  let forms =
    for_family(fn =>
      equal_up_to_aliases(ctx, fn, Lazy.force(definition)) ? name : fn
    );
  let scope =
    switch (name.term) {
    | Var(owner) => bind_apart(ctx, TPat.temp(Var(owner)))
    /* A path has no binder to shadow. The family hook above also
       catches its definition at an alias or under a payload arrow. */
    | _ => ctx
    };
  Option.value(unfold_recursive(~forms, scope, ty), ~default=ty);
};
let unfold_sum = (~forms=?, ctx, ty) =>
  switch (unfold_recursive(~forms?, ctx, ty)) {
  | Some({ term: Unknown(Hole(MultiHole([Typ(held)]))), _ }) =>
    unfold_recursive(~forms?, ctx, held)
  /* Only unknown_with_constructors holds another type. */
  | other => other
  };

/* Look for a family on the way to the head, before applying it
   consumes its parameters. Use the same reductions and bounds as
   get_sum_constructors, including for deferred and recursive families. */
let find_family = (ctx, ty, ~f) => {
  let found = ref(None);
  let forms =
    for_family(fn => {
      /* Looking up a recursive entry passes through an open family
         over the entry's temporary self and parameters. Only a family
         closed back in the calling scope can declare the constructor. */
      if (Option.is_none(found^)
          && List.for_all(free_vars(fn), ~f=is_bound(ctx))) {
        found := f(fn);
      };
      fn;
    });
  ignore(unfold_sum(~forms, ctx, ty));
  found^;
};
let unfold_recursive = (ctx, ty) => unfold_recursive(ctx, ty);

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
let get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) => {
  let unfolded = unfold_sum(ctx, ty);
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
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => None
    }
  );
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => false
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
  | Path(Call(t1, t2))
  | TypParamAp(t1, t2) =>
    /* A single tuple argument has its own parentheses, `T((a, b))`, and several
       arguments have none, `T(a, b)`. */
    print_head(t1) ++ "(" ++ print_written(t2) ++ ")"
  | TypTuple(ts) => String.concat(~sep=", ", List.map(~f=print_written, ts))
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

let shared_names = (ctx: Ctx.t, ~met: t, a: t, b: t): t => {
  /* As in meet, comparing the normal forms may have introduced
     projections by position. They are not names a program can use. */
  let named = shared_names_with(~args=TypWalk.visits(), ctx, ~met, a, b);
  phys_equal(named, met) ? met : without_positions(ctx, named);
};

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
  /* A tagged view has already written its projections. Its static
     counterpart still has the selection that opened to a type. */
  let printed = t => term_of(WrittenNames.projection(t));
  switch (printed(ty), printed(ty')) {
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
  | (TypeMember(r1), TypeMember(r2)) when Grammar.equal_member_ref(r1, r2) =>
    []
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
  | (Path(Literal(a)), Path(Literal(b))) when Atom.equal(a, b) => []
  | (Path(Call(t1a, t1b)), Path(Call(t2a, t2b)))
  | (Path(Instantiate(t1a, t1b)), Path(Instantiate(t2a, t2b)))
  | (Path(Narrow(t1a, t1b)), Path(Narrow(t2a, t2b)))
  | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
    diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
  /* A type of another form differs as a whole. */
  | (TypParamAp(_), _) => get_ids()
  | (TypTuple(tys1), TypTuple(tys2))
      when List.length(tys1) == List.length(tys2) =>
    List.map2_exn(tys1, tys2, ~f=diff(~ctx?)) |> List.concat
  /* A type of another form, or a tuple of another width, differs as a whole. */
  | (TypTuple(_), _) => get_ids()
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
  | (Path(Select(t1, TypeStep, l1)), Path(Select(t2, TypeStep, l2)))
  | (Path(Select(t1, ModuleStep, l1)), Path(Select(t2, ModuleStep, l2)))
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
  | (Path(_), _)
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
  | (Sig(before), Sig(after)) =>
    /* Pair repeated members in order within their namespace. A type
       can change from hidden to defined or back at the same slot. */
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
    let known = Index.create(8);
    List.iter(
      List.rev(Sig.members(Sig.items(before))),
      ~f=m => {
        let (key, shown) = field(m);
        Index.add(known, key, shown);
      },
    );
    List.concat_map(Sig.items(after), ~f=item =>
      switch (Sig.member_of_item(item)) {
      | None => []
      | Some(member) =>
        let (key, shown) = field(member);
        let previous = Index.find_opt(known, key);
        Index.remove(known, key);
        switch (previous, shown) {
        | (Some(`Defined(ty)), `Defined(t)) => diff(~ctx?, ty, t)
        | (Some(`Hidden(n)), `Hidden(m)) when n == m => []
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
