/* Build and inspect written types, their labels and annotations. */

open Util;
open OptUtil.Syntax;

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Atom(Atom.cls)
  | DynamicType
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

let fresh_atom: Atom.cls => t = cls => fresh(Atom(cls));
let temp: term => t = term =>
  Grammar.typ({
    term,
    annotation: IdTagged.IdTag.temp(),
  });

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
        called: exp.annotation.called,
      },
    }
    |> continue;
  /* One object stays one object, wherever the type holds it, and whenever.
     VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let f_typ =
    Grammar.map_written((continue, ty) =>
      ObjectTable.find_or_add(table, ty, () => f(continue, ty))
    );
  ty =>
    map_term(
      ~f_exp=f,
      ~f_pat=f,
      ~f_typ,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_hyp=f,
      /* A label hole's site, like that of a signature hole, is part
         of the type that a cast compares. */
      ~f_label=
        (continue, l) =>
          switch (Label.status(l)) {
          | UnknownLabel => continue(l)
          | _ => f(continue, l)
          },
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
      ~f_typ=TypWalk.once(Grammar.map_written(f)),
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
    let node' = Grammar.typ(made_distinct(Grammar.written(node)));
    switch (written_term(node)) {
    | Prod(_) =>
      let outer = products^;
      products := [(ids(node), ids(node')), ...outer];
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
  | Unknown(Dynamic) => DynamicType
  | Unknown(SynSwitch) => SynSwitch
  | Unknown(Erased(_) | Internal | Infer(_)) => Internal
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
  | DynamicType => "Dynamic Type"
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

let rec written_arrow = (typ: t) =>
  switch (written_term(typ)) {
  | Parens(ty)
  | Projector(_, ty) => written_arrow(ty)
  | Arrow(_) => true
  | _ => false
  };

/* Whether the type is itself a signature (not looking through parens). */
let written_sig = (typ: t): bool =>
  switch (written_term(typ)) {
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

let written_void = (typ: t) =>
  switch (written_term(typ)) {
  | Sum(ctrs) => ConstructorMap.is_empty(ctrs)
  | Rec(_, body) =>
    switch (written_term(body)) {
    | Sum(ctrs) => ConstructorMap.is_empty(ctrs)
    | _ => false
    }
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

/* An explicit dynamic annotation answers a hole. Keeps_meet in Compare
   keeps that answer when a meet reuses a whole type. */
let meet_type_provenance =
    (p1: TermBase.type_provenance, p2: TermBase.type_provenance)
    : TermBase.type_provenance =>
  switch (p1, p2) {
  | (Infer(_) as sought, _)
  | (_, Infer(_) as sought) => sought
  | (Dynamic, _)
  | (_, Dynamic) => Dynamic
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
  switch (written_term(ty)) {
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
  | Unknown(Dynamic) => Some(TyVar.of_written(BaseAtom.dynamic_token))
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
        let (term, wrap) = unwrap_written(ty);
        switch (term) {
        | Path(Select(_)) =>
          TypWalk.map_value_path(
            ~written=true,
            ~in_type=below(scope),
            (go, p) => {
              let (term, rewrap) = unwrap_written(p);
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
let written_tuple = (ty: t): tuple_type =>
  switch (written_term(ty)) {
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
    (
      ~claim=TupleEntry.term_claim,
      ~label_is_marked: bool,
      ty: TupleEntry.t(t),
      entry: TupleEntry.t('e),
    )
    : bool =>
  label_is_marked
    ? Option.is_none(match_tup_label(ty))
    : TupleEntry.may_line_up(label_claim(ty), claim(entry));

let align_entries =
    (tys: list(TupleEntry.t(t)), entries: list(TupleEntry.t('e)))
    : list(TupleEntry.t('e)) => {
  let source = TupleEntry.Literal(entries);
  let infer =
    TupleEntry.may_add_labels(source)
    && !List.exists(entries, ~f=TupleEntry.label_unknown);
  switch (
    TupleEntry.arrange(
      ~place=label_claim,
      ~entry=TupleEntry.claim_at(source),
      tys,
      entries,
    )
    |> List.map2(tys, ~f=(ty, entry) =>
         infer ? TupleEntry.with_inferred_label(ty, entry) : entry
       )
  ) {
  | Ok(entries) => entries
  | Unequal_lengths => entries
  };
};

/* The ids ty's statics info is stored under: a product also owns its
   entries' `=` tiles */
let info_ids = (ty: t): list(Id.t) =>
  switch (written_term(ty)) {
  | Prod(entries) => ids(ty) @ TupleEntry.eq_ids(entries)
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
  | Sig(_) => ids(ty)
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
  switch (IdTagged.names(ty), written_term(ty)) {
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
      switch (written_term(mapped)) {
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

let has_label_hole: t => bool =
  somewhere(ty =>
    switch (written_term(ty)) {
    | Prod(entries) => List.exists(entries, ~f=TupleEntry.label_unknown)
    /* No other form has labels of its own. */
    | _ => false
    }
  );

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
    switch (written_term(ty)) {
    | Sig(Open(_)) => true
    /* No other form is one. */
    | _ => false
    }
  );

let is_dynamic: TermBase.type_provenance => bool =
  fun
  | Dynamic => true
  | Internal
  | Erased(_)
  | Hole(_)
  | SynSwitch
  | Infer(_) => false;

/* A signature hole could declare anything. An item written without a type
   has the type `?`. */
let contains_unknown = include_dynamic =>
  somewhere(ty =>
    switch (written_term(ty)) {
    | Unknown(p) => include_dynamic || !is_dynamic(p)
    | Sig(s) =>
      List.exists(Sig.items(s), ~f=item =>
        Sig.is_hole(item) || Sig.has_unknown_type(item)
      )
    /* No other form holds one but in its parts. */
    | _ => false
    }
  );

let is_open =
  somewhere(~in_names=true, ty =>
    switch (written_term(ty)) {
    | Unknown(Infer(_)) => true
    /* Any other form holds one only in its parts. */
    | _ => false
    }
  );

/* Change references, including those in the arguments of remembered names.
   As in Typ.subst a shared part of a type stays shared. */
let replace_open = (f, ty) => {
  let visits = TypWalk.visits_keeping(~after=0);
  let rec go = ty =>
    !is_open(ty)
      ? ty
      : TypWalk.visit(visits, ty, () =>
          switch (written_term(ty)) {
          | Unknown(Infer(id, path)) => f(id, path)
          /* This is a substitution on syntax. No other node is a reference. */
          | _ => TypWalk.map_parts(go, map_names(~f=go, ty))
          }
        );
  go(ty);
};

let has_unknown = contains_unknown(true);
let has_hole = contains_unknown(false);

let has_hole_item =
  somewhere(ty =>
    switch (written_term(ty)) {
    | Sig(s) => Sig.has_hole_item(Sig.items(s))
    /* Any other form has one only in its parts. */
    | _ => false
    }
  );

let has_cast_hole = ty => has_hole_item(ty) || has_label_hole(ty);

/* Two occurrences of one label or signature hole have the same possible
   fillings. Two separately written holes can be filled independently.
   Only casts need to distinguish the sites. Their memoized comparisons
   must make the same distinction, even inside another type. */
let item_holes = items => List.filter(items, ~f=Sig.is_hole);

let hash_for_cast = {
  let table = ObjectTable.create();
  let rec go = (ty: t) =>
    !has_cast_hole(ty)
      ? TypHash.hash(ty)
      : ObjectTable.find_or_add(
          table,
          ty,
          () => {
            let* h = TypHash.hash(ty);
            let sites =
              switch (written_term(ty)) {
              | Prod(es) =>
                List.filter_map(es, ~f=e =>
                  switch (e) {
                  | Labeled(_, l, _) when TupleEntry.label_unknown(e) =>
                    Some(
                      TypHash.of_string(
                        Id.to_string(IdTagged.hole_site(l)),
                      ),
                    )
                  | _ => None
                  }
                )
              | Sig(s) =>
                List.map(item_holes(Sig.items(s)), ~f=item =>
                  TypHash.of_string(Id.to_string(IdTagged.hole_site(item)))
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
      switch (written_term(ty)) {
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

let written_any_module = (ty: t): bool =>
  switch (written_term(strip_wrappers(ty))) {
  | Sig(s) =>
    let items = Sig.items(s);
    !List.is_empty(items) && List.for_all(items, ~f=Sig.is_whole_hole);
  /* No other type is one of modules only. */
  | _ => false
  };

let knows_a_module =
  somewhere(ty =>
    switch (written_term(ty)) {
    | Sig(_) => !written_any_module(ty)
    /* Any other form has one only in its parts. */
    | _ => false
    }
  );
