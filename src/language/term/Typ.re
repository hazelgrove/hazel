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
  /* `_` in a type application's argument slot, `T(String, _)`; like
     Constructor, a cls of ExplicitNonlabel by its position */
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
        called: IdTagged.called(exp),
      },
    }
    |> continue;
  /* One object stays one object, wherever the type holds it, and whenever.
     VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let f_typ = (continue, ty) =>
    ObjectTable.find_or_add(table, ty, () => f(continue, ty));
  ty => map_term(~f_exp=f, ~f_pat=f, ~f_typ, ~f_tpat=f, ~f_rul=f, ty);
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
  | Sig => "Signature type"
  | TypeMember => "Type member";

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
  | Label(_)
  | ExplicitNonlabel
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
  | TupLabel(_)
  | Arrow(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_) => false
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
  | Sig(_)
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
  | Sig(_)
  | TypeMember(_) => None
  };
};

/* Whether a type in a label's place is one: a name or a hole */
let rec is_label_form = (ty: t): bool =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => is_label_form(ty)
  | Label(_)
  | Unknown(_) => true
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => false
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
  | Sig(_)
  | TypeMember(_) => None
  };
let match_tup_label = ty => {
  switch (match_tup_optional_label(ty)) {
  | Some((Some(name), t')) => Some((name, t'))
  | _ => None
  };
};

let ill_kinded = (at_unknown_args: t): t =>
  Unknown(Hole(MultiHole([Typ(at_unknown_args)]))) |> temp;

let parts = TypWalk.parts;
let somewhere = TypWalk.somewhere;
let free_vars = TypWalk.free_vars;
let mentioned_vars = TypWalk.mentioned_vars;
let shown_vars = TypWalk.shown_vars;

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

/* The items of a signature as written, each with what it declares. The first
   item of a name and kind is the member: a later one declares nothing, so the
   name goes on meaning the first. */
let declarations =
    (items: list(Sig.t)): list((Sig.t, option((string, TyVar.t)))) => {
  List.folding_map(
    items,
    ~init=[],
    ~f=(declared, item) => {
      let same = ((is_type', written')) =>
        Option.exists(Sig.declared_by(item), ~f=((written, _)) =>
          Bool.equal(Sig.is_type(item), is_type')
          && String.equal(written, written')
        );
      switch (Sig.declared_by(item)) {
      | Some((written, _) as declares) when !List.exists(declared, ~f=same) => (
          [(Sig.is_type(item), written), ...declared],
          (item, Some(declares)),
        )
      | Some(_)
      | None => (declared, (item, None))
      };
    },
  );
};

/* [ty], called [names] first of all, and then what it was called already. */
let also_called = (names: list(IdTagged.IdTag.called), ty: t): t =>
  switch (names) {
  | [] => ty
  | [_, ..._] => IdTagged.with_called(names @ IdTagged.called(ty), ty)
  };

/* What [ty] was written by before it was written out: an application of a type
   with names is that of each name. */
let rec earlier_names = (ty: t): list(IdTagged.IdTag.called) =>
  IdTagged.called(ty)
  @ (
    switch (term_of(ty)) {
    | TypParamAp(fn, arg) when List.is_empty(IdTagged.called(ty)) =>
      List.map(earlier_names(fn), ~f=({ args, _ } as called) =>
        {
          ...called,
          args: args @ [arg],
        }
      )
    /* No other form is made of what a name stands for in part. */
    | _ => []
    }
  );

/* The names it was written by that a signature hides. */
let hidden_names = (ty: t): list(IdTagged.IdTag.called) =>
  List.filter(earlier_names(ty), ~f=({ of_, _ }) =>
    switch (of_) {
    | Hidden
    | PartOfHidden => true
    | Known => false
    }
  );

let hidden_as = (name: t, def: t): t => {
  let def = strip_wrappers(def);
  also_called(
    [
      {
        name,
        args: [],
        of_: Hidden,
      },
    ],
    def,
  );
};

let as_hidden_as = (~from: t, ty: t): t =>
  IdTagged.is_called_hidden(ty) ? ty : also_called(hidden_names(from), ty);

let has_hidden_name: t => bool = somewhere(IdTagged.is_called_hidden);

let hide_name = (x: TyVar.t, ty: t): t => {
  let is_named = ({ name, of_, _ }: IdTagged.IdTag.called) =>
    switch (term_of(name), of_) {
    | (Var(y), Known) => TyVar.equal(x, y)
    /* A name of a member of another module, or hidden already. */
    | _ => false
    };
  let hide = (called: IdTagged.IdTag.called) =>
    is_named(called)
      ? {
        ...called,
        name: Var(TyVar.of_written(TyVar.written(x))) |> temp,
        of_: Hidden,
      }
      : called;
  map_term(
    ~f_typ=
      TypWalk.once((continue, ty) => {
        let called = IdTagged.called(ty);
        let ty = continue(ty);
        List.exists(called, ~f=is_named)
          ? IdTagged.with_called(List.map(called, ~f=hide), ty) : ty;
      }),
    ty,
  );
};

let not_hidden = (ty: t): t =>
  IdTagged.with_called(
    List.filter(IdTagged.called(ty), ~f=({ of_, _ }: IdTagged.IdTag.called) =>
      switch (of_) {
      | Known => true
      | Hidden
      | PartOfHidden => false
      }
    ),
    ty,
  );

/* [ty], a head normal form, with its parts marked if it is hidden. */
let with_hidden_parts: t => t = {
  let table = ObjectTable.create();
  let marked = (whole: IdTagged.IdTag.called) =>
    map_term(~f_typ=(continue, part) =>
      switch (term_of(part)) {
      /* Its label is no type. */
      | TupLabel(_) => continue(part)
      | Label(_)
      | ExplicitNonlabel => part
      /* Any other part of the type is a type. */
      | _ =>
        IdTagged.is_called_hidden(part)
          ? part
          : also_called(
              [
                {
                  ...whole,
                  of_: PartOfHidden,
                },
              ],
              part,
            )
      }
    );
  ty =>
    switch (hidden_names(ty), term_of(ty)) {
    /* What a recursive type or a type function has in it is the type again,
       unfolded or applied. */
    | ([], _)
    | (_, Rec(_) | TypAbs(_)) => ty
    | ([whole, ..._], _) =>
      ObjectTable.find_or_add(table, ty, () =>
        map_term(
          ~f_typ=
            (continue, ty') =>
              phys_equal(ty', ty) ? continue(ty') : marked(whole, ty'),
          ty,
        )
      )
    };
};

/* [ty] without the names that it and its parts were written by. */
let nameless: t => t = {
  let table = ObjectTable.create();
  let f_typ = (continue, ty) =>
    ObjectTable.find_or_add(table, ty, () =>
      continue(
        List.is_empty(IdTagged.called(ty))
          ? ty : IdTagged.with_called([], ty),
      )
    );
  ty => map_term(~f_typ, ty);
};

/* A hole item could declare anything, and an item without a type is of any. */
let has_unknown =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Unknown(_) => true
    | Sig(s) =>
      List.exists(ClosedSig.items(Sig.closed(s)), ~f=(item: Sig.t) =>
        switch (Sig.member_of_item(item)) {
        | Some(Val(_, { term: Unknown(_), _ })) => true
        | Some(Val(_) | TypeManifest(_) | TypeAbstract(_)) => false
        | None => Sig.is_hole(item)
        }
      )
    /* No other form is unknown itself. */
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
  somewhere(ty =>
    switch (term_of(ty)) {
    | TypeMember(_) => true
    /* Only that leaf refers to a member. */
    | _ => false
    }
  );

/* What [ty] is projected from, itself if it is no projection, and the labels. */
let rec projected_from_labels = (~labels=[], ty: t): (t, list(string)) =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => projected_from_labels(~labels, ty)
  | ProdProjection(ty, { term: Label(label), _ }) =>
    projected_from_labels(~labels=[label, ...labels], ty)
  /* No other form is a projection. */
  | _ => (ty, labels)
  };

/* [ty], the type of an item of a signature, with [f] of each reference in it to
   a member of that signature, or, by [out] more, of one further out, in its
   place: of its `TypeMember` leaves, those that lead out of all the signatures
   inside [ty]. A projection from such a leaf, by the labels, is [f_projected] of
   the whole if that is given. */
let rec map_refs_out =
        (
          ~up=0,
          ~f: (~out: int, list(string), t) => t,
          ~f_projected:
             option(
               (~out: int, list(string), ~labels: list(string), t) => t,
             )=?,
          ty: t,
        )
        : t =>
  if (!has_member_ref(ty)) {
    ty;
  } else {
    map_term(
      ~f_typ=
        (continue, ty) => {
          let (term, rewrap) = unwrap(ty);
          switch (term) {
          | TypeMember({ up: out, path }) =>
            out >= up ? f(~out=out - up, path, ty) : ty
          | ProdProjection(_) =>
            switch (projected_from_labels(ty), f_projected) {
            | (
                ({ term: TypeMember({ up: out, path }), _ }, labels),
                Some(f),
              )
                when out >= up =>
              f(~out=out - up, path, ~labels, ty)
            /* It is from something else, or asked of the leaf only. */
            | _ => continue(ty)
            }
          | Sig(Closed(items)) =>
            Sig(
              Closed(
                ClosedSig.map(
                  Sig.map_typ(map_refs_out(~up=up + 1, ~f, ~f_projected?)),
                  items,
                ),
              ),
            )
            |> rewrap
          | ProofOf(_) => ty
          | Sig(Open(_))
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | ExplicitNonlabel
          | Label(_)
          | Var(_)
          | Parens(_)
          | Projector(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | TupLabel(_)
          | Rec(_)
          | Poly(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | ProdExtension(_) => continue(ty)
          };
        },
      ty,
    );
  };

/* Of the references to members of that signature, and no further. */
let map_member_refs = (~f: (list(string), t) => t): (t => t) =>
  map_refs_out(~f=(~out, path, ty) => out == 0 ? f(path, ty) : ty);

/* [ty], the type of an item of a signature, as it is read inside [by] more
   signatures. */
let further_in = (~by: int): (t => t) =>
  map_refs_out(~f=(~out, path, ty) => {
    let (_, rewrap) = unwrap(ty);
    TypeMember({
      up: out + by,
      path,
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
       many places becomes one, in as many. An argument is in the names of a type
       and in the type as well. */
    let visits = TypWalk.visits();
    let rec go = (ty: t): t =>
      TypWalk.visit(visits, ty, () =>
        switch (IdTagged.called(ty)) {
        | [] => within(ty)
        | [_, ..._]
            when !List.mem(mentioned_vars(ty), str, ~equal=TyVar.equal) => ty
        | [_, ..._] as names =>
          let names =
            List.map(names, ~f=({ args, _ } as called) =>
              {
                ...called,
                args: List.map(args, ~f=go),
              }
            );
          switch (term_of(ty)) {
          | Var(y) when TyVar.equal(str, y) => also_called(names, s)
          | _ => IdTagged.with_called(names, within(ty))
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
      | ExplicitNonlabel => ExplicitNonlabel |> rewrap
      | Unknown(Hole(MultiHole([Typ(ty)]))) =>
        Unknown(Hole(MultiHole([Typ(go(ty))]))) |> rewrap
      | Unknown(prov) => Unknown(prov) |> rewrap
      | Arrow(ty1, ty2) => Arrow(go(ty1), go(ty2)) |> rewrap
      | TypParamAp(ty1, ty2) => TypParamAp(go(ty1), go(ty2)) |> rewrap
      | TypTuple(ts) => TypTuple(List.map(~f=go, ts)) |> rewrap
      | Prod(tys) => Prod(List.map(~f=go, tys)) |> rewrap
      | TupLabel(label, ty) => TupLabel(label, go(ty)) |> rewrap
      | Sum(sm) => Sum(ConstructorMap.map(Option.map(~f=go), sm)) |> rewrap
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
      | ProdProjection(t1, t2) => ProdProjection(go(t1), go(t2)) |> rewrap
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
    ProdProjection(ty, Label(label) |> temp) |> temp
  );

let member_as_written = ({ path, _ }: Grammar.member_ref): t =>
  switch (path) {
  | [root, ...path] => project(Var(TyVar.of_written(root)) |> temp, path)
  | [] => Unknown(Internal) |> temp
  };

/* The variable a path (`I.T`) is projected from, and its labels. */
let path_labels = (ty: t): option((TyVar.t, list(string))) =>
  switch (projected_from_labels(ty)) {
  | ({ term: Var(x), _ }, labels) => Some((x, labels))
  /* No other form is a path. */
  | _ => None
  };

/* [ty], the type of an item of a signature, with each path that is a member of
   that signature made a reference to the member by where it is. [place] gives
   the labels that lead to the member from the signature, and None for any other
   path. Inside a signature in [ty] the member is as many signatures further
   out. */
let rec to_member_refs_from =
        (
          ~up: int,
          ~place: (TyVar.t, list(string)) => option(list(string)),
          ty: t,
        )
        : t => {
  let go = to_member_refs_from(~up, ~place);
  let reference = (ty: t): option(t) => {
    let (_, rewrap) = unwrap(ty);
    Option.bind(path_labels(ty), ~f=((x, labels)) =>
      place(x, labels)
      |> Option.map(~f=path =>
           TypeMember({
             up,
             path,
           })
           |> rewrap
         )
    );
  };
  map_term(
    ~f_typ=
      (continue, ty) => {
        let (term, rewrap) = unwrap(ty);
        switch (term) {
        | Var(_)
        | ProdProjection(_) =>
          switch (reference(ty)) {
          | Some(ty) => ty
          | None => continue(ty)
          }
        | Sig(Closed(items)) =>
          Sig(
            Closed(
              ClosedSig.map(
                Sig.map_typ(to_member_refs_from(~up=up + 1, ~place)),
                items,
              ),
            ),
          )
          |> rewrap
        /* A constructor is no type variable, though map_term walks it as
           one. */
        | Sum(sm) => Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
        | ProofOf(_) => ty
        | Sig(Open(_))
        | TypeMember(_)
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | ExplicitNonlabel
        | Label(_)
        | Parens(_)
        | List(_)
        | Projector(_)
        | Arrow(_)
        | Prod(_)
        | TupLabel(_)
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | ProdExtension(_) => continue(ty)
        };
      },
    ty,
  );
};

type sibling = {
  name: TyVar.t,
  label: string,
  is_type: bool,
};

/* [ty] with each mention of a member in [siblings] made a reference to it: the
   type `T` is `this.T`, and the path `I.T`, projected from the module `I`,
   `this.I.T`. A projection from a type stays one, from the reference `this.S`:
   the signature can have a module of that name too. */
let to_member_refs = (~siblings: list(sibling), ty: t): t =>
  List.is_empty(siblings)
    ? ty
    : to_member_refs_from(
        ~up=0,
        ~place=
          (x, labels) =>
            List.find(siblings, ~f=({ name, is_type, _ }) =>
              TyVar.equal(name, x)
              && Bool.equal(is_type, List.is_empty(labels))
            )
            |> Option.map(~f=({ label, _ }) => [label, ...labels]),
        ty,
      );

/* Whether [item] declares the member that a reference with this path starts at:
   the type, or the module that a longer path leads through. All that looks for
   what a reference means asks this, and the order of the items says nothing. */
let declares_start = (path: list(string), item: Sig.t): bool =>
  switch (path, Sig.member_of_item(item)) {
  | ([label], Some(TypeManifest(x, _) | TypeAbstract(x, _)))
  | ([label, _, ..._], Some(Val(x, _))) => String.equal(label, x)
  | (_, Some(TypeManifest(_) | TypeAbstract(_) | Val(_)) | None) => false
  };

/* A path to a member of a signature, with the parameters of the type hidden
   there. */
type hidden_member = {
  path: list(string),
  params: list(TPat.t),
};

/* A signature around the item being read. Its members are looked up by name, each
   read once and when it is asked for: they can refer to each other in any order,
   and two modules each to a type of the other. */
type scope = {
  items: list(Sig.t),
  self: option(t),
  hidden: hidden_member => t,
  /* The definitions read, None while one is being read. */
  definitions: Hashtbl.t(string, option(t)),
  modules: Hashtbl.t(string, scope),
};

let scope_of = (~self=?, ~hidden, s: Grammar.signature(IdTagged.IdTag.t)) => {
  items: ClosedSig.items(Sig.closed(s)),
  self,
  hidden,
  definitions: Hashtbl.create((module String)),
  modules: Hashtbl.create((module String)),
};

/* A closed signature's items, each read on its own: a reference to a sibling
   (`this.T`, `this.I.T`) is replaced by what it refers to, the member's
   definition or, given the module path [self] the signature is read through, the
   member of that path (`self.T`, `self.I.T`). The order of the items does not
   matter.

   A type the signature hides has no definition: [hidden] says what a reference
   to one is read as, by default unknown. [signature] is the one a type stands
   for, asked where a sub-module's signature goes by a name (`module I : S`),
   which may hide a type. */
let read_items =
    (
      ~self: option(t)=?,
      ~hidden: hidden_member => t=_ => Unknown(Internal) |> temp,
      ~signature: t => option(Grammar.signature(IdTagged.IdTag.t))=_ => None,
      s: Grammar.signature(IdTagged.IdTag.t),
    )
    : list(Sig.t) => {
  /* [scopes]: the signatures around [ty], the innermost first. */
  let rec read = (scopes: list(scope), ty: t): t =>
    map_refs_out(
      ~f=
        (~out, path, ty) =>
          switch (List.drop(scopes, out)) {
          /* It is to a signature further out than those read. */
          | [] => ty
          | [{ self: Some(self), _ }, ..._] => project(self, path)
          /* A path to nothing is unknown, as any is. */
          | [here, ...around] =>
            member_of(here, around, path)
            |> Option.value(~default=Unknown(Internal) |> temp)
          },
      ~f_projected=
        (~out, path, ~labels, ty) =>
          switch (List.drop(scopes, out)) {
          | [] => ty
          /* `self.S.T` would be read as from a module `S`, if there is one. */
          | [{ self: Some(self), items, _ }, ..._]
              when !List.exists(items, ~f=declares_start(path @ labels)) =>
            project(self, path @ labels)
          /* A signature alone is no module, so what it hides has no path. */
          | [here, ...around] =>
            member_of(here, around, path)
            |> Option.value_map(
                 ~default=Unknown(Internal) |> temp,
                 ~f=
                   through(
                     ~hidden=_ => Unknown(Internal) |> temp,
                     _,
                     labels,
                   ),
               )
          },
      ty,
    )
  and definition_of = (here: scope, around, name, def: t): option(t) =>
    switch (Hashtbl.find(here.definitions, name)) {
    | Some(found) => found
    | None =>
      Hashtbl.set(here.definitions, ~key=name, ~data=None);
      let def = Some(read([here, ...around], def));
      Hashtbl.set(here.definitions, ~key=name, ~data=def);
      def;
    }
  /* What [path] leads to from the signature [here]. */
  and member_of = (here: scope, around, path): option(t) =>
    switch (
      List.find(here.items, ~f=declares_start(path))
      |> Option.bind(~f=Sig.member_of_item)
    ) {
    | None => None
    | Some(TypeManifest(name, def)) =>
      definition_of(here, around, name, def)
    | Some(TypeAbstract(_, params)) =>
      Some(
        here.hidden({
          path,
          params,
        }),
      )
    | Some(Val(name, ty)) =>
      let rest = List.drop(path, 1);
      let hidden = ({ path, params }) =>
        here.hidden({
          path: [name, ...path],
          params,
        });
      switch (term_of(strip_wrappers(ty))) {
      /* As it is written: only the member asked for is read. */
      | Sig(Closed(_) as s) =>
        let module_ =
          Hashtbl.find_or_add(here.modules, name, ~default=() =>
            scope_of(~hidden, s)
          );
        switch (member_of(module_, [here, ...around], rest)) {
        | Some(ty) => Some(ty)
        | None => Some(project(read([here, ...around], ty), rest))
        };
      | _ => Some(through(~hidden, read([here, ...around], ty), rest))
      };
    }
  /* What [path] leads to from [ty], read already. */
  and through = (~hidden, ty: t, path): t => {
    let found =
      switch (term_of(strip_wrappers(ty))) {
      | Sig(Closed(_) as s) => member_of(scope_of(~hidden, s), [], path)
      /* The signature goes by a name, `module I : S`, and is read by it
         where it hides nothing, or the path is into a tuple type. */
      | _ =>
        let hides = ref(false);
        let hidden = member => {
          hides := true;
          hidden(member);
        };
        signature(ty)
        |> Option.bind(~f=s => member_of(scope_of(~hidden, s), [], path))
        |> Option.filter(~f=_ => hides^);
      };
    Option.value(found, ~default=project(ty, path));
  };
  let here = scope_of(~self?, ~hidden, s);
  List.map(here.items, ~f=item =>
    switch (Sig.member_of_item(item)) {
    /* The object that references to it are read as. */
    | Some(TypeManifest(name, def)) when Option.is_none(self) =>
      Sig.map_typ(
        ty =>
          phys_equal(ty, def)
            ? definition_of(here, [], name, def) |> Option.value(~default=ty)
            : read([here], ty),
        item,
      )
    | Some(TypeManifest(_) | TypeAbstract(_) | Val(_))
    | None => Sig.map_typ(read([here]), item)
    }
  );
};

/* The items of a closed signature, each after those it refers to, and else as
   they were, so that it reads the same when it is printed. Of two modules that
   refer to each other, one has to come first. */
let in_order = (items: list(Sig.t)): list(Sig.t) => {
  let visited = Hash_set.create((module Int));
  let ordered = ref([]);
  let rec add = (i, item) =>
    if (!Hash_set.mem(visited, i)) {
      Hash_set.add(visited, i);
      let _: Sig.t =
        Sig.map_typ(
          map_member_refs(~f=(path, ty) => {
            List.findi(items, ~f=(_, item) => declares_start(path, item))
            |> Option.iter(~f=((i, item)) => add(i, item));
            ty;
          }),
          item,
        );
      ordered := [item, ...ordered^];
    };
  List.iteri(items, ~f=add);
  List.rev(ordered^);
};

let resolved_items = (~self=?, s): list(Sig.t) => read_items(~self?, s);

let sig_members = (~self=?, s): list(Sig.member) =>
  Sig.members(resolved_items(~self?, s));

/* Whether reading the members of a signature on their own may take more than
   their definitions: where it hides a type, or refers to a member of a
   sub-module, whose signature, if it goes by a name, may hide one. */
let may_hide: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Sig(s) =>
      List.exists(Sig.items(s), ~f=(item: Sig.t) =>
        switch (item.term) {
        | SigTypeAbstract(_) => true
        | SigType(_)
        | SigLet(_)
        | SigModule(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => false
        }
      )
    | TypeMember({ path: [_, _, ..._], _ }) => true
    /* No other form declares a member or refers to one. */
    | _ => false
    }
  );

/* Whether `name` is bound in ctx: as a type, or as a value, which roots
   paths (`m` in `m.T`). Written types enter statics through
   `unbound_to_unknown`, so every type name in ctx is bound there, and
   binding a name that is not bound cannot capture anything. */
let is_bound = (ctx: Ctx.t, name: TyVar.t): bool =>
  Option.is_some(Ctx.lookup_tvar(ctx, name))
  || Option.is_some(Ctx.lookup_var_named(ctx, name));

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
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | TypeMember(_) => continue(ty)
        }
      ),
    ty,
  );

let rec forget_projectors = (ty: t): t =>
  map_term(
    ~f_typ=
      (continue, ty: t) =>
        switch (ty.term) {
        | Projector(_, inner) => forget_projectors(inner)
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
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | ProofOf(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | TypeMember(_) => continue(ty)
        },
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

/* Bind each variable in [tp] (a single binder, parenthesized binder, or
   multi-binder tuple `a, b`) as an abstract type parameter, returning the
   extended context and renamed pattern. With [site] the binder is one of the
   program (`typfun`), named by its site (bind_tvar); otherwise it is one of a
   type's own (`poly`, `rec`, `abs`), whose name stays as written. */
let rec bind_tpat_abstract =
        (~site=false, ~skip_base=false, ctx: Ctx.t, tp: TPat.t)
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

let bind_var =
    (ctx: Ctx.t, ~name: string, ~id: Id.t, ~typ: t, ~custom_statics=None, ())
    : (Ctx.t, TyVar.t) => {
  let name = TyVar.at(name, Binder(id));
  (
    Ctx.extend(
      ctx,
      VarEntry({
        name,
        id,
        typ,
        custom_statics,
        stands_for: None,
      }),
    ),
    name,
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
    | Some(Abstract) => true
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
          bind_tpat_abstract(~skip_base=true, ctx, param)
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

let rec resolve_vars = (ctx: Ctx.t, ty: t): t => {
  let under = (tp, body) => {
    let (ctx, tp) = bind_tpat_abstract(ctx, tp);
    (tp, resolve_vars(ctx, body));
  };
  map_term(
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
        | ProdProjection(left, label) =>
          switch (path_root(left)) {
          | Some({ name, rename, _ }) =>
            let left =
              Ctx.lookup_root_in_term(ctx, name)
              |> Option.value_map(~default=left, ~f=rename);
            ProdProjection(left, resolve_vars(ctx, label)) |> rewrap;
          | None => continue(ty)
          }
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
          Sig(Open(resolve_vars_in_items(ctx, items))) |> rewrap
        /* No item of a closed signature is in scope in another. */
        | Sig(Closed(items)) =>
          Sig(
            Closed(ClosedSig.map(Sig.map_typ(resolve_vars(ctx)), items)),
          )
          |> rewrap
        | ProofOf(_) => ty
        /* No type variables in them */
        | Atom(_)
        | DrvQuoteTy(_)
        | ExplicitNonlabel
        | Label(_)
        | TypeMember(_) => ty
        /* A multihole may hold types. */
        | Unknown(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | TupLabel(_)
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
/* Written items scope sequentially. A type member is in scope in its own
   definition; a value member roots the paths after it. Each is bound by its
   site, as a declaration in the program is, which is how closing the
   signature knows its mentions (to_member_refs). */
and resolve_vars_in_items = (ctx: Ctx.t, items: list(Sig.t)): list(Sig.t) =>
  declarations(items)
  |> List.folding_map(~init=ctx, ~f=(ctx, (item: Sig.t, declares)) =>
       switch (item.term) {
       | SigType(tp, def) =>
         let ctx =
           switch (declares) {
           | Some((_, name)) => bind_named(ctx, ~name, tp, Abstract)
           | None => ctx
           };
         let (ctx_def, tp) = bind_member_params(ctx, tp);
         let item: Sig.t = {
           ...item,
           term: SigType(tp, resolve_vars(ctx_def, def)),
         };
         (ctx, item);
       | SigTypeAbstract(tp) =>
         let ctx =
           switch (declares) {
           | Some((_, name)) => bind_named(ctx, ~name, tp, Abstract)
           | None => ctx
           };
         (ctx, item);
       | SigLet(_)
       | SigModule(_)
       | Invalid(_)
       | EmptyHole
       | MultiHole(_) =>
         let item' =
           TermBase.Sig.map_term(
             ~f_typ=(_, ty) => resolve_vars(ctx, ty),
             item,
           );
         let ctx =
           switch (declares) {
           | Some((name, _)) =>
             bind_var(
               ctx,
               ~name,
               ~id=IdTagged.rep_id(item),
               ~typ=Unknown(Internal) |> temp,
               (),
             )
             |> fst
           | None => ctx
           };
         (ctx, item');
       }
     );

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

/* What the written name of [x] means where ctx is in scope. The root of a path
   (`M` in `M.T`) is read as the newest type or value of its name, any other
   variable as the newest type. */
let read_in = (ctx: Ctx.t, ~root: bool, x: TyVar.t): option(TyVar.t) => {
  let written = TyVar.written(x);
  root
    ? Ctx.newest_type_or_value_written(ctx, written)
    : Ctx.newest_type_written(ctx, written);
};

let reads_as_itself = (ctx: Ctx.t, ~root: bool, x: TyVar.t): bool =>
  Option.exists(read_in(ctx, ~root, x), ~f=TyVar.equal(x));

/* ctx with the variables [tp] binds, for reading a type under it as it is. */
let bind_shown = (ctx: Ctx.t, tp: TPat.t): Ctx.t =>
  List.fold_left(TPat.binders_of(tp), ~init=ctx, ~f=(ctx, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(name) => bind_named(ctx, ~name, b, Abstract)
    | None => ctx
    }
  );

type item_scope = {
  item: Sig.t,
  ctx: Ctx.t,
  member: option(TyVar.t),
};

/* The site by which the members of kind [what] are named in the signature that is
   [depth] signatures deep in a type. Their own ids may be the temporary one. */
let member_site = {
  let sites = Stdlib.Hashtbl.create(16);
  (~what: string, ~depth: int) => (
    {
      let key = sprintf("%s member %d", what, depth);
      switch (Stdlib.Hashtbl.find_opt(sites, key)) {
      | Some(site) => site
      | None =>
        let site = TyVar.Binder(Id.mk_str(key));
        Stdlib.Hashtbl.replace(sites, key, site);
        site;
      };
    }: TyVar.site
  );
};

let item_scopes =
    (~depth: int, ctx: Ctx.t, s: Grammar.signature(IdTagged.IdTag.t))
    : list(item_scope) => {
  /* A mention in an open signature is as written, so there a member keeps its
     name too. */
  let named = (~what, label) =>
    switch (s) {
    | Open(_) => TyVar.of_written(label)
    | Closed(_) => TyVar.at(label, member_site(~what, ~depth))
    };
  let (with_types, items) =
    List.fold_map(
      declarations(Sig.items(s)),
      ~init=ctx,
      ~f=(with_types, (item, declared)) => {
        let head =
          switch (item.term, declared) {
          | (SigType(tp, _) | SigTypeAbstract(tp), Some((label, _))) =>
            TPat.alias_head(tp)
            |> Option.map(~f=((x, head, _)) =>
                 (
                   Option.is_some(TyVar.as_written(x))
                     ? named(~what="type", label) : x,
                   head,
                 )
               )
          | (SigType(_) | SigTypeAbstract(_), None)
          | (
              SigLet(_) | SigModule(_) | Invalid(_) | EmptyHole | MultiHole(_),
              _,
            ) =>
            None
          };
        (
          Option.value_map(head, ~default=with_types, ~f=((name, head)) =>
            bind_shown(with_types, TPat.rename(name, head))
          ),
          (item, declared, Option.map(head, ~f=fst)),
        );
      },
    );
  List.folding_map(
    items, ~init=with_types, ~f=(ctx, (item, declared, type_member)) =>
    switch (declared, Sig.member_of_item(item)) {
    | (Some((label, _)), Some(Val(_, typ))) =>
      let name = named(~what="value", label);
      let after =
        Ctx.extend(
          ctx,
          VarEntry({
            name,
            id: Sig.rep_id(item),
            typ,
            custom_statics: None,
            stands_for: None,
          }),
        );
      (
        after,
        {
          item,
          ctx,
          member: Some(name),
        },
      );
    | (Some(_), Some(TypeManifest(_) | TypeAbstract(_)) | None)
    | (None, _) =>
      let params =
        switch (item.term) {
        | SigType(tp, _)
        | SigTypeAbstract(tp) =>
          TPat.alias_head(tp)
          |> Option.value_map(~default=[], ~f=((_, _, params)) => params)
        | SigLet(_)
        | SigModule(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => []
        };
      (
        ctx,
        {
          item,
          ctx: List.fold(params, ~init=ctx, ~f=bind_shown),
          member: type_member,
        },
      );
    }
  );
};

/* A signature's `type` item with its name, but not its parameters, as [x]. */
let rename_type_item = (x: TyVar.t, item: Sig.t): Sig.t => {
  let rec go = (tp: TPat.t): TPat.t => {
    let (term, rewrap) = IdTagged.unwrap(tp);
    switch (term) {
    | Parens(tp) => (Parens(go(tp)): TPat.term) |> rewrap
    | Param(head, params) => (Param(go(head), params): TPat.term) |> rewrap
    | Var(_) => TPat.rename(x, tp)
    | Tuple(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => tp
    };
  };
  switch (item.term) {
  | SigType(tp, def) => {
      ...item,
      term: SigType(go(tp), def),
    }
  | SigTypeAbstract(tp) => {
      ...item,
      term: SigTypeAbstract(go(tp)),
    }
  | SigLet(_)
  | SigModule(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };
};

let find_declared = (items: list(item_scope), path: list(string)) =>
  List.find(items, ~f=({ item, member, _ }) =>
    Option.is_some(member) && declares_start(path, item)
  );

let has_closed_sig: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Sig(Closed(_)) => true
    /* No other form is one. */
    | _ => false
    }
  );

/* [ty], read where ctx is in scope, with each member of a closed signature, and
   each reference to it (`this.T`, `this.I.T`), named as item_scopes names it. So
   showing and printing, which tag or rename a mention that would be read as
   another binding, do so for a reference. [scopes]: the items of the
   signatures around [ty], the innermost first. [note]
   is given the name of each value member. */
let rec members_as_vars =
        (
          ~scopes: list(list(item_scope))=[],
          ~note: TyVar.t => unit=ignore,
          ctx: Ctx.t,
          ty: t,
        )
        : t =>
  if (!has_closed_sig(ty) && !has_member_ref(ty)) {
    ty;
  } else {
    let under = (tp, body) =>
      members_as_vars(~scopes, ~note, bind_shown(ctx, tp), body);
    map_term(
      ~f_typ=
        (continue, ty) => {
          let (term, rewrap) = unwrap(ty);
          switch (term) {
          | TypeMember({ up, path } as member) =>
            let mention =
              List.nth(scopes, up)
              |> Option.bind(~f=find_declared(_, path))
              |> Option.bind(~f=({ member, _ }) => member)
              |> Option.map(~f=x =>
                   project(Var(x) |> temp, List.drop(path, 1))
                 );
            term_of(
              Option.value_or_thunk(mention, ~default=() =>
                member_as_written(member)
              ),
            )
            |> rewrap;
          | Sig(Closed(_) as s) =>
            let items = item_scopes(~depth=List.length(scopes), ctx, s);
            List.iter(items, ~f=({ item, member, _ }) =>
              switch (Sig.member_of_item(item)) {
              | Some(Val(_)) => Option.iter(member, ~f=note)
              | Some(TypeManifest(_) | TypeAbstract(_))
              | None => ()
              }
            );
            let scopes = [items, ...scopes];
            let items =
              List.map(
                items,
                ~f=({ item, ctx, member }) => {
                  let item =
                    Option.value_map(member, ~default=item, ~f=x =>
                      rename_type_item(x, item)
                    );
                  Sig.map_typ(members_as_vars(~scopes, ~note, ctx), item);
                },
              );
            Sig(Closed(ClosedSig.of_items(items))) |> rewrap;
          | Rec(tp, body) => Rec(tp, under(tp, body)) |> rewrap
          | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
          | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
          | ProofOf(_) => ty
          | Sig(Open(_))
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | ExplicitNonlabel
          | Label(_)
          | Var(_)
          | Parens(_)
          | Projector(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | TupLabel(_)
          | TypParamAp(_)
          | TypTuple(_)
          | ProdProjection(_)
          | ProdExtension(_) => continue(ty)
          };
        },
      ty,
    );
  };

/* show_vars_in, for types with their written type functions applied. */
let show_vars_in_applied =
    (~ctx: Ctx.t=Ctx.empty, tys: list(t)): (t => (t, Id.Map.t(shown_var))) => {
  let tys = List.map(tys, ~f=members_as_vars(ctx));
  let same_written = (x, y) =>
    String.equal(TyVar.written(x), TyVar.written(y));
  /* The names in the types that nothing binds. */
  let unbound = List.concat_map(tys, ~f=ty => free_vars(ty));

  /* Whether x's written name means another binding there. A name as written that
     nothing binds means what it reads as; so of the names nothing binds that
     share a written name, that one means itself. */
  let shadowed = (ctx, ~root, x) =>
    switch (read_in(ctx, ~root, x)) {
    | Some(_) =>
      !reads_as_itself(ctx, ~root, x)
      && (Option.is_none(TyVar.as_written(x)) || is_bound(ctx, x))
    | None =>
      Option.is_none(TyVar.as_written(x))
      && List.exists(unbound, ~f=y =>
           !TyVar.equal(y, x) && same_written(x, y)
         )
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
  /* The type variables of [ty], read where ctx is in scope, [root] as what a path
     starts at, [depth] signatures deep. */
  let rec occurrences =
          (~root=false, ~depth=0, ctx: Ctx.t, ty: t): list(var_occurrence) => {
    let within = (~root=false) => occurrences(~root, ~depth);
    switch (term_of(ty)) {
    | Var(var) => [
        {
          node: rep_id(ty),
          var,
          bound_at: binder_id(ctx, var),
          shadowed: shadowed(ctx, ~root, var),
        },
      ]
    /* Only inside its signature is a reference to a sibling one. */
    | TypeMember(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_)
    | ProofOf(_) => []
    | Rec(tp, body)
    | Poly(tp, body)
    | TypAbs(tp, body) => binders(tp) @ within(bind_shown(ctx, tp), body)
    | Parens(ty)
    | Projector(_, ty) => within(~root, ctx, ty)
    | List(ty) => within(ctx, ty)
    /* In the place of a label can stand what is none. */
    | TupLabel(label, ty) => within(ctx, label) @ within(ctx, ty)
    | ProdProjection(ty, label) =>
      within(~root=true, ctx, ty) @ within(ctx, label)
    | ProdExtension(t1, t2)
    | Arrow(t1, t2)
    | TypParamAp(t1, t2) => within(ctx, t1) @ within(ctx, t2)
    | Sum(sm) => ConstructorMap.free_variables(within(ctx), sm)
    | Prod(tys)
    | TypTuple(tys) => List.concat_map(tys, ~f=within(ctx))
    | Sig(s) =>
      let items = item_scopes(~depth, ctx, s);
      let heads =
        List.filter_map(items, ~f=({ item, _ }) =>
          switch (item.term) {
          | SigType(tp, _)
          | SigTypeAbstract(tp) => TPat.alias_head(tp)
          | SigLet(_)
          | SigModule(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => None
          }
        );
      List.concat_map(heads, ~f=((_, head, params)) =>
        binders(head) @ List.concat_map(params, ~f=binders)
      )
      @ List.concat_map(items, ~f=({ item, ctx, _ }) =>
          Option.to_list(Sig.typ_of_item(item))
          |> List.concat_map(~f=occurrences(~depth=depth + 1, ctx))
        );
    };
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
        members_as_vars(ctx, ty),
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
  | TypeMember(_)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | ExplicitNonlabel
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
  | TupLabel(_)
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
      | TypeMember(_)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | ExplicitNonlabel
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
      | TupLabel(_)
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
  let values = ref([]);
  let x =
    map(
      ~f_exp=(continue, exp) => continue(exp),
      ~f_typ=
        (_, ty) =>
          members_as_vars(
            ~note=x => values := [x, ...values^],
            Ctx.empty,
            ty,
          ),
      ~f_tpat=(continue, tp) => continue(tp),
      x,
    );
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
           | SigType(tp, _)
           | SigTypeAbstract(tp) => List.hd(flatten_tpat(tp))
           | SigLet(_)
           | SigModule(_)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => None
           }
         )
      |> List.filter_map(~f=TPat.tyvar_of_utpat)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | Var(_)
    | TypeMember(_)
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
    | TypParamAp(_)
    | TypTuple(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_) => []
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
        | SigType(tp, _)
        | SigTypeAbstract(tp) => flatten_tpat(tp)
        | SigLet(_)
        | SigModule(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => []
        }
      )
    | Var(_)
    | TypeMember(_)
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
    | TypParamAp(_)
    | TypTuple(_)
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
      bound :=
        List.concat_map(binders, ~f=flatten_tpat)
        |> List.filter_map(~f=TPat.tyvar_of_utpat)
        |> (xs => xs @ bound^);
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
      let apart = TyVar.written_apart(values^ @ all);
      /* The names of the binders whose scope the walk is in, the innermost
         first, and with them those of a signature's value members, which only
         root paths. A variable no binder in [x] binds prints as written: the
         names in scope where [x] is read are not known here, and a number could
         make it one of them. */
      let scoped = ref([]);
      /* How many signatures the walk is in. */
      let depth = ref(0);
      let printed = x =>
        List.find(scoped^, ~f=((y, _, _)) => TyVar.equal(x, y))
        |> Option.value_map(~default=TyVar.written(x), ~f=((_, name, _)) =>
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
                (continue, ty) => {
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
                },
              ),
            ~f_tpat=(continue, tp) => continue(tp),
            x,
          );
        found^;
      };
      /* Walks a node where [binders] bind, [free] giving the variables
         free in it. A member of a signature, one of [members], prints as
         written: it is known by that name. Any other binder does too,
         unless it would capture a variable free in the node, which prints
         so already, or a member would capture one of its own; then as
         apart. */
      let within = (~members=[], binders: list(TPat.t), free, walk) => {
        let outside = scoped^;
        List.iter(List.concat_map(binders, ~f=flatten_tpat), ~f=tp =>
          Option.iter(
            TPat.tyvar_of_utpat(tp),
            ~f=x => {
              let written = TyVar.written(x);
              let mem = List.mem(_, x, ~equal=TyVar.equal);
              let to_part = () =>
                mem(behind_member)
                || List.exists(Lazy.force(free), ~f=y =>
                     String.equal(printed(y), written)
                   );
              scoped :=
                [
                  (
                    x,
                    !mem(members) && to_part() ? apart(x) : written,
                    `Type,
                  ),
                  ...scoped^,
                ];
            },
          )
        );
        let walked = walk();
        scoped := outside;
        walked;
      };
      /* A use of [x] prints as its binder does, unless a member of a
         signature around it has that name: the use is then named apart
         from it, by a name nothing has, as a member keeps its own. A name as
         written that nothing here binds means what it reads as. */
      let used = (~root, x) => {
        let name = printed(x);
        let bound =
          List.exists(scoped^, ~f=((y, _, _)) => TyVar.equal(x, y));
        switch (
          List.find(scoped^, ~f=((_, name', kind)) =>
            String.equal(name, name')
            && (
              switch (kind) {
              | `Type => true
              | `Value => root
              }
            )
          )
        ) {
        | Some((y, _, _))
            when
              !TyVar.equal(x, y)
              && (bound || Option.is_none(TyVar.as_written(x))) =>
          apart(x)
        | Some(_)
        | None => name
        };
      };
      /* The node of the variable the path last come to starts at. */
      let root = ref(None);
      let rec root_of = (ty: t): option(t) =>
        switch (term_of(ty)) {
        | Var(_) => Some(ty)
        | Parens(ty)
        | Projector(_, ty)
        | ProdProjection(ty, _) => root_of(ty)
        /* No other form is a path. */
        | _ => None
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
      let rec f_typ = (continue, ty) =>
        past_ctrs(~f_exp, ~f_tpat, f_typ_past_ctrs, continue, ty)
      and f_typ_past_ctrs = (continue, ty) => {
        let (term, rewrap) = unwrap(ty);
        let bind = (~members=[]) =>
          within(~members, typ_binders(ty), lazy(free_of_typ(ty)));
        switch (term) {
        | Var(x) =>
          let root = Option.exists(root^, ~f=phys_equal(ty));
          continue(
            (Var(TyVar.of_written(used(~root, x))): term) |> rewrap,
          );
        | ProdProjection(path, _) =>
          root := root_of(path);
          continue(ty);
        | Sig(s) =>
          let scopes = item_scopes(~depth=depth^, Ctx.empty, s);
          let walked = () =>
            bind(
              ~members=member_heads(ty),
              () => {
                let items =
                  List.map(
                    scopes,
                    ~f=({ item, member, _ }) => {
                      let walked =
                        TermBase.Sig.map_term(~f_exp, ~f_typ, ~f_tpat, item);
                      switch (Sig.member_of_item(item), member) {
                      | (Some(Val(label, _)), Some(name)) =>
                        scoped := [(name, label, `Value), ...scoped^]
                      | (Some(TypeManifest(_) | TypeAbstract(_)), _)
                      | (_, None)
                      | (None, Some(_)) => ()
                      };
                      walked;
                    },
                  );
                (
                  Sig(
                    switch (s) {
                    | Open(_) => Open(items)
                    | Closed(_) => Closed(ClosedSig.of_items(items))
                    },
                  ): term
                )
                |> rewrap;
              },
            );
          incr(depth);
          let walked = walked();
          decr(depth);
          walked;
        | Rec(_)
        | Poly(_)
        | TypAbs(_) => bind(() => continue(ty))
        | TypeMember(_)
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
        | ProdExtension(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_) => continue(ty)
        };
      };
      map(~f_exp, ~f_typ, ~f_tpat, x);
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
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) =>
    TypDeferral.expand(~annotation=IdTagged.IdTag.temp(), fn, arg)
  };

let is_unknown = (ty: t): bool =>
  switch (term_of(ty)) {
  | Unknown(_) => true
  /* Only a hole is unknown. */
  | _ => false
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
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => false
  };

/* Callee and arguments are reduced first and the result is not reduced
   again. That leaves no application of a written `abs` in a well-kinded
   type, as parameters have kind Type, so substituting for one applies
   nothing new; and it ends on an ill-kinded one, such as `abs x -> x(x)`
   applied to itself. */
let rec apply_written_abs = (ty: t): t =>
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
            |> Option.value(~default=TypParamAp(fn, arg) |> rewrap);
          }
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
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | TypeMember(_) => continue(ty)
        };
      }),
    ty,
  );

/* Applied first, as applying can put a variable under a binder that shadows
   it, and repeats nodes, each copy of which is to have ids of its own. */
let show_vars_in =
    (~ctx: option(Ctx.t)=?, tys: list(t)): (t => (t, Id.Map.t(shown_var))) => {
  let show =
    show_vars_in_applied(~ctx?, List.map(tys, ~f=apply_written_abs));
  ty => show(apply_written_abs(ty));
};

/* Keep argument groups intact: R(a, b)(c) has two beta steps. */
type recursive_spine = {
  head: t,
  binder: TPat.t,
  body: t,
  args: list(t),
};

let recursive_spine = (ty: t) => {
  let rec go = (ty, args) =>
    switch (term_of(ty)) {
    /* Deferred slots make a type function, not a family instance. */
    | TypParamAp(_, arg) when TypDeferral.has_deferral(arg) => None
    | TypParamAp(fn, arg) => go(fn, [arg, ...args])
    | Rec(binder, body) =>
      Some({
        head: ty,
        binder,
        body,
        args,
      })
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
    | TypTuple(_)
    | Sig(_)
    | TypeMember(_) => None
    };
  go(ty, []);
};

let recursive_head = ty => Option.map(recursive_spine(ty), ~f=s => s.head);

let fast_equal = Equality.semantic.typ;
let fast_equal_with_annotations = Equality.semantic_with_annotations.typ;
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

/* The callee under the applications of a weak head normal form. */
let rec callee = ty =>
  switch (term_of(ty)) {
  | TypParamAp(fn, _) => callee(fn)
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
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => ty
  };

/* The normal forms [normalize] has found, by the type object: what a name
   stands for is one object, and so is an argument wherever it was put. Each is
   normalized once, and its normal form is one object in the result. Written out
   at each use, records of records grow past all use. Found where applications
   are [reduced], and where they are [kept]. Names are looked for from the
   start, and other types after some [steps], as most are small, and gone
   through in less than it takes to keep anything.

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
  /* A normal form with each list of names it was given. One without them is
     never taken for one with, nor for one with others: equal types keep the
     names each was written by. */
  named: ObjectTable.t(t, list((list(IdTagged.IdTag.called), t))),
};
let steps_to_keep = 50;
let new_normal_forms = (~all_names=true, ()): normal_forms => {
  all_names,
  steps: ref(0),
  reduced: TypWalk.visits(),
  kept: TypWalk.visits(),
  named: ObjectTable.create(),
};

/* In the scope of a binder of these names. */
let under_names = (names: list(TyVar.t), forms: normal_forms): normal_forms => {
  ...forms,
  reduced: TypWalk.under(names, forms.reduced),
  kept: TypWalk.under(names, forms.kept),
};

/* [normal], a normal form, called [names] too: one object, as [normal] is. */
let normal_called =
    (~forms, names: list(IdTagged.IdTag.called), normal: t): t => {
  let same_names =
    List.equal((a: IdTagged.IdTag.called, b: IdTagged.IdTag.called) =>
      fast_equal(a.name, b.name)
      && List.equal(phys_equal, a.args, b.args)
      && Poly.equal(a.of_, b.of_)
    );
  switch (names) {
  | [] => normal
  | [_, ..._] =>
    let known =
      ObjectTable.find(forms.named, normal) |> Option.value(~default=[]);
    switch (List.Assoc.find(known, names, ~equal=same_names)) {
    | Some(named) => named
    | None =>
      let named = also_called(names, normal);
      ObjectTable.set(forms.named, normal, [(names, named), ...known]);
      ObjectTable.set(
        TypWalk.table_for([named], forms.reduced),
        named,
        named,
      );
      named;
    };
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
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | TypTuple(_)
    | ProofOf(_)
    | Sig(_)
    | TypeMember(_) => false
    }
  );

/* The members of the signature [ty], each read on its own (resolved_items),
   found once for each signature. */
let members_of: t => list(Sig.member) = {
  /* VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  ty =>
    switch (term_of(ty)) {
    | Sig(s) => ObjectTable.find_or_add(table, ty, () => sig_members(s))
    /* Only a signature has members. */
    | _ => []
    };
};

/* The variable a type path (`m.T`, `m.P.T`) is rooted at. */
let rec long_path_root = (ty: t): option(TyVar.t) =>
  switch (term_of(ty)) {
  | Var(root) => Some(root)
  | Parens(ty)
  | Projector(_, ty)
  | ProdProjection(ty, _) => long_path_root(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | TupLabel(_)
  | ProdExtension(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => None
  };

/* [path], a module path, by the module it leads to: where its root is another
   name for a module (Ctx.var_entry's stands_for), by that module's own path.
   A note is written in this form, so one step brings any path to it. */
let rec canonical_path = (ctx: Ctx.t, path: t): t => {
  let (term, rewrap) = unwrap(path);
  switch (term) {
  | Parens(path)
  | Projector(_, path) => canonical_path(ctx, path)
  | Var(x) =>
    switch (Ctx.lookup_var_named(ctx, x)) {
    | Some({ stands_for: Some(module_), _ }) => module_
    | Some({ stands_for: None, _ })
    | None => path
    }
  | ProdProjection(left, label) =>
    let canonical = canonical_path(ctx, left);
    phys_equal(canonical, left)
      ? path : ProdProjection(canonical, label) |> rewrap;
  /* No other form is a path. */
  | _ => path
  };
};

/* What a projection takes from a type (projection). [Hidden]: the hidden type of
   a module, which nothing but its path names: the path, in canonical form.
   [Blocked]: nothing yet, as there is an application in the way that was to be
   left as it is, or a reference to a member of a signature around the type. */
type projected =
  | Projected(t)
  | Hidden(t)
  | Blocked
  | Nothing;

/* Whether [ty] takes an entry of a variable, which it can only once that is known. */
let takes_of_variable: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | ProdProjection(tuple, _) => Option.is_some(var_of(tuple))
    | ProdExtension(t1, t2) =>
      Option.is_some(var_of(t1)) || Option.is_some(var_of(t2))
    /* No other form takes entries. */
    | _ => false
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

/* A name or a path as written (`T`, `M.T`), for what it stands for to be called
   by; None for any other type. */
let rec name_of = (ty: t): option(t) =>
  switch (term_of(ty)) {
  | Var(x) => Some(Var(x) |> temp)
  | Parens(ty)
  | Projector(_, ty) => name_of(ty)
  | ProdProjection(ty, { term: Label(label), _ }) =>
    name_of(ty)
    |> Option.map(~f=ty => ProdProjection(ty, Label(label) |> temp) |> temp)
  /* A member of a type written out, or by where it is in a signature, has no
     name that could be shown further out. */
  | _ => None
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
      | ExplicitNonlabel
      | Label(_)
      | TupLabel(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | ProofOf(_)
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
      | Some(reduct) =>
        go(reduct) |> as_hidden_as(~from=TypParamAp(fn_whnf, arg) |> temp)
      /* Stuck, or a recursive family at an argument: that is a normal
         form, peered into one step at a time by `unfold`. */
      | None => TypParamAp(fn_whnf, arg) |> rewrap
      }
    };
  | TupLabel({ term: ExplicitNonlabel, _ }, ty) => go(ty)
  | ProdProjection(left, label) =>
    let (_, rewrap) = unwrap(left);
    let projected =
      switch (label.term) {
      | Label(l) =>
        projection(~rec_counter, ~apply, ~on_variable, ~forms?, ctx, left, l)
      /* Only a label names an entry. It would be better to do this via a more
         direct error recovery mechanism in statics. */
      | _ => Nothing
      };
    switch (projected) {
    | Projected(definition) =>
      let head = go(definition);
      switch (term_of(head), name_of(ty)) {
      /* Unfolded, it has itself in it, which goes by this name then. */
      | (Rec(_), Some(name)) when List.is_empty(IdTagged.called(head)) =>
        also_called(
          [
            {
              name,
              args: [],
              of_: Known,
            },
          ],
          head,
        )
      /* Any other type is only what it is defined as. */
      | _ => head
      };
    | Hidden(path) => path
    | Blocked => ty
    | Nothing => Unknown(Internal) |> rewrap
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
    | _ =>
      switch (
        Option.map(product(t1), ~f=term_of),
        Option.map(product(t2), ~f=term_of),
      ) {
      | (Some(Prod(tys1)), Some(Prod(tys2))) =>
        product_extension(tys1, tys2) |> rewrap
      /* Only products extend each other. It would be better to do this via a
         more direct error recovery mechanism in statics. */
      | _ => Unknown(Internal) |> rewrap
      }
    };
  /* A recursion whose definition is a hole is a hole, also at arguments. */
  | Rec(tp, body) =>
    let body = strip_wrappers(body);
    let is_own =
      Option.equal(TyVar.equal, var_of(body), TPat.tyvar_of_utpat(tp));
    let body = is_own ? body : without_names(ctx, body);
    is_unknown(body) ? body : ty;
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | ProofOf(_)
  | Sig(_)
  | TypeMember(_) => ty
  };
}
/* What the projection of [label] from [left] is: from a module or a signature
   its type member of that name, and from a tuple type the entry. */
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
  /* Nothing is known to be in it. */
  | Hidden(_) => Nothing
  | (Blocked | Nothing) as other => other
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
    : projected =>
  switch (term_of(left)) {
  | Parens(left)
  | Projector(_, left) =>
    projected_from(~rec_counter, ~apply, ~on_variable, ~forms?, ctx, left)
  | Var(x) =>
    switch (Ctx.newest_tvar_or_var(ctx, x)) {
    | Some(`Var({ typ, _ })) =>
      is_module(ctx, typ) ? Projected(typ) : Nothing
    | Some(`TVar(_))
    | None => Projected(left)
    }
  /* What is in it is known where the signature around it is read (read_items). */
  | TypeMember(_) => Blocked
  | ProdProjection(left, { term: Label(label), _ }) =>
    switch (
      projected_from(~rec_counter, ~apply, ~on_variable, ~forms?, ctx, left)
    ) {
    | Projected(ty) =>
      project_named(
        ~rec_counter,
        ~apply,
        ~on_variable,
        ~forms?,
        ~within_path=true,
        ~path=left,
        ctx,
        ty,
        label,
      )
    | Hidden(_) => Nothing
    | (Blocked | Nothing) as other => other
    }
  /* Any other form is a type, and no path. */
  | _ => Projected(left)
  }
/* [ty]: the type [path] denotes, as projected_from finds it. */
and project_named =
    (
      ~rec_counter,
      ~apply,
      ~on_variable,
      ~forms: option(normal_forms)=?,
      ~within_path,
      ~path: t,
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
  | _ =>
    let pick = ty =>
      switch (term_of(ty)) {
      | Prod(tys) => project_type(tys, label)
      | Sig(s) =>
        let members =
          may_hide(ty) && is_module_path(ctx, path)
            ? read_items(
                ~hidden=({ path: labels, _ }) => project(path, labels),
                ~signature=signature_named(ctx),
                s,
              )
              |> Sig.members
            : members_of(ty);
        let inner_module =
          within_path
            ? Sig.find_value(members, label)
              |> Option.filter(~f=is_module(ctx))
            : None;
        Option.first_some(inner_module, Sig.find_type_def(members, label));
      /* Nothing else has entries or members. */
      | _ => None
      };
    switch (pick_entries(~on_variable, ~forms?, ctx, ~pick, named)) {
    | Some(ty) => Projected(ty)
    | None =>
      is_module_path(ctx, path)
      && Option.is_some(hidden_params(ctx, named, label))
        ? Hidden(canonical_path(ctx, project(path, [label]))) : Nothing
    };
  };
}
/* The path of the hidden type [ty] is, in canonical form; None if it is none. */
and hidden_path = (ctx: Ctx.t, ty: t): option(t) =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => hidden_path(ctx, ty)
  | ProdProjection(left, { term: Label(label), _ }) =>
    switch (projection(ctx, left, label)) {
    | Hidden(path) => Some(path)
    | Projected(_)
    | Blocked
    | Nothing => None
    }
  /* No other form is a path. */
  | _ => None
  }
/* Whether [path] leads to a module: a variable or a member of one. Otherwise it
   is a type, or leads through one, and what its signature hides is unknown. */
and is_module_path = (ctx: Ctx.t, path: t): bool =>
  switch (term_of(path)) {
  | Parens(path)
  | Projector(_, path) => is_module_path(ctx, path)
  | Var(x) =>
    switch (Ctx.newest_tvar_or_var(ctx, x)) {
    | Some(`Var({ typ, _ })) => is_module(ctx, typ)
    | Some(`TVar(_))
    | None => false
    }
  | ProdProjection(left, { term: Label(label), _ }) =>
    is_module_path(ctx, left)
    && (
      switch (projected_from(ctx, left)) {
      | Projected(ty) =>
        Option.bind(signature_of(ctx, ty), ~f=signature =>
          Sig.find_value(members_of(signature), label)
        )
        |> Option.exists(~f=is_module(ctx))
      | Hidden(_)
      | Blocked
      | Nothing => false
      }
    )
  /* No other form is a path. */
  | _ => false
  }
/* The parameters of the type [label] that the signature [ty] hides, if it
   does. */
and hidden_params = (ctx: Ctx.t, ty: t, label: string): option(list(TPat.t)) =>
  Option.bind(signature_of(ctx, ty), ~f=signature =>
    Sig.find_hidden_type(members_of(signature), label)
  )
and signature_named =
    (ctx: Ctx.t, ty: t): option(Grammar.signature(IdTagged.IdTag.t)) =>
  switch (signature_of(ctx, ty)) {
  | Some({ term: Sig(s), _ }) => Some(s)
  /* No other type is one. */
  | _ => None
  }
/* The signature [ty] stands for, if it does. */
and signature_of = (ctx: Ctx.t, ty: t): option(t) =>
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
/* Whether a value of type [ty] is a module: whether its type is a signature. */
and is_module = (ctx: Ctx.t, ty: t): bool =>
  Option.is_some(signature_of(ctx, ty))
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

   [on_variable] is called if there are no entries as a type variable stands for
   the tuple, so that they can still come to be known. */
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
    let mentions_itself = picked =>
      List.exists(
        mentioned_vars(picked),
        ~f=List.mem(own, ~equal=TyVar.equal),
      );
    let to_normalize = picked =>
      mentions_itself(picked) && may_project(picked);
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
    mentions_itself(picked) ? subst(callee(named), tp, picked) : picked;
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
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | ProofOf(_)
  | TypeMember(_) =>
    normalize_term(~rec_counter, ~expand, ~apply, ~forms, ctx, ty)
  }
/* The normal form of [ty], found once. */
and normalize_kept =
    (~rec_counter, ~expand, ~apply, ~forms, ctx: Ctx.t, ty: t): t => {
  let table = TypWalk.table_for([ty], apply ? forms.reduced : forms.kept);
  switch (ObjectTable.find(table, ty)) {
  | Some(normal) => normal
  | None =>
    let normal =
      normalize_term(~rec_counter, ~expand, ~apply, ~forms, ctx, ty);
    ObjectTable.set(table, ty, normal);
    ObjectTable.set(table, normal, normal);
    normal;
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
    normal_called(~forms, IdTagged.called(ty) @ by, normal);
  let by_itself = () =>
    name_of(ty)
    |> Option.map(~f=(name): IdTagged.IdTag.called =>
         {
           name,
           args: [],
           of_: Known,
         }
       )
    |> Option.to_list;
  switch (term) {
  /* as in weak_head_normalize */
  | _ when rec_counter > 1000 => ty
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
  | ExplicitNonlabel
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
    let t2 = normalize_with(~apply=true, ctx, t2);
    let fn = normalize_with(~apply=true, ctx, t1);
    let head =
      apply && forms.all_names
        ? weak_head_normalize(~forms=?shared, ctx, t1) : t1;
    /* An entry of a parameter is known only once that is applied. */
    let t1 = headed_by_abs(head) && takes_of_variable(head) ? head : fn;
    let applied =
      List.map(IdTagged.called(fn), ~f=({ args, _ } as called) =>
        {
          ...called,
          args: args @ [t2],
        }
      );
    switch (apply ? beta(t1, t2) : None) {
    | Some(reduct) => normalize(ctx, reduct) |> named(~by=applied)
    | None =>
      let normal = TypParamAp(t1, t2) |> rewrap;
      /* What has names already has these among them, if it had them first. */
      List.is_empty(IdTagged.called(ty))
        ? normal_called(~forms, applied, normal) : normal;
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
  /* One that an application blocks comes back as it is. */
  | ProdProjection(tuple, label) =>
    let reduct = weak_head_normalize(~apply, ~forms=?shared, ctx, ty);
    if (Option.is_some(hidden_path(ctx, reduct))) {
      reduct |> named(~by=by_itself());
    } else if (phys_equal(reduct, ty)) {
      ProdProjection(normalize(ctx, tuple), label) |> rewrap;
    } else {
      normalize(ctx, reduct) |> named(~by=by_itself());
    };
  | ProdExtension(t1, t2) =>
    let reduct = weak_head_normalize(~apply, ~forms=?shared, ctx, ty);
    phys_equal(reduct, ty)
      ? ProdExtension(normalize(ctx, t1), normalize(ctx, t2)) |> rewrap
      : normalize(ctx, reduct);
  | TupLabel({ term: ExplicitNonlabel, _ }, ty) => normalize(ctx, ty) // Drop ExplicitNonlabel in normalization
  /* A label is not a type to normalize: a well-formed one is a name or a
     hole, and anything else is a sort error, left as written (a signature
     there is not closed, so it must not be read) */
  | TupLabel(label, ty) => TupLabel(label, normalize(ctx, ty)) |> rewrap
  | Sum(ts) =>
    Sum(ConstructorMap.map(Option.map(~f=normalize(ctx)), ts)) |> rewrap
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
    ~forms?,
    ctx,
    ty,
  )
  |> with_hidden_parts;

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
          | ExplicitNonlabel
          | Label(_)
          | TupLabel(_)
          | Parens(_)
          | Projector(_)
          | TypTuple(_)
          | ProofOf(_)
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
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Poly(_)
    | TypTuple(_)
    | ProofOf(_)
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

/* One step of unfolding, the only one: whatever has to see through a
   recursive type takes this step, or repeats it (unfold_recursive). Its
   result is reduced to its head, and may be recursive again. */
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
      by_definition(~self=callee(named), spine)
      |> weak_head_normalize(ctx)
      |> as_hidden_as(~from=named)
      |> with_hidden_parts,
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
  | Projected(ty)
  | Hidden(ty) => Some(ty)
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

let path_sig = (ctx: Ctx.t, path: t): option(ClosedSig.t(Sig.t)) =>
  Option.bind(path_type(ctx, path), ~f=as_sig(ctx));

let path_signature = (ctx: Ctx.t, path: t): option(t) =>
  Option.bind(path_type(ctx, path), ~f=head_sig(ctx))
  |> Option.map(~f=s => Sig(s) |> temp);

let path_prod = (ctx: Ctx.t, path: t): option(list(t)) =>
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

let path_definition = (ctx: Ctx.t, ty: t): t =>
  Option.value_or_thunk(member_definition(ctx, ty), ~default=() =>
    weak_head_normalize(ctx, ty)
  );

/* Whether a projection (`m.T`) occurs in [ty]. leave_scope runs at the end of
   every scope: for a type that has none, as most do, this saves comparing the
   contexts, which showed in the scaling check. */
let has_projection: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | ProdProjection(_) => true
    /* No other form is one. */
    | _ => false
    }
  );

/* [ty] with [f] of each of its projections, or itself where that is None. */
let rec map_projections = (~f: t => option(t), ty: t): t =>
  if (!has_projection(ty)) {
    ty;
  } else {
    map_term(
      ~f_typ=
        (continue, ty) =>
          switch (term_of(ty)) {
          | ProdProjection(_) =>
            switch (f(ty)) {
            | Some(ty) => ty
            | None => continue(ty)
            }
          | Sig(Closed(items)) =>
            let (_, rewrap) = unwrap(ty);
            Sig(
              Closed(
                ClosedSig.map(Sig.map_typ(map_projections(~f)), items),
              ),
            )
            |> rewrap;
          | Sig(Open(_))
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
          | Rec(_)
          | Poly(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | ProofOf(_)
          | ProdExtension(_)
          | TypeMember(_) => continue(ty)
          },
      ty,
    );
  };

let reduce_paths_from = (is_left: TyVar.t => bool, ~inner: Ctx.t, ty: t): t =>
  if (!has_projection(ty)) {
    ty;
  } else {
    let escapes = path => Option.exists(long_path_root(path), ~f=is_left);
    let rec go = ty =>
      map_projections(ty, ~f=path =>
        if (!escapes(path)) {
          None;
        } else {
          switch (hidden_path(inner, path)) {
          | Some(path) => Some(path)
          | None => Some(go(path_definition(inner, path)))
          };
        }
      );
    go(ty);
  };

let hidden_type_params = (ctx: Ctx.t, ty: t): option(list(TPat.t)) =>
  switch (Option.map(hidden_path(ctx, ty), ~f=term_of)) {
  | Some(ProdProjection(left, { term: Label(label), _ })) =>
    Option.bind(path_type(ctx, left), ~f=ty => hidden_params(ctx, ty, label))
  /* The path of a hidden type is a projection from its module. */
  | Some(_)
  | None => None
  };

/* Whether a function type is anywhere in the type. */
let has_arrow: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Arrow(_) => true
    /* Whether another form has one is a question for its parts. */
    | _ => false
    }
  );

/* [ty] with each hidden type of a module that has gone out of scope given a
   place of its own: the first type member defined as it, where [ty] provides
   it (not where a function takes it), hides it, and is what the other items of
   the signatures around it mean by it, before it or after. Anywhere else it is
   unknown.

   [inner] binds the modules; those [outer] does not bind are gone. */
let own_hidden = (~inner: Ctx.t, ~outer: Ctx.t, ty: t): t => {
  let gone = (path: t): bool =>
    Option.exists(long_path_root(path), ~f=root => !is_bound(outer, root));
  let forget =
    map_projections(~f=path =>
      gone(path) ? Some(Unknown(Internal) |> temp) : None
    );
  /* The parameters of the hidden type gone that [def] is; None if it is none. */
  let gone_hidden = def => gone(def) ? hidden_type_params(inner, def) : None;
  /* The type members of [ty], also in its modules, that are such types, each by
     the labels that lead to it. */
  let rec places = (ty: t): list((t, list(string))) =>
    switch (term_of(strip_wrappers(ty))) {
    | Sig(Closed(items)) =>
      List.concat_map(ClosedSig.items(items), ~f=item =>
        switch (Sig.member_of_item(item)) {
        | Some(TypeManifest(label, def)) =>
          let def = strip_wrappers(def);
          Option.is_some(gone_hidden(def)) ? [(def, [label])] : [];
        | Some(Val(label, ty)) =>
          List.map(places(ty), ~f=((path, labels)) =>
            (path, [label, ...labels])
          )
        | Some(TypeAbstract(_))
        | None => []
        }
      )
    /* No path leads into any other type. */
    | _ => []
    };
  let rec provide = (ty: t): t => {
    let (term, rewrap) = unwrap(ty);
    switch (term) {
    | Sig(Closed(items)) =>
      let places = places(ty);
      let item = (item: Sig.t): Sig.t =>
        provide_item(
          List.is_empty(places)
            ? item
            : Sig.map_typ(
                to_member_refs_from(~up=0, ~place=(x, labels) =>
                  List.Assoc.find(
                    places,
                    project(Var(x) |> temp, labels),
                    ~equal,
                  )
                  |> Option.filter(~f=labels => !declares_start(labels, item))
                ),
                item,
              ),
        );
      let items = ClosedSig.items(items) |> List.map(~f=item) |> in_order;
      Sig(Closed(ClosedSig.of_items(items))) |> rewrap;
    | Parens(ty) => Parens(provide(ty)) |> rewrap
    | Projector(data, ty) => Projector(data, provide(ty)) |> rewrap
    | TupLabel(label, ty) => TupLabel(label, provide(ty)) |> rewrap
    | List(ty) => List(provide(ty)) |> rewrap
    | Arrow(ty_in, ty_out) =>
      Arrow(forget(ty_in), provide(ty_out)) |> rewrap
    | Prod(tys) => Prod(List.map(tys, ~f=provide)) |> rewrap
    | ProdExtension(ty1, ty2) =>
      ProdExtension(provide(ty1), provide(ty2)) |> rewrap
    | Sum(sm) =>
      Sum(ConstructorMap.map(Option.map(~f=provide), sm)) |> rewrap
    | Rec(tp, body) => Rec(tp, provide(body)) |> rewrap
    | Poly(tp, body) => Poly(tp, provide(body)) |> rewrap
    /* What a type function does with its argument is known if it is written out,
       and that it provides it if there is no function in it. */
    | TypParamAp(fn, arg) =>
      let provides_arg = {
        let def = normalize(inner, fn);
        switch (term_of(def)) {
        | TypAbs(_)
        | Rec(_) => !has_arrow(def)
        /* Nothing is known of it. */
        | _ => false
        };
      };
      provides_arg
        ? TypParamAp(forget(fn), provide(arg)) |> rewrap : forget(ty);
    | TypTuple(tys) => TypTuple(List.map(tys, ~f=provide)) |> rewrap
    | Sig(Open(_))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | TypeMember(_)
    | ExplicitNonlabel
    | Label(_)
    | TypAbs(_)
    | ProofOf(_)
    | ProdProjection(_) => forget(ty)
    };
  }
  and provide_item = (item: Sig.t): Sig.t =>
    switch (item.term, Sig.member_of_item(item)) {
    | (SigType(tp, def), Some(TypeManifest(_))) =>
      switch (gone_hidden(strip_wrappers(def))) {
      | Some(params) => {
          ...item,
          term: Sig.abstract_item(tp, params).term,
        }
      | None => Sig.map_typ(forget, item)
      }
    | (_, Some(Val(_))) => Sig.map_typ(provide, item)
    | (_, Some(TypeManifest(_) | TypeAbstract(_)) | None) =>
      Sig.map_typ(forget, item)
    };
  let has_gone =
    somewhere(ty =>
      switch (term_of(ty)) {
      | ProdProjection(_) => gone(ty)
      /* No other form is a path. */
      | _ => false
      }
    );
  has_projection(ty) && has_gone(ty) ? provide(ty) : ty;
};

let leave_scope = (~inner: Ctx.t, ~outer: Ctx.t, ty: t): t =>
  if (!has_projection(ty)) {
    ty;
  } else {
    let escaping =
      Ctx.added(inner, outer)
      |> List.filter_map(
           ~f=
             fun
             | Ctx.VarEntry({ name, _ }) => Some(name)
             | TVarEntry(_)
             | ConstructorEntry(_)
             | LivelitEntry(_) => None,
         );
    reduce_paths_from(List.mem(escaping, ~equal=TyVar.equal), ~inner, ty)
    |> own_hidden(~inner, ~outer);
  };

/* Whether [ty] stands for a recursive type. */
let is_recursive = (ctx: Ctx.t, ty: t): bool =>
  Option.is_some(recursive_spine(weak_head_normalize(ctx, ty)));

/* [ty], the type of a module, with the types it hides defined where [define]
   has a definition for the labels that lead to them, through its sub-modules
   too. A sub-module of a recursive type that is around it already is as it was,
   as there is no end of them: [around] are those types, without their arguments,
   which can grow. A type that hides nothing is as it was. */
let rec define_hidden =
        (
          ~around: list(t)=[],
          ~define: (~params: list(TPat.t), list(string)) => option(t),
          ctx: Ctx.t,
          ty: t,
        )
        : t => {
  let defined = ref(false);
  let own = recursive_head(weak_head_normalize(ctx, ty));
  let around' = Option.to_list(own) @ around;
  let define_item = (item: Sig.t): Sig.t =>
    switch (item.term, Sig.member_of_item(item)) {
    | (SigTypeAbstract(tp), Some(TypeAbstract(label, params))) =>
      switch (define(~params, [label]), TPat.alias_head(tp)) {
      | (Some(def), Some((_, head, _))) =>
        defined := true;
        {
          ...item,
          term: SigType(head, def),
        };
      | (None, _)
      | (_, None) => item
      }
    | (_, Some(Val(label, ty))) =>
      let define = (~params, labels) => define(~params, [label, ...labels]);
      let ty' = define_hidden(~around=around', ~define, ctx, ty);
      if (phys_equal(ty', ty)) {
        item;
      } else {
        defined := true;
        Sig.map_typ(_ => ty', item);
      };
    | (_, Some(TypeManifest(_) | TypeAbstract(_)) | None) => item
    };
  switch (signature_named(ctx, ty)) {
  | None => ty
  | Some(_)
      when Option.exists(own, ~f=List.mem(around, _, ~equal=fast_equal)) => ty
  | Some(s) =>
    let items = ClosedSig.map(define_item, Sig.closed(s));
    defined^ ? Sig(Closed(items)) |> temp : ty;
  };
};

let define_hidden = (~define, ctx, ty) => define_hidden(~define, ctx, ty);

let hides = (ctx: Ctx.t, ty: t): bool => {
  let hides = ref(false);
  let _: t =
    define_hidden(
      ~define=
        (~params as _, _) => {
          hides := true;
          None;
        },
      ctx,
      ty,
    );
  hides^;
};

/* The type [ty] of the module that [path] leads to, with each type it hides
   named by its path: `type T = A.T`. */
let name_hidden = (ctx: Ctx.t, ~path: t, ty: t): t =>
  define_hidden(
    ~define=(~params as _, labels) => Some(project(path, labels)),
    ctx,
    ty,
  );

/* [ty], a normal form, with each hidden type unknown: the path of one, and one
   in a signature, which a reference to it then finds to be so. */
let rec forget_hidden = (ctx: Ctx.t, ty: t): t => {
  let unknown = () => Unknown(Internal) |> temp;
  map_term(
    ~f_typ=
      (continue, ty) => {
        let (term, rewrap) = unwrap(ty);
        switch (term) {
        | ProdProjection(_) when Option.is_some(hidden_path(ctx, ty)) =>
          unknown()
        /* A hidden type of a type is unknown, whatever it is applied to. */
        | TypParamAp(fn, _) =>
          switch (term_of(callee(fn))) {
          | ProdProjection(_)
              when Option.is_some(hidden_path(ctx, callee(fn))) =>
            unknown()
          /* Any other application is of a type that is known. */
          | _ => continue(ty)
          }
        | Sig(Closed(items)) =>
          let define = (item: Sig.t): Sig.t =>
            switch (item.term, Sig.member_of_item(item)) {
            | (SigTypeAbstract(tp), Some(TypeAbstract(_, params))) =>
              switch (TPat.alias_head(tp)) {
              | Some((_, head, _)) =>
                let def =
                  switch (params) {
                  | [] => unknown()
                  | [param] => TypAbs(param, unknown()) |> temp
                  | [_, ..._] =>
                    TypAbs(TPat.temp(Tuple(params)), unknown()) |> temp
                  };
                {
                  ...item,
                  term: SigType(head, def),
                };
              | None => item
              }
            | (
                SigTypeAbstract(_) | SigType(_) | SigLet(_) | SigModule(_) |
                Invalid(_) |
                EmptyHole |
                MultiHole(_),
                _,
              ) =>
              Sig.map_typ(forget_hidden(ctx), item)
            };
          Sig(Closed(ClosedSig.map(define, items))) |> rewrap;
        | ProofOf(_) => ty
        /* A hole keeps the type written there, so that is looked into. */
        | Unknown(_)
        | Sig(Open(_))
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | TypeMember(_)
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
        | TypAbs(_)
        | TypTuple(_)
        | ProdProjection(_)
        | ProdExtension(_) => continue(ty)
        };
      },
    ty,
  );
};

let mentions_hidden: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    /* In a normal form, only a hidden type is projected. */
    | ProdProjection(_) => true
    | Sig(_) => may_hide(ty)
    /* No other form is a hidden type, or has one as a member. */
    | _ => false
    }
  );

let erase_hidden = (ctx: Ctx.t, ty: t): t => {
  let ty = normalize(ctx, ty);
  mentions_hidden(ty) ? forget_hidden(ctx, ty) : ty;
};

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

/* Where in a type a function is: under the value members [members], at [ty]. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

let fun_in = (~on_visit=ignore, ctx: Ctx.t, ty: t): option(fun_in) => {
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
    | TupLabel(_, t)
    | List(t) => visit(t)
    | Arrow(_)
    | Poly(_)
    | ProofOf(_) =>
      Some({
        members: [],
        ty,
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
              /* Reuse the flags wherever substitution puts the arguments,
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
      | ExplicitNonlabel
      | Label(_)
      | TupLabel(_)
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
      | TypeMember(_) => visit(app)
      };
    | TypTuple(tys)
    | Prod(tys) => List.find_map(tys, ~f=visit)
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
    | ProdExtension(_) => visit(weak_head_normalize(ctx, ty))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | TypeMember(_)
    | ExplicitNonlabel => None
    | Sig(_) =>
      List.find_map(members_of(ty), ~f=(member: Sig.member) =>
        switch (member) {
        | Val(x, ty) =>
          visit(ty)
          |> Option.map(~f=({ members, ty }) =>
               {
                 members: [x, ...members],
                 ty,
               }
             )
        | TypeManifest(_)
        | TypeAbstract(_) => None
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
/* A type member of a signature, by the labels that lead to it through the modules
   whose signatures are written out in it. */
type place = list(string);
let equal_place: (place, place) => bool = List.equal(String.equal);

/* What a type member is: hidden, or defined in the module [at]. */
type type_member =
  | IsHidden(list(TPat.t))
  | IsDefined({
      at: place,
      def: t,
    });

let written_out = (ty: t) =>
  switch (term_of(strip_wrappers(ty))) {
  | Sig(Closed(items)) => Some(items)
  /* No other form has members written out. */
  | _ => None
  };

let rec type_members = (~at: place=[], items): list((place, type_member)) =>
  List.concat_map(
    Sig.members(ClosedSig.items(items)), ~f=(member: Sig.member) =>
    switch (member) {
    | TypeAbstract(x, params) => [(at @ [x], IsHidden(params))]
    | TypeManifest(x, def) => [
        (
          at @ [x],
          IsDefined({
            at,
            def,
          }),
        ),
      ]
    | Val(x, ty) =>
      Option.value_map(
        written_out(ty),
        ~default=[],
        ~f=type_members(~at=at @ [x]),
      )
    }
  );

/* The hidden type that the one at [place] is, by its place, if it is defined as
   one or hidden itself. */
let hidden_place = (members, place: place): option(place) => {
  let rec go = (~seen, place) =>
    if (List.mem(seen, place, ~equal=equal_place)) {
      None;
    } else {
      switch (List.Assoc.find(members, place, ~equal=equal_place)) {
      | Some(IsHidden(_)) => Some(place)
      | Some(IsDefined({ at, def })) =>
        switch (term_of(strip_wrappers(def))) {
        | TypeMember({ up, path }) when up <= List.length(at) =>
          go(
            ~seen=[place, ...seen],
            List.take(at, List.length(at) - up) @ path,
          )
        /* It is defined as something else, or as a type further out. */
        | _ => None
        }
      | None => None
      };
    };
  go(~seen=[], place);
};

/* [s2] with its hidden types hidden where [s1] hides them, if a type has the same
   names in both: `{ type T; type U = T }` and `{ type U; type T = U }` say the
   same. */
let hidden_alike =
    (
      s1: Grammar.signature(IdTagged.IdTag.t),
      s2: Grammar.signature(IdTagged.IdTag.t),
    )
    : Grammar.signature(IdTagged.IdTag.t) => {
  let members1 = type_members(Sig.closed(s1));
  let members2 = type_members(Sig.closed(s2));
  /* The place in [s2] of a type that it is to hide at another, and that one. */
  let moved =
    List.filter_map(members1, ~f=((place, member)) =>
      switch (member) {
      | IsDefined(_) => None
      | IsHidden(_) =>
        hidden_place(members2, place)
        |> Option.filter(~f=from =>
             !equal_place(from, place)
             && Option.equal(
                  equal_place,
                  hidden_place(members1, from),
                  Some(place),
                )
           )
        |> Option.map(~f=from => (from, place))
      }
    );
  /* The places that are to hide one, with its parameters. */
  let hides =
    List.filter_map(moved, ~f=((from, place)) =>
      switch (List.Assoc.find(members2, from, ~equal=equal_place)) {
      | Some(IsHidden(params)) => Some((place, params))
      | Some(IsDefined(_))
      | None => None
      }
    );
  /* From an item of the module [at], [out] signatures up and then down. */
  let rec reference = (~at: place, to_: place) =>
    switch (at, to_) {
    | ([x, ...at], [y, _, ..._]) when String.equal(x, y) =>
      reference(~at, List.tl_exn(to_))
    | _ => (List.length(at), to_)
    };
  let rec move = (~at: place, items) => {
    let typ =
      map_refs_out(~f=(~out, path, ty) => {
        let (term, rewrap) = unwrap(ty);
        let to_ =
          out <= List.length(at)
            ? List.Assoc.find(
                moved,
                List.take(at, List.length(at) - out) @ path,
                ~equal=equal_place,
              )
            : None;
        switch (term, to_) {
        | (TypeMember({ up, _ }), Some(to_)) =>
          let (out', path) = reference(~at, to_);
          TypeMember({
            up: up - out + out',
            path,
          })
          |> rewrap;
        /* Only references come here, and this one is to no type that moved. */
        | _ => ty
        };
      });
    ClosedSig.map(
      (item: Sig.t) =>
        switch (item.term, Sig.member_of_item(item)) {
        | (SigTypeAbstract(tp), Some(TypeAbstract(x, _))) =>
          switch (
            List.Assoc.find(moved, at @ [x], ~equal=equal_place),
            TPat.alias_head(tp),
          ) {
          | (None, _)
          | (_, None) => item
          | (Some(to_), Some((_, head, _))) =>
            let (up, path) = reference(~at, to_);
            let def =
              TypeMember({
                up,
                path,
              })
              |> temp;
            {
              ...item,
              term: SigType(head, def),
            };
          }
        | (SigType(tp, _), Some(TypeManifest(x, _)))
            when List.Assoc.mem(hides, at @ [x], ~equal=equal_place) =>
          let params =
            List.Assoc.find_exn(hides, at @ [x], ~equal=equal_place);
          {
            ...item,
            term: Sig.abstract_item(tp, params).term,
          };
        | (_, Some(Val(x, ty))) =>
          Sig.map_typ(
            _ =>
              switch (written_out(ty)) {
              | Some(items) =>
                Sig(Closed(move(~at=at @ [x], items))) |> temp
              | None => typ(ty)
              },
            item,
          )
        | (_, Some(TypeManifest(_) | TypeAbstract(_)) | None) =>
          Sig.map_typ(typ, item)
        },
      items,
    );
  };
  List.is_empty(moved) ? s2 : Closed(move(~at=[], Sig.closed(s2)));
};

/* Two signatures opened together: the items of each, read on their own, with one
   new type variable, bound in the ctx returned, for each type that either hides
   at the same path. So two hidden types that correspond are one type of which
   nothing is known, whatever else is compared. [as_members] takes a type made of
   these, which are the [variables], back to the members it is made of. */
type opened = {
  ctx: Ctx.t,
  items1: list(Sig.t),
  items2: list(Sig.t),
  variables: list(TyVar.t),
  as_members: t => t,
};

let open_together =
    (
      ctx: Ctx.t,
      s1: Grammar.signature(IdTagged.IdTag.t),
      s2: Grammar.signature(IdTagged.IdTag.t),
    )
    : opened => {
  let as_type = s => Sig(s) |> temp;
  if (!may_hide(as_type(s1)) && !may_hide(as_type(s2))) {
    {
      ctx,
      items1: resolved_items(s1),
      items2: resolved_items(s2),
      variables: [],
      as_members: Fn.id,
    };
  } else {
    let free = lazy(free_vars(as_type(s1)) @ free_vars(as_type(s2)));
    let opened: ref(list((list(string), TyVar.t))) = ref([]);
    let ctx = ref(ctx);
    let hidden = ({ path, params }) => {
      let x =
        switch (
          List.Assoc.find(opened^, path, ~equal=List.equal(String.equal))
        ) {
        | Some(x) => x
        | None =>
          let x =
            TyVar.fresh(
              ~taken=
                x =>
                  is_bound(ctx^, x)
                  || List.mem(Lazy.force(free), x, ~equal=TyVar.equal),
              TyVar.of_written(String.concat(~sep=".", path)),
            );
          opened := [(path, x), ...opened^];
          ctx :=
            bind_apart(
              ~typ_kind=Sig.hidden_kind(params),
              ctx^,
              Var(x) |> TPat.fresh,
            );
          x;
        };
      Var(x) |> temp;
    };
    let read = read_items(~hidden, ~signature=signature_named(ctx^));
    let items1 = read(s1);
    let items2 = read(hidden_alike(s1, s2));
    {
      ctx: ctx^,
      items1,
      items2,
      variables: List.map(opened^, ~f=snd),
      as_members:
        List.is_empty(opened^)
          ? Fn.id
          : (
            ty =>
              to_member_refs_from(
                ~up=0,
                ~place=
                  (x, labels) =>
                    /* From a hidden type nothing is projected. */
                    List.is_empty(labels)
                      ? List.find_map(opened^, ~f=((path, y)) =>
                          Option.some_if(TyVar.equal(x, y), path)
                        )
                      : None,
                ty,
              )
          ),
    };
  };
};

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

/* [ty], a type function that has no definition, written as one: `abs a -> M.T(a)`
   for the hidden type `M.T`. The two are one type, and this is how it compares
   with another that is written. None if [ty] is anything else. */
let written_as_function = (ctx: Ctx.t, ty: t): option(t) => {
  let arity =
    switch (term_of(ty)) {
    | ProdProjection(_) =>
      hidden_type_params(ctx, ty) |> Option.map(~f=List.length)
    | Var(x) when Ctx.is_abstract(ctx, x) =>
      switch (Ctx.lookup_tvar_typ_kind(ctx, x)) {
      | Some(Arrow(params, _)) => Some(List.length(params))
      | Some(Type | Unknown)
      | None => None
      }
    /* Only these name a type that has no definition. */
    | _ => None
    };
  switch (arity) {
  | None
  | Some(0) => None
  | Some(n) =>
    let deferred = List.init(n, ~f=_ => ExplicitNonlabel |> temp);
    let arg =
      switch (deferred) {
      | [slot] => slot
      | slots => TypTuple(slots) |> temp
      };
    TypDeferral.expand(~annotation=temp(TypTuple([])).annotation, ty, arg);
  };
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
      | (Var(n1), Var(n2)) => TyVar.equal(n1, n2) /* both unresolvable in ctx */
      | (Sig(Open(_)), _)
      | (_, Sig(Open(_))) => raise(Sig.OpenSignature)
      | (Sig(sx), Sig(sy)) =>
        /* Order-insensitive, as in [meet]. */
        let { ctx, items1, items2, _ } = open_together(ctx, sx, sy);
        let mx = Sig.members(items1);
        let my = Sig.members(items2);
        /* A hole stands for members that a value may have. */
        Bool.equal(Sig.has_hole_item(items1), Sig.has_hole_item(items2))
        && same_member_names(mx, my)
        && List.for_all(
             ~f=
               (m: Sig.member) =>
                 switch (m) {
                 | Val(x, t1) =>
                   Sig.find_value(my, x)
                   |> Option.value_map(~default=false, ~f=go(ctx, t1))
                 | TypeManifest(n, t1) =>
                   Sig.find_type_def(my, n)
                   |> Option.value_map(~default=false, ~f=go(ctx, t1))
                 | TypeAbstract(n, params) =>
                   Sig.find_hidden_type(my, n)
                   |> Option.exists(~f=params' =>
                        List.length(params) == List.length(params')
                      )
                 },
             mx,
           );
      | (List(x), List(y)) => go(ctx, x, y)
      | (Arrow(x1, y1), Arrow(x2, y2)) =>
        go(ctx, x1, x2) && go(ctx, y1, y2)
      | (Prod(xs), Prod(ys)) =>
        List.length(xs) == List.length(ys)
        && List.for_all2_exn(xs, ys, ~f=go(ctx))
      | (TupLabel(l1, x), TupLabel(l2, y)) =>
        fast_equal(l1, l2) && go(ctx, x, y)
      /* A bad entry is a sort error, left as written (a signature in one
         stays open), so it is compared as written, as a label is above. */
      | (Sum(xs), Sum(ys)) =>
        ConstructorMap.equal_with_written(
          ~written=fast_equal,
          go(ctx),
          xs,
          ys,
        )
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
      | (TypAbs(_), Var(_) | ProdProjection(_)) =>
        Option.exists(written_as_function(ctx, b), ~f=go(ctx, a))
      | (Var(_) | ProdProjection(_), TypAbs(_)) =>
        Option.exists(written_as_function(ctx, a), ~f=a => go(ctx, a, b))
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

   Where a parameter is used only in part, `a.x`, all of it counts: two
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
  let rec written_entries = (tuple: t): option(list(t)) =>
    switch (term_of(strip_wrappers(tuple))) {
    | Prod(tys) =>
      let duplicate_labels =
        LabeledTuple.get_duplicate_labels(match_tup_label, tys);
      Some(remove_duplicate_labels(~duplicate_labels, tys));
    | ProdExtension(t1, t2) =>
      let* tys1 = written_entries(t1);
      let* tys2 = written_entries(t2);
      switch (product_extension(tys1, tys2)) {
      | Prod(tys) => Some(tys)
      /* It is always a tuple. */
      | _ => None
      };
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
      written_entries(ty) |> Option.value_map(~default=none, ~f=all)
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
        | Sig(_)
        | TypeMember(_) => here(reduct)
        };
      } else {
        used;
      };
    | List(ty)
    | TupLabel(_, ty) => all([ty])
    | Arrow(t1, t2) => all([t1, t2])
    | Prod(_) =>
      written_entries(ty) |> Option.value_map(~default=none, ~f=all)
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
    | TypeMember(_) => none
    /* Substitution leaves a proof's expression alone. */
    | ProofOf(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_) => none
    };
  };
  go(~bound=[], ~calls=[], ~visits=TypWalk.visits(), fn);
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

/* The types [ty] is made of, itself included, one object once, however often it
   is held, counted no further than [limit].

   What goes through a type below a growing call has to take each object once
   too. An argument that doubles at each step, `P((a, a))`, is one object more
   at each, and too much to walk through as a tree after a few. */
let size_up_to = (limit: int, ty: t): int => {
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

/* The most work a meet does below a recursive function called at arguments
   that changed: all that TypWalk.work counts, which is types met, gone through,
   reduced and unfolded, plus the nodes of the arguments; and how many such calls
   it follows into each other. */
let max_growing_work = 20_000;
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
    | Projector(_)
    | TupLabel(_) => lazy(is_hole(ctx, ty))
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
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
   that is only written in another way is seen not to have changed. [shown]: [at],
   as [anonymous]. */
type call = {
  fn: t,
  at: t,
  shown: t,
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
   those in it, and the [sides] are [anonymous]. With others it is [family] at
   those, and [name] is [family] at its own. */
type assumed = {
  calls: (option(call), option(call)),
  sides: list(t),
  variables: list(TyVar.t),
  name: TyVar.t,
  family: TyVar.t,
  as_both: bool,
  is1: Lazy.t(bool),
  is2: Lazy.t(bool),
  mutable came_up: bool,
  mutable at_others: bool,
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

let has_signature: t => bool =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Sig(_) => true
    /* Whether another form has one is a question for its parts. */
    | _ => false
    }
  );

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

/* Whether [side], one of two types, lists all that their meet [met] does, beside
   the parts that both have: the entries of a sum, the members of a signature, and
   how many types a `poly` or an `abs` takes. A hole for them says less than the thing itself, and the meet
   has what the other side says. The two are of one form, or this is not asked of
   them: another form is met by what it reduces to. The entries of tuples need no
   look, as there are as many on both sides. */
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
  | (Poly(tp, _), Poly(tp_met, _))
  | (TypAbs(tp, _), TypAbs(tp_met, _)) =>
    !TPat.binds_any_number(tp) || TPat.binds_any_number(tp_met)
  | (Sig(items), Sig(met)) =>
    let items = ClosedSig.items(Sig.closed(items));
    let met = ClosedSig.items(Sig.closed(met));
    let members = List.filter_map(items, ~f=Sig.member_of_item);
    List.for_all(List.filter_map(met, ~f=Sig.member_of_item), ~f=member =>
      List.exists(members, ~f=Sig.same_kind(member))
    )
    && Bool.equal(Sig.has_hole_item(items), Sig.has_hole_item(met));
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
   turns out to be one of the two; for one that came up under other names,
   `rec X -> abs p -> …` at them.

   Without arguments that change, finitely many pairs can come up, and this
   ends: those that do not matter are left out of every call that a definition
   makes to itself ([without_idle_calls]), so they are in neither side of a pair,
   and a new name for a variable is no change.

   With arguments that change it may not: `P((a, a))` below `P(a)` is a new pair
   at every step. What is below such a call is [growing], and limited by [work] and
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
   binder ([shared_binders]).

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
      shown: fst(anonymous([at])) |> List.hd_exn,
    };
  };
  let at_variables = (family, variables) =>
    TypParamAp(
      Var(family) |> temp,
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
    | Some((i, { name, family, as_both, is1, is2, _ } as pair)) =>
      let at_others = !List.equal(TyVar.equal, variables, pair.variables);
      pair.came_up = true;
      pair.at_others = pair.at_others || at_others;
      Some({
        ty: at_others ? at_variables(family, variables) : Var(name) |> temp,
        left: as_both,
        right: as_both,
        is1,
        is2,
        /* What is unmatched in the pair is found where it came up first, by the
           names it has there. */
        unmatched: at_others ? variables : [],
        on: List.length(assumed) - 1 - i,
        blocked: false,
      });
    | None =>
      let changed = (call, before) =>
        switch (call, before) {
        | (Some(call), Some(before)) =>
          same(call.fn, before.fn) && !same(call.shown, before.shown)
        | (Some(_) | None, Some(_) | None) => false
        };
      let grows =
        List.exists(assumed, ~f=({ calls: (c1, c2), _ }) =>
          changed(fst(calls), c1) || changed(snd(calls), c2)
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
        let family =
          TyVar.fresh(
            ~taken=x => is_bound(ctx, x) || TyVar.equal(x, name),
            name,
          );
        let tp_family: TPat.t = Var(family) |> TPat.temp;
        /* [name] and [family] in the meet made of the pair, bound. */
        let closed = (pair: assumed, ty) => {
          let free = free_vars(ty);
          let uses = List.mem(free, ~equal=TyVar.equal);
          if (pair.at_others && (uses(name) || uses(family))) {
            let binders: list(TPat.t) =
              List.map(variables, ~f=x => (Var(x): TPat.term) |> TPat.temp);
            let binder: TPat.t =
              switch (binders) {
              | [tp] => tp
              | _ => (Tuple(binders): TPat.term) |> TPat.temp
              };
            let own = at_variables(family, variables);
            let body = TypAbs(binder, subst(own, tp, ty)) |> temp;
            subst(Rec(tp_family, body) |> temp, tp_family, own);
          } else {
            uses(name) ? Rec(tp, ty) |> temp : ty;
          };
        };
        let place = List.length(assumed);
        let rec go = (~as_both, ~is1, ~is2) => {
          let before = known.resting;
          let pair = {
            calls,
            sides,
            variables,
            name,
            family,
            as_both,
            is1,
            is2,
            came_up: false,
            at_others: false,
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
              bind_apart(bind_apart(ctx, tp), tp_family),
              ty1',
              ty2',
            )
            |> Option.map(~f=met =>
                 {
                   ...met,
                   ty: met.left || met.right ? met.ty : closed(pair, met.ty),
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
    | ProdExtension(_) => reduce_head(ctx, ty)
    | ProdProjection(_) =>
      let (head, blocked) = reduce_head(ctx, ty);
      /* So is a hidden type, by its path. */
      (same(head, ty) ? ty : head, blocked);
    | TupLabel(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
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
    | TypeMember(_)
    | Sig(_) => (ty, false)
    };
  /* [ty] without what only wraps a type. */
  let rec unwrapped = ty =>
    switch (term_of(ty)) {
    | Parens(ty)
    | Projector(_, ty)
    | TupLabel({ term: ExplicitNonlabel, _ }, ty) => unwrapped(ty)
    /* Any other form says something of its own. */
    | _ => ty
    };
  /* Not those that name a type of a module. */
  let is_projection = ty =>
    switch (term_of(ty)) {
    | ProdProjection(_) =>
      Option.is_none(hidden_path(ctx, ty))
      && Option.is_none(member_definition(ctx, ty))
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
     have one, but for an item that now refers to a later one (in_order).

     The types that either hides are paired by their paths before any two members
     are compared (open_together), and each member is read on its own, with a
     sibling's definition for the sibling. So what a member's type says of a
     sibling does not depend on the order of the items, or on which pairs were
     compared before. */
  let of_signatures = (xs, ys): option(met) => {
    /* The parts are met in the scope of the types hidden in both. */
    let { ctx, items1, items2, variables, as_members } =
      open_together(ctx, Closed(xs), Closed(ys));
    /* They are bound on the way, as the variable of a `poly` is: a signature
       that hands on a type it hides to itself, `module N : S(T)`, comes up
       again. */
    let meet = meet_under(~bound=variables @ bound);
    let members1 = Sig.members(items1);
    let members2 = Sig.members(items2);
    let hole1 = Sig.has_hole_item(ClosedSig.items(xs));
    let hole2 = Sig.has_hole_item(ClosedSig.items(ys));
    let beyond = (members, others) =>
      List.filter(members, ~f=m =>
        !List.exists(others, ~f=Sig.same_kind(m))
      );
    let only1 = beyond(members1, members2);
    let only2 = beyond(members2, members1);
    if (!List.is_empty(only1) && !hole2 || !List.is_empty(only2) && !hole1) {
      None;
    } else {
      /* `?`, or for a type with parameters also a function of as many to `?`. */
      let is_unknown_def = (~params, def) => {
        let def = weak_head_normalize(ctx, def);
        switch (term_of(def)) {
        | TypAbs(tp, body) =>
          List.length(TPat.binders_of(tp)) == List.length(params)
          && is_unknown(weak_head_normalize(bind_apart(ctx, tp), body))
        /* No other form is a function. */
        | _ => is_unknown(def)
        };
      };
      /* What a member is met to, and whether that is what the first has. */
      let of_typ = (item, ty, other): option((Sig.t, bool)) => {
        let+ met =
          switch (other) {
          | None => Some(is_first(ty))
          | Some(other) => meet(ctx, ty, other)
          };
        note(met);
        (Sig.map_typ(_ => met.ty, item), met.left);
      };
      /* None for an item that declares no member. A hidden type meets one hidden
         in the other signature, or one of unknown definition. */
      let member_met = (item: Sig.t): option(option((Sig.t, bool))) =>
        switch (Sig.member_of_item(item)) {
        | None => Some(None)
        | Some(Val(x, ty)) =>
          of_typ(item, ty, Sig.find_value(members2, x))
          |> Option.map(~f=Option.some)
        | Some(TypeManifest(x, ty)) =>
          switch (Sig.find_hidden_type(members2, x)) {
          | None =>
            of_typ(item, ty, Sig.find_type_def(members2, x))
            |> Option.map(~f=Option.some)
          | Some(params) when is_unknown_def(~params, ty) =>
            left := false;
            is1 := no;
            Some(
              Some((Sig.item_of_member(TypeAbstract(x, params)), false)),
            );
          | Some(_) => None
          }
        | Some(TypeAbstract(x, params)) =>
          switch (
            Sig.find_hidden_type(members2, x),
            Sig.find_type_def(members2, x),
          ) {
          | (Some(params'), _) =>
            List.length(params) == List.length(params')
              ? Some(Some((item, true))) : None
          | (None, Some(def)) when is_unknown_def(~params, def) =>
            right := false;
            is2 := no;
            Some(Some((item, true)));
          | (None, Some(_)) => None
          | (None, None) => Some(Some((item, true)))
          }
        };
      let+ mets = Option.all(List.map(items1, ~f=member_met));
      /* An item keeps its form, and its type as written where the meet is that.
         If a type member's definition is another now, a reference to it no
         longer says what it did, so the type is given as read on its own. */
      let same_types =
        List.for_all2_exn(items1, mets, ~f=(item, met) =>
          switch (item.term, met) {
          | (SigType(_) | SigTypeAbstract(_), Some((_, left))) => left
          | (SigType(_) | SigTypeAbstract(_), None)
          | (
              SigLet(_) | SigModule(_) | Invalid(_) | EmptyHole | MultiHole(_),
              _,
            ) =>
            true
          }
        );
      let items =
        List.zip_exn(ClosedSig.items(xs), mets)
        |> List.filter_map(~f=((written, met)) =>
             switch (met) {
             | None => None
             | Some((_, true)) when same_types => Some(written)
             | Some((item, _)) => Some(Sig.map_typ(as_members, item))
             }
           );
      let hole = hole1 && hole2 ? [TempGrammar.Sig.empty_hole()] : [];
      whole(
        Sig(
          Closed(
            ClosedSig.of_items(
              in_order(
                items
                @ List.map(only2, ~f=member =>
                    Sig.map_typ(as_members, Sig.item_of_member(member))
                  )
                @ hole,
              ),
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
    | (
        Parens(_) | Projector(_) | TupLabel({ term: ExplicitNonlabel, _ }, _),
        _,
      )
    | (
        _,
        Parens(_) | Projector(_) | TupLabel({ term: ExplicitNonlabel, _ }, _),
      ) =>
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
    | _ =>
      switch (of_heads()) {
      | Some(met) => met
      | None => of_forms()
      }
    }
  /* Two types that are their own heads. */
  and of_forms = () =>
    switch (term_of(ty1), term_of(ty2)) {
    /* The hidden type of a module meets only itself, as an abstract type
       variable does. */
    | (ProdProjection(_), ProdProjection(_)) when same(ty1, ty2) => first
    | (TypAbs(_), Var(_) | ProdProjection(_)) =>
      let* ty2 = written_as_function(ctx, ty2);
      let+ ty = part(ty1, ty2);
      whole(ty);
    | (Var(_) | ProdProjection(_), TypAbs(_)) =>
      let* ty1 = written_as_function(ctx, ty1);
      let+ ty = part(ty1, ty2);
      whole(ty);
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
    | (TupLabel(lab1, ty1'), TupLabel(lab2, ty2')) =>
      /* Labels meet as names and holes. Anything else in a label's place is a
         sort error, left as written (a signature there is not closed), so it is
         compared, not met. */
      let* lab =
        is_label_form(lab1) && is_label_form(lab2)
          ? part(lab1, lab2) : fast_equal(lab1, lab2) ? Some(lab1) : None;
      let+ ty = part(ty1', ty2');
      whole(TupLabel(lab, ty) |> temp);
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
        let* tys = ListUtil.map2_opt(part, tys1, tys2);
        let+ tys = Option.all(tys);
        whole(Prod(tys) |> temp);
      };
    | (Prod(_), _) => None
    | (Sum(sm1), Sum(sm2)) =>
      let+ sm = ConstructorMap.meet(equal, part, sm1, sm2);
      whole(Sum(sm) |> temp);
    | (Sum(_), _) => None
    | (List(ty1), List(ty2)) =>
      let+ ty = part(ty1, ty2);
      whole(List(ty) |> temp);
    | (List(_), _) => None
    | (ProofOf(e1), ProofOf(e2)) =>
      Equality.semantic.exp(e1, e2) ? first : None
    | (ProofOf(_), _) => None
    // We would prefer for this to be a sort difference and never appear in a meet.
    // These get marked in statics but that does not remove them from the utyp's propagated on parents.
    | (ExplicitNonlabel, _) => None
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

let found_meet = (ctx: Ctx.t, ty1: t, ty2: t): option(met) => {
  let find = (~by_definitions) => {
    let known = {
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
let meet = (ctx: Ctx.t, ty1: t, ty2: t): option(t) =>
  Option.map(found_meet(ctx, ty1, ty2), ~f=({ ty, _ }: met) => ty);

let has_synswitch =
  somewhere(ty =>
    switch (term_of(ty)) {
    | Unknown(SynSwitch) => true
    /* Any other form is what it says. */
    | _ => false
    }
  );
let rec match_synswitch = (t1: t, t2: t): t =>
  has_synswitch(t1) ? match_within(t1, t2) : t1
and match_within = (t1, t2) => {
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
  | (TypeMember(_), _)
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

let rec written_params = (def: t): list(TPat.t) =>
  switch (term_of(strip_wrappers(def))) {
  | TypAbs(tp, _) => TPat.binders_of(tp)
  /* A recursive family, `rec T -> abs a -> ...`. */
  | Rec(_, body) => written_params(body)
  /* No other form takes arguments. */
  | _ => []
  };

/* How many parameters a type member takes, its definition being [def]; None if
   that is unknown. */
let member_arity = (ctx: Ctx.t, def: t): option(int) => {
  let def = weak_head_normalize(ctx, def);
  is_unknown(def)
    ? None
    : Some(
        hidden_type_params(ctx, def)
        |> Option.value(~default=written_params(def))
        |> List.length,
      );
};

type awaited = {
  stand_in: TyVar.t,
  path: list(string),
  arity: int,
};

let awaited_equal = (a: awaited, b: awaited): bool =>
  TyVar.equal(a.stand_in, b.stand_in)
  && List.equal(String.equal, a.path, b.path)
  && Int.equal(a.arity, b.arity);

type in_body = {
  ty: t,
  awaits: bool,
};

let sig_in_body =
    (ctx: Ctx.t, ty: t): option((list(Sig.t), list(awaited))) =>
  head_sig(ctx, ty)
  |> Option.map(~f=s => {
       let awaited = ref([]);
       let hidden = ({ path, params }) => {
         /* No name of a program has a dot in it. */
         let stand_in =
           TyVar.of_written(String.concat(~sep=".", ["this", ...path]));
         if (!List.exists(awaited^, ~f=a => TyVar.equal(a.stand_in, stand_in))) {
           awaited :=
             [
               {
                 stand_in,
                 path,
                 arity: List.length(params),
               },
               ...awaited^,
             ];
         };
         Var(stand_in) |> temp;
       };
       let signature = signature_named(ctx);
       let items =
         hides(ctx, ty)
           ? read_items(~hidden, ~signature, s) : read_items(~signature, s);
       (items, List.rev(awaited^));
     });

let define_awaited =
    (
      ctx: Ctx.t,
      ~member: (~is_type: bool, string) => option(TyVar.t),
      awaited: list(awaited),
      ty: t,
    )
    : in_body => {
  let definition = ({ path, arity, _ }) => {
    let sibling = (~is_type, label) =>
      member(~is_type, label) |> Option.map(~f=name => Var(name) |> temp);
    switch (path) {
    | [] => None
    | [label] =>
      sibling(~is_type=true, label)
      |> Option.filter(~f=def =>
           member_arity(ctx, def) |> Option.for_all(~f=Int.equal(arity))
         )
    | [label, ...labels] =>
      sibling(~is_type=false, label) |> Option.map(~f=project(_, labels))
    };
  };
  let known = {
    ty,
    awaits: false,
  };
  if (List.is_empty(awaited)) {
    known;
  } else {
    let mentioned = mentioned_vars(ty);
    List.fold(awaited, ~init=known, ~f=({ ty, awaits }, a) =>
      if (List.mem(mentioned, a.stand_in, ~equal=TyVar.equal)) {
        let def = definition(a);
        {
          ty:
            subst(
              Option.value(def, ~default=Unknown(Internal) |> temp),
              Var(a.stand_in) |> TPat.fresh,
              ty,
            ),
          awaits: awaits || Option.is_none(def),
        };
      } else {
        {
          ty,
          awaits,
        };
      }
    );
  };
};

/* The signature [ty], each type it hides defined as the module of type [from]
   that it is given to defines it. The module goes by a name of its own, the path
   returned, bound in the ctx returned: a type that it hides too is known by that
   path. */
let filled_in = (ctx: Ctx.t, ~from: t, ty: t): (Ctx.t, t, t) => {
  /* A keyword, so no name of the program. It is the same one each time, as
     what is asked of the context is compared between checks. */
  let module_ =
    TyVar.fresh(~taken=is_bound(ctx), TyVar.of_written("module"));
  let inner =
    Ctx.extend(
      ctx,
      VarEntry({
        name: module_,
        id: Id.invalid,
        typ: from,
        custom_statics: None,
        stands_for: None,
      }),
    );
  let path = Var(module_) |> temp;
  let define = (~params, labels) => {
    let def = project(path, labels);
    let is_member =
      Option.is_some(hidden_path(inner, def))
      || Option.is_some(member_definition(inner, def));
    let same_arity =
      member_arity(inner, def)
      |> Option.for_all(~f=Int.equal(List.length(params)));
    is_member && same_arity ? Some(def) : None;
  };
  (inner, path, define_hidden(~define, inner, ty));
};

let fill_hidden = (ctx: Ctx.t, ~from: t, ty: t): t => {
  let (inner, _, filled) = filled_in(ctx, ~from, ty);
  leave_scope(~inner, ~outer=ctx, filled);
};

type coercion = {
  filled: t,
  ty: t,
};

let rec mark_hidden = (ctx: Ctx.t, ~hidden_by: t, ty: t): t => {
  let (term, rewrap) = unwrap(ty);
  switch (term, term_of(head_type(ctx, hidden_by))) {
  | (Sig(Closed(items)), Sig(_)) =>
    let members =
      signature_named(ctx, hidden_by)
      |> Option.value_map(~default=[], ~f=s => sig_members(s));
    let mark = (item: Sig.t): Sig.t =>
      switch (Sig.member_of_item(item)) {
      | Some(TypeManifest(label, _))
          when Option.is_some(Sig.find_hidden_type(members, label)) =>
        Sig.map_typ(hidden_as(Var(TyVar.of_written(label)) |> temp), item)
      | Some(Val(label, _)) =>
        switch (Sig.find_value(members, label)) {
        | Some(hidden_by) => Sig.map_typ(mark_hidden(ctx, ~hidden_by), item)
        | None => item
        }
      | Some(TypeManifest(_) | TypeAbstract(_))
      | None => item
      };
    Sig(Closed(ClosedSig.map(mark, items))) |> rewrap;
  | (Prod(tys), Prod(hidden_by)) =>
    Util.ListUtil.map2_opt(
      (ty, hidden_by) => mark_hidden(ctx, ~hidden_by, ty),
      tys,
      hidden_by,
    )
    |> Option.value_map(~default=ty, ~f=tys => Prod(tys) |> rewrap)
  | (TupLabel(label, ty), TupLabel(_, hidden_by)) =>
    TupLabel(label, mark_hidden(ctx, ~hidden_by, ty)) |> rewrap
  /* Only these are coerced to hide a type (coerce). */
  | _ => ty
  };
};

/* [within]: whether these are parts of the types to coerce. A recursive type in
   one is only compared: there is no end to its own parts. */
let rec coerce =
        (~within=false, ctx: Ctx.t, ~seal: bool, ~from: t, to_: t)
        : option(coercion) =>
  switch (meet(ctx, from, to_)) {
  | Some(ty) =>
    Some({
      filled: ty,
      ty,
    })
  | None when within && (is_recursive(ctx, from) || is_recursive(ctx, to_)) =>
    None
  | None =>
    let (from, to_head) = (head_type(ctx, from), head_type(ctx, to_));
    switch (term_of(from), term_of(to_head)) {
    | (Sig(_), Sig(_)) =>
      let (inner, path, filled) = filled_in(ctx, ~from, to_head);
      if (provides(inner, ~path, ~from, to_head)) {
        let filled = leave_scope(~inner, ~outer=ctx, filled);
        Some({
          filled,
          ty: seal ? to_ : filled,
        });
      } else {
        None;
      };
    | (Prod(froms), Prod(tos)) =>
      let* parts =
        ListUtil.map2_opt(
          (from, to_) => coerce(~within=true, ctx, ~seal, ~from, to_),
          froms,
          tos,
        );
      let+ parts = Option.all(parts);
      let tuple = part => Prod(List.map(parts, ~f=part)) |> temp;
      {
        filled: tuple(({ filled, _ }) => filled),
        ty: tuple(({ ty, _ }) => ty),
      };
    | (TupLabel(l1, from), TupLabel(l2, to_)) when fast_equal(l1, l2) =>
      let+ { filled, ty } = coerce(~within=true, ctx, ~seal, ~from, to_);
      {
        filled: TupLabel(l2, filled) |> temp,
        ty: TupLabel(l2, ty) |> temp,
      };
    /* Only a module has members to drop or hide. */
    | _ => None
    };
  }
/* Whether the module that [path] leads to, of type [from], has all that [to_] says
   it has, where a type that [to_] hides is the module's. The members of both are
   read through the path, so each type of the module is the same one in both,
   hidden by either or not. Of two recursive types there is no end to the
   parts. */
and provides = (~within=false, ctx: Ctx.t, ~path: t, ~from: t, to_: t): bool =>
  is_consistent(ctx, from, to_)
  || !(within && is_recursive(ctx, from) && is_recursive(ctx, to_))
  && (
    switch (head_sig(ctx, from), head_sig(ctx, to_)) {
    | (Some(from), Some(to_)) =>
      let have = sig_members(~self=path, from);
      let missing = Sig.has_hole_item(Sig.items(from));
      let member = name => project(path, [name]);
      List.for_all(sig_members(~self=path, to_), ~f=(wanted: Sig.member) =>
        switch (wanted) {
        | Val(x, ty) =>
          switch (Sig.find_value(have, x)) {
          | Some(from) =>
            provides(~within=true, ctx, ~path=member(x), ~from, ty)
          | None => missing
          }
        | TypeManifest(x, ty) =>
          Sig.has_type(have, x)
            ? is_consistent(ctx, member(x), ty) : missing
        | TypeAbstract(x, params) =>
          Sig.has_type(have, x)
            ? member_arity(ctx, member(x))
              |> Option.for_all(~f=Int.equal(List.length(params)))
            : missing
        }
      );
    | (Some(_), None)
    | (None, _) => false
    }
  );

let coerce = (ctx: Ctx.t, ~seal: bool, ~from: t, to_: t) =>
  coerce(ctx, ~seal, ~from, to_);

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
  | ExplicitNonlabel
  | Label(_)
  | Poly(_)
  | TypAbs(_)
  | ProofOf(_) => true
  | Var(_)
  | Prod(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | ProdProjection(_)
  | ProdExtension(_)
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
let get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) => {
  let held = (ty: t): t =>
    switch (term_of(ty)) {
    | Unknown(Hole(MultiHole([Typ(ty)]))) => ty
    /* Every other form is the type itself. */
    | _ => ty
    };
  let unfolded =
    Option.bind(unfold_recursive(ctx, ty), ~f=ty =>
      unfold_recursive(ctx, held(ty))
    );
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
    | Sig(_)
    | TypeMember(_) => None
    }
  );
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
  | TypeMember(_)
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
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Prod(_)
  | Sum(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | ExplicitNonlabel
  | TypeMember(_)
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
  | TypeMember(_)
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
  | _ => false
  };

/* The elements of a tuple of two or more. Written bare as an argument, in
   `T(a, b)` or `e@<a, b>`, they are that many arguments, so a single tuple
   argument is written in its own parentheses: `T((a, b))`. */
let tuple_elements = (ty: t): option(list(t)) =>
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
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => None
  };

let arg_of_entry = (ty: t): t =>
  switch (term_of(ty)) {
  | TupLabel({ term: ExplicitNonlabel, _ }, _) => ty
  | TupLabel(_) => Prod([ty]) |> fresh
  /* `TupLabel` is the form of an entry, so no other form is one. */
  | _ => ty
  };

let entry_of_arg = (ty: t): t =>
  switch (term_of(ty)) {
  | Prod([{ term: TupLabel({ term: ExplicitNonlabel, _ }, _), _ }]) => ty
  | Prod([{ term: TupLabel(_), _ } as entry]) => entry
  /* Only the shape above comes from an entry (`arg_of_entry`). */
  | _ => ty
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
  | Var(_)
  | TypeMember(_) => false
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
  | Var(tvar) => TyVar.written(tvar)
  | TypAbs(tv, t) =>
    "abs " ++ pretty_print_tvar(tv) ++ " -> " ++ print_written(t)
  | TypParamAp(t1, t2) =>
    /* a single tuple argument keeps its own parens: `T((a, b))` */
    let arg =
      Option.is_some(tuple_elements(t2))
        ? "(" ++ print_written(t2) ++ ")" : print_written(t2);
    print_head(t1) ++ "(" ++ arg ++ ")";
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
    ++ List.fold_left(
         ~f=(acc, t) => acc ++ ", " ++ print_written(t),
         ~init=print_written(t0),
         ts,
       )
    ++ ")"
  | ProdProjection(t, label) => print_head(t) ++ "." ++ print_written(label)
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
  | Sig(s) =>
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
    ++ String.concat(~sep="; ", List.map(~f=sig_item_str, Sig.items(s)))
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
/* The head [ty] of a postfix form, `T(a)` or `T.l`: another postfix form or
   a type in its own brackets as is, any other compound type in parentheses,
   as `(abs a -> a)(Int)` is not `abs a -> a(Int)`. */
and print_head = (ty: t): string =>
  switch (term_of(ty)) {
  | Parens(ty)
  | Projector(_, ty) => print_head(ty)
  | TypParamAp(_)
  | ProdProjection(_)
  | Prod(_) => print_written(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdExtension(_)
  | TypAbs(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => paren_pretty_print(ty)
  };

let pretty_print = (ty: t): string => print_written(written_apart(ty));

/* Written out at every place that holds it, a type of a few objects can be a text
   without end. */
let max_short = 200;
let pretty_print_short = (ty: t): string => {
  let written = ref(0);
  let rec is_short = ty => {
    written := written^ + 1;
    written^ <= max_short && List.for_all(parts(ty), ~f=is_short);
  };
  is_short(ty) ? pretty_print(ty) : "…";
};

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
    | TypeMember(_)
    | ProofOf(_) => ()
    /* Syntactic, not `Sig.members`: an item whose name is a hole still
       prints. */
    | Sig(s) =>
      List.iter(
        ~f=item => Option.iter(~f=collect_ann_ids, Sig.typ_of_item(item)),
        Sig.items(s),
      )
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
  | (ExplicitNonlabel, ExplicitNonlabel) => []
  | (ExplicitNonlabel, _) => get_ids()
  | (TypeMember(r1), TypeMember(r2))
      when
        Int.equal(r1.up, r2.up) && List.equal(String.equal, r1.path, r2.path) =>
    []
  | (TypeMember(_), _) => get_ids()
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
