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
  | ProofOf
  | ProdProjection
  | ProdExtension
  | Sig
  | TypeMember
  | Escaped
  | Implicit;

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

/* ==================== Implicit module binders ====================
   `Implicit(mp)` is a component of an arrow domain that binds a module
   variable, with the signature the MPat carries (`?` when unannotated), in
   the later components of the domain and in the codomain. Everywhere else
   the component behaves as its signature. */
let implicit_binder = (mp: MPat.t): option((Var.t, t)) =>
  switch (MPat.binder(mp)) {
  | Some((x, Some(sig_))) => Some((x, sig_))
  | Some((x, None)) => Some((x, Unknown(Internal) |> temp))
  | None => None
  };

let implicit_sig = (mp: MPat.t): t =>
  switch (implicit_binder(mp)) {
  | Some((_, sig_)) => sig_
  | None => Unknown(Internal) |> temp
  };

let rec strip_parens = (ty: t): t =>
  switch (term_of(ty)) {
  | Parens(ty) => strip_parens(ty)
  | _ => ty
  };

/* The binder a domain component introduces, if it is an implicit one. */
let component_binder = (c: t): option((Var.t, t)) =>
  switch (term_of(strip_parens(c))) {
  | Implicit(mp) => implicit_binder(mp)
  | _ => None
  };

/* The top-level components of an arrow domain: a tuple's items, else the
   domain itself. */
let dom_items = (dom: t): list(t) =>
  switch (term_of(strip_parens(dom))) {
  | Prod(ts) => ts
  | _ => [dom]
  };

/* Rebuild a domain from its transformed items, keeping the tuple node. */
let rebuild_dom = (dom: t, items: list(t)): t =>
  switch (term_of(strip_parens(dom)), items) {
  | (Prod(_), _) => {
      ...strip_parens(dom),
      term: Prod(items),
    }
  | (_, [item]) => item
  | (_, items) => Prod(items) |> temp
  };

let implicit_binders = (dom: t): list((Var.t, t)) =>
  List.filter_map(~f=component_binder, dom_items(dom));

let has_implicit_binders = (dom: t): bool =>
  !List.is_empty(implicit_binders(dom));

let binder_names = (bs: list((Var.t, t))): list(Var.t) =>
  List.map(~f=fst, bs);

/* Each domain item paired with the binders of the items before it. */
let dom_items_scoped = (dom: t): list((list((Var.t, t)), t)) =>
  List.fold_left(
    ~f=
      ((before, acc), c) =>
        (
          before @ Option.to_list(component_binder(c)),
          [(before, c), ...acc],
        ),
    ~init=([], []),
    dom_items(dom),
  )
  |> snd
  |> List.rev;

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
  | ProofOf(_) => ProofOf
  | ProdProjection(_) => ProdProjection
  | ProdExtension(_) => ProdExtension
  | Sig(_) => Sig
  | TypeMember(_) => TypeMember
  | Escaped(_) => Escaped
  | Implicit(_) => Implicit;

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
  | ProofOf => "Proof type"
  | ProdProjection => "Tuple projection"
  | ProdExtension => "Tuple extension"
  | Sig => "Signature type"
  | TypeMember => "Type member"
  | Escaped => "Escaped abstract type"
  | Implicit => "Implicit module binder";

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
  | Sum(_)
  | Poly(_)
  | ProofOf(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_)
  | Escaped(_) => false
  | Implicit(_) => false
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
  | Sig(_)
  | Escaped(_)
  | Implicit(_)
  | TypeMember(_) => ty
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
  | Sig(_)
  | Escaped(_)
  | Implicit(_)
  | TypeMember(_) => None
  };
let match_tup_label = ty => {
  switch (match_tup_optional_label(ty)) {
  | Some((Some(name), t')) => Some((name, t'))
  | _ => None
  };
};

/* What a substituted name is bound as: a type variable, replaced wherever it
   occurs; a module, replaced only where it roots a path (`m.T`); a
   signature's type member, replaced at its `TypeMember` leaves. [`Type] is
   a name replaced only where it is a type, not where it roots a path. */
type binder = [
  | `TVar
  | `Var
  | `Type
  | `TypeMember
];

/* The free variables of [ty] that substituting for a [binder] would
   replace: every one for a type variable, only path roots for a module,
   only types for [`Type], only `TypeMember` leaves for a type member. A
   closed signature's members bind nothing: see [close]. A path root is
   bound by a value member, which is named as written. */
let rec free_vars =
        (~binder: binder=`TVar, ~bound=[], ~bound_roots=[], ty: t)
        : list(TyVar.t) => {
  let go = free_vars(~binder, ~bound, ~bound_roots);
  let root_bound = v =>
    Option.exists(TyVar.as_written(v), ~f=x =>
      List.mem(bound_roots, x, ~equal=String.equal)
    );
  switch (term_of(ty)) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel => []
  | TypeMember(name) =>
    switch (binder) {
    | `TypeMember => [TyVar.of_written(name)]
    | `TVar
    | `Type
    | `Var => []
    }
  | Var(v) =>
    switch (binder) {
    | `TVar
    | `Type when !List.mem(bound, v, ~equal=TyVar.equal) => [v]
    | `TVar
    | `Type
    | `Var
    | `TypeMember => []
    }
  /* The label is provenance, not a type: the binder it names is gone. */
  | Escaped(_) => []
  | Parens(ty)
  | Projector(_, ty) => go(ty)
  | List(ty) => go(ty)
  | Arrow(dom, cod) when has_implicit_binders(dom) =>
    /* An implicit binder roots paths in the later components and the
       codomain, like a signature's value member in the later items. */
    let (bound_roots, vs) =
      List.fold_left(
        ~f=
          ((bound_roots, acc), c) =>
            (
              binder_names(Option.to_list(component_binder(c))) @ bound_roots,
              acc @ free_vars(~binder, ~bound, ~bound_roots, c),
            ),
        ~init=(bound_roots, []),
        dom_items(dom),
      );
    vs @ free_vars(~binder, ~bound, ~bound_roots, cod);
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => go(t1) @ go(t2)
  | Implicit(mp) => go(implicit_sig(mp))
  | Sum(sm) => ConstructorMap.free_variables(go, sm)
  | Prod(tys) => List.concat_map(~f=go, tys)
  | ProdProjection(t1, _) =>
    switch (binder, term_of(t1)) {
    | (`Type | `TypeMember, Var(_)) => []
    | (`TVar | `Var, Var(v)) =>
      List.mem(bound, v, ~equal=TyVar.equal) || root_bound(v) ? [] : [v]
    | (_, _) => go(t1)
    }
  | TupLabel(_, ty) => go(ty)
  | Rec(x, ty)
  | Poly(x, ty) =>
    free_vars(
      ~binder,
      ~bound=(x |> TPat.tyvar_of_utpat |> Option.to_list) @ bound,
      ~bound_roots,
      ty,
    )
  | ProofOf(_) => []
  | Sig(Closed(items)) =>
    List.concat_map(
      ~f=
        (m: Sig.member) =>
          switch (m) {
          | Val(_, ty)
          | TypeManifest(_, ty) => go(ty)
          | TypeAbstract(_) => []
          },
      Sig.members(ClosedSig.items(items)),
    )
  /* Written items scope sequentially: a later item may mention an earlier
     type member or root a path at an earlier value member, and a type
     member's name is in scope in its own definition. */
  | Sig(Open(items)) =>
    let (_, _, vs) =
      List.fold_left(
        ~f=
          ((bound, bound_roots, acc), item: Sig.t) => {
            let member = Sig.member_of_item(item);
            let bound =
              switch (member) {
              | Some(TypeManifest(name, _) | TypeAbstract(name)) => [
                  TyVar.of_written(name),
                  ...bound,
                ]
              | Some(Val(_))
              | None => bound
              };
            let vs =
              switch (Sig.typ_of_item(item)) {
              | Some(ty) => free_vars(~binder, ~bound, ~bound_roots, ty)
              | None => []
              };
            let bound_roots =
              switch (member) {
              | Some(Val(name, _)) => [name, ...bound_roots]
              | Some(TypeManifest(_) | TypeAbstract(_))
              | None => bound_roots
              };
            (bound, bound_roots, acc @ vs);
          },
        ~init=(bound, bound_roots, []),
        items,
      );
    vs;
  };
};

/* Number of Unknown constructors in type AST */
let rec count_unknowns = (ty: t): int =>
  switch (ty.term) {
  | Unknown(_) => 1
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | TypeMember(_) => 0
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
  | Poly(_, ty) => count_unknowns(ty)
  | ProofOf(_) => 0
  | ExplicitNonlabel
  | Label(_) => 0
  | TupLabel(_, ty) => count_unknowns(ty)
  | ProdProjection(ty1, _) => count_unknowns(ty1)
  | ProdExtension(ty1, ty2) => count_unknowns(ty1) + count_unknowns(ty2)
  | Escaped(_) => 0
  | Implicit(mp) => count_unknowns(implicit_sig(mp))
  /* A hole item could declare anything, so it counts as one. */
  | Sig(s) =>
    List.fold_left(
      ~f=
        (acc, item: Sig.t) =>
          switch (Sig.member_of_item(item)) {
          | Some(Val(_, ty) | TypeManifest(_, ty)) =>
            acc + count_unknowns(ty)
          | Some(TypeAbstract(_)) => acc
          | None => Sig.is_hole(item) ? acc + 1 : acc
          },
      ~init=0,
      ClosedSig.items(Sig.closed(s)),
    )
  };

let contains_unknown = (ty: t): bool => count_unknowns(ty) > 0;

/* Capture-avoiding substitution of `s` for `x` in `ty`.

   When recursing under a type binder `Poly(tp2, body)` or `Rec(tp2, body)`
   whose name occurs free in `s`, naive substitution would let occurrences of
   that name introduced by substituting `s` be captured by the binder. To
   avoid this, we alpha-rename the clashing binder to a renaming of it
   (`TyVar.fresh`) that is neither `x` nor free in `s` or the body, so the
   substitution cannot reach it, before recursing. The inner subst used for
   renaming is itself capture-avoiding, so repeated collisions are handled
   naturally.

   A closed signature's items name each other only by `TypeMember` leaves
   (see [close]), which only a `TypeMember` substitution touches, and that
   stops at a nested signature's item declaring the name: the leaves after
   it are that item's. Otherwise the items are substituted into
   independently. */
let rec subst = (~binder: binder=`TVar, s: t, x: TPat.t, ty: t): t =>
  switch (TPat.tyvar_of_utpat(x)) {
  | None => ty
  | Some(str) =>
    let avoid_capture = (s: t, tp2: TPat.t, body: t): (TPat.t, t) =>
      switch (TPat.tyvar_of_utpat(tp2)) {
      | Some(name) when List.mem(free_vars(s), name, ~equal=TyVar.equal) =>
        let taken = [str, ...free_vars(s)] @ free_vars(body);
        let fresh =
          TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), name);
        let tp2': TPat.t = Var(fresh) |> TPat.fresh;
        (tp2', subst(Var(fresh) |> temp, tp2, body));
      | _ => (tp2, body)
      };
    let rec go = (ty: t): t => {
      let (term, rewrap) = unwrap(ty);
      switch (term) {
      | Atom(_)
      | Label(_)
      | ExplicitNonlabel
      | Unknown(_)
      | ProofOf(_)
      | DrvQuoteTy(_)
      | Escaped(_) => ty
      | TypeMember(y) =>
        switch (binder) {
        | `TypeMember when TyVar.equal(str, TyVar.of_written(y)) => s
        | `TypeMember
        | `TVar
        | `Type
        | `Var => ty
        }
      | Arrow(dom, cod)
          when Poly.equal(binder, `Var) && has_implicit_binders(dom) =>
        /* An implicit binder named like the module shadows it in the later
           components and the codomain. */
        let (shadowed, rev) =
          List.fold_left(
            ~f=
              ((shadowed, acc), c) =>
                (
                  shadowed
                  || Option.exists(component_binder(c), ~f=((name, _)) =>
                       TyVar.equal(str, TyVar.of_written(name))
                     ),
                  [shadowed ? c : go(c), ...acc],
                ),
            ~init=(false, []),
            dom_items(dom),
          );
        Arrow(rebuild_dom(dom, List.rev(rev)), shadowed ? cod : go(cod))
        |> rewrap;
      | Arrow(ty1, ty2) => Arrow(go(ty1), go(ty2)) |> rewrap
      | Implicit(mp) => Implicit(MPat.map_typ(go, mp)) |> rewrap
      | Prod(tys) => Prod(List.map(~f=go, tys)) |> rewrap
      | TupLabel(label, ty) => TupLabel(label, go(ty)) |> rewrap
      | Sum(sm) => Sum(ConstructorMap.map(Option.map(~f=go), sm)) |> rewrap
      | Poly(tp2, _)
      | Rec(tp2, _)
          when
            Option.equal(
              TyVar.equal,
              TPat.tyvar_of_utpat(x),
              TPat.tyvar_of_utpat(tp2),
            ) => ty
      | Poly(tp2, ty) =>
        let (tp2', ty') = avoid_capture(s, tp2, ty);
        Poly(tp2', go(ty')) |> rewrap;
      | Rec(tp2, ty) =>
        let (tp2', ty') = avoid_capture(s, tp2, ty);
        Rec(tp2', go(ty')) |> rewrap;
      | List(ty) => List(go(ty)) |> rewrap
      | Var(y) =>
        switch (binder) {
        | `TVar
        | `Type when TyVar.equal(str, y) => s
        | `TVar
        | `Type
        | `Var
        | `TypeMember => ty
        }
      | Parens(ty) => Parens(go(ty)) |> rewrap
      | Projector(data, ty) => Projector(data, go(ty)) |> rewrap
      | ProdProjection(t1, t2) =>
        let t1 =
          switch (binder, term_of(t1)) {
          | (`Var, Var(y)) when TyVar.equal(str, y) => s
          | (`Type, Var(_)) => t1
          | _ => go(t1)
          };
        ProdProjection(t1, go(t2)) |> rewrap;
      | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
      | Sig(s) =>
        let rec go_items = (items: list(Sig.t)): list(Sig.t) =>
          switch (items) {
          | [] => []
          | [item, ...rest] =>
            let declares =
              switch (binder) {
              | `TypeMember =>
                switch (item.term) {
                | SigType({term: Var(y), _}, _)
                | SigTypeAbstract({term: Var(y), _}) => TyVar.equal(str, y)
                | SigType(_)
                | SigTypeAbstract(_)
                | SigLet(_)
                | SigModule(_)
                | Invalid(_)
                | EmptyHole
                | MultiHole(_) => false
                }
              | `TVar
              | `Type
              | `Var => false
              };
            declares
              ? [item, ...rest]
              : [Sig.map_typ(go, item), ...go_items(rest)];
          };
        Sig(
          Closed(
            ClosedSig.of_items(go_items(ClosedSig.items(Sig.closed(s)))),
          ),
        )
        |> rewrap;
      };
    };
    go(ty);
  };

/* A closed signature's item refers to an earlier type member of the
   signature only by a `TypeMember` leaf; everything else in it is written in
   terms of the context outside the signature. [resolve_type_members(sub)]
   substitutes for the leaves [sub] names. */
let resolve_type_members = (sub: list((string, t)), ty: t): t =>
  List.fold_left(
    ~f=
      (ty, (name, def)) =>
        subst(
          ~binder=`TypeMember,
          def,
          Var(TyVar.of_written(name)) |> TPat.fresh,
          ty,
        ),
    ~init=ty,
    sub,
  );

/* A closed signature's items with their own `TypeMember` leaves resolved:
   to each member's definition, so the items are independent of one another,
   or, given the module path [self] the signature is read through, to the
   member of that path (`self.T`). An abstract member has no definition: it
   is the path's member, [abstract] of its name where given, else `?`. */
let resolved_items =
    (
      ~self: option(t)=?,
      ~abstract: option(Var.t => t)=?,
      ~value: option(Var.t => option(t))=?,
      s: Grammar.signature(IdTagged.IdTag.t),
    )
    : list(Sig.t) => {
  let path_member = name =>
    Option.map(
      ~f=path => ProdProjection(path, Label(name) |> temp) |> temp,
      self,
    );
  let abstract_member = name =>
    switch (path_member(name), abstract) {
    | (Some(member), _) => member
    | (None, Some(abstract)) => abstract(name)
    | (None, None) => Unknown(Internal) |> temp
    };
  let (_, rev) =
    List.fold_left(
      ~f=
        ((sub, acc), item: Sig.t) => {
          let item = Sig.map_typ(resolve_type_members(sub), item);
          let sub =
            switch (item.term) {
            | SigType({term: Var(name), _}, def) =>
              /* members bind as written: their names are their labels */
              let name = TyVar.written(name);
              let member = Option.value(~default=def, path_member(name));
              [
                (name, member),
                ...List.Assoc.remove(sub, name, ~equal=String.equal),
              ];
            | SigTypeAbstract({term: Var(name), _}) =>
              let name = TyVar.written(name);
              [
                (name, abstract_member(name)),
                ...List.Assoc.remove(sub, name, ~equal=String.equal),
              ];
            /* A later member may be typed by a path through this one
               (`Inner.T`), rooted at its leaf: through [self] that is the
               path through it, else the path into its own type. */
            | SigLet(_)
            | SigModule(_) =>
              switch (Sig.member_of_item(item)) {
              | Some(Val(name, typ)) =>
                let provided = Option.bind(value, ~f=f => f(name));
                let default = Option.value(~default=typ, path_member(name));
                [
                  (name, Option.value(~default, provided)),
                  ...List.Assoc.remove(sub, name, ~equal=String.equal),
                ];
              | Some(TypeManifest(_) | TypeAbstract(_))
              | None => sub
              }
            | SigType(_)
            | SigTypeAbstract(_)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => sub
            };
          (sub, [item, ...acc]);
        },
      ~init=([], []),
      ClosedSig.items(Sig.closed(s)),
    );
  List.rev(rev);
};

/* An abstract member read as itself, for comparing a signature's members
   where it is bound abstract (`bind_sig_item_renaming`): equal to itself
   only. */
let rigid_member = (name: Var.t): t => Var(TyVar.of_written(name)) |> temp;

/* A path through a sibling member read as it stands, rooted at the
   member's leaf, for comparing: stuck, so equal to itself only. */
let rigid_root = (name: Var.t): option(t) =>
  Some(TypeMember(name) |> temp);

/* The members of a closed signature, each typed independently of the others
   (or through [self], see `resolved_items`). Every reading of a member's
   type goes through here. */
let sig_members =
    (~self: option(t)=?, ~abstract=?, ~value=?, s): list(Sig.member) =>
  Sig.members(resolved_items(~self?, ~abstract?, ~value?, s));

let rec has_fun = (typ: t) =>
  switch (typ.term) {
  | Parens(typ)
  | Projector(_, typ)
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
  | Var(_)
  | TypeMember(_)
  | Escaped(_) => false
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
  | Implicit(mp) => has_fun(implicit_sig(mp))
  | Sig(s) =>
    List.exists(
      ~f=
        (m: Sig.member) =>
          switch (m) {
          | Val(_, ty) => has_fun(ty)
          | TypeManifest(_)
          | TypeAbstract(_) => false
          },
      sig_members(s),
    )
  };

/* A recursive type whose body, under any binders, parentheses, projectors
   and non-labels, is one of its own bound variables: `rec x -> x`,
   `rec x -> (x)`, `rec x -> rec y -> x`. It has no unrolling and stands for
   no type. Some(binder) when [ty] is one, with [binder] the binder its body
   refers to: the innermost of that name, so the inner one in
   `rec x -> rec x -> x`. */
let non_contractive = (ty: t): option(TPat.t) => {
  let rec go = (bound: list((TyVar.t, TPat.t)), ty: t): option(TPat.t) =>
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
    | Sig(_)
    | TypeMember(_)
    | Escaped(_)
    | Implicit(_) => None
    };
  go([], ty);
};

/* Whether `name` is bound in ctx: as a type, or as a value, which roots
   paths (`m` in `m.T`). Written types enter statics through
   `unbound_to_unknown`, so every type name in ctx is bound there, and
   binding a name that is not bound cannot capture anything. */
let is_bound = (ctx: Ctx.t, name: TyVar.t): bool =>
  Option.is_some(Ctx.lookup_tvar(ctx, name))
  || Option.is_some(Ctx.lookup_var_named(ctx, name));

/* ty with each name ctx does not bind replaced by the unknown type, so a
   binding added to ctx later cannot capture it: a type that names no type
   (a value of its name roots paths, but is not a type), and a path root
   that names neither a type nor a value. */
let unbound_to_unknown = (ctx: Ctx.t, ty: t): t => {
  let unknown = (~binder, ~bound, ty, name) =>
    bound(name)
      ? ty
      : subst(
          ~binder,
          Unknown(Hole(Invalid(TyVar.written(name)))) |> temp,
          Var(name) |> TPat.fresh,
          ty,
        );
  let is_type = name => Option.is_some(Ctx.lookup_tvar(ctx, name));
  let ty =
    List.fold(
      free_vars(~binder=`Type, ty),
      ~init=ty,
      ~f=unknown(~binder=`Type, ~bound=is_type),
    );
  List.fold(
    free_vars(~binder=`Var, ty),
    ~init=ty,
    ~f=unknown(~binder=`Var, ~bound=is_bound(ctx)),
  );
};

/* When `name` is bound in ctx, the renaming of it to bind it under
   instead, the first ctx does not bind (`TyVar.fresh`). No written name
   refers to a renaming, so it captures nothing in the binder's scope.
   None when the name binds as written. */
let unshadow = (ctx: Ctx.t, name: TyVar.t): option(TyVar.t) =>
  is_bound(ctx, name)
    ? Some(TyVar.fresh(~taken=is_bound(ctx), name)) : None;

/* Bind the type variable [tp], a pattern naming [name], over a scope, as
   [kind]. Every binder statics reads binds through here: when [name] is
   bound in ctx the binder is renamed (unshadow), so it captures nothing.
   Returns ctx extended, and the name and pattern it is bound as, which
   are what the scope's types name it by. Binding that pattern again in the
   same ctx binds the same name. */
let bind_tvar =
    (ctx: Ctx.t, ~name: TyVar.t, tp: TPat.t, kind: Ctx.kind)
    : (Ctx.t, TyVar.t, TPat.t) => {
  let (name, tp) =
    switch (unshadow(ctx, name)) {
    | None => (name, tp)
    | Some(renamed) => (renamed, TPat.rename(renamed, tp))
    };
  (
    Ctx.extend_tvar(
      ctx,
      {
        name,
        id: TPat.rep_id(tp),
        kind,
      },
    ),
    name,
    tp,
  );
};

/* Bind a value written as [name], renamed by `unshadow` when its name is
   bound, so no type already naming an earlier binding (a path's root)
   comes to mean this one. An expression still finds it by its written
   name. Returns ctx extended and the name it is bound as. */
let bind_var =
    (ctx: Ctx.t, ~name: string, ~id: Id.t, ~typ: t, ~custom_statics=None, ())
    : (Ctx.t, TyVar.t) => {
  let written = TyVar.of_written(name);
  let name = unshadow(ctx, written) |> Option.value(~default=written);
  (
    Ctx.extend(
      ctx,
      VarEntry({
        name,
        id,
        typ,
        custom_statics,
      }),
    ),
    name,
  );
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
      | Ctx.TVarEntry({name, _}) when refers_to(name) => Some(name)
      | _ => None,
  );
};

/* [ty], read where ctx is in scope, with each type member [labels] names,
   declared earlier in a signature or module and bound in ctx, read as its
   `TypeMember` leaf. */
let to_type_members = (ctx: Ctx.t, labels: list(string), ty: t): t =>
  List.fold_left(
    ~f=
      (ty, label) =>
        switch (lookup_written(ctx, TyVar.of_written(label))) {
        | Some(bound) =>
          subst(TypeMember(label) |> temp, Var(bound) |> TPat.fresh, ty)
        | None => ty
        },
    ~init=ty,
    labels,
  );

/* The binding that `x`, written where ctx is in scope as the root of a
   path (`x` in `x.T`), refers to: the newest type or value of its name,
   as it is bound. None for a name nothing binds. A renaming refers to
   itself. */
let lookup_root = (ctx: Ctx.t, x: TyVar.t): option(TyVar.t) =>
  switch (TyVar.as_written(x)) {
  | None => Some(x)
  | Some(written) =>
    List.find_map(
      ctx.entries,
      ~f=
        fun
        | Ctx.TVarEntry({name, _})
        | VarEntry({name, _})
            when String.equal(TyVar.written(name), written) =>
          Some(name)
        | _ => None,
    )
  };

/* ty, written where ctx is in scope, with each type variable named as the
   binding it refers to. A binder inside ty whose name is bound is renamed
   by `unshadow`, as statics binds it; a signature's members keep their
   names, which are its labels. A path's root names a type variable only
   when the newest binding of its name is one. A name ctx does not bind is
   left as written. The expression of a ProofOf type is resolved when
   statics checks it. */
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
        | ProdProjection({term: Var(x), _} as root, label) =>
          let root =
            switch (lookup_root(ctx, x)) {
            | Some(name) => {
                ...root,
                term: (Var(name): term),
              }
            | None => root
            };
          ProdProjection(root, resolve_vars(ctx, label)) |> rewrap;
        | Poly(tp, body) =>
          let (ctx, tp) = bind(tp);
          Poly(tp, resolve_vars(ctx, body)) |> rewrap;
        | Rec(tp, body) =>
          let (ctx, tp) = bind(tp);
          Rec(tp, resolve_vars(ctx, body)) |> rewrap;
        | Sig(Open(items)) =>
          Sig(Open(resolve_vars_in_items(ctx, items))) |> rewrap
        /* closed items mention no sibling, so none scopes over another */
        | Sig(Closed(items)) =>
          Sig(Closed(ClosedSig.map(resolve_vars_in_item(ctx), items)))
          |> rewrap
        | ProofOf(_) => ty
        | _ => continue(ty)
        };
      },
    ty,
  )
and resolve_vars_in_item = (ctx: Ctx.t, item: TermBase.Sig.t): TermBase.Sig.t =>
  TermBase.Sig.map_term(~f_typ=(_, ty) => resolve_vars(ctx, ty), item)
/* Written items scope sequentially. A type member is in scope in its own
   definition and binds as written, since its name is its label; a value
   member roots the paths after it. */
and resolve_vars_in_items =
    (ctx: Ctx.t, items: list(TermBase.Sig.t)): list(TermBase.Sig.t) =>
  switch (items) {
  | [] => []
  | [item, ...items] =>
    /* a type member is bound by its name's pattern, as an alias is */
    let id =
      switch (item.term) {
      | SigType(tp, _)
      | SigTypeAbstract(tp) => TPat.rep_id(tp)
      | _ => IdTagged.rep_id(item)
      };
    let (item, ctx) =
      switch (Sig.member_of_item(item)) {
      | Some(TypeManifest(name, _) | TypeAbstract(name)) =>
        let ctx =
          Ctx.extend_tvar(
            ctx,
            {
              name: TyVar.of_written(name),
              id,
              kind: Abstract,
            },
          );
        (resolve_vars_in_item(ctx, item), ctx);
      | Some(Val(name, _)) => (
          resolve_vars_in_item(ctx, item),
          Ctx.extend(
            ctx,
            VarEntry({
              name: TyVar.of_written(name),
              id,
              typ: Unknown(Internal) |> temp,
              custom_statics: None,
            }),
          ),
        )
      | None => (resolve_vars_in_item(ctx, item), ctx)
      };
    [item, ...resolve_vars_in_items(ctx, items)];
  };

/* The types a signature item is written with: a type member's
   definition, a value member's type. */
let item_types = (item: Sig.t): list(t) =>
  switch (item.term) {
  | SigType(_, ty) => [ty]
  | SigLet(_)
  | SigModule(_) =>
    switch (Sig.member_of_item(item)) {
    | Some(Val(_, ty)) => [ty]
    | Some(TypeManifest(_) | TypeAbstract(_))
    | None => []
    }
  | SigTypeAbstract(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => []
  };

/* Each occurrence of a type variable in a type, with the occurrence's id. */
let rec var_ids = (ty: t): list((TyVar.t, Id.t)) =>
  switch (term_of(ty)) {
  | Var(x) => [(x, rep_id(ty))]
  | TypeMember(x) => [(TyVar.of_written(x), rep_id(ty))]
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | ExplicitNonlabel
  | Label(_)
  | ProofOf(_)
  | Escaped(_) => []
  | Rec(_, ty)
  | Poly(_, ty)
  | Parens(ty)
  | Projector(_, ty)
  | List(ty)
  | TupLabel(_, ty)
  | ProdProjection(ty, _) => var_ids(ty)
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => var_ids(t1) @ var_ids(t2)
  | Sum(sm) => ConstructorMap.free_variables(var_ids, sm)
  | Prod(tys) => List.concat_map(~f=var_ids, tys)
  | Implicit(mp) => var_ids(implicit_sig(mp))
  | Sig(s) =>
    List.concat_map(
      ~f=item => List.concat_map(~f=var_ids, item_types(item)),
      Sig.items(s),
    )
  };

/* A type variable a type binds. */
type binder_scope = {
  name: TyVar.t,
  id: Id.t,
  /* Every type variable name in the binder's scope, bound or free. */
  scope: list(TyVar.t),
};

/* The type variables a type binds. A signature's type member is taken to
   scope over the whole signature. */
let rec binder_scopes = (ty: t): list(binder_scope) => {
  let names_in = (inner, ty) =>
    List.map(var_ids(ty), ~f=fst) @ List.map(inner, ~f=b => b.name);
  let binder = (tp, scope) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) => [
        {
          name,
          id: TPat.rep_id(tp),
          scope,
        },
      ]
    | None => []
    };
  switch (term_of(ty)) {
  | Rec(tp, body)
  | Poly(tp, body) =>
    let inner = binder_scopes(body);
    binder(tp, names_in(inner, body)) @ inner;
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | TypeMember(_)
  | Escaped(_)
  | ExplicitNonlabel
  | Label(_)
  | ProofOf(_) => []
  | Parens(ty)
  | Projector(_, ty)
  | List(ty)
  | TupLabel(_, ty)
  | ProdProjection(ty, _) => binder_scopes(ty)
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => binder_scopes(t1) @ binder_scopes(t2)
  | Sum(sm) => ConstructorMap.free_variables(binder_scopes, sm)
  | Prod(tys) => List.concat_map(tys, ~f=binder_scopes)
  | Implicit(mp) => binder_scopes(implicit_sig(mp))
  | Sig(s) =>
    let items = Sig.items(s);
    let inner =
      List.concat_map(items, ~f=item =>
        List.concat_map(item_types(item), ~f=binder_scopes)
      );
    let scope = names_in(inner, ty);
    List.concat_map(items, ~f=(item: Sig.t) =>
      switch (item.term) {
      | SigType(tp, _)
      | SigTypeAbstract(tp) => binder(tp, scope)
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => []
      }
    )
    @ inner;
  };
};

/* The type variables a type binds, with their binders' ids. */
let binders = (ty: t): list((TyVar.t, Id.t)) =>
  List.map(binder_scopes(ty), ~f=b => (b.name, b.id));

/* Every type variable name in a type, bound or free. */
let var_names = (ty: t): list(TyVar.t) =>
  List.map(var_ids(ty) @ binders(ty), ~f=fst);

/* The id of the binder [x] names in ctx: a type variable's, or a value's,
   which roots paths. */
let binder_id = (ctx: Ctx.t, x: TyVar.t): option(Id.t) =>
  switch (Ctx.lookup_tvar_id(ctx, x)) {
  | Some(id) => Some(id)
  | None =>
    Ctx.lookup_var_named(ctx, x) |> Option.map(~f=(v: Ctx.var_entry) => v.id)
  };

/* For types shown together, the name a type variable in them shows as:
   the name written for it, tagged with its binder's id, as `T~3f2`, when
   that name would read as another binding. In [ctx] the name reads as the
   binding it means there; otherwise, where two bindings in the types share
   it, as the one written as is. */
let surface_name_in =
    (~ctx: Ctx.t=Ctx.empty, tys: list(t)): (TyVar.t => string) => {
  let names =
    List.dedup_and_sort(
      List.concat_map(tys, ~f=var_names),
      ~compare=TyVar.compare,
    );
  let scopes = List.concat_map(tys, ~f=binder_scopes);
  let local = List.map(scopes, ~f=b => (b.name, b.id));
  let homonyms = x =>
    List.filter(names, ~f=y =>
      String.equal(TyVar.written(y), TyVar.written(x))
    );
  /* The binding x's written name means in ctx: a value's name is read as
     a path's root, the newest type or value of that name. */
  let meant = x => {
    let written = TyVar.of_written(TyVar.written(x));
    Option.is_some(Ctx.lookup_var_named(ctx, x))
      ? lookup_root(ctx, written) : lookup_written(ctx, written);
  };
  let tag = x =>
    switch (
      List.Assoc.find(local, x, ~equal=TyVar.equal),
      binder_id(ctx, x),
    ) {
    | (Some(id), _)
    | (None, Some(id)) => Some(Id.str3(id))
    | (None, None) => TyVar.tag(x)
    };
  /* Whether x is bound in the types, each time with nothing else written
     as it in its scope, where its written name can only mean it. */
  let alone_in_scope = (x, written) =>
    switch (List.filter(scopes, ~f=b => TyVar.equal(b.name, x))) {
    | [] => false
    | bs =>
      List.for_all(bs, ~f=b =>
        !
          List.exists(b.scope, ~f=y =>
            !TyVar.equal(y, x) && String.equal(TyVar.written(y), written)
          )
      )
    };
  let shown = x => {
    let written = TyVar.written(x);
    let group = homonyms(x);
    let plain =
      alone_in_scope(x, written)
      || (
        switch (meant(x), group) {
        | (Some(y), _) => TyVar.equal(x, y)
        | (None, [_]) => true
        | (None, _) => Option.is_some(TyVar.as_written(x))
        }
      );
    switch (tag(x)) {
    | Some(tag) when !plain => written ++ "~" ++ tag
    | _ => written
    };
  };
  shown;
};

/* Where each type variable in [typ] is bound, by the name it shows as
   among [tys] (see `surface_name_in`): by a binder in [typ], whose id is
   that of the `typfun`, alias or annotation it came from, or else in [ctx],
   as a type or, for a path's root (`m` in `m.T`), a value: a type names
   no value (`unbound_to_unknown`), so a name no type in [ctx] has is a
   root. Builtins, bound nowhere in the program, are left out. */
let binding_sites_in =
    (~ctx: Ctx.t=Ctx.empty, tys: list(t), typ: t): list((string, Id.t)) => {
  let shown = surface_name_in(~ctx, tys);
  let in_type = binders(typ);
  var_names(typ)
  |> List.dedup_and_sort(~compare=TyVar.compare)
  |> List.filter_map(~f=x =>
       switch (
         List.Assoc.find(in_type, x, ~equal=TyVar.equal),
         binder_id(ctx, x),
       ) {
       | (Some(id), _)
       | (None, Some(id)) when !Id.equal(id, Id.invalid) =>
         Some((shown(x), id))
       | _ => None
       }
     );
};

/* A name `surface_name_in` shows, split into the written name and the tag
   telling it apart from another binding of that name, `~` included. */
let split_tag = (shown: string): (string, option(string)) =>
  switch (String.lsplit2(shown, ~on='~')) {
  | Some((written, tag)) => (written, Some("~" ++ tag))
  | None => (shown, None)
  };

/* `surface_name_in`'s names applied to a type shown among [tys]. */
let surface_names_in = (~ctx: Ctx.t=Ctx.empty, tys: list(t)): (t => t) => {
  let shown = surface_name_in(~ctx, tys);
  ty =>
    map_term(
      ~f_typ=
        (continue, ty) => {
          let (term, rewrap) = unwrap(ty);
          switch (term) {
          | Var(x) => Var(TyVar.of_written(shown(x))) |> rewrap
          | _ => continue(ty)
          };
        },
      ~f_tpat=
        (_, tp) =>
          switch (TPat.tyvar_of_utpat(tp)) {
          | Some(x) => TPat.rename(TyVar.of_written(shown(x)), tp)
          | None => tp
          },
      ty,
    );
};

let surface_names = (ty: t): t => surface_names_in([ty], ty);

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
  | Sig(_)
  | TypeMember(_)
  | Escaped(_)
  | Implicit(_) => Some(ty)
  };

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

/* The walk below runs on one budget of fuel. When it runs out the whole
   walk is abandoned, and the entry points after it answer `?` (or no path
   head): a path with no weak head normal form, like `m.T` in
   `let m : { type T = m.T }` with an outer `m`, normalizes to `?` instead
   of crashing, and a cyclic alias is not explored once per branch. */
exception Out_of_fuel;

/* The variable a type path (`m.T`, `m.P.T`) is rooted at. */
let rec path_root = (ty: t): option(TyVar.t) =>
  switch (term_of(ty)) {
  | Var(root) => Some(root)
  | Parens(ty)
  | Projector(_, ty)
  | ProdProjection(ty, _) => path_root(ty)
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
  | Sig(_)
  | TypeMember(_)
  | Escaped(_)
  | Implicit(_) => None
  };

/* The roots of every type path in [ty]: the modules, named as written,
   the paths are rooted at. */
let rec path_roots = (ty: t): list(Var.t) =>
  switch (term_of(ty)) {
  | ProdProjection(p, {term: Label(_), _}) =>
    switch (path_root(ty)) {
    | Some(x) => Option.to_list(TyVar.as_written(x))
    | None => path_roots(p)
    }
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | ProofOf(_)
  | ExplicitNonlabel
  | Label(_)
  | TypeMember(_)
  | Escaped(_) => []
  | Arrow(dom, cod) when has_implicit_binders(dom) =>
    /* An implicit binder's own paths are not roots outside the arrow. */
    let except = (bs, roots) =>
      List.filter(
        ~f=r => !List.mem(binder_names(bs), r, ~equal=String.equal),
        roots,
      );
    List.concat_map(
      ~f=((before, c)) => except(before, path_roots(c)),
      dom_items_scoped(dom),
    )
    @ except(implicit_binders(dom), path_roots(cod));
  | Arrow(t1, t2)
  | ProdProjection(t1, t2)
  | ProdExtension(t1, t2) => path_roots(t1) @ path_roots(t2)
  | Implicit(mp) => path_roots(implicit_sig(mp))
  | Prod(tys) => List.concat_map(~f=path_roots, tys)
  | Sum(sm) =>
    List.concat_map(
      ~f=
        fun
        | ConstructorMap.BadEntry(_) => []
        | Variant(_, _, ty) =>
          Option.value_map(ty, ~default=[], ~f=path_roots),
      sm,
    )
  | Rec(_, ty)
  | List(ty)
  | Parens(ty)
  | Projector(_, ty)
  | Poly(_, ty)
  | TupLabel(_, ty) => path_roots(ty)
  | Sig(s) =>
    Sig.items(s)
    |> List.concat_map(~f=item =>
         List.concat_map(~f=path_roots, item_types(item))
       )
  };

/* Whether a type path is rooted at a member leaf: a path through a sibling
   member of a closed signature, which survives only when it reaches an
   abstract member, so it is stuck as it stands. */
let rec leaf_rooted = (ty: t): bool =>
  switch (term_of(ty)) {
  | TypeMember(_) => true
  | Parens(ty)
  | Projector(_, ty)
  | ProdProjection(ty, _) => leaf_rooted(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_)
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | TupLabel(_)
  | ProdExtension(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | Sig(_)
  | Escaped(_)
  | Implicit(_) => false
  };

/* Whether a type path is rooted at a module value, as against a signature
   alias or nothing: only such a path names a module whose abstract member
   it could be. */
let module_rooted = (ctx: Ctx.t, ty: t): bool =>
  switch (Option.bind(path_root(ty), ~f=Ctx.newest_tvar_or_var(ctx))) {
  | Some(`Var(_)) => true
  | Some(`TVar(_))
  | None => false
  };

let rec weak_head_normalize = (~rec_counter, ctx: Ctx.t, ty: t): t =>
  if (rec_counter > 1000) {
    raise(Out_of_fuel);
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
    | ProdProjection(_) when leaf_rooted(ty) => ty
    | ProdProjection(t, label) =>
      let (_, rewrap) = unwrap(ty);
      let default = Unknown(Internal) |> rewrap;
      switch (label.term, path_head(~rec_counter=rec_counter + 1, ctx, t)) {
      | (Label(l), Some({term: Sig(s), _})) =>
        /* `M.T`: type member of a module path or of a signature alias. An
           abstract member's path is stuck: it is the type, when a module
           value roots it; a signature alias names no module whose member
           it could be. */
        switch (Sig.find_type(sig_members(s), l)) {
        | Some(TypeManifest(_, ty')) =>
          weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty')
        | Some(TypeAbstract(_)) => module_rooted(ctx, ty) ? ty : default
        | Some(Val(_))
        | None => default
        }
      | (Label(l), Some({term: Prod(tys), _})) =>
        /* `P.x`: label of a labeled tuple type. */
        project_type(tys, l) |> Option.value(~default)
      | _ => default // It would be better to do this via a more direct error recovery mechanism in statics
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
/* What the left of a projection denotes, weak-head normalized: a module
   path's signature, or the expansion of a type. A variable root is
   whichever of a type and a value of that name was bound later; a value
   root counts only if it is a module, so `m.x` is no type. A mid-path label
   (`M.P.T`) names a sub-module, else a type member or a tuple label. Never
   uses Ctx.lookup_alias: it returns an invalid-hole type for unbound
   names, which would shadow the value namespace. */
and path_head = (~rec_counter, ctx: Ctx.t, t: t): option(t) =>
  if (rec_counter > 1000) {
    raise(Out_of_fuel);
  } else {
    let module_type = ty => {
      let ty = head_type(~rec_counter, ctx, ty);
      switch (term_of(ty)) {
      | Sig(_) => Some(ty)
      | _ => None
      };
    };
    switch (term_of(t)) {
    | Parens(t)
    | Projector(_, t) => path_head(~rec_counter=rec_counter + 1, ctx, t)
    | Var(n) =>
      switch (Ctx.newest_tvar_or_var(ctx, n)) {
      | Some(`TVar(_)) => Some(head_type(~rec_counter, ctx, t))
      | Some(`Var({typ, _})) => module_type(typ)
      | None => None
      }
    | ProdProjection(p, {term: Label(l), _}) =>
      switch (path_head(~rec_counter=rec_counter + 1, ctx, p)) {
      | Some({term: Sig(s), _}) =>
        let members = sig_members(s);
        switch (Option.bind(Sig.find_value(members, l), ~f=module_type)) {
        | Some(ty) => Some(ty)
        | None =>
          Sig.find_type_def(members, l)
          |> Option.map(~f=head_type(~rec_counter, ctx))
        };
      | Some({term: Prod(tys), _}) =>
        project_type(tys, l) |> Option.map(~f=head_type(~rec_counter, ctx))
      | _ => None
      }
    | ProdProjection(_) => None
    | _ => Some(head_type(~rec_counter, ctx, t))
    };
  }
/* Weak head normal form, a recursive type unrolled to its head; a
   non-contractive one stays as it is. */
and head_type = (~rec_counter, ctx: Ctx.t, ty: t): t => {
  let ty = weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty);
  switch (term_of(ty)) {
  | Rec(_) =>
    switch (unroll(ty)) {
    | Some(ty) => weak_head_normalize(~rec_counter=rec_counter + 1, ctx, ty)
    | None => ty
    }
  | _ => ty
  };
};

let weak_head_normalize = (ctx: Ctx.t, ty: t): t =>
  switch (weak_head_normalize(~rec_counter=0, ctx, ty)) {
  | ty => ty
  | exception Out_of_fuel =>
    let (_, rewrap) = unwrap(ty);
    Unknown(Internal) |> rewrap;
  };

let head_type = (ctx: Ctx.t, ty: t): t =>
  switch (head_type(~rec_counter=0, ctx, ty)) {
  | ty => ty
  | exception Out_of_fuel =>
    let (_, rewrap) = unwrap(ty);
    Unknown(Internal) |> rewrap;
  };

/* [ty] read as the type of the module [path]: an abstract type member T of
   its signature is the path's member `path.T`, so that an alias of the
   module shares its abstract types (`module N = M` gives `N.T = M.T`) and a
   member typed by T reads as `path.T`. A signature with no abstract member
   is unchanged. */
let strengthen = (ty: t, ~path: t): t =>
  switch (term_of(ty)) {
  | Sig(Closed(items)) =>
    let (_, rewrap) = unwrap(ty);
    let manifest = (item: Sig.t): Sig.t =>
      switch (item.term) {
      | SigTypeAbstract({term: Var(name), _} as tp) => {
          ...item,
          term:
            SigType(
              tp,
              ProdProjection(path, Label(TyVar.written(name)) |> temp)
              |> temp,
            ),
        }
      | SigTypeAbstract(_)
      | SigType(_)
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => item
      };
    Sig(Closed(ClosedSig.map(manifest, items))) |> rewrap;
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_)
  | ProofOf(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | TupLabel(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | Sig(Open(_))
  | TypeMember(_)
  | Escaped(_)
  | Implicit(_) => ty
  };

/* The signature items a module path denotes, if any, each independent of
   the others (see `resolved_items`). A type alias whose expansion is a
   signature also counts, so `S.T` resolves on `type S = { type T = Int }`. */
let path_sig = (ctx: Ctx.t, t: t): option(ClosedSig.t(Sig.t)) =>
  switch (path_head(~rec_counter=0, ctx, t)) {
  | Some({term: Sig(s), _}) => Some(ClosedSig.of_items(resolved_items(s)))
  | _ => None
  | exception Out_of_fuel => None
  };

/* The labeled tuple type the left of a projection denotes, if any, with
   its root read as path_head reads it: `P.x` projects a tuple alias `P`
   only while no value named `P` was bound after it. */
let path_prod = (ctx: Ctx.t, t: t): option(list(t)) =>
  switch (path_head(~rec_counter=0, ctx, t)) {
  | Some({term: Prod(tys), _}) => Some(tys)
  | _ => None
  | exception Out_of_fuel => None
  };

/* The signature [ty] is, if it is one, its items as they are. */
let head_sig =
    (ctx: Ctx.t, ty: t): option(Grammar.signature(IdTagged.IdTag.t)) =>
  switch (term_of(head_type(ctx, ty))) {
  | Sig(s) => Some(s)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_)
  | ProofOf(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | TupLabel(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | TypeMember(_)
  | Escaped(_)
  | Implicit(_) => None
  };

/* The items of [ty]'s signature, if it is one, each independent. */
let as_sig = (ctx: Ctx.t, ty: t): option(ClosedSig.t(Sig.t)) =>
  head_sig(ctx, ty)
  |> Option.map(~f=s => ClosedSig.of_items(resolved_items(s)));

/* What an escaping abstract path becomes where nothing names it: an escaped
   abstract type whose identity comes from a site, or plain unknown, which is
   what a failed implicit resolution wants, since the failure is already
   reported and opacity would only cascade. */
type escape_to =
  | EscapesAt(Id.t)
  | ErasesToUnknown;

/* `m.Inner.T` as text: the label an escaped type keeps for display. */
let rec path_label = (ty: t): string =>
  switch (term_of(ty)) {
  | Var(x) => TyVar.written(x)
  | TypeMember(x) => x
  | Parens(ty)
  | Projector(_, ty) => path_label(ty)
  | ProdProjection(p, {term: Label(l), _}) => path_label(p) ++ "." ++ l
  | Escaped(e) => Grammar.escaped_label(e)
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
  | ProdProjection(_)
  | ProdExtension(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | Sig(_)
  | Implicit(_) => "?"
  };

/* [ty] read outside the scope of the values [escaping] bind, named as they
   are bound: a type path rooted at one of them (`m.T`) is replaced by what
   it denotes in [ctx], the scope's context, or, where it denotes nothing
   there, by what [escape_to] says: an escaped abstract type identified by
   that site and the path, or plain unknown. */
let rec avoid =
        (ctx: Ctx.t, ~escape_to: escape_to, ~escaping: list(TyVar.t), ty: t)
        : t => {
  let escapes = root => List.mem(escaping, root, ~equal=TyVar.equal);
  /* An escaping path: what it denotes in [ctx], or stuck there, an
     abstract member of the escaping module that nothing outside can name. */
  let escaping_path =
      (ty: t)
      : [
          | `Denotes(t)
          | `Stuck(t)
          | `No
        ] =>
    switch (term_of(ty), path_root(ty)) {
    | (ProdProjection(_), Some(root)) when escapes(root) =>
      let denoted = weak_head_normalize(ctx, ty);
      switch (term_of(denoted), path_root(denoted)) {
      | (ProdProjection(_), Some(root')) when TyVar.equal(root, root') =>
        `Stuck(denoted)
      | _ => `Denotes(denoted)
      };
    | _ => `No
    };
  let stuck = (ty: t) =>
    switch (escaping_path(ty)) {
    | `Stuck(_) => true
    | `Denotes(_)
    | `No => false
    };
  /* Nothing outside names this abstract type any more: it becomes an
     escaped one rather than `?` (still abstract, still consistent with `?`,
     no longer consistent with a concrete type), its identity derived from
     the site and the path so the same escape at the same site is the same
     type on every pass. */
  let escaped = (w: t): term =>
    switch (escape_to) {
    | ErasesToUnknown => Unknown(Internal)
    | EscapesAt(site) =>
      let label = path_label(w);
      Escaped({
        id: Id.mk_str(Id.to_string(site) ++ "!" ++ label),
        label,
      });
    };
  switch (escaping) {
  | [] => ty
  | [_, ..._] =>
    map_term(
      ~f_typ=
        (continue, ty) => {
          let (_, rewrap) = unwrap(ty);
          switch (escaping_path(ty)) {
          | `Stuck(w) => escaped(w) |> rewrap
          | `Denotes(denoted) => avoid(ctx, ~escape_to, ~escaping, denoted)
          | `No =>
            switch (term_of(ty)) {
            /* Generativity: a member defined as a stuck escaping path is
               abstract outside the scope (`fun (m : S) -> m : S -> S`); the
               members typed by it name it by its leaf already. */
            | Sig(Closed(items)) =>
              /* [named]: the stuck paths earlier members are now abstract
                 for; a later mention of one is that member's leaf. */
              let name_paths = (named, ty) =>
                map_term(
                  ~f_typ=
                    (continue, t) =>
                      switch (
                        List.find(
                          ~f=((path, _)) => fast_equal(t, path),
                          named,
                        )
                      ) {
                      | Some((_, name)) =>
                        let (_, rewrap) = unwrap(t);
                        TypeMember(name) |> rewrap;
                      | None => continue(t)
                      },
                  ty,
                );
              let (_, rev) =
                List.fold_left(
                  ~f=
                    ((named, acc), item: Sig.t) => {
                      let item = Sig.map_typ(name_paths(named), item);
                      switch (item.term) {
                      | SigType({term: Var(name), _} as tp, def)
                          when stuck(def) => (
                          /* members bind as written */
                          [(def, TyVar.written(name)), ...named],
                          [
                            {
                              ...item,
                              term: Grammar.SigTypeAbstract(tp),
                            },
                            ...acc,
                          ],
                        )
                      | SigType(tp, def) when stuck(def) => (
                          named,
                          [
                            {
                              ...item,
                              term: Grammar.SigTypeAbstract(tp),
                            },
                            ...acc,
                          ],
                        )
                      | SigType(_)
                      | SigTypeAbstract(_)
                      | SigLet(_)
                      | SigModule(_)
                      | Invalid(_)
                      | EmptyHole
                      | MultiHole(_) => (
                          named,
                          [
                            Sig.map_typ(
                              avoid(ctx, ~escape_to, ~escaping),
                              item,
                            ),
                            ...acc,
                          ],
                        )
                      };
                    },
                  ~init=([], []),
                  ClosedSig.items(items),
                );
              Sig(Closed(ClosedSig.of_items(List.rev(rev)))) |> rewrap;
            /* An implicit binder of an arrow domain is in scope for the
               later components and the codomain: it does not escape
               there. */
            | Arrow(dom, cod) when has_implicit_binders(dom) =>
              let unbind = bs =>
                List.filter(
                  ~f=
                    x =>
                      !
                        List.exists(binder_names(bs), ~f=b =>
                          TyVar.equal(x, TyVar.of_written(b))
                        ),
                  escaping,
                );
              let items =
                List.map(
                  ~f=
                    ((before, c)) =>
                      avoid(ctx, ~escape_to, ~escaping=unbind(before), c),
                  dom_items_scoped(dom),
                );
              Arrow(
                rebuild_dom(dom, items),
                avoid(
                  ctx,
                  ~escape_to,
                  ~escaping=unbind(implicit_binders(dom)),
                  cod,
                ),
              )
              |> rewrap;
            | _ => continue(ty)
            }
          };
        },
      ty,
    )
  };
};

/* Give every distinct escaped abstract type in [ty] an id derived from
   [site] and its old id, so each application site sees its own abstract
   types (the generative reading: two calls of the same function return
   incomparable types) while the same site stays stable across statics
   passes, which is what keeps re-checking an elaboration type-equal. */
let freshen_escaped = (~site: Id.t, ty: t): t =>
  map_term(
    ~f_typ=
      (cont, ty) =>
        switch (term_of(ty)) {
        | Escaped({id, label}) => {
            ...ty,
            term:
              Escaped({
                id:
                  Id.mk_str(Id.to_string(site) ++ ":" ++ Id.to_string(id)),
                label,
              }),
          }
        | _ => cont(ty)
        },
    ty,
  );

/* [ty], found where [inner] is in scope, as read where [outer] is, [inner]
   being [outer] with some values bound: no type names one of those values
   outside its scope (avoid), except those [keep] names, which the type
   itself binds (an arrow's implicit binders). */
let leave_scope =
    (
      ~escape_to: escape_to,
      ~keep: list(Var.t)=[],
      ~inner: Ctx.t,
      ~outer: Ctx.t,
      ty: t,
    )
    : t =>
  avoid(
    inner,
    ~escape_to,
    ~escaping=
      Ctx.added_bindings(inner, outer).entries
      |> List.filter_map(
           ~f=
             fun
             | Ctx.VarEntry({name, _})
                 when
                   !List.mem(keep, TyVar.written(name), ~equal=String.equal) =>
               Some(name)
             | _ => None,
         ),
    ty,
  );

/* A signature member bound under a renaming of its written name, and
   which of the later items' mentions of it are still to be renamed: a type
   member's type variables and path roots, a value member's path roots. */
type member_renaming = {
  kind: binder,
  from: TyVar.t,
  to_: TyVar.t,
  vars: bool,
  roots: bool,
};

/* [ty], read in the scope of the member [r] renames, with its mentions of
   the member renamed. A binder of the member's name inside [ty] ends the
   renaming in its scope, as does a member of that name in a written
   signature: a type member for both kinds of mention, a value member for
   path roots. */
let rec rename_member = (r: member_renaming, ty: t): t =>
  !r.vars && !r.roots
    ? ty
    : map_term(
        ~f_typ=
          (continue, ty) => {
            let (term, rewrap) = unwrap(ty);
            switch (term) {
            | Var(x) when r.vars && TyVar.equal(x, r.from) =>
              Var(r.to_) |> rewrap
            | ProdProjection({term: Var(x), _} as root, label) =>
              let root =
                r.roots && TyVar.equal(x, r.from)
                  ? {
                    ...root,
                    term: (Var(r.to_): term),
                  }
                  : root;
              ProdProjection(root, rename_member(r, label)) |> rewrap;
            | Poly(tp, _)
            | Rec(tp, _)
                when
                  Option.exists(
                    TPat.tyvar_of_utpat(tp),
                    ~f=TyVar.equal(r.from),
                  ) => ty
            | Sig(Open(items)) =>
              Sig(Open(rename_member_in_items(~top=false, r, items)))
              |> rewrap
            | ProofOf(_) => ty
            | _ => continue(ty)
            };
          },
        ty,
      )
/* Written items scope sequentially. A later member of the renamed one's
   name ends the renaming from where its scope begins, except at the top of
   the renamed member's own signature ([top]), where one of its kind only
   repeats it and binds nothing. */
and rename_member_in_items =
    (~top: bool, r: member_renaming, items: list(Sig.t)): list(Sig.t) =>
  switch (items) {
  | [] => []
  | [item, ...items] =>
    let in_item = r =>
      TermBase.Sig.map_term(~f_typ=(_, ty) => rename_member(r, ty), item);
    let named = n => TyVar.equal(TyVar.of_written(n), r.from);
    let repeats = kind => top && Poly.equal(kind, r.kind);
    switch (Sig.member_of_item(item)) {
    /* in scope in its own definition */
    | Some(TypeManifest(n, _)) when named(n) && !repeats(`TVar) =>
      let r = {
        ...r,
        vars: false,
        roots: false,
      };
      [in_item(r), ...rename_member_in_items(~top, r, items)];
    | Some(Val(n, _)) when named(n) && !repeats(`Var) => [
        in_item(r),
        ...rename_member_in_items(
             ~top,
             {
               ...r,
               roots: false,
             },
             items,
           ),
      ]
    | _ => [in_item(r), ...rename_member_in_items(~top, r, items)]
    };
  };

/* Where an arrow's implicit binders are in scope: the context, the
   renaming of the written mentions of the binders in the later components
   and the codomain, and its inverse, for types built from them. */
type implicit_scope = (Ctx.t, t => t, t => t);

/* An implicit binder binds its name as a module of its signature [sig_]
   (read in [scope]) for the later components of the domain and the
   codomain, under a name nothing in ctx has (unshadow). */
let bind_implicit =
    ((ctx, rename, unrename): implicit_scope, (name, sig_): (Var.t, t))
    : implicit_scope => {
  let written = TyVar.of_written(name);
  let (ctx, bound) = bind_var(ctx, ~name, ~id=Id.invalid, ~typ=sig_, ());
  let renaming = (from, to_) =>
    rename_member({
      kind: `Var,
      from,
      to_,
      vars: false,
      roots: true,
    });
  TyVar.equal(written, bound)
    ? (ctx, rename, unrename)
    : (
      ctx,
      ty => renaming(written, bound, rename(ty)),
      ty => unrename(renaming(bound, written, ty)),
    );
};

let bind_implicits = (ctx: Ctx.t, bs: list((Var.t, t))): implicit_scope =>
  List.fold_left(
    ~f=
      ((_, rename, _) as scope, (name, sig_)) =>
        bind_implicit(scope, (name, rename(sig_))),
    ~init=(ctx, Fun.id, Fun.id),
    bs,
  );

/* Bind the member declared by a closed signature item, if any, under a
   name nothing in ctx has (unshadow), so it captures no mention of its
   name in the types ctx holds. Its label stays as written. The renaming,
   when it has one, is for the later items' mentions of it. */
let bind_sig_item =
    (ctx: Ctx.t, item: Sig.t): (Ctx.t, option(member_renaming)) => {
  let renaming = (~kind, from: TyVar.t, (ctx, to_: TyVar.t)) => (
    ctx,
    TyVar.equal(from, to_)
      ? None
      : Some({
          kind,
          from,
          to_,
          vars: Poly.equal(kind, `TVar),
          roots: true,
        }),
  );
  switch (item.term) {
  | SigType({term: Var(name), _} as tp, ty) =>
    let (ctx, bound, _) = bind_tvar(ctx, ~name, tp, Singleton(ty));
    renaming(~kind=`TVar, name, (ctx, bound));
  | SigTypeAbstract({term: Var(name), _} as tp) =>
    let (ctx, bound, _) = bind_tvar(ctx, ~name, tp, Abstract);
    renaming(~kind=`TVar, name, (ctx, bound));
  | SigLet(_)
  | SigModule(_) =>
    switch (Sig.member_of_item(item)) {
    | Some(Val(name, typ)) =>
      bind_var(ctx, ~name, ~id=IdTagged.rep_id(item), ~typ, ())
      |> renaming(~kind=`Var, TyVar.of_written(name))
    | Some(TypeManifest(_) | TypeAbstract(_))
    | None => (ctx, None)
    }
  | SigType(_, _)
  | SigTypeAbstract(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (ctx, None)
  };
};

/* One step of reading a closed signature's items in order, each where the
   earlier members are bound, as a later member may be typed by a path
   through an earlier value or module member (`Inner.T`): bind [item], read
   independently, and extend [rename], what to apply to a later type before
   reading it, with the member's renaming (bind_sig_item). */
let bind_sig_item_renaming =
    ((ctx, rename): (Ctx.t, t => t), item: Sig.t): (Ctx.t, t => t) => {
  let (ctx, renaming) = bind_sig_item(ctx, Sig.map_typ(rename, item));
  (
    ctx,
    switch (renaming) {
    | Some(r) => (ty => rename_member(r, rename(ty)))
    | None => rename
    },
  );
};

/* [tvar]'s variable bound over the body of a binder in a type
   `resolve_vars` has resolved, which renamed it apart from ctx, so it binds
   as it is (bind_tvar); a hole binds nothing. */
let extend_tvar_of_utpat = (ctx: Ctx.t, tvar: TPat.t, kind: Ctx.kind): Ctx.t =>
  switch (TPat.tyvar_of_utpat(tvar)) {
  | Some(name) =>
    let (ctx, _, _) = bind_tvar(ctx, ~name, tvar, kind);
    ctx;
  | None => ctx
  };

/* Whether [x] occurs anywhere in [ty], bound, free or binding. */
let occurs = (x: TyVar.t, ty: t): bool => {
  let found = ref(false);
  let is_x = (tp: TPat.t) =>
    Option.exists(TPat.tyvar_of_utpat(tp), ~f=TyVar.equal(x));
  let _: t =
    map_term(
      ~f_typ=
        (continue, ty) => {
          switch (term_of(ty)) {
          | Var(y) when TyVar.equal(x, y) => found := true
          | _ => ()
          };
          found^ ? ty : continue(ty);
        },
      ~f_tpat=
        (continue, tp) => {
          if (is_x(tp)) {
            found := true;
          };
          continue(tp);
        },
      ty,
    );
  found^;
};

/* The binder of a `Rec` or `Poly` bound for a walk over its [bodies]: the
   ctx to walk them in, the binder as bound, and what to apply to each body
   before walking it. Like every binder, it gets a name nothing in ctx has:
   when its name is bound, it is renamed apart (unshadow), to a name that
   occurs nowhere in the bodies, so the renaming captures nothing. A body
   naming only the binder looks nothing else up in ctx, so it cannot reach
   a type that mentions the outer binding; then the binder binds as it is.
   A recursive alias's `Rec` binder is the alias's own name, which is bound
   wherever the alias is used; this keeps that from renaming at every use. */
let enter_binder =
    (ctx: Ctx.t, tp: TPat.t, bodies: list(t)): (Ctx.t, TPat.t, t => t) => {
  let bind = (name, tp) =>
    Ctx.extend_tvar(
      ctx,
      {
        name,
        id: TPat.rep_id(tp),
        kind: Abstract,
      },
    );
  switch (TPat.tyvar_of_utpat(tp)) {
  | None => (ctx, tp, Fun.id)
  | Some(name) =>
    let names_other = body =>
      List.exists(free_vars(body), ~f=v => !TyVar.equal(v, name));
    if (is_bound(ctx, name) && List.exists(bodies, ~f=names_other)) {
      let fresh =
        TyVar.fresh(
          ~taken=n => is_bound(ctx, n) || List.exists(bodies, ~f=occurs(n)),
          name,
        );
      let renaming = {
        kind: `TVar,
        from: name,
        to_: fresh,
        vars: true,
        roots: true,
      };
      let tp = TPat.rename(fresh, tp);
      (bind(fresh, tp), tp, rename_member(renaming));
    } else {
      (bind(name, tp), tp, Fun.id);
    };
  };
};

/* [form], a `Rec` or `Poly` built under a binder enter_binder renamed from
   [written], bound by [written] again, as it was before the walk. When the
   body mentions [written]'s name, which the binder would capture, it keeps
   the renaming. */
let restore_binder = (~written: TPat.t, form: t): t => {
  let (term, rewrap) = unwrap(form);
  let restored = (tp: TPat.t, body: t) =>
    switch (TPat.tyvar_of_utpat(written), TPat.tyvar_of_utpat(tp)) {
    | (Some(name), Some(fresh))
        when !TyVar.equal(name, fresh) && !occurs(name, body) =>
      Some(
        rename_member(
          {
            kind: `TVar,
            from: fresh,
            to_: name,
            vars: true,
            roots: true,
          },
          body,
        ),
      )
    | _ => None
    };
  switch (term) {
  | Rec(tp, body) =>
    switch (restored(tp, body)) {
    | Some(body) => Rec(written, body) |> rewrap
    | None => form
    }
  | Poly(tp, body) =>
    switch (restored(tp, body)) {
    | Some(body) => Poly(written, body) |> rewrap
    | None => form
    }
  | _ => form
  };
};

/* Members of a signature a type-level path may continue through
   (`M.P.T`), as path_head reads them: value members whose type is a
   signature, type members defined as a signature or a labeled tuple, and
   either kind when its type is unknown. */
let sig_module_member_names = (ctx: Ctx.t, items: list(Sig.t)): list(Var.t) => {
  let members = Sig.members(items);
  let continues = (~through_tuple, ty) =>
    switch (term_of(head_type(ctx, ty))) {
    | Sig(_)
    | Unknown(_) => true
    | Prod(_) => through_tuple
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

/* ~expand restricts which alias names get expanded (default: all): a
   signature's expectations expand only the type names the module body
   declares, keeping outer aliases as written. */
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
  | Label(_)
  | TypeMember(_)
  | Escaped(_) => ty
  | Parens(t)
  | Projector(_, t) => normalize(ctx, t)
  | List(t) => List(normalize(ctx, t)) |> rewrap
  | Arrow(dom, cod) when has_implicit_binders(dom) =>
    /* Binders are in scope for the later components and the codomain. */
    let ((ctx', rename, unrename), rev) =
      List.fold_left(
        ~f=
          (((ctx, rename, unrename) as scope, acc), c) => {
            let c' = normalize(ctx, rename(c));
            let scope =
              switch (component_binder(c')) {
              | Some(b) => bind_implicit(scope, b)
              | None => scope
              };
            (scope, [unrename(c'), ...acc]);
          },
        ~init=((ctx, Fun.id, Fun.id), []),
        dom_items(dom),
      );
    Arrow(
      rebuild_dom(dom, List.rev(rev)),
      unrename(normalize(ctx', rename(cod))),
    )
    |> rewrap;
  | Arrow(t1, t2) =>
    Arrow(normalize(ctx, t1), normalize(ctx, t2)) |> rewrap
  | Implicit(mp) => Implicit(MPat.map_typ(normalize(ctx), mp)) |> rewrap
  | Prod(ts) =>
    let ts = List.map(~f=normalize(ctx), ts);
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(match_tup_label, ts);
    let ts =
      List.is_empty(duplicate_labels)
        ? ts : remove_duplicate_labels(~duplicate_labels, ts);
    Prod(ts) |> rewrap;
  | ProdProjection(_) =>
    let w = weak_head_normalize(ctx, ty);
    is_stuck_path_term(w) ? w : normalize(ctx, w);
  | ProdExtension(_) => weak_head_normalize(ctx, ty) |> normalize(ctx)
  | TupLabel({term: ExplicitNonlabel, _}, ty) => normalize(ctx, ty) // Drop ExplicitNonlabel in normalization
  | TupLabel(label, ty) =>
    TupLabel(normalize(ctx, label), normalize(ctx, ty)) |> rewrap
  | Sum(ts) =>
    Sum(ConstructorMap.map(Option.map(~f=normalize(ctx)), ts)) |> rewrap
  | Rec(written, ty) =>
    let (ctx, tp, rename) = enter_binder(ctx, written, [ty]);
    Rec(tp, normalize(ctx, rename(ty)))
    |> rewrap
    |> restore_binder(~written);
  | Poly(written, ty) =>
    let (ctx, tp, rename) = enter_binder(ctx, written, [ty]);
    Poly(tp, normalize(ctx, rename(ty)))
    |> rewrap
    |> restore_binder(~written);
  | ProofOf(_) => ty // Todo: should we normalize this?
  | Sig(s) =>
    /* An item that declares no member is dropped from the normal form,
       except a hole, which could declare any. A `TypeMember` leaf stays: it
       names a sibling, so the normal form shows `let x : T` as written. */
    /* A later member may be typed by a path through an earlier value or
       module member (`Inner.T`), so each is normalized where the earlier
       ones are bound. */
    let (_, rev) =
      List.zip_exn(ClosedSig.items(Sig.closed(s)), resolved_items(s))
      |> List.filter(~f=((item, _)) =>
           Option.is_some(Sig.member_of_item(item)) || Sig.is_hole(item)
         )
      |> List.fold_left(
           ~f=
             (((ctx, rename) as scope, acc), (item, independent)) =>
               (
                 bind_sig_item_renaming(scope, independent),
                 [
                   Sig.map_typ(ty => normalize(ctx, rename(ty)), item),
                   ...acc,
                 ],
               ),
           ~init=((ctx, Fun.id), []),
         );
    Sig(Closed(ClosedSig.of_items(List.rev(rev)))) |> rewrap;
  };
};

/* Lattice meet on types. This was called 'join' in the 2019 Hazelnut live paper,
   but we're now calling it 'meet' to clarify that Unknown represents the top
   (least precise) element in the precision ordering: specific types dominate Unknown. */

/* A function inside a type: its type, and the signature members it is
   found under, outermost first (none when the type itself is a function,
   or the function sits in a tuple, list or sum). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

/* The first function in [ty], resolving aliases on demand rather than
   normalizing the whole type. Rec binders shadow their name, so bound
   occurrences don't re-expand through the outer context. Functions have no
   equality, so a type with one in it cannot be compared. */
let fun_in = (ctx: Ctx.t, ty: t): option(fun_in) => {
  let rec go = (~depth, ~members, ctx: Ctx.t, ty: t): option(fun_in) =>
    depth > 256
      ? None
      : {
        let go = go(~depth=depth + 1);
        switch (term_of(ty)) {
        | Parens(t)
        | Projector(_, t)
        | TupLabel(_, t)
        | ProdProjection(t, _) => go(~members, ctx, t)
        | Arrow(_)
        | Poly(_)
        | ProofOf(_) =>
          Some({
            members,
            ty,
          })
        | Var(x) =>
          switch (Ctx.lookup_alias(ctx, x)) {
          | Some(t) => go(~members, ctx, t)
          | None => None
          }
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
        | ExplicitNonlabel
        | TypeMember(_)
        | Escaped(_)
        | Implicit(_) => None
        | Sig(s) =>
          List.find_map(
            ~f=
              (m: Sig.member) =>
                switch (m) {
                | Val(x, t) => go(~members=members @ [x], ctx, t)
                | TypeManifest(_)
                | TypeAbstract(_) => None
                },
            sig_members(s),
          )
        | List(t) => go(~members, ctx, t)
        | Rec(tp, t) =>
          let (ctx, _, rename) = enter_binder(ctx, tp, [t]);
          go(~members, ctx, rename(t));
        | Sum(sm) =>
          List.find_map(
            ~f=
              fun
              | ConstructorMap.Variant(_, _, Some(t)) => go(~members, ctx, t)
              | _ => None,
            sm,
          )
        | Prod(tys) => List.find_map(~f=go(~members, ctx), tys)
        | ProdExtension(t1, t2) =>
          switch (go(~members, ctx, t1)) {
          | Some(f) => Some(f)
          | None => go(~members, ctx, t2)
          }
        };
      };
  go(~depth=0, ~members=[], ctx, ty);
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
      let a = weak_head_normalize(ctx, a);
      let b = weak_head_normalize(ctx, b);
      switch (term_of(a), term_of(b)) {
      | (Var(n1), Var(n2)) => TyVar.equal(n1, n2) /* both unresolvable in ctx */
      | (Sig(Open(_)), _)
      | (_, Sig(Open(_))) => raise(Sig.OpenSignature)
      | (Sig(sx), Sig(sy)) =>
        /* Order-insensitive, as in [meet]. */
        let xs =
          resolved_items(~abstract=rigid_member, ~value=rigid_root, sx);
        let mx = Sig.members(xs);
        let my = sig_members(~abstract=rigid_member, ~value=rigid_root, sy);
        /* Each member is compared where the earlier value and module
           members are bound: a later one may be typed by a path through
           them. */
        let rec members_equal = ((ctx, rename) as scope, items: list(Sig.t)) =>
          switch (items) {
          | [] => true
          | [item, ...items] =>
            let same = (t1, t2) => go(ctx, rename(t1), rename(t2));
            let equal =
              switch (Sig.member_of_item(item)) {
              | Some(Val(x, t1)) =>
                Sig.find_value(my, x)
                |> Option.value_map(~default=false, ~f=same(t1))
              | Some(TypeManifest(n, t1)) =>
                Sig.find_type_def(my, n)
                |> Option.value_map(~default=false, ~f=same(t1))
              | Some(TypeAbstract(n)) =>
                switch (Sig.find_type(my, n)) {
                | Some(TypeAbstract(_)) => true
                | Some(TypeManifest(_) | Val(_))
                | None => false
                }
              | None => true
              };
            equal
            && members_equal(bind_sig_item_renaming(scope, item), items);
          };
        same_member_names(mx, my) && members_equal((ctx, Fun.id), xs);
      | (List(x), List(y)) => go(ctx, x, y)
      | (Arrow(x1, y1), Arrow(x2, y2))
          when has_implicit_binders(x1) || has_implicit_binders(x2) =>
        /* Same implicit positions and binder names; a binder is in scope
           for the later components and the codomain. */
        let rec go_items = ((ctx, rename, _) as scope, xs, ys) =>
          switch (xs, ys) {
          | ([], []) => Some(scope)
          | ([c1, ...xs], [c2, ...ys]) =>
            switch (component_binder(c1), component_binder(c2)) {
            | (Some((n1, s1)), Some((n2, s2))) =>
              String.equal(n1, n2) && go(ctx, rename(s1), rename(s2))
                ? go_items(bind_implicit(scope, (n1, rename(s1))), xs, ys)
                : None
            | (None, None) =>
              go(ctx, rename(c1), rename(c2))
                ? go_items(scope, xs, ys) : None
            | _ => None
            }
          | _ => None
          };
        switch (
          go_items((ctx, Fun.id, Fun.id), dom_items(x1), dom_items(x2))
        ) {
        | Some((ctx', rename, _)) => go(ctx', rename(y1), rename(y2))
        | None => false
        };
      | (Arrow(x1, y1), Arrow(x2, y2)) =>
        go(ctx, x1, x2) && go(ctx, y1, y2)
      | (Implicit(mp1), Implicit(mp2)) =>
        switch (implicit_binder(mp1), implicit_binder(mp2)) {
        | (Some((n1, s1)), Some((n2, s2))) =>
          String.equal(n1, n2) && go(ctx, s1, s2)
        | _ => false
        }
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
          let (ctx, _, rename) = enter_binder(ctx, tp1, [x, y]);
          go(ctx, rename(x), rename(y));
        | _ => fast_equal(a, b)
        }
      /* Atoms, Unknowns, Labels: compared again now that their heads are
         alias-resolved. */
      | _ => fast_equal(a, b)
      };
    };
  go(~depth=0, ctx, a, b);
};

/* Whether a type alias bound by [tpat] is recursive, given its definition
   [def]: Recursive(`rec tpat -> def`) when [def] mentions the alias's name,
   and Plain, with [def] standing as written, otherwise. The `rec` binds
   [tpat] itself, so the alias and its recursive type share one binder.
   `type T = T` is Recursive, with the non-contractive `rec T -> T`. Only
   [def]'s own free variables are read, so a definition reaching the alias
   through another alias, as in `type y = x in type x = y`, is Plain. */
[@deriving show({with_path: false})]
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

/* Structural canonicalization WITHOUT alias expansion: desugars Sig,
   computes tuple projections/extensions, dedups labels, strips wrapper
   noise — but leaves every alias compact. This is the right form for
   types EMBEDDED into elaborations (ascriptions, recorded elab_syn_ty):
   they only need to be resolvable in ctx, and expanding them is what
   made large-sum programs quadratically slow downstream. */
let canonicalize = (ctx: Ctx.t, ty: t): t =>
  normalize(~expand=_ => false, ctx, ty);

/* A signature item's closed form, or why it has none and binds nothing. */
type sig_item_closed =
  | Item(Sig.t)
  /* Repeats an earlier member's name and kind; the first is the member. */
  | Duplicate(Sig.member)
  /* A `let` whose pattern names no member. */
  | NotAName;

/* An item of a signature as written, its closed form, and the context it is
   read in: the one outside the signature extended with the earlier members,
   closed. */
type sig_item_scope = {
  written: Sig.t,
  closed: sig_item_closed,
  ctx: Ctx.t,
};

/* [ty], read where ctx is in scope, with every path rooted at one of the
   value or module members [roots], bound in ctx, rooted at that member's
   leaf instead: in a closed signature the name means the sibling, and a
   closed item names no sibling by a variable. Such a path survives
   normalization only when the member it reaches is abstract. */
let to_member_roots = (ctx: Ctx.t, roots: list(Var.t), ty: t): t =>
  List.fold_left(
    ~f=
      (ty, root) =>
        switch (lookup_root(ctx, TyVar.of_written(root))) {
        | Some(bound) =>
          subst(
            ~binder=`Var,
            TypeMember(root) |> temp,
            Var(bound) |> TPat.fresh,
            ty,
          )
        | None => ty
        },
    ~init=ty,
    roots,
  );

/* The closed items of [scopes], as a closed signature. */
let closed_of_scopes = (scopes: list(sig_item_scope)): ClosedSig.t(Sig.t) =>
  scopes
  |> List.filter_map(~f=(scope: sig_item_scope) =>
       switch (scope.closed) {
       | Item(item) => Some(item)
       | Duplicate(_)
       | NotAName => None
       }
     )
  |> ClosedSig.of_items;

/* [ty] with every signature in it closed: each member's type written in
   terms of the context outside its signature, except for an earlier type
   member, which it names by a `TypeMember` leaf. Signature items are
   written sequentially: a later item may mention an earlier type member by
   name or root a path at an earlier module member, and a type member's
   name is in scope in its own definition. Closing turns a mention of an
   earlier type member into its leaf, resolves paths rooted at earlier
   module members, makes a self-mentioning type member recursive, and
   expands an outer alias named like a later type member, so no `Var` in a
   member type means a sibling and no substitution can capture one. Every
   signature type statics works with is closed, here, when it is read from
   the syntax. */
let rec close = (ctx: Ctx.t, ty: t): t => {
  let (term, rewrap) = unwrap(ty);
  switch (term) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_)
  | TypeMember(_)
  | Escaped(_)
  | ProofOf(_) => ty
  | Parens(t) => Parens(close(ctx, t)) |> rewrap
  | Projector(d, t) => Projector(d, close(ctx, t)) |> rewrap
  | List(t) => List(close(ctx, t)) |> rewrap
  | Arrow(dom, cod) when has_implicit_binders(dom) =>
    /* A binder is in scope for the later components and the codomain. */
    let ((ctx', rename, unrename), rev) =
      List.fold_left(
        ~f=
          (((ctx, rename, unrename) as scope, acc), c) => {
            let c' = close(ctx, rename(c));
            let scope =
              switch (component_binder(c')) {
              | Some(b) => bind_implicit(scope, b)
              | None => scope
              };
            (scope, [unrename(c'), ...acc]);
          },
        ~init=((ctx, Fun.id, Fun.id), []),
        dom_items(dom),
      );
    Arrow(
      rebuild_dom(dom, List.rev(rev)),
      unrename(close(ctx', rename(cod))),
    )
    |> rewrap;
  | Arrow(t1, t2) => Arrow(close(ctx, t1), close(ctx, t2)) |> rewrap
  | Implicit(mp) => Implicit(MPat.map_typ(close(ctx), mp)) |> rewrap
  | Prod(ts) => Prod(List.map(~f=close(ctx), ts)) |> rewrap
  | TupLabel(l, t) => TupLabel(l, close(ctx, t)) |> rewrap
  | ProdProjection(t1, t2) =>
    ProdProjection(close(ctx, t1), close(ctx, t2)) |> rewrap
  | ProdExtension(t1, t2) =>
    ProdExtension(close(ctx, t1), close(ctx, t2)) |> rewrap
  | Sum(sm) =>
    Sum(ConstructorMap.map(Option.map(~f=close(ctx)), sm)) |> rewrap
  | Rec(written, t) =>
    let (ctx, tp, rename) = enter_binder(ctx, written, [t]);
    Rec(tp, close(ctx, rename(t))) |> rewrap |> restore_binder(~written);
  | Poly(written, t) =>
    let (ctx, tp, rename) = enter_binder(ctx, written, [t]);
    Poly(tp, close(ctx, rename(t))) |> rewrap |> restore_binder(~written);
  | Sig(Open(items)) => Sig(Closed(close_items(ctx, items))) |> rewrap
  /* Already closed: its members are independent, so each is closed alone,
     never re-read as mentioning a sibling. */
  | Sig(Closed(items)) =>
    Sig(Closed(ClosedSig.map(Sig.map_typ(close(ctx)), items))) |> rewrap
  };
}
and close_items = (ctx: Ctx.t, items: list(Sig.t)): ClosedSig.t(Sig.t) =>
  closed_of_scopes(sig_item_scopes(ctx, items))
/* The type an alias [tp] defined as [def] stands for: [def] closed with
   the alias's own name abstract, then recursive as recursive_def says. */
and alias_def = (ctx: Ctx.t, written: TPat.t, def: t): t => {
  let (ctx, tp, rename) = enter_binder(ctx, written, [def]);
  let def = close(ctx, rename(def));
  switch (recursive_def(tp, def)) {
  | Recursive(ty_rec) => restore_binder(~written, ty_rec)
  | Plain => def
  };
}
and sig_item_scopes = (ctx: Ctx.t, items: list(Sig.t)): list(sig_item_scope) => {
  let type_members = Sig.type_names(Sig.members(items));
  /* members bind as written: their names are their labels */
  let is_type_member = n =>
    Option.exists(TyVar.as_written(n), ~f=x =>
      List.exists(~f=String.equal(x), type_members)
    );
  /* [earlier]: the type members declared before the item, each of which it
     names by its leaf. */
  let close_item = (ctx, ~earlier, ~earlier_values, item: Sig.t) => {
    let closed =
      switch (item.term) {
      | SigType(tp, _) => alias_def(ctx, tp)
      | SigTypeAbstract(_)
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => close(ctx)
      };
    Sig.map_typ(
      ty =>
        to_member_roots(
          ctx,
          earlier_values,
          normalize(
            ~expand=is_type_member,
            ctx,
            to_type_members(ctx, earlier, closed(ty)),
          ),
        ),
      item,
    );
  };
  /* The first item declaring a name and kind is the member. A later one,
     and a `let` that names no member, are marked where they are written
     (Statics) and are left out here. A member renamed as it binds has its
     later mentions renamed to match, in [written] as Statics reads it. The
     context is extended with each member read independently ([sub]
     resolves the earlier leaves), so no context entry holds a leaf. */
  let rec go = (ctx, seen, sub, items) =>
    switch (items) {
    | [] => []
    | [written, ...rest] =>
      let closed =
        close_item(
          ctx,
          ~earlier=List.map(~f=fst, sub),
          ~earlier_values=Sig.value_names(seen),
          written,
        );
      let independent = Sig.map_typ(resolve_type_members(sub), closed);
      let (closed, seen, sub, (ctx_after, renaming)) =
        switch (Sig.read_item(closed)) {
        | Member(m) when List.exists(~f=Sig.same_kind(m), seen) => (
            Duplicate(m),
            seen,
            sub,
            (ctx, None),
          )
        | Member(m) =>
          let (ctx_after, renaming) = bind_sig_item(ctx, independent);
          let sub =
            switch (Sig.member_of_item(independent)) {
            | Some(TypeManifest(name, def)) => [(name, def), ...sub]
            /* Read by the abstract type variable it is bound as. */
            | Some(TypeAbstract(name)) =>
              let bound =
                Option.value_map(
                  renaming, ~default=TyVar.of_written(name), ~f=r =>
                  r.to_
                );
              [(name, Var(bound) |> temp), ...sub];
            | Some(Val(_))
            | None => sub
            };
          (Item(closed), [m, ...seen], sub, (ctx_after, renaming));
        | Incomplete => (Item(closed), seen, sub, (ctx, None))
        | NotAName => (NotAName, seen, sub, (ctx, None))
        };
      /* A type member's name is in scope in its own definition; a value
         or module member's is not. */
      let (read_in, written) =
        switch (written.term) {
        | SigType(tp, def) => (
            ctx_after,
            switch (renaming) {
            | Some(r) => {
                ...written,
                term: (SigType(tp, rename_member(r, def)): Sig.term),
              }
            | None => written
            },
          )
        | SigTypeAbstract(_) => (ctx_after, written)
        | SigLet(_)
        | SigModule(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => (ctx, written)
        };
      let rest =
        switch (renaming) {
        | Some(r) => rename_member_in_items(~top=true, r, rest)
        | None => rest
        };
      [
        {
          written,
          closed,
          ctx: read_in,
        },
        ...go(ctx_after, seen, sub, rest),
      ];
    };
  go(ctx, [], [], items);
};

/* A type path or extension reduced to its weak head, if that makes
   progress: none when [ty] is neither or does not reduce. */
let reduced_path = (ctx: Ctx.t, ty: t): option(t) =>
  switch (term_of(ty)) {
  | ProdProjection(_)
  | ProdExtension(_) =>
    let reduced = weak_head_normalize(ctx, ty);
    switch (term_of(reduced)) {
    | ProdProjection(_)
    | ProdExtension(_) => None
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | ProofOf(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | TupLabel(_)
    | Sum(_)
    | Rec(_)
    | Poly(_)
    | Sig(_)
    | TypeMember(_)
    | Escaped(_)
    | Implicit(_) => Some(reduced)
    };
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_)
  | ProofOf(_)
  | Parens(_)
  | Projector(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | TupLabel(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | Sig(_)
  | TypeMember(_)
  | Escaped(_)
  | Implicit(_) => None
  };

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
    List.mem(Lazy.force(free), x, ~equal=TyVar.equal);
  let rename = (x, tp, body) => subst(Var(x) |> temp, tp, body);
  switch (TPat.tyvar_of_utpat(tp1), TPat.tyvar_of_utpat(tp2)) {
  | (Some(x1), Some(x2)) when TyVar.equal(x1, x2) => (tp1, body1, body2) /* no renaming needed */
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
    let fresh_name =
      TyVar.fresh(~taken=x' => free_in(x', free1) || free_in(x', free2), x);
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
   unrolling on the way here. */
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
  /* An abstract type variable has no alias to expand; a path on the other
     side may still denote it (`m.T` with `type T = a`), so the path is
     reduced and met again, once it makes progress. */
  | (Var(name), _) =>
    switch (Ctx.lookup_alias(ctx, name)) {
    | Some(ty_name) =>
      let+ ty_meet = meet'(ty_name, ty2);
      equal(ty_name, ty_meet) ? ty1 : ty_meet;
    | None =>
      let* ty2 = reduced_path(ctx, ty2);
      meet'(ty1, ty2);
    }
  | (_, Var(name)) =>
    switch (Ctx.lookup_alias(ctx, name)) {
    | Some(ty_name) =>
      let+ ty_meet = meet'(ty_name, ty1);
      equal(ty_name, ty_meet) ? ty2 : ty_meet;
    | None =>
      let* ty1 = reduced_path(ctx, ty1);
      meet'(ty1, ty2);
    }
  /* Note: Ordering of Unknown, Var, and Rec above is load-bearing! */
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
  /* Outside an arrow domain an implicit binder is its signature. */
  | (Implicit(mp1), Implicit(mp2)) =>
    let+ s = meet'(implicit_sig(mp1), implicit_sig(mp2));
    Implicit(MPat.with_typ(mp1, s)) |> temp;
  | (Implicit(mp), _) => meet'(implicit_sig(mp), ty2)
  | (_, Implicit(mp)) => meet'(ty1, implicit_sig(mp))
  | (Rec(tp1, body1), Rec(tp2, body2)) =>
    let (tp, body1, body2) = shared_binder(tp1, body1, tp2, body2);
    let (ctx, tp_walk, rename) = enter_binder(ctx, tp, [body1, body2]);
    let+ ty_body = meet(~seen, ctx, rename(body1), rename(body2));
    Rec(tp_walk, ty_body) |> temp |> restore_binder(~written=tp);
  /* A recursive type meets a structural one through its unrolling; a
     non-contractive type has no unrolling and meets nothing. */
  | (Rec(_), _) =>
    through_unrolling(ty1, ty2, (~seen, ty1') => meet(~seen, ctx, ty1', ty2))
  | (_, Rec(_)) =>
    through_unrolling(ty2, ty1, (~seen, ty2') => meet(~seen, ctx, ty1, ty2'))
  | (Poly(tp1, body1), Poly(tp2, body2)) =>
    let (tp, body1, body2) = shared_binder(tp1, body1, tp2, body2);
    let (ctx, tp_walk, rename) = enter_binder(ctx, tp, [body1, body2]);
    let+ ty_body = meet(~seen, ctx, rename(body1), rename(body2));
    Poly(tp_walk, ty_body) |> temp |> restore_binder(~written=tp);
  | (Poly(_), _) => None
  | (Atom(c1), Atom(c2)) when Atom.equal_cls(c1, c2) => Some(ty1)
  | (Atom(_), _) => None
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => Some(ty1)
  | (DrvQuoteTy(_), _) => None
  | (Label(name1), Label(name2))
      when LabeledTuple.equal_label(name1, name2) =>
    Some(ty1)
  | (Label(_), _) => None
  | (Arrow(d1, c1), Arrow(d2, c2))
      when
        (has_implicit_binders(d1) || has_implicit_binders(d2))
        && !(unknown_dom(ctx, d1) || unknown_dom(ctx, d2)) =>
    /* Same implicit positions; the right side's binders are renamed to the
       left's, which are in scope for the later components and the
       codomain. An unknown domain meets any domain, binders included, in
       the ordinary arm below. */
    let* ((ctx', rename, unrename), items, c2) =
      meet_dom(~seen, ctx, d1, d2, c2);
    let+ c = meet(~seen, ctx', rename(c1), rename(c2));
    Arrow(rebuild_dom(d1, items), unrename(c)) |> temp;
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
  /* Signatures are met through their independent members, so a leaf only
     meets itself. */
  | (TypeMember(x), TypeMember(y)) => String.equal(x, y) ? Some(ty1) : None
  | (TypeMember(_), _) => None
  // We would prefer for this to be a sort difference and never appear in a meet.
  // These get marked in statics but that does not remove them from the utyp's propagated on parents.
  | (ExplicitNonlabel, _) => None
  | (Sig(Closed(xs)), Sig(Closed(ys))) =>
    /* Exact consistency: the same value-member names and the same
       type-member names (order-insensitive), members pairwise consistent,
       except that a hole item on one side stands for the members the
       other side has beyond it. The result is built from the left
       operand's items, so each keeps its form, and its type as written
       where the meet refines nothing; then the right's members the left
       lacks; then a hole, if both sides keep one. */
    /* Member types are compared independent; a left item kept as written
       keeps its leaves, which name members the result has. */
    let x_written = ClosedSig.items(xs);
    let xs =
      resolved_items(~abstract=rigid_member, ~value=rigid_root, Closed(xs));
    let ys =
      resolved_items(~abstract=rigid_member, ~value=rigid_root, Closed(ys));
    let x_items =
      List.zip_exn(x_written, xs)
      |> List.filter(~f=((_, item)) =>
           Option.is_some(Sig.member_of_item(item))
         );
    let mx = Sig.members(List.map(~f=snd, x_items));
    let my = Sig.members(ys);
    let hole_x = Sig.has_hole_item(xs);
    let hole_y = Sig.has_hole_item(ys);
    let within = (a: list(Sig.member), b: list(Sig.member)) =>
      List.for_all(
        ~f=x => Option.is_some(Sig.find_value(b, x)),
        Sig.value_names(a),
      )
      && List.for_all(
           ~f=t => Option.is_some(Sig.find_type(b, t)),
           Sig.type_names(a),
         );
    if (!(hole_y || within(mx, my)) || !(hole_x || within(my, mx))) {
      None;
    } else {
      /* Rebuilt from the left operand's items so each keeps its form, and
         its type as written where the meet refines nothing. */
      let meet_item = ((ctx, rename), (written, item): (Sig.t, Sig.t)) => {
        let met = (t1, t2) => {
          let t1 = rename(t1);
          let+ t = meet(ctx, t1, rename(t2));
          equal(t, t1) ? written : Sig.map_typ(_ => t, item);
        };
        switch (Sig.member_of_item(item)) {
        | Some(Val(x, t1)) =>
          switch (Sig.find_value(my, x)) {
          | None => Some(written)
          | Some(t2) => met(t1, t2)
          }
        | Some(TypeManifest(n, t1)) =>
          switch (Sig.find_type(my, n)) {
          | None => Some(written)
          | Some(TypeManifest(_, t2)) => met(t1, t2)
          | Some(TypeAbstract(_) | Val(_)) => None
          }
        /* An abstract member meets an abstract member only; a module that
           defines it is sealed to it by `coercion`, not here. */
        | Some(TypeAbstract(n)) =>
          switch (Sig.find_type(my, n)) {
          | None
          | Some(TypeAbstract(_)) => Some(written)
          | Some(TypeManifest(_) | Val(_)) => None
          }
        | None => Some(written)
        };
      };
      /* A later member may be typed by a path through an earlier value or
         module member (`Inner.T`): each is met where the earlier ones are
         bound. */
      let rec meet_items = (scope, pairs, acc) =>
        switch (pairs) {
        | [] => Some(List.rev(acc))
        | [(written, item), ...pairs] =>
          let* met = meet_item(scope, (written, item));
          meet_items(
            bind_sig_item_renaming(scope, item),
            pairs,
            [met, ...acc],
          );
        };
      let+ items = meet_items((ctx, Fun.id), x_items, []);
      let extra =
        my
        |> List.filter(~f=(m: Sig.member) =>
             switch (m) {
             | Val(x, _) => Option.is_none(Sig.find_value(mx, x))
             | TypeManifest(n, _)
             | TypeAbstract(n) => Option.is_none(Sig.find_type(mx, n))
             }
           )
        |> List.map(~f=Sig.item_of_member);
      let hole = hole_x && hole_y ? [TempGrammar.Sig.empty_hole()] : [];
      Sig(Closed(ClosedSig.of_items(items @ extra @ hole))) |> temp;
    };
  | (Sig(Open(_)), _)
  | (_, Sig(Open(_))) => raise(Sig.OpenSignature)
  | (Sig(_), _) => None
  /* An escaped abstract type is consistent with itself and, through the
     Unknown cases above, with `?`. Nothing else. */
  | (Escaped(e1), Escaped(e2)) =>
    Grammar.escaped_equal(e1, e2) ? Some(ty1) : None
  | (Escaped(_), _) => None
  };
}

/* An arrow domain that is unknown after alias expansion. */
and unknown_dom = (ctx: Ctx.t, dom: t): bool =>
  switch (term_of(weak_head_normalize(ctx, dom))) {
  | Unknown(_) => true
  | _ => false
  }

/* Pairwise meet of two arrow domains with implicit binders: same length,
   implicit components at the same positions. Returns the scope of the left
   binders, the met items, and the right codomain with its binders renamed
   to the left's. */
and meet_dom =
    (~seen, ctx: Ctx.t, d1: t, d2: t, c2: t)
    : option((implicit_scope, list(t), t)) => {
  let rec go = ((ctx, rename, unrename) as scope, xs, ys, c2, acc) =>
    switch (xs, ys) {
    | ([], []) => Some((scope, List.rev(acc), c2))
    | ([x, ...xs], [y, ...ys]) =>
      switch (
        term_of(strip_parens(x)),
        component_binder(x),
        component_binder(y),
      ) {
      | (Implicit(mp1), Some((n1, s1)), Some((n2, s2))) =>
        let* s = meet(~seen, ctx, rename(s1), rename(s2));
        let to_left =
          String.equal(n1, n2)
            ? Fun.id
            : subst(
                ~binder=`Var,
                Var(TyVar.of_written(n1)) |> temp,
                Var(TyVar.of_written(n2)) |> TPat.fresh,
              );
        go(
          bind_implicit(scope, (n1, s)),
          xs,
          List.map(~f=to_left, ys),
          to_left(c2),
          [Implicit(MPat.with_typ(mp1, unrename(s))) |> temp, ...acc],
        );
      | (_, None, None) =>
        let* c = meet(~seen, ctx, rename(x), rename(y));
        go(scope, xs, ys, c2, [unrename(c), ...acc]);
      | _ => None
      }
    | _ => None
    };
  go((ctx, Fun.id, Fun.id), dom_items(d1), dom_items(d2), c2, []);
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
    | (Sig(Closed(f)), Sig(Closed(t))) =>
      sig_sub(ctx, ~from=f, ~to_=t) ? Some(to_) : None
    | (Sig(Open(_)), _)
    | (_, Sig(Open(_))) => raise(Sig.OpenSignature)
    | (Prod(fs), Prod(ts)) when List.length(fs) == List.length(ts) =>
      let+ tys =
        List.map2_exn(~f=(f, t) => coercion(ctx, ~from=f, ~to_=t), fs, ts)
        |> OptUtil.sequence;
      Prod(tys) |> temp;
    | (TupLabel(lf, f), TupLabel(lt, t)) =>
      let* l = meet(ctx, lt, lf);
      let+ t = coercion(ctx, ~from=f, ~to_=t);
      TupLabel(l, t) |> temp;
    /* Outside an arrow domain an implicit binder is its signature. */
    | (Implicit(mpf), _) =>
      coercion(ctx, ~from=implicit_sig(mpf), ~to_) |> Option.map(~f=_ => to_)
    | (_, Implicit(mpt)) =>
      coercion(ctx, ~from, ~to_=implicit_sig(mpt)) |> Option.map(~f=_ => to_)
    | _ => None
    }
  }
/* `from <: to_` for signatures: every member `to_` declares is provided by
   `from` with a type that coerces to it; members of `from` that `to_` does
   not declare are ignored. Members are compared resolved (see
   `resolved_items`), so neither signature's own type names are in play. A
   hole item in `from` stands for the members it lacks. */
and sig_sub =
    (ctx: Ctx.t, ~from: ClosedSig.t(Sig.t), ~to_: ClosedSig.t(Sig.t)): bool => {
  let from_items = resolved_items(~abstract=rigid_member, Closed(from));
  let from_members = Sig.members(from_items);
  let hole_from = Sig.has_hole_item(from_items);
  /* `from`'s members are bound: a `to_` member typed by a path through a
     sibling (`Inner.T`) means what `from` provides for that sibling, and
     `from`'s own abstract members are rigid. */
  let (ctx, rename) =
    List.fold_left(
      ~f=bind_sig_item_renaming,
      ~init=(ctx, Fun.id),
      from_items,
    );
  /* `to_`'s members typed by its abstract T are checked at `from`'s T. */
  let realized = name =>
    switch (Sig.find_type(from_members, name)) {
    | Some(TypeManifest(_, def)) => def
    | Some(TypeAbstract(_)) => rigid_member(name)
    | Some(Val(_))
    | None => Unknown(Internal) |> temp
    };
  let provided = (m: Sig.member) =>
    switch (m) {
    | Val(x, t_to) =>
      switch (Sig.find_value(from_members, x)) {
      | Some(t_from) =>
        Option.is_some(
          coercion(ctx, ~from=rename(t_from), ~to_=rename(t_to)),
        )
      | None => hole_from
      }
    | TypeManifest(name, d_to) =>
      switch (Sig.find_type(from_members, name)) {
      | Some(TypeManifest(_, d_from)) =>
        Option.is_some(meet(ctx, rename(d_to), rename(d_from)))
      | Some(TypeAbstract(_) | Val(_)) => false
      | None => hole_from
      }
    /* Sealing: an abstract member is realized by whatever `from` declares
       under its name, manifest or abstract. */
    | TypeAbstract(name) =>
      Option.is_some(Sig.find_type(from_members, name)) || hole_from
    };
  List.for_all(
    ~f=provided,
    Sig.members(
      resolved_items(
        ~abstract=realized,
        ~value=Sig.find_value(from_members),
        Closed(to_),
      ),
    ),
  );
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
  | (ProofOf(_), _)
  | (ProdProjection(_), _)
  | (ProdExtension(_), _)
  | (Escaped(_), _) => t1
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
  | (TypeMember(_), _)
  | (Sig(_), _) => t1
  /* An implicit binder whose signature is still to be inferred takes the
     expected one, a binder's or a plain module's. */
  | (Implicit(mp), _) =>
    let expected =
      switch (term_of(t2)) {
      | Implicit(mp2) => implicit_sig(mp2)
      | _ => t2
      };
    Implicit(
      MPat.with_typ(mp, match_synswitch(implicit_sig(mp), expected)),
    )
    |> rewrap1;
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
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_)
      | TypeMember(_)
      | Escaped(_)
      | Implicit(_) => None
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
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | ExplicitNonlabel
  | TypeMember(_)
  | Escaped(_)
  | Sig(_)
  | Implicit(_) => false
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
  | ProofOf(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sum(_)
  | TypeMember(_)
  | Escaped(_)
  | Sig(_)
  | Implicit(_) => None
  };

let rec is_syn_plus = (ty: t): bool =>
  switch (ty |> term_of) {
  | TupLabel(_, x)
  | Parens(x)
  | Projector(_, x) => is_syn_plus(x)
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
  | TypeMember(_)
  | Escaped(_)
  | Sig(_)
  | Implicit(_) => false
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
  | Var(_)
  | TypeMember(_) => false
  | ProdProjection(_, _)
  | ProdExtension(_, _)
  | TupLabel(_, _)
  | Rec(_, _)
  | Poly(_, _)
  | Arrow(_, _)
  | Prod(_)
  | Sum(_) => true /* disambiguate between (A + B) -> C and A + (B -> C) */
  | Implicit(_) => true
  | Sig(_) => false /* already wrapped in {} */
  | Escaped(_) => false /* one atom: the path it came from */
  };

let pretty_print_tvar = (tv: TPat.t): string =>
  switch (IdTagged.term_of(tv)) {
  | Var(x) => TyVar.written(x)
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
  | Var(tvar) => TyVar.written(tvar)
  | TypeMember(tvar) => tvar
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
  | Implicit(mp) =>
    "implicit "
    ++ (
      switch (MPat.binder(mp)) {
      | Some((x, Some(s))) => x ++ " : " ++ pretty_print(s)
      | Some((x, None)) => x
      | None => "?"
      }
    )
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
    "{ "
    ++ String.concat(~sep="; ", List.map(~f=sig_item_str, Sig.items(s)))
    ++ " }";
  | Escaped(e) => Grammar.escaped_label(e)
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
    | ProdProjection(t1, t2) =>
      collect_ann_ids(t1);
      collect_ann_ids(t2);
    | List(t)
    | Parens(t)
    | Projector(_, t)
    | Rec(_, t)
    | Poly(_, t) => collect_ann_ids(t)
    | Prod(ts) => List.iter(~f=collect_ann_ids, ts)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | TypeMember(_)
    | Escaped(_)
    | ProofOf(_) => ()
    /* The binder's signature, as for a Sig's items below. The `:` of
       `implicit S : SIG` is a shard of the binder's own tile, so the
       ascription node's ids print nowhere and are not the type's. */
    | Implicit(mp) =>
      Option.iter(~f=collect_ann_ids, Option.bind(MPat.binder(mp), ~f=snd));
      switch (IdTagged.term_of(mp)) {
      | Asc(_) =>
        let unprinted = Id.Set.of_list(mp.annotation.ids);
        ids := List.filter(~f=id => !Id.Set.mem(id, unprinted), ids^);
      | Var(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => ()
      };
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
          ~expanded_aliases: list(TyVar.t)=[],
          ty: t,
          ty': t,
        )
        : list(Id.t) => {
  let get_ids = () => all_ids(ty');
  let expand = name =>
    if (List.exists(expanded_aliases, ~f=TyVar.equal(name))) {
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
  | (TypeMember(x1), TypeMember(x2)) when String.equal(x1, x2) => []
  | (TypeMember(_), _) => get_ids()
  | (Escaped(e1), Escaped(e2)) when Grammar.escaped_equal(e1, e2) => []
  | (Escaped(_), _) => get_ids()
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
  | (Implicit(_), Implicit(_)) when fast_equal(ty, ty') => []
  | (Implicit(_), _) => get_ids()
  };
};
