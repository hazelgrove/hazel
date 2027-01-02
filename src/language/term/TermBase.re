let continue = x => x;
/*
   This megafile contains the definitions of the expression data types in
   Hazel. They are all in one file because they are mutually recursive, and
   OCaml doesn't let us have mutually recursive files. Any definition that
   is not mutually recursive across the whole data structure should be
   defined in Any.re, Exp.re, Typ.re, Pat.re, TPat.re, etc...

   Each module has:

   - A type definition for the term

   - A map_term function that allows you to apply a function to every term in
     the data structure with the following type:

     map_term:
     (
       ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
       ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
       ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
       ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
       ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
       t
     ) =>
     t;

     Each argument to `map_term` specifies what should happen at each node in the
     data structure. Each function takes two arguments: a `continue` function that
     allows the map to continue on all the children nodes, and the current node
     itself. If you don't explicitly call the `continue` function, the map will
     not traverse the children nodes. If you don't provide a function for a
     specific kind of node, the map will simply continue at that node without
     any additional action.

   - A fast_equal function that compares two terms for equality, it performs
     structural equality except for the case of closures, where it just compares
     the id of the closure.
 */

[@deriving (show({ with_path: false }), sexp, yojson)]
type any_t = Grammar.any_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_t = Grammar.exp_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_term = Grammar.exp_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_t = Grammar.pat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_term = Grammar.pat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_t = Grammar.typ_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_term = Grammar.typ_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type signature = Grammar.signature(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_t = Grammar.tpat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_term = Grammar.tpat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type rul_t = Grammar.rul_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type rul_term = Grammar.rul_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mod_t = Grammar.mod_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mod_term = Grammar.mod_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type sig_t = Grammar.sig_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type sig_term = Grammar.sig_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mpat_t = Grammar.mpat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mpat_term = Grammar.mpat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type label_t = Grammar.label_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type label_term = Grammar.label_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type hyp_t = Grammar.hyp_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type hyp_term = Grammar.hyp_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type stepper_filter_kind_t = Grammar.stepper_filter_kind_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type type_hole = Grammar.type_hole(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type type_provenance = Grammar.type_provenance(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type filter = Grammar.filter(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type deferral_position_t = Grammar.deferral_position_t;

let is_dynamic: type_provenance => bool =
  fun
  | Dynamic => true
  | Internal
  | Erased(_)
  | Hole(_)
  | SynSwitch => false;

/* The heads whose names can be read by an earlier definition. */
let module_equations = (items: list(mod_t)) =>
  List.filter_map(items, ~f=item =>
    switch (item.term) {
    | ModType(tp, def) => Some((tp, def))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModLet(_)
    | ModExp(_)
    | ModuleMod(_)
    | ModRenamed(_)
    | ModVal(_) => None
    }
  );
let signature_heads = (items: list(sig_t)) =>
  List.filter_map(items, ~f=item =>
    switch (item.term) {
    | SigType(tp, _) => Some(tp)
    | SigLet(_)
    | SigModule(_)
    | SigHole(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => None
    }
  );

/* The type a signature's item is written with: a type member's definition, or
   what a `let` or `module` item is ascribed, under parentheses and projectors.
   None if it is written without one. */
let typ_of_sig_item = (item: sig_t): option(typ_t) => {
  let rec of_pat = (p: pat_t) =>
    switch (p.term) {
    | Asc(_, ty) => Some(ty)
    | Parens(p)
    | Projector(_, p) => of_pat(p)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Qualified(_)
    | Cons(_)
    | Var(_)
    | Tuple(_)
    | LabelLit(_)
    | TypeParams(_)
    | Ap(_) => None
    };
  switch (item.term) {
  | SigLet(p) => of_pat(p)
  | SigType(_, ty) => ty
  | SigHole(_, ty)
  | SigModule({ term: Asc(_, ty), _ }) => Some(ty)
  | SigModule({
      term:
        Arguments(_) | TypeParams(_) | Var(_) | Invalid(_) | EmptyHole |
        MultiHole(_),
      _,
    })
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };
};

/* The types [ty] is made of, those of a signature's items among them. A label
   is no such part. */
let typ_parts = (ty: typ_t): list(typ_t) =>
  switch (Grammar.written(ty).term) {
  /* The type an ill-kinded one is held as is used where the `?` is */
  | Unknown(Hole(MultiHole([Typ(ty)]))) => [ty]
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | TypeMember(_)
  | Var(_) => []
  | Sig(Open(items)) => List.filter_map(items, ~f=typ_of_sig_item)
  | Sig(Closed(items)) =>
    List.filter_map(ClosedSig.items(items), ~f=typ_of_sig_item)
  | Parens(ty)
  | Projector(_, ty)
  | List(ty)
  | Path(Select(ty, _, _))
  | ProdProjection(ty, _)
  | Rec(_, ty)
  | Poly(_, ty)
  | TypAbs(_, ty) => [ty]
  | Path(Literal(_) | This) => []
  | Path(Hidden({ typ, known, _ })) => [typ, ...Known.paths(known)]
  | Path(Call(t1, t2) | Instantiate(t1, t2) | Narrow(t1, t2))
  | TypParamAp(t1, t2)
  | ProdExtension(t1, t2)
  | Arrow(t1, t2) => [t1, t2]
  | TypTuple(tys) => tys
  | Prod(entries) =>
    List.map(
      entries,
      ~f=
        fun
        | Grammar.Labeled(_, _, ty)
        | Unlabeled(ty) => ty,
    )
  | Sum(sm) =>
    List.filter_map(
      sm,
      ~f=
        fun
        | ConstructorMap.Variant(_, _, ty) => ty
        | BadEntry(ty) => Some(ty),
    )
  };

/* Whether anything but types and the names they bind is in [ty]: an expression,
   terms that did not parse, or a signature. If [through_signatures], what is in
   a signature counts, and not the signature. Found once for each type object. */
let holds_others = (~through_signatures: bool): (typ_t => bool) => {
  /* VALID for good: it depends on the type alone. */
  let table = ObjectTable.create();
  let rec in_tpat = (tp: tpat_t) =>
    switch (tp.term) {
    | MultiHole(_) => true
    | Invalid(_)
    | EmptyHole
    | Var(_) => false
    | Nonrec(head) => in_tpat(head)
    | Param(head, tps) => List.exists([head, ...tps], ~f=in_tpat)
    | Tuple(tps) => List.exists(tps, ~f=in_tpat)
    | Parens(tp) => in_tpat(tp)
    };
  let in_label = (l: label_t) =>
    switch (l.term) {
    | MultiHole(_) => true
    | Invalid(_)
    | EmptyHole
    | Label(_)
    | ExplicitNonlabel => false
    };
  let in_parts = (go, ty) => List.exists(typ_parts(ty), ~f=go);
  let rec go = (ty: typ_t) =>
    switch (Grammar.written(ty).term) {
    | Sig(s) =>
      !through_signatures
      || ObjectTable.find_or_add(table, ty, () =>
           List.exists(
             switch (s) {
             | Open(items) => items
             | Closed(items) => ClosedSig.items(items)
             },
             ~f=in_item,
           )
         )
    /* Even a hole holding just Typ(t) has an Any wrapper to visit. */
    | Unknown(Hole(MultiHole(_))) => true
    | Unknown(Hole(EmptyHole | Invalid(_)) | SynSwitch | Dynamic | Internal)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | TypeMember(_)
    | Var(_) => false
    | Unknown(Erased(ty))
    | List(ty)
    | Parens(ty)
    | Projector(_, ty) => go(ty)
    | Path(Select(ty, _, label))
    | ProdProjection(ty, label) => in_label(label) || go(ty)
    /* A literal in an expression in a type has a value, even
       though its representation has no separate Exp node. */
    | Path(Literal(_)) => !through_signatures
    | Path(_) => ObjectTable.find_or_add(table, ty, () => in_parts(go, ty))
    | Rec(tp, ty)
    | Poly(tp, ty)
    | TypAbs(tp, ty) => in_tpat(tp) || go(ty)
    | TypParamAp(_)
    | ProdExtension(_)
    | Arrow(_)
    | TypTuple(_)
    | Sum(_) => ObjectTable.find_or_add(table, ty, () => in_parts(go, ty))
    | Prod(entries) =>
      ObjectTable.find_or_add(table, ty, () =>
        List.exists(
          entries,
          ~f=
            fun
            | Grammar.Labeled(_, l, _) => in_label(l)
            | Unlabeled(_) => false,
        )
        || in_parts(go, ty)
      )
    }
  and in_item = (item: sig_t) =>
    switch (item.term) {
    | MultiHole(_) => true
    | Invalid(_)
    | EmptyHole => false
    | SigHole(xs, args) => !List.is_empty(xs) || go(args)
    | SigLet(p) => in_pat(p)
    | SigType(tp, ty) => in_tpat(tp) || Option.exists(ty, ~f=go)
    | SigModule(mp) => in_mpat(mp)
    }
  and in_mpat = (mp: mpat_t) =>
    switch (mp.term) {
    | MultiHole(_) => true
    | Invalid(_)
    | EmptyHole
    | Var(_) => false
    | Arguments(mp, p) => in_mpat(mp) || in_pat(p)
    | TypeParams(mp, tp) => in_mpat(mp) || in_tpat(tp)
    | Asc(mp, ty) => in_mpat(mp) || go(ty)
    }
  and in_pat = (p: pat_t) =>
    switch (p.term) {
    | MultiHole(_) => true
    | Invalid(_)
    | EmptyHole
    | Wild
    | Atom(_)
    | Var(_)
    | LabelLit(_)
    | Constructor(_, None | Some(None)) => false
    | Constructor(_, Some(Some(ty))) => go(ty)
    | ListLit(ps) => List.exists(ps, ~f=in_pat)
    | Qualified(_) => true
    | TypeParams(p, tp) => in_pat(p) || in_tpat(tp)
    | Cons(p1, p2)
    | Ap(p1, p2) => in_pat(p1) || in_pat(p2)
    | Tuple(entries) =>
      List.exists(
        entries,
        ~f=
          fun
          | Grammar.Labeled(_, l, p) => in_label(l) || in_pat(p)
          | Unlabeled(p) => in_pat(p),
      )
    | Parens(p)
    | Projector(_, p) => in_pat(p)
    | Asc(p, ty) => in_pat(p) || go(ty)
    };
  go;
};
let holds_other_terms = holds_others(~through_signatures=false);
let holds_expressions = holds_others(~through_signatures=true);

/* map_eq maps a labeled entry's `=` annotation, which no term holds */
let map_tuple_entry =
    (
      map_eq: IdTagged.IdTag.t => IdTagged.IdTag.t,
      map_label: label_t => label_t,
      map_value: 'e => 'e,
      entry: Grammar.tuple_entry(IdTagged.IdTag.t, 'e),
    )
    : Grammar.tuple_entry(IdTagged.IdTag.t, 'e) =>
  switch (entry) {
  | Labeled(eq, l, v) => Labeled(map_eq(eq), map_label(l), map_value(v))
  | Unlabeled(v) => Unlabeled(map_value(v))
  };

module rec Any: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = any_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = any_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x: any_t,
      ) => {
    let rec_call = (y: any_t): any_t =>
      switch (y) {
      | Exp(x) =>
        Exp(
          Exp.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | Pat(x) =>
        Pat(
          Pat.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | Typ(x) =>
        Typ(
          TypMap.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | TPat(x) =>
        TPat(
          TPat.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | Rul(x) =>
        Rul(
          Rul.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      /* Drv terms have their own traversal machinery in DrvTermBase; the
         generic Any.map_term doesn't descend into them. */
      | Drv(x) => Drv(x)
      | Mod(x) =>
        Mod(
          Mod.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | Sig(x) =>
        Sig(
          Sig.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | MPat(x) =>
        MPat(
          MPat.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | Hyp(x) =>
        Hyp(
          Hyp.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | Label(x) =>
        Label(
          Label.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_hyp,
            ~f_label,
            ~f_eq,
            ~f_any,
            x,
          ),
        )
      | Any () => Any()
      };
    x |> f_any(rec_call);
  };
}
and Exp: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = exp_t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type deferral_position = deferral_position_t;
  /* For passes over a program. [enter] can change scope for a line's body
     and supply its rebuilding function. Otherwise [f_exp] must map
     the line through its continuation, with the body already mapped. */
  let program:
    (
      ~enter: ('s, t) => option(('s, t => t))=?,
      ~f_exp: ('s, t => t, t) => t,
      ~f_typ: ('s, typ_t => typ_t, typ_t) => typ_t,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: ('s, Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      's,
      t => t,
      t
    ) =>
    t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = exp_t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type deferral_position = deferral_position_t;

  let map_node =
      (
        ~line,
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let typ_map_term =
      TypMap.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let mpat_map_term =
      MPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let hyp_map_term =
      Hyp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let label_map_term =
      Label.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let flt_map_term =
      StepperFilterKind.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let map_body =
      switch (line) {
      | None => exp_map_term
      | Some((_, body)) => (_ => body)
      };
    let rec_call = ({ term, _ } as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Atom(_)
        | DrvQuote(_)
        | Constructor(_)
        | LabelLit(_)
        | Deferral(_)
        | Var(_)
        | LivelitName(_)
        | Undefined => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | DynamicErrorHole(e, err) => DynamicErrorHole(exp_map_term(e), err)
        | ListLit((ts, t)) =>
          ListLit((List.map(~f=exp_map_term, ts), typ_map_term(t)))
        | Fun(p, e, t, f) =>
          Fun(
            pat_map_term(p),
            exp_map_term(e),
            Option.map(~f=typ_map_term, t),
            f,
          )
        | TypFun(tp, e, f) => TypFun(tpat_map_term(tp), exp_map_term(e), f)
        | Tuple(xs) =>
          Tuple(
            List.map(
              ~f=map_tuple_entry(f_eq, label_map_term, exp_map_term),
              xs,
            ),
          )
        | TupleExtension(e1, e2) =>
          TupleExtension(exp_map_term(e1), exp_map_term(e2))
        | Dot(e, l) => Dot(exp_map_term(e), label_map_term(l))
        | Let(p, e1, e2) =>
          Let(pat_map_term(p), exp_map_term(e1), map_body(e2))
        | Theorem(p, e1, e2) =>
          Theorem(hyp_map_term(p), exp_map_term(e1), map_body(e2))
        | Forall(p, e) => Forall(pat_map_term(p), exp_map_term(e))
        | FixF(p, e, env) => FixF(pat_map_term(p), exp_map_term(e), env)
        | TyAlias(tp, t, e) =>
          TyAlias(tpat_map_term(tp), typ_map_term(t), map_body(e))
        | Use(t, e) => Use(typ_map_term(t), map_body(e))
        | Ap(op, e1, e2) => Ap(op, exp_map_term(e1), exp_map_term(e2))
        | TypAp(e, t) => TypAp(exp_map_term(e), typ_map_term(t))
        | DeferredAp(e, es) =>
          DeferredAp(
            exp_map_term(e),
            List.map(
              ~f=map_tuple_entry(f_eq, label_map_term, exp_map_term),
              es,
            ),
          )
        | If(e1, e2, e3) =>
          If(exp_map_term(e1), exp_map_term(e2), exp_map_term(e3))
        | Seq(e1, e2) => Seq(exp_map_term(e1), map_body(e2))
        | Test(e) => Test(exp_map_term(e))
        | HintedTest(e, h) => HintedTest(exp_map_term(e), exp_map_term(h))
        | Filter(f, e) => Filter(flt_map_term(f), map_body(e))
        | Closure(env, e) => Closure(env, exp_map_term(e))
        | Parens(e) => Parens(exp_map_term(e))
        | Projector(data, e) => Projector(data, exp_map_term(e))
        | Cons(e1, e2, t) =>
          Cons(exp_map_term(e1), exp_map_term(e2), typ_map_term(t))
        | ListConcat(e1, e2, t) =>
          ListConcat(exp_map_term(e1), exp_map_term(e2), typ_map_term(t))
        | UnOp(op, e) => UnOp(op, exp_map_term(e))
        | BinOp(op, e1, e2) =>
          BinOp(op, exp_map_term(e1), exp_map_term(e2))
        | BuiltinFun(str) => BuiltinFun(str)
        | Match(e, rls) =>
          Match(
            exp_map_term(e),
            List.map(
              ~f=((p, e)) => (pat_map_term(p), exp_map_term(e)),
              rls,
            ),
          )
        | Asc(e, t) => Asc(exp_map_term(e), typ_map_term(t))
        | Module(items) =>
          Module(
            List.map(
              ~f=
                Mod.map_term(
                  ~f_exp,
                  ~f_pat,
                  ~f_typ,
                  ~f_tpat,
                  ~f_rul,
                  ~f_mod,
                  ~f_sig,
                  ~f_mpat,
                  ~f_hyp,
                  ~f_label,
                  ~f_eq,
                  ~f_any,
                ),
              items,
            ),
          )
        | ModuleExp(mp, def, body) =>
          ModuleExp(mpat_map_term(mp), exp_map_term(def), map_body(body))
        },
    };
    let rec_call = node => {
      incr(IdTagged.built);
      rec_call(node);
    };
    switch (line) {
    | None => f_exp(rec_call, x)
    | Some((at_root, _)) => at_root(rec_call, x)
    };
  };
  let map_term = map_node(~line=None);
  let program =
      (
        ~enter=(_, _) => None,
        ~f_exp,
        ~f_typ,
        ~f_pat=?,
        ~f_mod=?,
        ~f_sig=?,
        ~f_hyp=?,
        ~f_tpat=?,
        ~f_rul=_ => continue,
        ~f_mpat=?,
        ~f_label=?,
        ~f_eq=?,
        ~f_any=?,
        scope,
        descend,
        root,
      ) => {
    let rec visit = (scope, descend, e) =>
      switch (Grammar.program_body(e)) {
      | None => f_exp(scope, descend, e)
      | Some(_) => lines(scope, [], e)
      }
    and lines = (scope, pending, e) => {
      let map =
        map_node(
          ~f_exp=visit(scope),
          ~f_typ=f_typ(scope),
          ~f_pat?,
          ~f_mod?,
          ~f_sig?,
          ~f_hyp?,
          ~f_tpat?,
          ~f_rul=f_rul(scope),
          ~f_mpat?,
          ~f_label?,
          ~f_eq?,
          ~f_any?,
        );
      switch (Grammar.program_body(e)) {
      | None =>
        let last = map(~line=None, e);
        List.fold(pending, ~init=last, ~f=(body, finish) => finish(body));
      | Some(body) =>
        let (below, finish) =
          switch (enter(scope, e)) {
          | Some(binding) => binding
          | None => (
              scope,
              (answer => map(~line=Some((f_exp(scope), answer)), e)),
            )
          };
        lines(below, [finish, ...pending], body);
      };
    };
    visit(scope, descend, root);
  };
}
and Pat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = pat_term; // The second Typ.t field is only meaningful in dynamic patterns
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = pat_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = pat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = pat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let typ_map_term =
      TypMap.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let label_map_term =
      Label.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec_call = ({ term, _ } as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Wild
        | Atom(_)
        | Constructor(_)
        | LabelLit(_)
        | Var(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | ListLit(ts) => ListLit(List.map(~f=pat_map_term, ts))
        | Qualified(e, l) =>
          Qualified(
            Exp.map_term(
              ~f_exp,
              ~f_pat,
              ~f_typ,
              ~f_tpat,
              ~f_rul,
              ~f_mod,
              ~f_sig,
              ~f_mpat,
              ~f_hyp,
              ~f_label,
              ~f_eq,
              ~f_any,
              e,
            ),
            label_map_term(l),
          )
        | TypeParams(p, tp) =>
          TypeParams(pat_map_term(p), tpat_map_term(tp))
        | Ap(e1, e2) => Ap(pat_map_term(e1), pat_map_term(e2))
        | Cons(e1, e2) => Cons(pat_map_term(e1), pat_map_term(e2))
        | Tuple(xs) =>
          Tuple(
            List.map(
              ~f=map_tuple_entry(f_eq, label_map_term, pat_map_term),
              xs,
            ),
          )
        | Parens(e) => Parens(pat_map_term(e))
        | Projector(data, p) => Projector(data, pat_map_term(p))
        | Asc(e, t) => Asc(pat_map_term(e), typ_map_term(t))
        },
    };
    let rec_call = node => {
      incr(IdTagged.built);
      rec_call(node);
    };
    x |> f_pat(rec_call);
  };
}
and TypMap: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = typ_t;

  type sum_map = ConstructorMap.t(t);

  /* Parens and Projector are transparent: code that inspects the head or
     shape of a type without normalizing it must look through them. */
  let strip_wrappers: t => t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = typ_t;

  type sum_map = ConstructorMap.t(t);

  let rec strip_wrappers = (ty: t): t =>
    switch (Grammar.written(ty).term) {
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

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let label_map_term =
      Label.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    /* The callbacks are fixed for the whole walk. Re-entering map_term
       for each child would keep them all on the stack at every level. */
    let rec typ_map_term = ty => f_typ(rec_call, ty)
    /* Apart, as the names of every case of a function are in its frame in JavaScript,
       and [rec_call] is on the stack once for each level of a type. */
    and path_map_term =
        (term: term, path: Grammar.path_step(IdTagged.IdTag.t)): term =>
      switch (path) {
      | Select(t, kind, l) =>
        Path(Select(typ_map_term(t), kind, label_map_term(l)))
      | Literal(a) => Path(Literal(a))
      | Call(l, r) => Path(Call(typ_map_term(l), typ_map_term(r)))
      | Instantiate(l, r) =>
        Path(Instantiate(typ_map_term(l), typ_map_term(r)))
      | Narrow(l, r) => Path(Narrow(typ_map_term(l), typ_map_term(r)))
      | This => term
      | Hidden({ name, thing, typ, known }) =>
        Path(
          Hidden({
            name,
            thing,
            typ: typ_map_term(typ),
            known: Known.map(~f=path => Some(typ_map_term(path)), known),
          }),
        )
      }
    and sig_map_term = (s: signature): term => {
      let item_map_term =
        Sig.map_term(
          ~f_exp,
          ~f_pat,
          ~f_typ,
          ~f_tpat,
          ~f_rul,
          ~f_mod,
          ~f_sig,
          ~f_mpat,
          ~f_hyp,
          ~f_label,
          ~f_eq,
          ~f_any,
        );
      Sig(
        switch (s) {
        | Open(items) => Open(List.map(~f=item_map_term, items))
        | Closed(items) => Closed(ClosedSig.map(item_map_term, items))
        },
      );
    }
    and rec_call = (ty: t) => {
      incr(IdTagged.built);
      let node = Grammar.written(ty);
      let term = node.term;
      Grammar.typ({
        ...node,
        term:
          switch (term) {
          | Unknown(Hole(EmptyHole))
          | Unknown(Hole(Invalid(_)))
          | Unknown(Dynamic)
          | Unknown(SynSwitch)
          | Unknown(Internal)
          | Atom(_)
          | DrvQuoteTy(_)
          | Label(_)
          | Deferral
          | TypeMember(_)
          | Var(_) => term
          | List(t) => List(typ_map_term(t))
          | TypAbs(tp, t) => TypAbs(tpat_map_term(tp), typ_map_term(t))
          | TypParamAp(t1, t2) =>
            TypParamAp(typ_map_term(t1), typ_map_term(t2))
          | TypTuple(ts) => TypTuple(List.map(~f=typ_map_term, ts))
          /* Erasure keeps a checked path or a public signature. It
             has tags of its own even when evaluation sees only ?. */
          | Unknown(Erased(t)) => Unknown(Erased(typ_map_term(t)))
          | Unknown(Hole(MultiHole(things))) =>
            Unknown(Hole(MultiHole(List.map(~f=any_map_term, things))))
          | Prod(xs) =>
            Prod(
              List.map(
                ~f=map_tuple_entry(f_eq, label_map_term, typ_map_term),
                xs,
              ),
            )
          | Parens(e) => Parens(typ_map_term(e))
          | Projector(data, t) => Projector(data, typ_map_term(t))
          | Arrow(t1, t2) => Arrow(typ_map_term(t1), typ_map_term(t2))
          | Sum(variants) =>
            Sum(
              List.map(
                ~f=
                  fun
                  | ConstructorMap.Variant(c, ann, t) => {
                      /* We turn a variant back into its original term (see MakeTerm.parse_sum_term)
                       * in order to map over it. The main reason this was implemented is so that
                       * id renaming passes work. */
                      switch (
                        Grammar.written(
                          typ_map_term(
                            Grammar.typ({
                              term: Var(TyVar.of_written(c)),
                              annotation:
                                IdTagged.IdTag.mk(
                                  ~after_name=ann.before_argument,
                                  ann.ids,
                                  ann.secondary,
                                ),
                            }),
                          ),
                        )
                      ) {
                      | {
                          term: Var(c),
                          annotation: { ids, secondary, after_name, _ },
                        } =>
                        ConstructorMap.Variant(
                          TyVar.written(c),
                          {
                            ids,
                            secondary,
                            before_argument: after_name,
                          },
                          Option.map(~f=typ_map_term, t),
                        )
                      | t => BadEntry(typ_map_term(Grammar.typ(t)))
                      };
                    }
                  | ConstructorMap.BadEntry(t) =>
                    ConstructorMap.BadEntry(typ_map_term(t)),
                variants,
              ),
            )
          | ProdProjection(t, l) =>
            ProdProjection(typ_map_term(t), label_map_term(l))
          | Path(path) => path_map_term(term, path)
          | ProdExtension(t1, t2) =>
            ProdExtension(typ_map_term(t1), typ_map_term(t2))
          | Rec(tp, t) => Rec(tpat_map_term(tp), typ_map_term(t))
          | Poly(tp, t) => Poly(tpat_map_term(tp), typ_map_term(t))
          | Sig(s) => sig_map_term(s)
          },
      });
    };
    /* Nothing given has anything to do here. Most maps are of expressions, and
       the types in those can be huge, with one object in many places. Even when
       a type holds an expression or signature, visit each type object once so
       shared DAGs stay linear under expression walks. */
    if (phys_equal(f_typ, continue)
        && phys_equal(f_tpat, continue)
        && phys_equal(f_label, continue)
        && phys_equal(f_eq, continue)) {
      /* A signature is gone through only for what may be in it. */
      let has_nothing_to_map = ty =>
        !holds_other_terms(ty)
        || phys_equal(f_pat, continue)
        && phys_equal(f_sig, continue)
        && phys_equal(f_mpat, continue)
        && !holds_expressions(ty);
      if (has_nothing_to_map(x)) {
        x;
      } else {
        let table = ObjectTable.create();
        let f_typ = (cont, ty) =>
          has_nothing_to_map(ty)
            ? ty : ObjectTable.find_or_add(table, ty, () => cont(ty));
        TypMap.map_term(
          ~f_exp,
          ~f_pat,
          ~f_typ,
          ~f_tpat,
          ~f_rul,
          ~f_mod,
          ~f_sig,
          ~f_mpat,
          ~f_hyp,
          ~f_label,
          ~f_eq,
          ~f_any,
          x,
        );
      };
    } else {
      typ_map_term(x);
    };
  };
}
and TPat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = tpat_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;

  let tyvar_of_utpat: t => option(TyVar.t);

  let binders_of: t => list(t);

  let tyvars_of: t => list(TyVar.t);

  /* [tp] with any enclosing parentheses removed. */
  let unwrap_parens: t => t;

  /* The name a (possibly parameterized, possibly parenthesized) alias head
     binds: `T` for `T`, `T(a, b)` and `(T)`; None for holes and tuples. */
  let head_name_of: t => option(TyVar.t);

  /* What the pattern of a type declaration binds: the name, the pattern that
     binds it, and the parameters, for `T`, `T(a, b)` and either in parentheses.
     None when it names no alias. */
  let alias_head: t => option((TyVar.t, t, list(t)));
  let alias_names: list(t) => list(TyVar.t);

  /* A literal re-export: T = T or T(a,b) = T(a,b). Its right hand side
     sees the previous binding, as in an ordinary use of T here. */
  let reexports: (t, typ_t) => bool;
  let explicit_nonrec: t => bool;
  let in_previous_scope: (t, typ_t) => bool;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = tpat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec_call = ({ term, _ } as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Var(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | Nonrec(inner) => Nonrec(tpat_map_term(inner))
        | Param(head, params) =>
          Param(tpat_map_term(head), List.map(~f=tpat_map_term, params))
        | Tuple(tps) => Tuple(List.map(~f=tpat_map_term, tps))
        | Parens(tp) => Parens(tpat_map_term(tp))
        },
    };
    let rec_call = node => {
      incr(IdTagged.built);
      rec_call(node);
    };
    x |> f_tpat(rec_call);
  };

  let rec tyvar_of_utpat = ({ term, _ }: t) =>
    switch (term) {
    | Var(x) => Some(x)
    | Parens(inner) => tyvar_of_utpat(inner)
    | _ => None
    };

  let rec binders_of = (tpat: t): list(t) =>
    switch (tpat.term) {
    | Tuple(tps) => tps
    | Parens(inner) => binders_of(inner)
    | Var(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Nonrec(_)
    | Param(_, _) => [tpat]
    };

  let tyvars_of = (tpat: t): list(TyVar.t) =>
    binders_of(tpat) |> List.filter_map(~f=tyvar_of_utpat);

  let rec unwrap_parens = (tp: t): t =>
    switch (tp.term) {
    | Parens(inner) => unwrap_parens(inner)
    | Var(_)
    | Nonrec(_)
    | Param(_, _)
    | Tuple(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => tp
    };

  let rec head_name_of = (tpat: t): option(TyVar.t) =>
    switch (tpat.term) {
    | Var(name) => Some(name)
    | Param(head, _) => head_name_of(head)
    | Nonrec(inner)
    | Parens(inner) => head_name_of(inner)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Tuple(_) => None
    };

  let rec alias_head = (tpat: t): option((TyVar.t, t, list(t))) => {
    let tpat = unwrap_parens(tpat);
    switch (tpat.term) {
    | Nonrec(inner) => alias_head(inner)
    | Var(name) => Some((name, tpat, []))
    | Param(head, params) =>
      let head = unwrap_parens(head);
      head_name_of(head) |> Option.map(~f=name => (name, head, params));
    | Tuple(_)
    | Parens(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => None
    };
  };

  let alias_names = heads =>
    List.filter_map(heads, ~f=tp =>
      Option.map(alias_head(tp), ~f=((x, _, _)) => x)
    );

  let explicit_nonrec = tp =>
    switch (unwrap_parens(tp).term) {
    | Nonrec(_) => true
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Var(_)
    | Param(_)
    | Tuple(_)
    | Parens(_) => false
    };
  let reexports = (tp, def) => {
    let names = (x, ty) =>
      switch (Grammar.written(TypMap.strip_wrappers(ty)).term) {
      | Var(y) => String.equal(TyVar.written(x), TyVar.written(y))
      /* A literal re-export requires the bare variable itself, even if another form denotes the same type. */
      | _ => false
      };
    switch (
      alias_head(tp),
      Grammar.written(TypMap.strip_wrappers(def)).term,
    ) {
    | (Some((x, _, [])), _) => names(x, def)
    | (Some((x, _, params)), TypParamAp(fn, args)) =>
      let args =
        switch (Grammar.written(args).term) {
        | TypTuple(args) => args
        /* Only TypTuple separates arguments. Every other type occupies one argument slot. */
        | _ => [args]
        };
      names(x, fn)
      && !
           List.contains_dup(
             List.filter_map(params, ~f=tyvar_of_utpat),
             ~compare=TyVar.compare,
           )
      && List.length(params) == List.length(args)
      && List.for_all2_exn(params, args, ~f=(p, arg) =>
           Option.exists(tyvar_of_utpat(p), ~f=y => names(y, arg))
         );
    /* With parameters only a literal application can repeat the head. */
    | _ => false
    };
  };
  let in_previous_scope = (tp, def) =>
    explicit_nonrec(tp) || reexports(tp, def);
}
and Rul: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = rul_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = rul_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = rul_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = rul_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec_call = ({ term, _ } as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | Invalid(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | Rules(e, rls) =>
          Rules(
            exp_map_term(e),
            List.map(
              ~f=((p, e)) => (pat_map_term(p), exp_map_term(e)),
              rls,
            ),
          )
        },
    };
    let rec_call = node => {
      incr(IdTagged.built);
      rec_call(node);
    };
    x |> f_rul(rec_call);
  };
}
and Mod: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = mod_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = mod_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = mod_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = mod_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let typ_map_term =
      TypMap.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let mpat_map_term =
      MPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec_call = ({ term, annotation }: t): t => {
      annotation:
        switch (annotation.checked) {
        | Exports(entries) => {
            ...annotation,
            checked:
              Exports(
                List.map(entries, ~f=((x, ty)) => (x, typ_map_term(ty))),
              ),
          }
        | Unchecked
        | Selected
        | SelectedAt(_) => annotation
        },
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | ModLet(p, e) => ModLet(pat_map_term(p), exp_map_term(e))
        | ModType(tp, t) => ModType(tpat_map_term(tp), typ_map_term(t))
        | ModExp(e) => ModExp(exp_map_term(e))
        | ModuleMod(mp, e) => ModuleMod(mpat_map_term(mp), exp_map_term(e))
        | ModRenamed(labels, p, e) =>
          ModRenamed(labels, pat_map_term(p), exp_map_term(e))
        | ModVal(x, e) => ModVal(x, exp_map_term(e))
        },
    };
    let rec_call = node => {
      incr(IdTagged.built);
      rec_call(node);
    };
    x |> f_mod(rec_call);
  };
}
and Sig: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = sig_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = sig_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = sig_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = sig_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let typ_map_term =
      TypMap.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let mpat_map_term =
      MPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec_call = ({ term, _ } as s: t) => {
      ...s,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | SigHole(xs, args) =>
          SigHole(List.map(~f=any_map_term, xs), typ_map_term(args))
        | SigLet(p) => SigLet(pat_map_term(p))
        | SigType(tp, t) =>
          SigType(tpat_map_term(tp), Option.map(t, ~f=typ_map_term))
        | SigModule(mp) => SigModule(mpat_map_term(mp))
        },
    };
    let rec_call = node => {
      incr(IdTagged.built);
      rec_call(node);
    };
    x |> f_sig(rec_call);
  };
}

and MPat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = mpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = mpat_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = mpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = mpat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let _ = (f_exp, f_pat, f_typ, f_tpat, f_rul);
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let typ_map_term =
      TypMap.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec rec_call = node => {
      incr(IdTagged.built);
      rebuild(node);
    }
    and rebuild = ({ term, _ } as mp: t) => {
      ...mp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Var(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | Arguments(mp, p) =>
          Arguments(f_mpat(rec_call, mp), pat_map_term(p))
        | TypeParams(mp, tp) =>
          TypeParams(f_mpat(rec_call, mp), tpat_map_term(tp))
        | Asc(inner, ty) => Asc(f_mpat(rec_call, inner), typ_map_term(ty))
        },
    };
    x |> f_mpat(rec_call);
  };
}
and Label: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = label_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = label_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = label_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = label_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec rec_call = node => {
      incr(IdTagged.built);
      rebuild(node);
    }
    and rebuild = ({ term, _ } as l: t) => {
      ...l,
      term:
        switch (term) {
        | Invalid(_)
        | EmptyHole
        | Label(_)
        | ExplicitNonlabel => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        },
    };
    x |> f_label(rec_call);
  };
}
and Hyp: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = hyp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = hyp_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = hyp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = hyp_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
        x,
      ) => {
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    let rec rec_call = node => {
      incr(IdTagged.built);
      rebuild(node);
    }
    and rebuild = ({ term, _ } as l: t) => {
      ...l,
      term:
        switch (term) {
        | Invalid(_)
        | EmptyHole
        | Var(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        },
    };
    x |> f_hyp(rec_call);
  };
}
and StepperFilterKind: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = stepper_filter_kind_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (TypMap.t => TypMap.t, TypMap.t) => TypMap.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;

  let map: (Exp.t => Exp.t, t) => t;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = stepper_filter_kind_t;

  let map = (mapper, filter: t): t => {
    switch (filter) {
    | Filter({ act, pat }) =>
      Filter({
        act,
        pat: mapper(pat),
      })
    | Residue(idx, act) => Residue(idx, act)
    };
  };

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_hyp=continue,
        ~f_label=continue,
        ~f_eq=continue,
        ~f_any=continue,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_hyp,
        ~f_label,
        ~f_eq,
        ~f_any,
      );
    (
      fun
      | Filter({ pat: e, act }) =>
        Filter({
          pat: exp_map_term(e),
          act,
        })
      | Residue(i, a) => Residue(i, a):
        t => t
    );
  };
};

let map_program =
    (
      ~f_exp=continue,
      ~f_typ=continue,
      ~f_pat=?,
      ~f_mod=?,
      ~f_sig=?,
      ~f_hyp=?,
      ~f_tpat=?,
      ~f_rul=?,
      ~f_mpat=?,
      ~f_label=?,
      ~f_eq=?,
      ~f_any=?,
      any,
    ) =>
  Any.map_term(
    ~f_exp=
      Exp.program(
        ~f_exp=() => f_exp,
        ~f_typ=() => f_typ,
        ~f_pat?,
        ~f_mod?,
        ~f_sig?,
        ~f_hyp?,
        ~f_tpat?,
        ~f_rul=?Option.map(f_rul, ~f=(f, ()) => f),
        ~f_mpat?,
        ~f_label?,
        ~f_eq?,
        ~f_any?,
        (),
      ),
    ~f_typ,
    ~f_pat?,
    ~f_mod?,
    ~f_sig?,
    ~f_hyp?,
    ~f_tpat?,
    ~f_rul?,
    ~f_mpat?,
    ~f_label?,
    ~f_eq?,
    ~f_any?,
    any,
  );

/* Keep accessors outside the recursive group so the JS compiler can inline them. */
module Typ = {
  include TypMap;
  let written_term: t => term = ty => Grammar.written(ty).term;
  let with_term = (ty, term) =>
    Grammar.typ({
      ...Grammar.written(ty),
      term,
    });
  let ids = ty => IdTagged.ids(Grammar.written(ty));
  let unwrap_written: t => (term, term => t) = ty => {
    let (term, wrap) = IdTagged.unwrap(Grammar.written(ty));
    (term, term => Grammar.typ(wrap(term)));
  };
  let rep_id: t => Id.t = ty => IdTagged.rep_id(Grammar.written(ty));

  let fresh: term => t = term => Grammar.typ(IdTagged.fresh(term));
};
