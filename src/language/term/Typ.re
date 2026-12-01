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

/* Typ's helpers over a stage's terms */
module Make =
       /* A stage whose terms hold types as written */
       (
         S: Stage.S with type ty('ann, 'typ, 'exp) = 'typ,
         /* A proof type's expression as a computed type holds it */
         /* A proof type's expression as a computed type holds it, and back */
         P: {
           let proof_exp:
             Grammar.Make(S).exp_t(IdTagged.IdTag.t) => TermBase.Exp.t;
           let proof_of_exp:
             TermBase.Exp.t => Grammar.Make(S).exp_t(IdTagged.IdTag.t);
         },
       ) => {
  module G = Grammar.Make(S);
  module TB = TermBase.Make(S);
  module MT = MapTerm.Make(S);
  module TupleEntry = TupleEntry.Make(S);
  module Label = Label.Make(S);
  module Pat = Pat.Make(S);
  module TPat = TPat.Make(S);
  module Sig = Sig.Make(S);

  include TB.Typ;
  include MT.Typ;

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

  let hole = (tms: list(TB.Any.t)): TB.Typ.term =>
    switch (tms) {
    | [] => Unknown(Hole(EmptyHole))
    | [_, ..._] => Unknown(Hole(MultiHole(tms)))
    };

  let cls_of_term: G.typ_term('a) => cls =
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

  /* The ids ty's statics info is stored under: a product also owns its
     entries' `=` tiles */
  let info_ids = (ty: t): list(Id.t) =>
    switch (ty.term) {
    | Prod(entries) => IdTagged.ids(ty) @ TupleEntry.eq_ids(entries)
    | _ => IdTagged.ids(ty)
    };

  /* A product entry labeled by statics rather than written by the user */
  let labeled_entry = (name: LabelName.t, ty: t): TupleEntry.t(t) =>
    Labeled(IdTagged.IdTag.temp(), Label.temp(Label(name)), ty);

  /* The field a signature's `let` item declares: `let x : T` gives
     ("x", Some(T)) and `let x` gives ("x", None), looking through Parens and
     Projector on both the item and the bound variable. Other patterns
     declare no field. */
  /* The label a signature's `let` exports, and its written type */
  let sig_let_field = (pat: Pat.t): option((LabelName.t, option(t))) => {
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
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Ap(_)
      | Asc(_) => None
      };
    switch (Pat.strip_wrappers(pat).term) {
    | Var(name) => Some((LabelName.of_var(name), None))
    | Asc(p, typ) =>
      var_of(p) |> Option.map(~f=x => (LabelName.of_var(x), Some(typ)))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Ap(_) => None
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
      Sum(
        ConstructorMap.map_variant_args(
          Option.map(~f=desugar_sig(ctx)),
          sm,
        ),
      )
      |> rewrap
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

  let rec free_vars = (~bound=[], ty: t): list(TypVar.t) =>
    switch (term_of(ty)) {
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_) => []
    | Var(v) => List.mem(bound, v, ~equal=TypVar.equal) ? [] : [v]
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
      free_vars(
        ~bound=(x |> TPat.tyvar_of_utpat |> Option.to_list) @ bound,
        ty,
      )
    | ProofOf(_) => []
    | Sig(_) => []
    };

  /* The type [ty] stands for in [ctx]. Parentheses and projectors are
     dropped, a signature becomes the product of its `let`s, and a product
     projection or extension is resolved, looking through the aliases at its
     operands' heads. Other aliases stay as written. */
  let rec compute = (ctx: Ctx.t, ty: t): Ty.t => {
    let computed = (term: Ty.term): Ty.t => {
      term,
      annotation: ty.annotation,
    };
    let product = (t: t) =>
      switch (Ty.weak_head_normalize(ctx, compute(ctx, t)).term) {
      | Prod(entries) => Some(entries)
      | _ => None
      };
    switch (ty.term) {
    | Parens(t)
    | Projector(_, t) => compute(ctx, t)
    | Unknown(SynSwitch) => computed(Unknown(SynSwitch))
    | Unknown(Internal) => computed(Unknown(Internal))
    | Unknown(Hole(EmptyHole)) => computed(Unknown(Hole(EmptyHole)))
    | Unknown(Hole(Invalid(s))) => computed(Unknown(Hole(Invalid(s))))
    | Unknown(Hole(MultiHole(_))) => computed(Unknown(Hole(MultiHole)))
    | Atom(cls) => computed(Atom(cls))
    | DrvQuoteTy(sort) => computed(DrvQuoteTy(sort))
    | Var(x) => computed(Var(x))
    | List(t) => computed(List(compute(ctx, t)))
    | Arrow(t1, t2) => computed(Arrow(compute(ctx, t1), compute(ctx, t2)))
    | Sum(m) => computed(Sum(ConstructorMap.map(compute(ctx), m)))
    | Prod(entries) =>
      computed(Prod(List.map(~f=compute_entry(ctx), entries)))
    | Label(name) => computed(Label(name))
    | Rec(tp, t) =>
      let x = TPat.tyvar_of_utpat(tp);
      computed(
        Rec(binder_of_tpat(tp), compute(Ctx.extend_dummy_tvar(ctx, x), t)),
      );
    | Poly(tp, t) =>
      let x = TPat.tyvar_of_utpat(tp);
      computed(
        Poly(
          binder_of_tpat(tp),
          compute(Ctx.extend_dummy_tvar(ctx, x), t),
        ),
      );
    | ProofOf(e) => computed(ProofOf(P.proof_exp(e)))
    | ProdProjection(t, label) =>
      let projected = {
        let* entries = product(t);
        let* name = Label.name(label);
        Ty.find_entry(name, entries);
      };
      Option.value(projected, ~default=computed(Unknown(Internal)));
    | ProdExtension(t1, t2) =>
      switch (product(t1), product(t2)) {
      | (Some(entries1), Some(entries2)) =>
        computed(Ty.product_extension(entries1, entries2))
      | _ => computed(Unknown(Internal))
      }
    | Sig(items) =>
      let field = (item: Sig.t) =>
        switch (item.term) {
        | SigLet(pat) =>
          sig_let_field(pat)
          |> Option.map(~f=((name, typ)) =>
               Ty.labeled_entry(
                 name,
                 switch (typ) {
                 | Some(typ) => compute(ctx, typ)
                 | None => Ty.unknown(Internal)
                 },
               )
             )
        | SigType(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => None
        };
      computed(Prod(List.filter_map(~f=field, items)));
    };
  }
  and compute_entry = (ctx: Ctx.t, entry: TupleEntry.t(t)): Ty.entry =>
    switch (entry) {
    | Labeled(_, {term: ExplicitNonlabel, _}, t)
    | Unlabeled(t) => Unlabeled(compute(ctx, t))
    | Labeled(eq, l, t) =>
      Labeled(
        eq,
        {
          term: Label.name(l),
          annotation: l.annotation,
        },
        compute(ctx, t),
      )
    }
  and binder_of_tpat = (tp: TPat.t): Ty.binder => {
    term: TPat.tyvar_of_utpat(tp),
    annotation: tp.annotation,
  };

  /* Whether a type alias [name] is recursive, read off its written
     definition [def]: Recursive(`rec name -> def`), computed with [name]
     bound, when [def] mentions [name] (through a projection `name.T` too), and
     Plain otherwise. `type T = T` is Recursive, with the non-contractive
     `rec T -> T`. Only [def]'s own free variables are read, so a definition
     reaching [name] through another alias, as in `type y = x in type x = y`,
     is Plain. */
  let recursive_def = (ctx: Ctx.t, name: TypVar.t, def: t): Ty.alias_def =>
    List.exists(free_vars(def), ~f=TypVar.equal(name))
      ? Recursive(
          Ty.temp(
            Rec(
              Ty.binder(name),
              compute(Ctx.extend_dummy_tvar(ctx, Some(name)), def),
            ),
          ),
        )
      : Plain;

  /* A computed type written out, as an elaborated term or a lowered module
     holds it */
  let rec of_ty = (ty: Ty.t): t => {
    let term: term =
      switch (ty.term) {
      | Unknown(SynSwitch) => Unknown(SynSwitch)
      | Unknown(Internal) => Unknown(Internal)
      | Unknown(Hole(EmptyHole)) => Unknown(Hole(EmptyHole))
      | Unknown(Hole(Invalid(s))) => Unknown(Hole(Invalid(s)))
      | Unknown(Hole(MultiHole)) => Unknown(Hole(MultiHole([])))
      | Atom(cls) => Atom(cls)
      | DrvQuoteTy(sort) => DrvQuoteTy(sort)
      | Var(x) => Var(x)
      | List(t) => List(of_ty(t))
      | Arrow(t1, t2) => Arrow(of_ty(t1), of_ty(t2))
      | Sum(m) => Sum(ConstructorMap.map(of_ty, m))
      | Prod(entries) => Prod(List.map(~f=entry_of_ty, entries))
      | Label(name) => Label(name)
      | Rec(b, t) => Rec(tpat_of_binder(b), of_ty(t))
      | Poly(b, t) => Poly(tpat_of_binder(b), of_ty(t))
      | ProofOf(e) => ProofOf(P.proof_of_exp(e))
      };
    {
      term,
      annotation: ty.annotation,
    };
  }
  and entry_of_ty = (entry: Ty.entry): TupleEntry.t(t) =>
    switch (entry) {
    | Unlabeled(t) => Unlabeled(of_ty(t))
    | Labeled(eq, l, t) =>
      Labeled(
        eq,
        {
          term:
            switch (l.term) {
            | Some(name) => Label(name)
            | None => EmptyHole
            },
          annotation: l.annotation,
        },
        of_ty(t),
      )
    }
  and tpat_of_binder = (b: Ty.binder): TPat.t => {
    term:
      switch (b.term) {
      | Some(x) => Var(x)
      | None => EmptyHole
      },
    annotation: b.annotation,
  };
  /* Every id in a type, including the variant_ann ids on Sum constructors. */
};

include Make(
          Stage.Unified,
          {
            let proof_exp = Fn.id;
            let proof_of_exp = Fn.id;
          },
        );

let (replace_temp, replace_temp_exp) = {
  let f:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a)
   =
    (continue, exp) => IdTagged.replace_temp(exp) |> continue;
  (
    map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f),
    MapTerm.Exp.map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_rul=f),
  );
};

/* Written equality, ids aside */
let equal = (t1: t, t2: t): bool => Equality.syntactic.typ(t1, t2);

/* Capture-avoiding substitution of `s` for `x` in the written type `ty`,
   for the types elaborated terms still hold.

   When recursing under a type binder `Poly(tp2, body)` or `Rec(tp2, body)`
   whose name occurs free in `s`, naive substitution would let occurrences of
   that name introduced by substituting `s` be captured by the binder. To
   avoid this, we alpha-rename the clashing binder to a fresh name (via
   `fresh_var`) before recursing. The inner subst used for renaming is itself
   capture-avoiding, so repeated collisions are handled naturally. */
let rec subst = (s: t, x: TPat.t, ty: t): t => {
  let avoid_capture = (tp2: TPat.t, body: t): (TPat.t, t) =>
    switch (TPat.tyvar_of_utpat(tp2)) {
    | Some(name) when List.mem(free_vars(s), name, ~equal=TypVar.equal) =>
      let fresh = Ty.fresh_var(name);
      let tp2': TPat.t = Var(fresh) |> TPat.fresh;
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
    | Prod(tys) =>
      Prod(List.map(~f=TupleEntry.map(subst(s, x)), tys)) |> rewrap
    | Sum(sm) =>
      Sum(ConstructorMap.map_variant_args(Option.map(~f=subst(s, x)), sm))
      |> rewrap
    | Poly(tp2, ty)
        when
          Option.equal(
            TypVar.equal,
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
            TypVar.equal,
            TPat.tyvar_of_utpat(x),
            TPat.tyvar_of_utpat(tp2),
          ) =>
      Rec(tp2, ty) |> rewrap
    | Rec(tp2, ty) =>
      let (tp2', ty') = avoid_capture(tp2, ty);
      Rec(tp2', subst(s, x, ty')) |> rewrap;
    | List(ty) => List(subst(s, x, ty)) |> rewrap
    | Var(y) => TypVar.equal(str, y) ? s : Var(y) |> rewrap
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

/* A computed type written out. A hole keeps its kind but not its contents,
   and a label or bound variable that was a hole comes back as an empty
   one. */
let all_ids = (ty: t): list(Id.t) => {
  let ids = ref([]);
  let _ =
    Grammar.map_typ_t(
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
    | ProdProjection(t, l) =>
      collect_ann_ids(t);
      ids := Label.ids(l) @ ids^;
    | List(t)
    | Parens(t)
    | Projector(_, t)
    | Rec(_, t)
    | Poly(_, t) => collect_ann_ids(t)
    | Prod(ts) =>
      List.iter(
        ~f=
          fun
          | Grammar.Labeled(_, l, t) => {
              ids := Label.ids(l) @ ids^;
              collect_ann_ids(t);
            }
          | Unlabeled(t) => collect_ann_ids(t),
        ts,
      )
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
          ~expanded_aliases: list(TypVar.t)=[],
          ty: t,
          ty': t,
        )
        : list(Id.t) => {
  let get_ids = () => all_ids(ty');
  let expand = name =>
    if (List.exists(expanded_aliases, ~f=TypVar.equal(name))) {
      None;
    } else {
      ctx
      |> Option.bind(~f=Ctx.lookup_alias(_, name))
      |> Option.map(~f=of_ty);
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
  | (Label(l1), Label(l2)) when LabelName.equal(l1, l2) => []
  | (Label(_), _) => get_ids()
  | (Var(v1), Var(v2)) when TypVar.equal(v1, v2) => []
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
        let label_ids =
          switch (e2) {
          | Grammar.Labeled(_, l, _)
              when
                !
                  Option.equal(
                    LabelName.equal,
                    TupleEntry.label_name(e1),
                    TupleEntry.label_name(e2),
                  ) =>
            Label.ids(l)
          | Labeled(_)
          | Unlabeled(_) => []
          };
        label_ids @ diff(~ctx?, TupleEntry.value(e1), TupleEntry.value(e2));
      },
    )
    |> List.concat
  | (Prod(_), _) => get_ids()
  | (List(t1), List(t2)) => diff(~ctx?, t1, t2)
  | (List(_), _) => get_ids()
  | (ProdProjection(t1, l1), ProdProjection(t2, l2)) =>
    diff(~ctx?, t1, t2)
    @ (
      Option.equal(LabelName.equal, Label.name(l1), Label.name(l2))
        ? [] : Label.ids(l2)
    )
  | (ProdProjection(_, _), _) => get_ids()
  | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
    diff(~ctx?, t1, t1') @ diff(~ctx?, t2, t2')
  | (ProdExtension(_, _), _) => get_ids()
  | (Sum(sm1), Sum(sm2)) =>
    let (inter, left, right) =
      ConstructorMap.venn_regions(
        ConstructorMap.same_constructor(Equality.semantic.typ),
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
  | (Sig(_), Sig(_)) when Equality.semantic.typ(ty, ty') => []
  | (Sig(_), _) => get_ids()
  };
};
