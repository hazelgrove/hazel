/* The traversals over a stage's term types (TermBase.Make). Every one is built on
   the one-level traversals that `[@deriving children]` (src/ppx_children)
   generates in Grammar: Grammar.map_children_<T> and
   Grammar.fold_children_<T> visit the nodes (Exp, Pat, Typ, ...) directly
   under a term, and nothing deeper. They are the only code that knows which
   constructors have children, so a new constructor needs no change here. */

module type S = MapTermIntf.S;

module Make = (S: Stage.S) => {
  module Tagged = IdTagged.Make(S.Tag);
  module Grammar = Grammar.Make(S);
  module TermBase = TermBase.Make(S);

  type any = TermBase.Any.t;
  type exp = TermBase.Exp.t;
  type pat = TermBase.Pat.t;
  type typ = TermBase.Typ.t;
  type tpat = TermBase.TPat.t;
  type rul = TermBase.Rul.t;
  type mod_ = TermBase.Mod.t;
  type sig_ = TermBase.Sig.t;
  type mpat = TermBase.MPat.t;
  type label = TermBase.Label.t;
  type stepper_filter_kind = TermBase.StepperFilterKind.t;

  let continue = x => x;

  type map_term('t) =
    (
      ~f_exp:
        (TermBase.Exp.t => TermBase.Exp.t, TermBase.Exp.t) => TermBase.Exp.t=?,
      ~f_pat:
        (TermBase.Pat.t => TermBase.Pat.t, TermBase.Pat.t) => TermBase.Pat.t=?,
      ~f_typ:
        (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t=?,
      ~f_tpat:
        (TermBase.TPat.t => TermBase.TPat.t, TermBase.TPat.t) =>
        TermBase.TPat.t
          =?,
      ~f_rul:
        (TermBase.Rul.t => TermBase.Rul.t, TermBase.Rul.t) => TermBase.Rul.t=?,
      ~f_mod:
        (TermBase.Mod.t => TermBase.Mod.t, TermBase.Mod.t) => TermBase.Mod.t=?,
      ~f_sig:
        (TermBase.Sig.t => TermBase.Sig.t, TermBase.Sig.t) => TermBase.Sig.t=?,
      ~f_mpat:
        (TermBase.MPat.t => TermBase.MPat.t, TermBase.MPat.t) =>
        TermBase.MPat.t
          =?,
      ~f_label:
        (TermBase.Label.t => TermBase.Label.t, TermBase.Label.t) =>
        TermBase.Label.t
          =?,
      ~f_any:
        (TermBase.Any.t => TermBase.Any.t, TermBase.Any.t) => TermBase.Any.t=?,
      't
    ) =>
    't;

  type mapper = Grammar.children_map(IdTag.tag(S.Tag.w));
  type folder('acc) = Grammar.children_fold(IdTag.tag(S.Tag.w), 'acc);

  /* map_term's arguments, one per sort. */
  type callbacks = {
    f_exp:
      (TermBase.Exp.t => TermBase.Exp.t, TermBase.Exp.t) => TermBase.Exp.t,
    f_pat:
      (TermBase.Pat.t => TermBase.Pat.t, TermBase.Pat.t) => TermBase.Pat.t,
    f_typ:
      (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t,
    f_tpat:
      (TermBase.TPat.t => TermBase.TPat.t, TermBase.TPat.t) => TermBase.TPat.t,
    f_rul:
      (TermBase.Rul.t => TermBase.Rul.t, TermBase.Rul.t) => TermBase.Rul.t,
    f_mod:
      (TermBase.Mod.t => TermBase.Mod.t, TermBase.Mod.t) => TermBase.Mod.t,
    f_sig:
      (TermBase.Sig.t => TermBase.Sig.t, TermBase.Sig.t) => TermBase.Sig.t,
    f_mpat:
      (TermBase.MPat.t => TermBase.MPat.t, TermBase.MPat.t) => TermBase.MPat.t,
    f_label:
      (TermBase.Label.t => TermBase.Label.t, TermBase.Label.t) =>
      TermBase.Label.t,
    f_any:
      (TermBase.Any.t => TermBase.Any.t, TermBase.Any.t) => TermBase.Any.t,
  };

  /* Traversals show each of a sum's constructor names as a Var node, so that
     id renaming passes reach it: we turn a variant back into its original term
     (see MakeTerm.parse_sum_term) in order to visit it. */
  let constructor_var =
      (c: Constructor.t, ann: ConstructorMap.variant_ann): TermBase.Typ.t => {
    term: Var(TypVar.of_constructor(c)),
    annotation: Tagged.Tag.mk_internal(ann.ids),
  };

  let map_sum =
      (
        map_typ: TermBase.Typ.t => TermBase.Typ.t,
        variants: ConstructorMap.t(TermBase.Typ.t),
      ) =>
    List.map(
      variants,
      ~f=
        fun
        | ConstructorMap.Variant(c, ann, t) =>
          switch (map_typ(constructor_var(c, ann))) {
          | {term: Var(name), annotation: {ids, _}} as mapped =>
            switch (Constructor.of_string(TypVar.to_string(name))) {
            | Some(c) =>
              ConstructorMap.Variant(
                c,
                {
                  ids,
                  secondary: ann.secondary,
                },
                Option.map(~f=map_typ, t),
              )
            | None => BadEntry(mapped)
            }
          | t => BadEntry(map_typ(t))
          }
        | ConstructorMap.BadEntry(t) => ConstructorMap.BadEntry(map_typ(t)),
    );

  let fold_sum =
      (
        fold_typ: (TermBase.Typ.t, 'acc) => 'acc,
        variants: ConstructorMap.t(TermBase.Typ.t),
        acc: 'acc,
      )
      : 'acc =>
    List.fold(variants, ~init=acc, ~f=(acc, variant) =>
      switch (variant) {
      | ConstructorMap.Variant(c, ann, t) =>
        Option.fold(
          t, ~init=fold_typ(constructor_var(c, ann), acc), ~f=(acc, t) =>
          fold_typ(t, acc)
        )
      | ConstructorMap.BadEntry(t) => fold_typ(t, acc)
      }
    );

  /* The one type constructor whose children traversals see differently from
     the generated functions (see constructor_var). */
  let as_sum =
      (term: TermBase.Typ.term): option(ConstructorMap.t(TermBase.Typ.t)) =>
    switch (term) {
    | Sum(variants) => Some(variants)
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
    };

  let map_typ_term = (m: mapper, term: TermBase.Typ.term): TermBase.Typ.term =>
    switch (as_sum(term)) {
    | Some(variants) => Sum(map_sum(m.typ_t, variants))
    | None => Grammar.map_children_typ_term(m, term)
    };

  let fold_typ_term =
      (f: folder('acc), term: TermBase.Typ.term, acc: 'acc): 'acc =>
    switch (as_sum(term)) {
    | Some(variants) => fold_sum(f.typ_t, variants, acc)
    | None => Grammar.fold_children_typ_term(f, term, acc)
    };

  /* The mapper that applies each callback at its sort, continuing into the
     node's children with this same mapper. */
  let deep_mapper = (cb: callbacks): mapper => {
    let rec m: mapper = {
      exp_t: x =>
        cb.f_exp(
          e =>
            {
              ...e,
              term: Grammar.map_children_exp_term(m, e.term),
            },
          x,
        ),
      pat_t: x =>
        cb.f_pat(
          p =>
            {
              ...p,
              term: Grammar.map_children_pat_term(m, p.term),
            },
          x,
        ),
      typ_t: x =>
        cb.f_typ(
          t =>
            {
              ...t,
              term: map_typ_term(m, t.term),
            },
          x,
        ),
      tpat_t: x =>
        cb.f_tpat(
          tp =>
            {
              ...tp,
              term: Grammar.map_children_tpat_term(m, tp.term),
            },
          x,
        ),
      rul_t: x =>
        cb.f_rul(
          r =>
            {
              ...r,
              term: Grammar.map_children_rul_term(m, r.term),
            },
          x,
        ),
      mod_t: x =>
        cb.f_mod(
          md =>
            {
              ...md,
              term: Grammar.map_children_mod_term(m, md.term),
            },
          x,
        ),
      sig_t: x =>
        cb.f_sig(
          s =>
            {
              ...s,
              term: Grammar.map_children_sig_term(m, s.term),
            },
          x,
        ),
      mpat_t: x =>
        cb.f_mpat(
          mp =>
            {
              ...mp,
              term: Grammar.map_children_mpat_term(m, mp.term),
            },
          x,
        ),
      label_t: x =>
        cb.f_label(
          l =>
            {
              ...l,
              term: Grammar.map_children_label_term(m, l.term),
            },
          x,
        ),
      any_t: x => cb.f_any(Grammar.map_children_any_t(m), x),
    };
    m;
  };

  /* map_term for the sort that `pick` selects from the mapper. */
  let map_term_at =
      (
        pick: (mapper, 't) => 't,
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_label=continue,
        ~f_any=continue,
        x: 't,
      )
      : 't =>
    pick(
      deep_mapper({
        f_exp,
        f_pat,
        f_typ,
        f_tpat,
        f_rul,
        f_mod,
        f_sig,
        f_mpat,
        f_label,
        f_any,
      }),
      x,
    );

  /* Collects a node's children in reverse; Any.children puts them in order. */
  let children_folder: folder(list(TermBase.Any.t)) = {
    exp_t: (e, acc) => [Exp(e), ...acc],
    pat_t: (p, acc) => [Pat(p), ...acc],
    typ_t: (t, acc) => [Typ(t), ...acc],
    tpat_t: (tp, acc) => [TPat(tp), ...acc],
    rul_t: (r, acc) => [Rul(r), ...acc],
    mod_t: (m, acc) => [Mod(m), ...acc],
    sig_t: (s, acc) => [Sig(s), ...acc],
    mpat_t: (mp, acc) => [MPat(mp), ...acc],
    label_t: (l, acc) => [Label(l), ...acc],
    any_t: (a, acc) => [a, ...acc],
  };

  module Any = {
    let map_term = map_term_at(m => m.any_t);

    let children = (x: TermBase.Any.t): list(TermBase.Any.t) =>
      List.rev(
        switch (x) {
        | Exp(e) =>
          Grammar.fold_children_exp_term(children_folder, e.term, [])
        | Pat(p) =>
          Grammar.fold_children_pat_term(children_folder, p.term, [])
        | Typ(t) => fold_typ_term(children_folder, t.term, [])
        | TPat(tp) =>
          Grammar.fold_children_tpat_term(children_folder, tp.term, [])
        | Rul(r) =>
          Grammar.fold_children_rul_term(children_folder, r.term, [])
        | Mod(m) =>
          Grammar.fold_children_mod_term(children_folder, m.term, [])
        | Sig(s) =>
          Grammar.fold_children_sig_term(children_folder, s.term, [])
        | MPat(mp) =>
          Grammar.fold_children_mpat_term(children_folder, mp.term, [])
        | Label(l) =>
          Grammar.fold_children_label_term(children_folder, l.term, [])
        | Drv(_)
        | Any () => []
        },
      );

    let rec fold =
            (
              x: TermBase.Any.t,
              ~init: 'acc,
              ~f: ('acc, TermBase.Any.t) => 'acc,
            )
            : 'acc =>
      List.fold(children(x), ~init=f(init, x), ~f=(acc, child) =>
        fold(child, ~init=acc, ~f)
      );

    let subterms = (x: TermBase.Any.t): list(TermBase.Any.t) =>
      fold(x, ~init=[], ~f=(acc, y) => [y, ...acc]) |> List.rev;
  };

  module Exp = {
    let map_term = map_term_at(m => m.exp_t);
  };

  module Pat = {
    let map_term = map_term_at(m => m.pat_t);
  };

  module Typ = {
    let map_term = map_term_at(m => m.typ_t);
  };

  module TPat = {
    let map_term = map_term_at(m => m.tpat_t);
  };

  module Rul = {
    let map_term = map_term_at(m => m.rul_t);
  };

  module Mod = {
    let map_term = map_term_at(m => m.mod_t);
  };

  module Sig = {
    let map_term = map_term_at(m => m.sig_t);
  };

  module MPat = {
    let map_term = map_term_at(m => m.mpat_t);
  };

  module Label = {
    let map_term = map_term_at(m => m.label_t);
  };

  module StepperFilterKind = {
    let map_term =
      map_term_at(m => Grammar.map_children_stepper_filter_kind_t(m));
  };
};

include Make(Stage.Internal);
