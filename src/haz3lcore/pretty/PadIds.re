open Util;
open Language;

/* HACK[Matt]: Sometimes terms that should have multiple ids won't because
   evaluation only ever gives them one.

   Some upstream producers (e.g., evaluator collapse, certain absorption
   paths) can emit ids lists with duplicates — e.g., [case_id, case_id, ...]
   for a Match where the adoption machinery did not preserve distinct rule
   ids. If we pass duplicates through unchanged, the pretty-printer will
   emit multiple Tile pieces sharing the same id (e.g., the case `[case;end]`
   form and all `[|;=>]` rules all tagged with case_id), and
   Segment.reassemble will group them into a single Aba match and fail
   with an out-of-order combined_shards assertion.

   To prevent that, pad_ids also ensures the returned list has:
   1. no duplicates within itself;
   2. no id equal to any id in [~forbidden].

   Padding and replacement ids are DERIVED (hash of ~base + counter),
   not minted: printing must be a pure function of the term. Fresh ids
   here would make double-prints of the same term differ. ~base defaults to
   the first id; pass it explicitly where ids can be empty. */
let pad_ids =
    (
      ~forbidden: list(Id.t)=[],
      ~base: option(Id.t)=?,
      n: int,
      ids: list(Id.t),
    )
    : list(Id.t) => {
  let base =
    switch (base, ids) {
    | (Some(b), _) => b
    | (None, [id, ..._]) => id
    | (None, []) => Id.invalid
    };
  let counter = ref(0);
  let forbidden_set = ref(Id.Set.of_list(forbidden));
  let rec derived = () => {
    incr(counter);
    let cand = Id.derive(~salt="pad" ++ string_of_int(counter^), base);
    Id.Set.mem(forbidden_set^, cand) ? derived() : cand;
  };
  let replace = id =>
    if (Id.Set.mem(forbidden_set^, id)) {
      let fresh = derived();
      forbidden_set := Id.Set.add(forbidden_set^, fresh);
      fresh;
    } else {
      forbidden_set := Id.Set.add(forbidden_set^, id);
      id;
    };
  let truncated =
    if (List.length(ids) < n) {
      ids @ List.init(n - List.length(ids), ~f=_ => derived());
    } else {
      ListUtil.split_n(n, ids) |> fst;
    };
  List.map(~f=replace, truncated);
};

let necessary_ids: Typ.t => int = ty =>
  switch (ty.term) {
  /* "()", "Void" and "{}" print from rep_id */
  | Prod([]) => 1
  | Sum([]) => 1
  /* one id per separator */
  | Prod(tys)
  | TypTuple(tys) => List.length(tys) - 1
  /* one id per variant; the single-variant form prints from rep_id */
  | Sum(tys) => max(1, List.length(tys))
  /* rep_id for the braces, then one id per `;` between items */
  | Sig(s) => max(1, List.length(Sig.items(s)))
  /* one grout id between entries */
  | Unknown(Hole(MultiHole(es))) => max(0, List.length(es) - 1)
  /* every other form prints from rep_id alone */
  | _ => 1
  };

/* Ids a printed type pattern consumes: one per comma of a binder list,
   and for `T(a, b)` the application's then one per comma. */
let necessary_tpat_ids: TPat.t => int = tp =>
  switch (tp.term) {
  | Tuple(tps) => List.length(tps) - 1
  | Param(_, params) => 1 + max(0, List.length(params) - 1)
  | Var(_)
  | Parens(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => 1
  };

/* Ids a printed variant consumes. */
let necessary_variant_ann_ids: ConstructorMap.variant(Typ.t) => int =
  fun
  | Variant(_, _, Some(_)) => 2 /* parens ID + constructor name ID */
  | Variant(_, _, None) => 1 /* constructor name ID */
  | BadEntry(_) => 0;

let pad_variant_ann =
    (v: ConstructorMap.variant(Typ.t)): ConstructorMap.variant(Typ.t) =>
  switch (v) {
  | Variant(c, ann, payload) =>
    let needed = necessary_variant_ann_ids(v);
    let current = List.length(ann.ids);
    let ids = ann.ids @ List.init(max(0, needed - current), ~f=_ => Id.mk());
    Variant(
      c,
      {
        ...ann,
        ids,
      },
      payload,
    );
  | BadEntry(_) => v
  };

let rec pad_variant_anns = (ty: Typ.t): Typ.t => {
  let term: Typ.term =
    switch (ty.term) {
    | Sum(variants) =>
      Sum(
        List.map(
          ~f=
            fun
            | ConstructorMap.Variant(c, ann, payload) => {
                let v =
                  ConstructorMap.Variant(
                    c,
                    ann,
                    Option.map(~f=pad_variant_anns, payload),
                  );
                pad_variant_ann(v);
              }
            | ConstructorMap.BadEntry(t) =>
              ConstructorMap.BadEntry(pad_variant_anns(t)),
          variants,
        ),
      )
    | Arrow(t1, t2) => Arrow(pad_variant_anns(t1), pad_variant_anns(t2))
    | Prod(ts) => Prod(List.map(~f=pad_variant_anns, ts))
    | List(t) => List(pad_variant_anns(t))
    | TupLabel(t1, t2) =>
      TupLabel(pad_variant_anns(t1), pad_variant_anns(t2))
    | Parens(t) => Parens(pad_variant_anns(t))
    | Rec(tp, t) => Rec(tp, pad_variant_anns(t))
    | Poly(tp, t) => Poly(tp, pad_variant_anns(t))
    | TypAbs(tp, t) => TypAbs(tp, pad_variant_anns(t))
    | TypParamAp(t1, t2) =>
      TypParamAp(pad_variant_anns(t1), pad_variant_anns(t2))
    | TypTuple(ts) => TypTuple(List.map(~f=pad_variant_anns, ts))
    | Projector(d, t) => Projector(d, pad_variant_anns(t))
    | ProdProjection(t1, t2) =>
      ProdProjection(pad_variant_anns(t1), pad_variant_anns(t2))
    | ProdExtension(t1, t2) =>
      ProdExtension(pad_variant_anns(t1), pad_variant_anns(t2))
    | Sig(Open(items)) =>
      Sig(Open(List.map(~f=Sig.map_typ(pad_variant_anns), items)))
    | Sig(Closed(items)) =>
      Sig(Closed(ClosedSig.map(Sig.map_typ(pad_variant_anns), items)))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | TypeMember(_)
    | ProofOf(_) => ty.term
    };
  {
    ...ty,
    term,
  };
};

let pad_typ_ids = (ty: Typ.t): Typ.t => {
  let ty =
    Typ.map_term(
      ~f_typ=
        (cont, ty) => {
          let current_ids = ty.annotation.ids;
          let needed_ids = necessary_ids(ty);
          let ids =
            current_ids
            @ List.init(max(0, needed_ids - List.length(current_ids)), ~f=_ =>
                Id.mk()
              );
          cont({
            ...ty,
            annotation: {
              ...ty.annotation,
              ids,
            },
          });
        },
      ~f_tpat=
        (cont, tp) => {
          let current_ids = tp.annotation.ids;
          let needed_ids = necessary_tpat_ids(tp);
          cont({
            ...tp,
            annotation: {
              ...tp.annotation,
              ids:
                current_ids
                @ List.init(
                    max(0, needed_ids - List.length(current_ids)), ~f=_ =>
                    Id.mk()
                  ),
            },
          });
        },
      ty,
    );
  pad_variant_anns(ty);
};
