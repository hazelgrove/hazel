/* A term with the parts a slice omits replaced by holes. */

let exp_hole = (e: Exp.t): Exp.t => {
  ...e,
  term: EmptyHole,
};
let pat_hole = (p: Pat.t): Pat.t => {
  ...p,
  term: EmptyHole,
};
let typ_hole = (t: Typ.t): Typ.t => {
  ...t,
  term: Unknown(Hole(EmptyHole)),
};
let tpat_hole = (tp: TPat.t): TPat.t => {
  ...tp,
  term: EmptyHole,
};
let mod_hole = (m: Mod.t): Mod.t => {
  ...m,
  term: EmptyHole,
};
let sig_hole = (s: Sig.t): Sig.t => {
  ...s,
  term: EmptyHole,
};
let mpat_hole = (mp: MPat.t): MPat.t => {
  ...mp,
  term: EmptyHole,
};
let label_hole = (l: Label.t): Label.t => {
  ...l,
  term: EmptyHole,
};

let without_marks =
    (omitted: Id.Set.t, entries: list(TupleEntry.t('e)))
    : list(TupleEntry.t('e)) =>
  List.map(entries, ~f=(entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(eq, _, value) when List.exists(eq.ids, ~f=Id.Set.mem(omitted)) =>
      Grammar.Unlabeled(value)
    | Labeled(_)
    | Unlabeled(_) => entry
    }
  );

let without_variants = (omitted: Id.Set.t, variants: Typ.sum_map): Typ.sum_map =>
  List.map(
    variants,
    ~f=
      fun
      | ConstructorMap.Variant(_, { ids: [id, ..._], _ }, _)
          when Id.Set.mem(omitted, id) =>
        ConstructorMap.BadEntry(
          IdTagged.derived(
            ~salt="omitted variant",
            id,
            Unknown(Hole(EmptyHole)): Typ.term,
          ),
        )
      | v => v,
  );

let applied = (e: Exp.t): Exp.t =>
  switch (Exp.term_of(e)) {
  | DeferredAp(fn, args)
      when
        !List.exists(args, ~f=arg => Exp.is_deferral(TupleEntry.value(arg))) =>
    let arg =
      switch (args) {
      | [Grammar.Unlabeled(arg)] => arg
      | _ => Exp.fresh(Tuple(args))
      };
    {
      ...e,
      term: Ap(Forward, fn, arg),
    };
  | _ => e
  };

let holding = (omitted: Id.Set.t, id_of, hole, ~unmarked=t => t, continue, t) =>
  Id.Set.mem(omitted, id_of(t)) ? hole(t) : continue(unmarked(t));

let exp_unmarked = (omitted: Id.Set.t, e: Exp.t): Exp.t =>
  switch (Exp.term_of(e)) {
  | Tuple(es) => {
      ...e,
      term: Tuple(without_marks(omitted, es)),
    }
  | DeferredAp(fn, args) => {
      ...e,
      term: DeferredAp(fn, without_marks(omitted, args)),
    }
  | _ => e
  };

let pat_unmarked = (omitted: Id.Set.t, p: Pat.t): Pat.t =>
  switch (Pat.term_of(p)) {
  | Tuple(ps) => {
      ...p,
      term: Tuple(without_marks(omitted, ps)),
    }
  | _ => p
  };

let typ_unmarked = (omitted: Id.Set.t, t: Typ.t): Typ.t =>
  switch (Typ.term_of(t)) {
  | Prod(ts) => {
      ...t,
      term: Prod(without_marks(omitted, ts)),
    }
  | Sum(variants) => {
      ...t,
      term: Sum(without_variants(omitted, variants)),
    }
  | _ => t
  };

let reconstruct_typ = (omitted: Id.Set.t, t: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      holding(
        omitted,
        Typ.rep_id,
        typ_hole,
        ~unmarked=typ_unmarked(omitted),
      ),
    ~f_tpat=holding(omitted, TPat.rep_id, tpat_hole),
    ~f_label=holding(omitted, Label.rep_id, label_hole),
    t,
  );

let reconstruct = (omitted: Id.Set.t, e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        holding(
          omitted,
          Exp.rep_id,
          exp_hole,
          ~unmarked=exp_unmarked(omitted),
          e => applied(continue(e)),
          e,
        ),
    ~f_pat=
      holding(
        omitted,
        Pat.rep_id,
        pat_hole,
        ~unmarked=pat_unmarked(omitted),
      ),
    ~f_typ=
      holding(
        omitted,
        Typ.rep_id,
        typ_hole,
        ~unmarked=typ_unmarked(omitted),
      ),
    ~f_tpat=holding(omitted, TPat.rep_id, tpat_hole),
    ~f_mod=holding(omitted, IdTagged.rep_id, mod_hole),
    ~f_sig=holding(omitted, IdTagged.rep_id, sig_hole),
    ~f_mpat=holding(omitted, IdTagged.rep_id, mpat_hole),
    ~f_label=holding(omitted, Label.rep_id, label_hole),
    e,
  );
