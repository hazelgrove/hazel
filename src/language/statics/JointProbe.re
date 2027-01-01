/* A probe, and whether a slice still gives it the type it asked for. */

open Poly;
open Util;
open Slicer;

type node = (Id.t, side);

type probe = {
  id: Id.t,
  side,
  query: TypSlice.t,
};

let key = (p: probe): node => (p.id, p.side);

let rec bare = (continue, t: Typ.t): Typ.t =>
  switch (Typ.term_of(t)) {
  | Parens(inner)
  | Projector(_, inner) => bare(continue, inner)
  | Unknown(_) => Typ.temp(Unknown(Internal))
  | _ => continue(t)
  };

let up_to_unknowns = (t: Typ.t): Typ.t => Typ.map_term(~f_typ=bare, t);

let up_to_spelling = (t: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=bare,
    ~f_tpat=
      (continue, tp) =>
        switch (tp.term) {
        | Var(_) => continue(TPat.fresh(EmptyHole))
        | _ => continue(tp)
        },
    t,
  );

let without_unused_binders = (t: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        switch (Typ.term_of(t)) {
        | Poly(tp, body) =>
          let used = Typ.free_vars(body);
          let named_by_use = (continue, tp: TPat.t) =>
            switch (TPat.tyvar_of_utpat(tp)) {
            | Some(x) when !List.mem(used, x, ~equal=TyVar.equal) =>
              TPat.fresh(EmptyHole)
            | _ => continue(tp)
            };
          continue(
            {
              ...t,
              term: Poly(TPat.map_term(~f_tpat=named_by_use, tp), body),
            }: Typ.t,
          );
        | _ => continue(t)
        },
    t,
  );

let up_to_unused_binders = (t: Typ.t): Typ.t =>
  without_unused_binders(up_to_unknowns(t));

let precision_geq = (ctx: Ctx.t, ty: Typ.t, query: Typ.t): bool => {
  let ty = Typ.desugar_sig(ctx, ty);
  switch (TypGap.slice_join(ctx, ty, Typ.desugar_sig(ctx, query))) {
  | Some(met) =>
    Typ.fast_equal(met, ty)
    || Typ.fast_equal(up_to_spelling(met), up_to_spelling(ty))
    || Typ.equal_up_to_aliases(ctx, met, ty)
    || Typ.equal_up_to_aliases(
         ctx,
         up_to_unused_binders(met),
         up_to_unused_binders(ty),
       )
  | None => false
  | exception _ => false
  };
};

let specialised = (t: Typ.t): Typ.t => {
  let same = (a, b) =>
    Slicer.is_unknown(a)
    && Slicer.is_unknown(b)
    || Typ.fast_equal(up_to_spelling(a), up_to_spelling(b));
  let same_all = (xs, ys) =>
    List.length(xs) == List.length(ys) && List.for_all2_exn(xs, ys, ~f=same);
  let instance = (t: Typ.t): option(Typ.t) =>
    switch (Typ.term_of(t)) {
    | TypParamAp(family, arg) =>
      switch (Typ.term_of(TypGap.unparen(family))) {
      | Rec(p, { term: TypAbs(ps, body), _ }) =>
        let binders = TPat.binders_of(ps);
        let args = Slicer.arguments(arg);
        let read = args =>
          switch (List.zip(binders, args)) {
          | Ok(pairs) =>
            List.filter_map(pairs, ~f=((b, arg)) =>
              Option.is_some(TPat.tyvar_of_utpat(b)) ? Some(arg) : None
            )
          | Unequal_lengths => args
          };
        if (List.length(binders) != List.length(args)) {
          None;
        } else {
          let regular = ref(true);
          let self = x =>
            Option.equal(TyVar.equal, TPat.tyvar_of_utpat(p), Some(x));
          let body =
            Typ.map_term(
              ~f_typ=
                (continue, t) =>
                  switch (Typ.term_of(t)) {
                  | TypParamAp({ term: Var(x), _ } as head, arg)
                      when self(x) =>
                    if (!same_all(read(Slicer.arguments(arg)), read(args))) {
                      regular := false;
                    };
                    head;
                  | _ => continue(t)
                  },
              Typ.subst_many(args, binders, body),
            );
          regular^
            ? Some(
                Typ.temp(
                  Prod(
                    List.map([Typ.temp(Rec(p, body)), arg], ~f=t =>
                      Grammar.Unlabeled(t)
                    ),
                  ),
                ),
              )
            : None;
        };
      | _ => None
      }
    | _ => None
    };
  Typ.map_term(
    ~f_typ=
      (continue, t) => continue(Option.value(instance(t), ~default=t)),
    t,
  );
};

let with_argument_gaps = (ctx: Ctx.t, q: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        switch (Typ.term_of(t)) {
        | TypParamAp(head, arg) when TypGap.is_gap(arg) =>
          switch (Typ.term_of(Typ.weak_head_normalize(ctx, head))) {
          | TypAbs(ps, _)
          | Rec(_, { term: TypAbs(ps, _), _ }) =>
            switch (TPat.binders_of(ps)) {
            | [_, _, ..._] as binders =>
              Typ.temp(
                TypParamAp(
                  head,
                  Typ.temp(TypTuple(List.map(binders, ~f=_ => TypGap.gap))),
                ),
              )
            | _ => continue(t)
            }
          | _ => continue(t)
          }
        | _ => continue(t)
        },
    q,
  );

let rec says_nothing = (q: Typ.t): bool =>
  TypGap.is_gap(q)
  || (
    switch (Typ.term_of(TypGap.unparen(q))) {
    | Rec(_, body) => says_nothing(body)
    | _ => false
    }
  );

let names_unknown = (ctx: Ctx.t, q: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(q))) {
  | Var(name) =>
    switch (Ctx.lookup_tvar(ctx, name)) {
    | Some(Singleton(_)) =>
      Slicer.is_unknown(Typ.weak_head_normalize(ctx, q))
    | _ => false
    }
  | _ => false
  };

let rec only_known = (ctx: Ctx.t, q: Typ.t): Typ.t =>
  if (TypGap.is_gap(q)) {
    q;
  } else if (says_nothing(Typ.normalize(ctx, q)) || names_unknown(ctx, q)) {
    TypGap.gap;
  } else {
    switch (Typ.term_of(q)) {
    | TypParamAp(_)
    | TypAbs(_) => q
    | _ => TypGap.rebuild(q, (_, part) => only_known(ctx, part))
    };
  };

let rec in_slots_of = (whole: Typ.t, t: Typ.t): Typ.t => {
  let whole = TypGap.unparen(whole);
  let t = TypGap.unparen(t);
  switch (Typ.term_of(whole), Typ.term_of(t)) {
  | (Prod(places), Prod(entries))
      when List.length(places) == List.length(entries) =>
    let entries =
      TupleEntry.arrange(
        ~place=Typ.label_claim,
        ~entry=Typ.label_claim,
        places,
        entries,
      );
    Typ.temp(
      Prod(
        List.map2_exn(places, entries, ~f=(place, entry) =>
          TypGap.with_value(
            entry,
            in_slots_of(TupleEntry.value(place), TupleEntry.value(entry)),
          )
        ),
      ),
    );
  | (List(whole), List(t)) => Typ.temp(List(in_slots_of(whole, t)))
  | (Arrow(a, b), Arrow(a', b')) =>
    Typ.temp(Arrow(in_slots_of(a, a'), in_slots_of(b, b')))
  | _ => t
  };
};

let supplies = (r: SliceMap.t, p: probe, ctx': Ctx.t, ty: Typ.t): bool => {
  let ctx = SliceMap.ctx_at(r, p.id);
  let q = TypSlice.typ(p.query);
  let named = q =>
    List.for_all(Typ.free_vars(q), ~f=x =>
      Option.is_none(Ctx.lookup_tvar_id(ctx, x))
      || Option.is_some(Ctx.lookup_tvar_id(ctx', x))
    );
  let covers = (ty, q) => named(q) && precision_geq(ctx', ty, q);
  let (ty, q) = (
    Typ.normalize(ctx', ty),
    Typ.normalize(ctx, only_known(ctx, with_argument_gaps(ctx, q))),
  );
  let in_original_slots = () =>
    switch (SliceMap.view(r, key(p))) {
    | Some(whole) => in_slots_of(Typ.normalize(ctx, whole), ty)
    | None => ty
    };
  covers(ty, q)
  || covers(specialised(ty), specialised(q))
  || covers(in_original_slots(), q);
};

let conflicts = (r: SliceMap.t, p: probe): bool =>
  Poly.equal(p.side, Syn) && SliceMap.mismatched(r.map, p.id);

let agrees = (r: SliceMap.t, r': SliceMap.t, p: probe): bool =>
  switch (SliceMap.view(r', key(p))) {
  | Some(ty) =>
    Bool.equal(conflicts(r, p), conflicts(r', p))
    && supplies(r, p, SliceMap.ctx_at(r', p.id), ty)
  | None => false
  };

let retyped = (r: SliceMap.t, omitted: Id.Set.t): option(SliceMap.t) =>
  switch (
    SliceMap.trace(r.ctx, SliceReconstruct.reconstruct(omitted, r.term))
  ) {
  | exception _ => None
  | r' => Some(r')
  };

let failing_in =
    (r: SliceMap.t, probes: list(probe), slice: option(SliceMap.t))
    : list((probe, option(Typ.t))) =>
  switch (slice) {
  | None => List.map(probes, ~f=p => (p, None))
  | Some(r') =>
    List.filter_map(probes, ~f=p =>
      agrees(r, r', p) ? None : Some((p, SliceMap.view(r', key(p))))
    )
  };

let failing =
    (r: SliceMap.t, probes: list(probe), omitted: Id.Set.t)
    : list((probe, option(Typ.t))) =>
  failing_in(r, probes, retyped(r, omitted));

let satisfied = (r: SliceMap.t, probes: list(probe), omitted: Id.Set.t): bool =>
  List.is_empty(failing(r, probes, omitted));
