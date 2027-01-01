/* Gapped types: a type slice is a type whose omitted parts are gaps. */

open Util;
open OptUtil.Syntax;

let gap: Typ.t = Typ.temp(Unknown(Gap));

let is_gap = (ty: Typ.t): bool =>
  switch (Typ.term_of(Typ.strip_wrappers(ty))) {
  | Unknown(Gap) => true
  | _ => false
  };

type entry = TupleEntry.t(Typ.t);

let gap_entry: entry = Grammar.Unlabeled(gap);

let written_label = (entry: entry): option(Label.t) =>
  switch (entry) {
  | Labeled(_, { term: Label(_), _ } as label, _) => Some(label)
  | Labeled(_, _, _)
  | Unlabeled(_) => None
  };

let entry_name = (entry: entry): option(string) =>
  Option.bind(written_label(entry), ~f=Label.name);

let is_gap_entry = (entry: entry): bool =>
  is_gap(TupleEntry.value(entry)) && Option.is_none(written_label(entry));

let with_value = (entry: entry, value: Typ.t): entry =>
  switch (entry) {
  | Labeled(eq, label, _) => Labeled(eq, label, value)
  | Unlabeled(_) => Unlabeled(value)
  };

let without_value = (entry: entry): entry =>
  Option.is_some(written_label(entry)) ? with_value(entry, gap) : gap_entry;

let label_part = (entry: entry): Typ.t =>
  switch (written_label(entry)) {
  | Some({ term: Label(name), annotation }) => {
      term: Label(name),
      annotation,
    }
  | Some(_)
  | None => gap
  };

let variant_name = (name, ann: ConstructorMap.variant_ann): Typ.t =>
  IdTagged.mk_internal(
    List.is_empty(ann.ids) ? [Id.invalid] : ann.ids,
    Var(TyVar.of_written(name)): Typ.term,
  );

let rec children = (ty: Typ.t): list(Typ.t) =>
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner) => children(inner)
  | List(inner)
  | TypAbs(_, inner)
  | Rec(_, inner)
  | Poly(_, inner)
  | ProdProjection(inner, _) => [inner]
  | Arrow(left, right)
  | TypParamAp(left, right)
  | ProdExtension(left, right) => [left, right]
  | Prod(items) =>
    List.concat_map(items, ~f=entry =>
      [label_part(entry), TupleEntry.value(entry)]
    )
  | TypTuple(items) => items
  | Sum(variants) =>
    List.concat_map(
      variants,
      ~f=
        fun
        | ConstructorMap.Variant(name, ann, payload) => [
            variant_name(name, ann),
            Option.value(~default=gap, payload),
          ]
        | ConstructorMap.BadEntry(inner) => [inner, gap],
    )
  | _ => []
  };

let stripped = Typ.strip_wrappers;

let rec entries = (ty: Typ.t): list(entry) =>
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner) => entries(inner)
  | Prod(items) => items
  | _ => []
  };

let named_entry = (ty: Typ.t, name: string): option(entry) =>
  List.find(entries(ty), ~f=entry =>
    Option.exists(entry_name(entry), ~f=String.equal(name))
  );

let named_value = (ty: Typ.t, name: string): option(Typ.t) =>
  Option.map(named_entry(ty, name), ~f=TupleEntry.value);

let gap_row: ConstructorMap.variant(Typ.t) = ConstructorMap.BadEntry(gap);

let is_gap_row = (v: ConstructorMap.variant(Typ.t)): bool =>
  switch (v) {
  | BadEntry(ty) => is_gap(ty)
  | Variant(_) => false
  };

let rec rebuild = (ty: Typ.t, f: (int, Typ.t) => Typ.t): Typ.t => {
  let (term, rewrap) = Typ.unwrap(ty);
  let term: Typ.term =
    switch (term) {
    | List(a) => List(f(0, a))
    | TypAbs(tp, a) => TypAbs(tp, f(0, a))
    | Rec(tp, a) => Rec(tp, f(0, a))
    | Poly(tp, a) => Poly(tp, f(0, a))
    | Parens(a) => Parens(rebuild(a, f))
    | Projector(p, a) => Projector(p, rebuild(a, f))
    | Arrow(a, b) => Arrow(f(0, a), f(1, b))
    | TypParamAp(a, b) => TypParamAp(f(0, a), f(1, b))
    | ProdProjection(a, label) => ProdProjection(f(0, a), label)
    | ProdExtension(a, b) => ProdExtension(f(0, a), f(1, b))
    | Prod(items) =>
      Prod(
        List.mapi(
          items,
          ~f=(i, entry) => {
            let value = f(2 * i + 1, TupleEntry.value(entry));
            is_gap(value) && is_gap(f(2 * i, label_part(entry)))
              ? gap_entry : with_value(entry, value);
          },
        ),
      )
    | TypTuple(items) => TypTuple(List.mapi(items, ~f))
    | Sum(variants) =>
      Sum(
        List.mapi(variants, ~f=(i, v) =>
          switch (v) {
          | ConstructorMap.Variant(name, ann, Some(payload)) =>
            let payload = f(2 * i + 1, payload);
            is_gap(payload) && is_gap(f(2 * i, variant_name(name, ann)))
              ? gap_row : ConstructorMap.Variant(name, ann, Some(payload));
          | ConstructorMap.Variant(name, ann, None) as v =>
            is_gap(f(2 * i, variant_name(name, ann))) ? gap_row : v
          | ConstructorMap.BadEntry(_) as b => b
          }
        ),
      )
    | term => term
    };
  rewrap(term);
};

let rec rebuild_entries = (ty: Typ.t, f: (int, entry) => entry): Typ.t => {
  let (term, rewrap) = Typ.unwrap(ty);
  switch (term) {
  | Parens(inner) => rewrap(Parens(rebuild_entries(inner, f)): Typ.term)
  | Projector(p, inner) =>
    rewrap(Projector(p, rebuild_entries(inner, f)): Typ.term)
  | Prod(items) => rewrap(Prod(List.mapi(items, ~f)): Typ.term)
  | _ => ty
  };
};

let only_entry = (ty: Typ.t, name: string, ~value: Typ.t): Typ.t =>
  rebuild_entries(ty, (_, entry) =>
    Option.exists(entry_name(entry), ~f=String.equal(name))
      ? with_value(entry, value) : gap_entry
  );

let hollow = (ty: Typ.t): Typ.t => rebuild(ty, (_, _) => gap);

let all_gaps = (ty: Typ.t): bool => List.for_all(children(ty), ~f=is_gap);

let or_gap = (ty: Typ.t): Typ.t => all_gaps(ty) ? gap : ty;

type mode =
  | Join
  | Meet
  | Diff;

let equal_mode = (a: mode, b: mode): bool =>
  switch (a, b) {
  | (Join, Join)
  | (Meet, Meet)
  | (Diff, Diff) => true
  | (Join | Meet | Diff, _) => false
  };

let aligned_rows = (sm1: Typ.sum_map, sm2: Typ.sum_map): bool =>
  List.length(sm1) == List.length(sm2)
  && List.exists(sm1 @ sm2, ~f=is_gap_row)
  && List.for_alli(sm1, ~f=(i, v1) =>
       List.for_alli(sm2, ~f=(j, v2) =>
         is_gap_row(v1)
         || is_gap_row(v2)
         || Bool.equal(
              i == j,
              ConstructorMap.same_constructor(Typ.equal, v1, v2),
            )
       )
     );

let combine_rows =
    (
      mode: mode,
      combine: (Typ.t, Typ.t) => option(Typ.t),
      sm1: Typ.sum_map,
      sm2: Typ.sum_map,
    )
    : option(Typ.sum_map) => {
  let is_diff = equal_mode(mode, Diff);
  let kept = (p: Typ.t, mk: Typ.t => ConstructorMap.variant(Typ.t)) =>
    is_diff && is_gap(p) ? gap_row : mk(p);
  let pair = ((v1, v2)): option(ConstructorMap.variant(Typ.t)) =>
    switch (mode, is_gap_row(v1), is_gap_row(v2)) {
    | (Join, true, _) => Some(v2)
    | (Join | Diff, false, true) => Some(v1)
    | (Meet, true, _)
    | (Meet, _, true)
    | (Diff, true, _) => Some(gap_row)
    | (Join | Meet | Diff, false, false) =>
      switch (v1, v2) {
      | (Variant(c, ids, Some(p1)), Variant(_, _, Some(p2))) =>
        let+ p = combine(p1, p2);
        kept(p, p => ConstructorMap.Variant(c, ids, Some(p)));
      | (Variant(_, _, None), Variant(_, _, None)) =>
        Some(is_diff ? gap_row : v1)
      | (BadEntry(p1), BadEntry(p2)) =>
        let+ p = combine(p1, p2);
        kept(p, p => ConstructorMap.BadEntry(p));
      | _ => None
      }
    };
  let* rows = List.map(List.zip_exn(sm1, sm2), ~f=pair) |> Option.all;
  is_diff && List.for_all(rows, ~f=is_gap_row) ? None : Some(rows);
};

let combine_sums =
    (
      mode: mode,
      combine: (Typ.t, Typ.t) => option(Typ.t),
      sm1: Typ.sum_map,
      sm2: Typ.sum_map,
    )
    : option(Typ.sum_map) => {
  let is_diff = equal_mode(mode, Diff);
  let open_row = (rows: Typ.sum_map) =>
    ConstructorMap.has_bad_entry(rows) ? rows : rows @ [gap_row];
  let row = pair =>
    switch (pair) {
    | (
        ConstructorMap.Variant(c, ids, Some(v1)),
        ConstructorMap.Variant(_, _, Some(v2)),
      ) =>
      switch (combine(v1, v2)) {
      | Some(v) when is_diff && is_gap(v) => None
      | Some(v) => Some(ConstructorMap.Variant(c, ids, Some(v)))
      | None => None
      }
    | (Variant(_, _, None) as v, Variant(_, _, None)) =>
      is_diff ? None : Some(v)
    | (BadEntry(_) as b, BadEntry(_)) => is_diff ? None : Some(b)
    | _ => None
    };
  let regions = () =>
    ConstructorMap.venn_regions(
      ConstructorMap.same_constructor(Typ.equal),
      sm1,
      sm2,
    );
  switch (mode) {
  | _ when aligned_rows(sm1, sm2) => combine_rows(mode, combine, sm1, sm2)
  | Join => ConstructorMap.meet(~size=_ => 0, Typ.equal, combine, sm1, sm2)
  | Meet =>
    let (inter, left, right) = regions();
    let kept = List.filter_map(~f=row, inter);
    List.is_empty(left)
    && List.is_empty(right)
    && List.length(kept) == List.length(inter)
      ? Some(kept) : Some(open_row(kept));
  | Diff =>
    let (inter, left, _) = regions();
    let met = List.filter_map(~f=row, inter);
    let kept = met @ left;
    switch (ConstructorMap.has_good_entry(kept)) {
    | false => None
    | true when List.length(met) == List.length(inter) => Some(kept)
    | true => Some(open_row(kept))
    };
  };
};

let fill_extension =
    (t1: Typ.t, t2: Typ.t, whole: list(entry)): option(Typ.t) => {
  let fill = (known: list(entry), ~from_end: bool): option(Typ.t) => {
    let unnamed = List.filter(~f=e => Option.is_none(entry_name(e)));
    let places = List.length(unnamed(whole));
    let positional =
      List.length(unnamed(known)) <= places
        ? unnamed(known)
        : List.filter(unnamed(known), ~f=e => !is_gap_entry(e));
    let has_place = entry =>
      switch (entry_name(entry)) {
      | Some(name) =>
        List.exists(whole, ~f=e =>
          Option.exists(entry_name(e), ~f=String.equal(name))
        )
      | None => List.length(positional) <= places
      };
    let skip = from_end ? places - List.length(positional) : 0;
    let (_, filled) =
      List.fold_left(whole, ~init=(0, []), ~f=((i, acc), entry) =>
        switch (entry_name(entry)) {
        | Some(name) =>
          let field =
            List.find(known, ~f=k =>
              Option.exists(entry_name(k), ~f=String.equal(name))
            );
          (i, [Option.value(field, ~default=gap_entry), ...acc]);
        | None =>
          let field = i >= skip ? List.nth(positional, i - skip) : None;
          (i + 1, [Option.value(field, ~default=gap_entry), ...acc]);
        }
      );
    List.for_all(known, ~f=has_place)
      ? Some(Typ.temp(Prod(List.rev(filled)))) : None;
  };
  switch (Typ.term_of(stripped(t1)), Typ.term_of(stripped(t2))) {
  | (Unknown(Gap), Prod(known)) => fill(known, ~from_end=true)
  | (Prod(known), Unknown(Gap)) => fill(known, ~from_end=false)
  | (Unknown(Gap), Unknown(Gap)) => Some(gap)
  | _ => None
  };
};

let kept_marker: Typ.t = Typ.temp(Label(""): Typ.term);

let is_marker = (part: Typ.t): bool =>
  switch (Typ.term_of(part)) {
  | Label("") => true
  | _ => false
  };

let max_unfoldings = 64;
let max_growing_calls = 8;

let calls_again = (ty: Typ.t, before: Typ.t): bool =>
  switch (
    Typ.term_of(Typ.strip_wrappers(ty)),
    Typ.term_of(Typ.strip_wrappers(before)),
  ) {
  | (TypParamAp(f, _), TypParamAp(g, _)) => Typ.fast_equal(f, g)
  | _ => false
  };

let is_deferral = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Deferral => true
  | _ => false
  };

let arguments = (arg: Typ.t): list(Typ.t) =>
  switch (Typ.term_of(arg)) {
  | TypTuple(ts) => ts
  | _ => [arg]
  };

let with_deferrals_read =
    (~written: Typ.t, family: Typ.t, given: Typ.t): Typ.t =>
  switch (Typ.term_of(written)) {
  | TypParamAp(head, places) when TypDeferral.has_deferral(places) =>
    let places = arguments(places);
    let given = arguments(given);
    let (head, slots) =
      switch (Typ.term_of(family)) {
      | TypParamAp(head, arg)
          when List.length(arguments(arg)) == List.length(places) => (
          head,
          arguments(arg),
        )
      | TypParamAp(head, _) => (head, List.map(places, ~f=_ => gap))
      | _ => (head, List.map(places, ~f=_ => gap))
      };
    let nth = ref(0);
    let read = (place, slot) =>
      if (is_deferral(place)) {
        let k = nth^;
        incr(nth);
        switch (List.nth(given, k)) {
        | Some(argument) => is_gap(argument) ? gap : place
        | None => gap
        };
      } else {
        slot;
      };
    let slots = List.map2_exn(places, slots, ~f=read);
    let arg =
      switch (slots) {
      | [slot] => slot
      | _ =>
        List.for_all(slots, ~f=is_gap) ? gap : Typ.temp(TypTuple(slots))
      };
    Typ.temp(TypParamAp(head, arg));
  | _ => family
  };

let rec combine =
        (
          ~seen: list((Typ.t, Typ.t))=[],
          ~mode: mode,
          ctx: Ctx.t,
          ty1: Typ.t,
          ty2: Typ.t,
        )
        : option(Typ.t) =>
  switch (mode) {
  | Join when is_marker(ty1) => Some(is_gap(ty2) ? ty1 : ty2)
  | Join when is_marker(ty2) => Some(is_gap(ty1) ? ty2 : ty1)
  | Meet when is_marker(ty1) || is_marker(ty2) =>
    Some(is_gap(ty1) || is_gap(ty2) ? gap : kept_marker)
  | Diff when is_marker(ty1) => Some(is_gap(ty2) ? ty1 : gap)
  | Diff when is_marker(ty2) => Some(ty1)
  | _ =>
    switch (mode, combine_in(~seen, ~mode, ctx, ty1, ty2)) {
    | (Join, result) => result
    | (Meet, None) => Some(gap)
    | (Diff, None) => Some(ty1)
    | (Meet | Diff, Some(_) as result) => result
    }
  }
and combine_in =
    (
      ~seen: list((Typ.t, Typ.t)),
      ~mode: mode,
      ctx: Ctx.t,
      ty1: Typ.t,
      ty2: Typ.t,
    )
    : option(Typ.t) => {
  let go = combine(~seen, ~mode, ctx);
  let is_diff = equal_mode(mode, Diff);
  let is_join = equal_mode(mode, Join);
  let met = (term: Typ.term) =>
    Typ.temp(term) |> Typ.with_sources_of(ty1) |> Typ.with_sources_of(ty2);
  let node = (parts: list(Typ.t), term: Typ.term) =>
    is_diff && List.for_all(parts, ~f=is_gap) ? gap : met(term);
  let leaf = () => is_diff ? Some(gap) : Some(ty1);
  let whnf = Typ.weak_head_normalize(ctx);
  let abstract = name => Option.is_none(Ctx.lookup_alias(ctx, name));
  let reduces = ty => !Typ.equal(whnf(ty), ty);
  let through_unfolding = (~fold=true, ty_rec: Typ.t, ty: Typ.t, go_unfolded) =>
    if (List.length(seen) > max_unfoldings) {
      None;
    } else if (List.exists(seen, ~f=((r, o)) =>
                 Typ.equal(r, ty_rec) && Typ.equal(o, ty)
               )) {
      is_diff ? Some(gap) : Some(ty_rec);
    } else if (List.count(seen, ~f=((r, _)) => calls_again(ty_rec, r))
               > max_growing_calls) {
      None;
    } else {
      let* unfolded = Typ.unfold_once(ctx, ty_rec);
      let+ result = go_unfolded(~seen=[(ty_rec, ty), ...seen], unfolded);
      fold && Equality.up_to_parens.typ(unfolded, result) ? ty_rec : result;
    };
  let first_unfolded = () =>
    through_unfolding(ty1, ty2, (~seen, ty1') =>
      combine(~seen, ~mode, ctx, ty1', ty2)
    );
  let second_unfolded = () =>
    through_unfolding(~fold=!is_diff, ty2, ty1, (~seen, ty2') =>
      combine(~seen, ~mode, ctx, ty1, ty2')
    );
  let under = (tp1, body1, tp2, body2, make: (TPat.t, Typ.t) => Typ.term) => {
    let* (tp, body1, body2) =
      Typ.shared_binders(ctx, tp1, body1, tp2, body2);
    let+ body = combine(~seen, ~mode, Typ.bind_apart(ctx, tp), body1, body2);
    make(tp, body) |> node([body]);
  };
  switch (Typ.term_of(ty1), Typ.term_of(ty2)) {
  | _ when phys_equal(ty1, ty2) => leaf()
  | (_, Parens(ty2))
  | (_, Projector(_, ty2)) => go(ty1, ty2)
  | (Parens(ty1), _)
  | (Projector(_, ty1), _) => go(ty1, ty2)
  | (Unknown(Gap), _) => is_join ? Some(ty2) : Some(gap)
  | (_, Unknown(Gap)) => is_join || is_diff ? Some(ty1) : Some(gap)
  | _ when Equality.syntactic.typ(ty1, ty2) => leaf()
  | (Unknown(_), Unknown(_)) =>
    is_diff ? Some(gap) : Typ.meet(ctx, ty1, ty2)
  | (Unknown(_), _) => is_join ? Some(ty2) : None
  | (_, Unknown(_)) => is_join ? Some(ty1) : None
  | (Var(n1), Var(n2)) =>
    if (TyVar.equal(n1, n2)) {
      leaf();
    } else {
      switch (Ctx.lookup_alias(ctx, n1), Ctx.lookup_alias(ctx, n2)) {
      | (Some(def1), Some(def2)) =>
        let+ result = go(def1, def2);
        Equality.up_to_parens.typ(def1, result)
          ? ty1
          : !is_diff && Equality.up_to_parens.typ(def2, result) ? ty2 : result;
      | (Some(def1), None) => go(def1, ty2)
      | (None, Some(def2)) => go(ty1, def2)
      | (None, None) => None
      };
    }
  | (Var(name), _) when abstract(name) && reduces(ty2) =>
    go(ty1, whnf(ty2))
  | (_, Var(name)) when abstract(name) && reduces(ty1) =>
    go(whnf(ty1), ty2)
  | (Var(name), _) =>
    let* def = Ctx.lookup_alias(ctx, name);
    let+ result = go(def, ty2);
    Equality.up_to_parens.typ(def, result) ? ty1 : result;
  | (_, Var(name)) when is_diff =>
    let* def = Ctx.lookup_alias(ctx, name);
    go(ty1, def);
  | (_, Var(name)) =>
    let* def = Ctx.lookup_alias(ctx, name);
    let+ result = go(def, ty1);
    Equality.up_to_parens.typ(def, result) ? ty2 : result;
  | (ProdProjection(_), _) =>
    let reduced = whnf(ty1);
    Typ.equal(reduced, ty1) ? first_unfolded() : go(reduced, ty2);
  | (_, ProdProjection(_)) =>
    let reduced = whnf(ty2);
    Typ.equal(reduced, ty2) ? second_unfolded() : go(ty1, reduced);
  | (ProdExtension(a1, b1), ProdExtension(a2, b2))
      when List.exists([a1, b1, a2, b2], ~f=ty => is_gap(whnf(ty))) =>
    let* a = go(a1, a2);
    let+ b = go(b1, b2);
    ProdExtension(a, b) |> node([a, b]);
  | (ProdExtension(a1, b1), _) =>
    is_gap(whnf(a1)) || is_gap(whnf(b1))
      ? switch (Typ.term_of(whnf(ty2))) {
        | Prod(whole) =>
          let* filled = fill_extension(whnf(a1), whnf(b1), whole);
          go(filled, ty2);
        | _ => None
        }
      : go(whnf(ty1), ty2)
  | (_, ProdExtension(a2, b2)) =>
    is_gap(whnf(a2)) || is_gap(whnf(b2))
      ? switch (Typ.term_of(whnf(ty1))) {
        | Prod(whole) =>
          let* filled = fill_extension(whnf(a2), whnf(b2), whole);
          go(ty1, filled);
        | _ => None
        }
      : go(ty1, whnf(ty2))
  | (
      TypParamAp({ term: Rec(_), _ } as r1, a1),
      TypParamAp({ term: Rec(_), _ } as r2, a2),
    )
      when Typ.fast_equal(r1, r2) =>
    let+ a = go(a1, a2);
    TypParamAp(r1, a) |> node([a]);
  | (TypParamAp({ term: Rec(_), _ }, _), _) => first_unfolded()
  | (_, TypParamAp({ term: Rec(_), _ }, _)) => second_unfolded()
  | (
      TypParamAp({ term: Var(n1), _ } as f, a1),
      TypParamAp({ term: Var(n2), _ }, a2),
    )
      when TyVar.equal(n1, n2) =>
    switch (go(a1, a2)) {
    | Some(a) => Some(TypParamAp(f, a) |> node([a]))
    | None => combine_applications(~seen, ~mode, ctx, ty1, ty2)
    }
  | (TypParamAp(_), _)
  | (_, TypParamAp(_)) => combine_applications(~seen, ~mode, ctx, ty1, ty2)
  | (TypTuple(ts1), TypTuple(ts2)) when List.length(ts1) == List.length(ts2) =>
    let+ tys = List.map2_exn(ts1, ts2, ~f=go) |> Option.all;
    TypTuple(tys) |> node(tys);
  | (Rec(tp1, body1), Rec(tp2, body2)) =>
    under(tp1, body1, tp2, body2, (tp, body) => Rec(tp, body))
  | (Rec(_), _) => first_unfolded()
  | (_, Rec(_)) => second_unfolded()
  | (Poly(tp1, body1), Poly(tp2, body2)) =>
    under(tp1, body1, tp2, body2, (tp, body) => Poly(tp, body))
  | (TypAbs(tp1, body1), TypAbs(tp2, body2)) =>
    under(tp1, body1, tp2, body2, (tp, body) => TypAbs(tp, body))
  | (Atom(c1), Atom(c2)) when Atom.equal_cls(c1, c2) => leaf()
  | (DrvQuoteTy(d1), DrvQuoteTy(d2)) when DrvSort.equal(d1, d2) => leaf()
  | (Label(l1), Label(l2)) when LabeledTuple.equal_label(l1, l2) => leaf()
  | (Deferral, Deferral) => leaf()
  | (Arrow(a1, b1), Arrow(a2, b2)) =>
    let* a = go(a1, a2);
    let+ b = go(b1, b2);
    Arrow(a, b) |> node([a, b]);
  | (Prod(es1), Prod(es2)) when List.length(es1) == List.length(es2) =>
    let es2 =
      TupleEntry.arrange(
        ~place=Typ.label_claim,
        ~entry=Typ.label_claim,
        es1,
        es2,
      );
    let+ entries =
      List.map2_exn(es1, es2, ~f=combine_entries(~mode, go)) |> Option.all;
    is_diff && List.for_all(entries, ~f=is_gap_entry)
      ? gap : met(Prod(entries));
  | (Sum(sm1), Sum(sm2)) =>
    switch (combine_sums(mode, go, sm1, sm2)) {
    | Some(sm) => Some(met(Sum(sm)))
    | None => is_diff ? Some(gap) : None
    }
  | (List(ty1), List(ty2)) =>
    let+ ty = go(ty1, ty2);
    List(ty) |> node([ty]);
  | (ProofOf(e1), ProofOf(e2)) when Equality.semantic.exp(e1, e2) => leaf()
  | _ => None
  };
}
and combine_entries =
    (~mode: mode, go: (Typ.t, Typ.t) => option(Typ.t), e1: entry, e2: entry)
    : option(entry) => {
  let agree =
    switch (entry_name(e1), entry_name(e2)) {
    | (Some(l1), Some(l2)) => String.equal(l1, l2)
    | _ => true
    };
  let combined = () => go(TupleEntry.value(e1), TupleEntry.value(e2));
  switch (mode, is_gap_entry(e1), is_gap_entry(e2)) {
  | _ when !agree =>
    switch (mode) {
    | Join => None
    | Meet => Some(gap_entry)
    | Diff => Some(e1)
    }
  | (Meet, _, _)
      when
        is_marker(TupleEntry.value(e1))
        && TupleEntry.is_explicit_nonlabel(e2) =>
    Some(e1)
  | (Meet, _, _)
      when
        is_marker(TupleEntry.value(e2))
        && TupleEntry.is_explicit_nonlabel(e1) =>
    Some(e2)
  | (Join, true, true) => Some(e1)
  | (Join, true, false) => Some(e2)
  | (Join | Diff, _, true) => Some(e1)
  | (Meet, true, _)
  | (Meet, _, true)
  | (Diff, true, _) => Some(gap_entry)
  | (Join, false, false) =>
    let+ value = combined();
    let labelled = Option.is_some(written_label(e2)) ? e2 : e1;
    with_value(labelled, value);
  | (Meet, false, false) =>
    let+ value = combined();
    switch (written_label(e1), written_label(e2)) {
    | (Some(_), Some(_)) => with_value(e1, value)
    | _ => Grammar.Unlabeled(value)
    };
  | (Diff, false, false) =>
    let+ value = combined();
    is_gap(value) ? gap_entry : with_value(e1, value);
  };
}
and combine_applications =
    (
      ~seen: list((Typ.t, Typ.t)),
      ~mode: mode,
      ctx: Ctx.t,
      ty1: Typ.t,
      ty2: Typ.t,
    )
    : option(Typ.t) => {
  let go = combine(~seen, ~mode, ctx);
  let is_diff = equal_mode(mode, Diff);
  let applied = (f1, a1, f2, a2) => {
    let* f = go(f1, f2);
    let+ a = go(a1, a2);
    let f =
      is_diff && !is_gap(a) ? with_deferrals_read(~written=f1, f, a) : f;
    is_diff && is_gap(f) && is_gap(a)
      ? gap
      : Typ.temp(TypParamAp(f, a))
        |> Typ.with_sources_of(ty1)
        |> Typ.with_sources_of(ty2);
  };
  let ty1' = Typ.weak_head_normalize(ctx, ty1);
  let ty2' = Typ.weak_head_normalize(ctx, ty2);
  let unchanged = Typ.equal(ty1', ty1) && Typ.equal(ty2', ty2);
  switch (
    Typ.term_of(ty1),
    Typ.term_of(ty2),
    Typ.term_of(ty1'),
    Typ.term_of(ty2'),
  ) {
  | (TypParamAp(f1, a1), TypParamAp(f2, a2), _, _)
      when is_gap(a1) || is_gap(a2) =>
    applied(f1, a1, f2, a2)
  | (_, _, TypParamAp(f1, a1), TypParamAp(f2, a2)) when unchanged =>
    applied(f1, a1, f2, a2)
  | _ when unchanged => None
  | _ =>
    let+ result = go(ty1', ty2');
    if (!Typ.equal(ty1', ty1) && Equality.slice.typ(result, ty1')) {
      ty1;
    } else if (!is_diff
               && !Typ.equal(ty2', ty2)
               && Equality.slice.typ(result, ty2')) {
      ty2;
    } else {
      result;
    };
  };
};

let rec forgets = (joined: Typ.t, a: Typ.t, b: Typ.t): bool => {
  let unknown = ty =>
    switch (Typ.term_of(stripped(ty))) {
    | Unknown(_) => true
    | _ => false
    };
  let (js, xs, ys) = (
    children(stripped(joined)),
    children(stripped(a)),
    children(stripped(b)),
  );
  unknown(joined)
    ? !unknown(a) && !unknown(b)
    : List.length(js) == List.length(xs)
      && List.length(js) == List.length(ys)
      && List.exists(
           List.zip_exn(js, List.zip_exn(xs, ys)), ~f=((j, (x, y))) =>
           forgets(j, x, y)
         );
};

let with_free_variables = (ctx: Ctx.t, tys: list(Typ.t)): Ctx.t =>
  List.concat_map(tys, ~f=Typ.free_vars)
  |> List.filter(~f=x => !Ctx.is_alias(ctx, x) && !Ctx.is_abstract(ctx, x))
  |> List.fold(~init=ctx, ~f=(ctx, x) =>
       Typ.bind_apart(ctx, TPat.temp(Var(x)))
     );

let slice_join = (ctx: Ctx.t, a: Typ.t, b: Typ.t): option(Typ.t) => {
  let ctx = with_free_variables(ctx, [a, b]);
  switch (combine(~mode=Join, ctx, a, b)) {
  | Some(joined) when forgets(joined, a, b) => None
  | joined => joined
  };
};

let slice_meet = (ctx: Ctx.t, a: Typ.t, b: Typ.t): Typ.t =>
  combine(~mode=Meet, ctx, a, b) |> Option.value(~default=gap);

let slice_diff = (ctx: Ctx.t, a: Typ.t, b: Typ.t): Typ.t =>
  combine(~mode=Diff, ctx, a, b) |> Option.value(~default=a);

let slice_join_normal = (ctx: Ctx.t, a: Typ.t, b: Typ.t): option(Typ.t) =>
  switch (slice_join(ctx, a, b)) {
  | Some(_) as joined => joined
  | None =>
    let ctx = with_free_variables(ctx, [a, b]);
    switch (slice_join(ctx, Typ.normalize(ctx, a), Typ.normalize(ctx, b))) {
    | Some(joined) when forgets(joined, a, b) => None
    | joined => joined
    };
  };

let rec slice_join_into =
        (ctx: Ctx.t, apart: list(Typ.t), q: Typ.t): list(Typ.t) =>
  switch (apart) {
  | [] => [q]
  | [p, ...rest] =>
    switch (slice_join_normal(ctx, p, q)) {
    | Some(joined) => [joined, ...rest]
    | None => [p, ...slice_join_into(ctx, rest, q)]
    }
  };

let slice_join_all = (ctx: Ctx.t, slices: list(Typ.t)): option(Typ.t) =>
  List.fold(slices, ~init=Some(gap), ~f=(joined, slice) =>
    Option.bind(joined, ~f=joined => combine(~mode=Join, ctx, joined, slice))
  );

let unparened: ObjectTable.t(Typ.t, Typ.t) = ObjectTable.create();

let unparen = (ty: Typ.t): Typ.t => {
  let rec without = (continue, t: Typ.t): Typ.t =>
    switch (Typ.term_of(t)) {
    | Parens(inner) => without(continue, inner)
    | Prod(written) =>
      let bare = continue(t);
      switch (Typ.unwrap(bare)) {
      | (Prod(entries), rewrap) =>
        Prod(TupleEntry.close_types_as(written, entries)) |> rewrap
      | _ => bare
      };
    | _ => continue(t)
    };
  ObjectTable.find_or_add(unparened, ty, () =>
    Typ.map_term(~f_typ=TypWalk.once(without), ty)
  );
};

let rec computed = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner) => computed(inner)
  | Var(_)
  | TypParamAp(_)
  | ProdProjection(_)
  | ProdExtension(_) => true
  | _ => false
  };

let equal = Equality.slice.typ;

let leq = (ctx: Ctx.t, a: Typ.t, b: Typ.t): bool =>
  switch (slice_join(ctx, a, b)) {
  | Some(j) => equal(j, b)
  | None => false
  };

let rec applied = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner) => applied(inner)
  | TypParamAp(_) => true
  | _ => false
  };

let applied_head = (ty: Typ.t, i: int): bool => i == 0 && applied(ty);

let rec subterm_paths = (ty: Typ.t): list(list(int)) =>
  List.concat(
    List.mapi(children(ty), ~f=(i, child) =>
      is_gap(child) || is_deferral(child) || applied_head(ty, i)
        ? [] : [[i], ...List.map(subterm_paths(child), ~f=p => [i, ...p])]
    ),
  );

let rec spine_to = (ty: Typ.t, path: list(int)): Typ.t =>
  switch (path) {
  | [] => ty
  | [i, ...rest] =>
    rebuild(ty, (j, child) =>
      j == i
        ? spine_to(child, rest)
        : applied_head(ty, j) || is_deferral(child) ? child : gap
    )
  };

let rec gap_at = (ty: Typ.t, path: list(int)): Typ.t =>
  switch (path) {
  | [] when List.exists(children(ty), ~f=is_deferral) =>
    rebuild(ty, (_, child) => is_deferral(child) ? child : gap)
  | [] => gap
  | [i, ..._] when applied_head(ty, i) => gap
  | [i, ...rest] =>
    rebuild(ty, (j, child) => j == i ? gap_at(child, rest) : child)
  };

let known = (ty: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      TypWalk.once((continue, t) =>
        switch (Typ.term_of(t)) {
        | Unknown(_) => gap
        | _ => continue(t)
        }
      ),
    ty,
  );

let has_gap: Typ.t => bool = TypWalk.somewhere(is_gap);

let rec at = (ty: Typ.t, path: list(int)): option(Typ.t) =>
  switch (path) {
  | [] => Some(ty)
  | [i, ...rest] =>
    switch (List.nth(children(unparen(ty)), i)) {
    | Some(c) => at(c, rest)
    | None => None
    }
  };

let paths = (ty: Typ.t): list(list(int)) =>
  is_gap(ty) ? [] : [[], ...subterm_paths(ty)];

let rec keep = (ty: Typ.t, paths: list(list(int))): Typ.t =>
  List.is_empty(paths)
    ? gap
    : rebuild(ty, (i, child) =>
        applied_head(ty, i)
          ? child
          : keep(
              child,
              List.filter_map(
                paths,
                ~f=
                  fun
                  | [j, ...rest] when j == i => Some(rest)
                  | _ => None,
              ),
            )
      );

let rec is_prefix = (a: list(int), b: list(int)): bool =>
  switch (a, b) {
  | ([], _) => true
  | ([x, ...a], [y, ...b]) => x == y && is_prefix(a, b)
  | _ => false
  };

let rec redex = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner)
  | TypParamAp(inner, _) => redex(inner)
  | TypAbs(_)
  | ProdProjection(_)
  | Unknown(_) => true
  | _ => false
  };

let rec reduced = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let ty = unparen(ty);
  switch (Typ.term_of(ty)) {
  | Var(name) when Option.is_none(Ctx.lookup_tvar(ctx, name)) =>
    Typ.temp(Unknown(Internal))
  | TypParamAp(f, _) when redex(f) =>
    let whnf = Typ.weak_head_normalize(ctx, ty);
    switch (Typ.term_of(whnf)) {
    | TypParamAp(_) => rebuild(whnf, (_, child) => reduced(ctx, child))
    | _ => reduced(ctx, whnf)
    };
  | ProdProjection(_)
  | ProdExtension(_) =>
    let whnf = Typ.weak_head_normalize(ctx, ty);
    switch (Typ.term_of(whnf)) {
    | ProdProjection(_) => whnf
    | ProdExtension(_) => rebuild(whnf, (_, child) => reduced(ctx, child))
    | _ => reduced(ctx, whnf)
    };
  | TypAbs(tp, _)
  | Rec(tp, _)
  | Poly(tp, _) =>
    let ctx = Typ.bind_apart(ctx, tp);
    rebuild(ty, (_, child) => reduced(ctx, child));
  | _ => rebuild(ty, (_, child) => reduced(ctx, child))
  };
};
