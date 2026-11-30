// Shape matching and type-level slicing: the one place query structure is read.

exception Incompatible_query(Typ.t);

let gap = Typ.gap;
let is_gap = Typ.is_gap;
let is_empty = Typ.is_empty;

let rec strip = (ty: Typ.t): Typ.t =>
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner) => strip(inner)
  | _ => ty
  };

let whnf = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  strip(Typ.weak_head_normalize(ctx, ty));

let gaps = (arity: int): list(Typ.t) => List.init(arity, _ => gap);

let arrow = (ctx: Ctx.t, query: Typ.t): (Typ.t, Typ.t) =>
  switch (Typ.term_of(whnf(ctx, query))) {
  | Arrow(dom, cod) => (dom, cod)
  | _ => (gap, gap)
  };

let mk_arrow = (dom: Typ.t, cod: Typ.t): Typ.t => Typ.temp(Arrow(dom, cod));

let prod = (ctx: Ctx.t, query: Typ.t, arity: int): list(Typ.t) =>
  switch (Typ.term_of(whnf(ctx, query))) {
  | Prod(items) when List.length(items) == arity => items
  | _ when arity == 1 && !is_gap(query) => [query]
  | _ => gaps(arity)
  };

let mk_prod = (items: list(Typ.t)): Typ.t =>
  switch (items) {
  | [single] => single
  | _ => Typ.temp(Prod(items))
  };

let list_elem = (ctx: Ctx.t, query: Typ.t): Typ.t =>
  switch (Typ.term_of(whnf(ctx, query))) {
  | List(inner) => inner
  | _ => gap
  };

let mk_list = (inner: Typ.t): Typ.t => Typ.temp(List(inner));

let poly = (ctx: Ctx.t, query: Typ.t): (option(TPat.t), Typ.t) =>
  switch (Typ.term_of(whnf(ctx, query))) {
  | Poly(binder, body) => (Some(binder), body)
  | _ => (None, gap)
  };

let mk_poly = (binder: TPat.t, body: Typ.t): Typ.t =>
  Typ.temp(Poly(binder, body));

let tup_label = (ctx: Ctx.t, query: Typ.t): (option(string), Typ.t) =>
  switch (Typ.term_of(whnf(ctx, query))) {
  | TupLabel({term: Label(name), _}, inner) => (Some(name), inner)
  | _ => (None, query)
  };

let mk_tup_label = (name: string, inner: Typ.t): Typ.t =>
  Typ.temp(TupLabel(Typ.temp(Label(name)), inner));

let labelled = (ctx: Ctx.t, query: Typ.t, name: string): Typ.t => {
  let of_item = item =>
    switch (tup_label(ctx, item)) {
    | (Some(found), inner) when found == name => Some(inner)
    | _ => None
    };
  switch (Typ.term_of(whnf(ctx, query))) {
  | Prod(items) =>
    List.find_map(of_item, items) |> Option.value(~default=gap)
  | _ => of_item(query) |> Option.value(~default=gap)
  };
};

let sum = (ctx: Ctx.t, query: Typ.t): option(Typ.sum_map) =>
  switch (Typ.term_of(whnf(ctx, query))) {
  | Sum(variants) => Some(variants)
  | _ => None
  };

let variant = (ctx: Ctx.t, query: Typ.t, name: string): option(Typ.t) =>
  switch (sum(ctx, query)) {
  | None => None
  | Some(variants) =>
    List.find_map(
      fun
      | ConstructorMap.Variant(found, _, payload) when found == name =>
        Some(Option.value(~default=gap, payload))
      | _ => None,
      variants,
    )
  };

let note = (id: Id.t): Id.Set.t =>
  id == Id.invalid ? Id.Set.empty : Id.Set.singleton(id);

let same_former = (a: Typ.t, b: Typ.t): bool =>
  switch (Typ.term_of(a), Typ.term_of(b)) {
  | (List(_), List(_))
  | (Arrow(_), Arrow(_))
  | (TupLabel(_), TupLabel(_))
  | (TypParamAp(_), TypParamAp(_))
  | (ProdProjection(_), ProdProjection(_))
  | (ProdExtension(_), ProdExtension(_))
  | (Prod(_), Prod(_))
  | (TypTuple(_), TypTuple(_))
  | (Sum(_), Sum(_))
  | (Rec(_), Rec(_))
  | (Poly(_), Poly(_))
  | (TypFun(_), TypFun(_)) => true
  | (Label(x), Label(y)) => x == y
  | _ => false
  };

let rec formers_match = (query: Typ.t, supplied: Typ.t): bool => {
  let query = strip(query);
  let supplied = strip(supplied);
  is_gap(query)
  || !is_gap(supplied)
  && (
    switch (Typ.children(query), Typ.children(supplied)) {
    | ([], _) => true
    | (queries, supplies) =>
      same_former(query, supplied)
      && List.length(queries) == List.length(supplies)
      && List.for_all2(formers_match, queries, supplies)
    }
  );
};

let formers_supplied = (ctx: Ctx.t, query: Typ.t, supplied: Typ.t): bool =>
  formers_match(whnf(ctx, query), whnf(ctx, supplied));

let rec residual =
        (~seen=[], ctx: Ctx.t, query: Typ.t, supplied: Typ.t): Typ.t => {
  let named = (t: Typ.t) =>
    switch (Typ.term_of(strip(t))) {
    | Var(name) => Some(name)
    | _ => None
    };
  let pair =
    switch (named(query), named(supplied)) {
    | (Some(q), Some(s)) => Some((q, s))
    | _ => None
    };
  let seen =
    switch (pair) {
    | Some(p) => [p, ...seen]
    | None => seen
    };
  let residual = residual(~seen);
  if (is_gap(query)) {
    gap;
  } else if (switch (pair) {
             | Some(p) => List.mem(p, List.tl(seen))
             | None => false
             }) {
    gap;
  } else if (is_gap(supplied) || !Typ.is_consistent(ctx, query, supplied)) {
    query;
  } else {
    let flat = () => {
      let left = Typ.subtract_uncollapsed(ctx, query, supplied);
      !is_empty(left)
        ? left
        : formers_supplied(ctx, query, supplied)
            ? gap : is_gap(left) ? query : left;
    };
    let all_gap = List.for_all(is_gap);
    let head = (t: Typ.t) => {
      let w = whnf(ctx, t);
      is_gap(w) ? strip(t) : w;
    };
    switch (Typ.term_of(head(query)), Typ.term_of(head(supplied))) {
    | (List(q), List(s)) =>
      let r = residual(ctx, q, s);
      is_gap(r) ? gap : mk_list(r);
    | (Arrow(q1, q2), Arrow(s1, s2)) =>
      let rs = [residual(ctx, q1, s1), residual(ctx, q2, s2)];
      all_gap(rs)
        ? gap : Typ.temp(Arrow(List.nth(rs, 0), List.nth(rs, 1)));
    | (Rec(qp, qb), Rec(sp, sb))
        when TPat.tyvars_of(qp) == TPat.tyvars_of(sp) =>
      let r = residual(ctx, qb, sb);
      is_gap(r) ? gap : Typ.temp(Rec(qp, r));
    | (ProdExtension(q1, q2), ProdExtension(s1, s2)) =>
      let rs = [residual(ctx, q1, s1), residual(ctx, q2, s2)];
      all_gap(rs)
        ? gap : Typ.temp(ProdExtension(List.nth(rs, 0), List.nth(rs, 1)));
    | (TupLabel(ql, q), TupLabel(sl, s))
        when Typ.equal(strip(ql), strip(sl)) =>
      let r = residual(ctx, q, s);
      is_gap(r) ? gap : Typ.temp(TupLabel(ql, r));
    | (Prod(qs), Prod(ss)) when List.length(qs) == List.length(ss) =>
      let rs = List.map2(residual(ctx), qs, ss);
      all_gap(rs) ? gap : Typ.temp(Prod(rs));
    | (Sum(qs), Sum(ss)) when List.length(qs) == List.length(ss) =>
      let entry_supplied = (q: ConstructorMap.variant(Typ.t)) =>
        switch (q) {
        | BadEntry(_) => true
        | Variant(name, _, payload) =>
          List.exists(
            (s: ConstructorMap.variant(Typ.t)) =>
              switch (s, payload) {
              | (Variant(other, _, None), None) => other == name
              | (Variant(other, _, Some(sp)), Some(qp)) =>
                other == name
                && Typ.is_consistent(ctx, qp, sp)
                && is_gap(residual(ctx, qp, sp))
              | _ => false
              },
            ss,
          )
        };
      List.for_all(entry_supplied, qs) ? gap : flat();
    | _ => flat()
    };
  };
};

let supplies = (ctx: Ctx.t, query: Typ.t, supplied: Typ.t): bool =>
  is_gap(residual(ctx, query, supplied));

let overlap = (ctx: Ctx.t, query: Typ.t, supplied: Typ.t): Typ.t =>
  supplies(ctx, query, supplied) ? query : Typ.overlap(ctx, query, supplied);

let variant_id =
  fun
  | [id, ..._] => id
  | [] => Id.invalid;

let positional_variants = (a: Typ.t, b: Typ.t): bool => {
  let names = (t: Typ.t) =>
    switch (Typ.term_of(t)) {
    | Sum(variants) =>
      List.map(
        fun
        | ConstructorMap.Variant(name, _, _) => Some(name)
        | ConstructorMap.BadEntry(_) => None,
        variants,
      )
    | _ => []
    };
  let (left, right) = (names(a), names(b));
  let sorted = l => List.sort_uniq(compare, l);
  let named = List.filter_map(Fun.id);
  let holed = List.mem(None, left) || List.mem(None, right);
  let alignable_by_name =
    List.length(left) != List.length(right)
    && List.length(sorted(named(left))) == List.length(named(left))
    && List.for_all(n => List.mem(Some(n), right), named(left));
  left == right
  || holed
  && !alignable_by_name
  || !holed
  && (
    List.length(sorted(left)) != List.length(left)
    || sorted(left) != List.sort(compare, right)
  );
};

let rec omit_typ = (ctx: Ctx.t, query: Typ.t, ty: Typ.t): Id.Set.t => {
  let query = strip(query);
  let query =
    switch (Typ.term_of(query), Typ.term_of(ty)) {
    | (TypFun(_, _), TypFun(_, _)) => query
    | (TypFun(_, body), _) => body
    | _ => query
    };
  switch (Typ.term_of(ty)) {
  | Parens(inner)
  | Projector(_, inner) when !is_gap(query) => omit_typ(ctx, query, inner)
  | Parens(inner)
  | Projector(_, inner) =>
    Id.Set.union(note(Typ.rep_id(ty)), note(Typ.rep_id(inner)))
  | Sig(_) => omit_sig(ctx, query, Typ.slice_desugar_sig(ctx, ty))
  | TupLabel(label, value) =>
    let asked =
      switch (Typ.term_of(query)) {
      | TupLabel(_, inner) => inner
      | _ => query
      };
    let label_omitted =
      switch (Typ.term_of(label), Typ.term_of(query)) {
      | (Label(_), _) => Id.Set.empty
      | _ when is_gap(query) => note(Typ.rep_id(label))
      | (_, TupLabel({term: ExplicitNonlabel, _}, _)) =>
        note(Typ.rep_id(label))
      | (_, TupLabel(asked_label, _)) => omit_typ(ctx, asked_label, label)
      | _ => Id.Set.empty
      };
    Id.Set.union(
      label_omitted,
      is_gap(asked)
        ? note(Typ.rep_id(value)) : omit_typ(ctx, asked, value),
    );
  | ProdExtension(base, ext) when !is_gap(query) =>
    switch (Typ.term_of(query)) {
    | ProdExtension(asked_base, asked_ext) =>
      Id.Set.union(
        omit_typ(ctx, asked_base, base),
        omit_typ(ctx, asked_ext, ext),
      )
    | _ => Id.Set.empty
    }
  | Sum(variants) when !is_gap(query) && !positional_variants(query, ty) =>
    switch (Typ.term_of(query)) {
    | Sum(asked) =>
      let asked_payload = name =>
        List.find_map(
          fun
          | ConstructorMap.Variant(n, _, payload) when n == name =>
            Some(
              Option.value(~default=Typ.temp(Unknown(Internal)), payload),
            )
          | _ => None,
          asked,
        );
      List.fold_left(
        (acc, variant) =>
          Id.Set.union(
            acc,
            switch (variant) {
            | ConstructorMap.Variant(name, ann, payload) =>
              switch (asked_payload(name), payload) {
              | (Some(q), Some(p)) => omit_typ(ctx, q, p)
              | (Some(_), None) => Id.Set.empty
              | (None, Some(p)) =>
                Id.Set.union(
                  note(variant_id(ann.ids)),
                  note(Typ.rep_id(p)),
                )
              | (None, None) => note(variant_id(ann.ids))
              }
            | ConstructorMap.BadEntry(_) => Id.Set.empty
            },
          ),
        Id.Set.empty,
        variants,
      );
    | _ => Id.Set.empty
    }
  | _ when is_gap(query) => note(Typ.rep_id(ty))
  | _ =>
    switch (Typ.children(ty), Typ.children(query)) {
    | (kids, parts)
        when
          kids != []
          && same_former(ty, query)
          && List.length(kids) == List.length(parts) =>
      List.fold_left2(
        (acc, kid, part) => Id.Set.union(acc, omit_typ(ctx, part, kid)),
        Id.Set.empty,
        kids,
        parts,
      )
    | _ => Id.Set.empty
    }
  };
}

and omit_sig = (ctx: Ctx.t, query: Typ.t, desugared: Typ.t): Id.Set.t => {
  let item = (item: Typ.t): Id.Set.t =>
    switch (Typ.term_of(item)) {
    | TupLabel({term: Label(name), _}, value) =>
      let asked = labelled(ctx, query, name);
      is_gap(asked) ? note(Typ.rep_id(item)) : omit_typ(ctx, asked, value);
    | _ => Id.Set.empty
    };
  switch (Typ.term_of(desugared)) {
  | Prod(items) =>
    List.fold_left(
      (acc, part) => Id.Set.union(acc, item(part)),
      Id.Set.empty,
      items,
    )
  | _ => item(desugared)
  };
};

let omit_tpat = (query: Typ.t, binder: TPat.t): Id.Set.t =>
  is_empty(query) ? note(TPat.rep_id(binder)) : Id.Set.empty;
