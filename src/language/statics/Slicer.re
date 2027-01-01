/* Slicer values, their plumbing, and the query construction shared by the slicing in Statics rules. */

open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type side =
  | Syn
  | Ana;

type out = {
  kept: Id.Set.t,
  gamma: list((Id.t, Typ.t)),
};

type engine = {
  query: (Id.t, side, Typ.t) => out,
  demand: (Id.t, side, Typ.t) => unit,
  probed: Id.t => bool,
  named: (Typ.t, Typ.t) => Typ.t,
  annotation: (Typ.t, Typ.t) => out,
  split:
    (~case: Id.t, ~whole: Typ.t, list((Id.t, Typ.t)), Typ.t) => list(Typ.t),
};

type fn = (engine, Typ.t) => out;

type t = {
  syn: fn,
  ana_of: list((Id.t, fn)),
};

let gap: out = {
  kept: Id.Set.empty,
  gamma: [],
};

let is_gap = TypGap.is_gap;

let leaf = (id: Id.t, q: Typ.t): out =>
  is_gap(q)
    ? gap
    : {
      kept: Id.Set.singleton(id),
      gamma: [],
    };

let union = (outs: list(out)): out => {
  kept:
    List.fold(outs, ~init=Id.Set.empty, ~f=(k, o) =>
      Id.Set.union(k, o.kept)
    ),
  gamma: List.concat_map(outs, ~f=o => o.gamma),
};

let keep = (ids: list(Id.t), outs: list(out)): out => {
  let o = union(outs);
  {
    ...o,
    kept: Id.Set.union(Id.Set.of_list(ids), o.kept),
  };
};

let ask = (eng: engine, id: Id.t, side: side, q: Typ.t): out =>
  is_gap(q) ? gap : eng.query(id, side, q);

let with_kept = (ids: list(Id.t), s: t): t => {
  let wrap = (f: fn): fn =>
    (eng, q) => is_gap(q) ? gap : keep(ids, [f(eng, q)]);
  {
    syn: wrap(s.syn),
    ana_of: List.map(s.ana_of, ~f=((id, f)) => (id, wrap(f))),
  };
};

let keeping_for = (child: Id.t, evidence: engine => list(out), s: t): t => {
  ...s,
  ana_of:
    List.map(s.ana_of, ~f=((id, f)) =>
      Id.equal(id, child)
        ? (
          id,
          (eng, q) =>
            is_gap(q) ? gap : union([f(eng, q), ...evidence(eng)]),
        )
        : (id, f)
    ),
};

let demanded = (xs: list(Id.t), o: out): list(Typ.t) =>
  List.filter_map(o.gamma, ~f=((b, q)) =>
    List.mem(xs, b, ~equal=Id.equal) ? Some(q) : None
  );

let assumption = (x: Id.t, ~ctx: Ctx.t, o: out): Typ.t =>
  demanded([x], o)
  |> TypGap.slice_join_all(ctx)
  |> Option.value(~default=TypGap.gap);

let assumptions_apart = (xs: list(Id.t), ~ctx: Ctx.t, o: out): list(Typ.t) =>
  demanded(xs, o) |> List.fold(~init=[], ~f=TypGap.slice_join_into(ctx));

let discharge = (xs: list(Id.t), o: out): out => {
  ...o,
  gamma:
    List.filter(o.gamma, ~f=((b, _)) => !List.mem(xs, b, ~equal=Id.equal)),
};

let default = (id: Id.t): t => {
  syn: (_, q) => leaf(id, q),
  ana_of: [],
};

let opaque: t = {
  syn: (_, _) => gap,
  ana_of: [],
};

let ana_of = (s: t, child: Id.t): option(fn) =>
  List.Assoc.find(s.ana_of, child, ~equal=Id.equal);

let labels = (q: Typ.t): list(string) =>
  List.filter_map(TypGap.entries(q), ~f=TypGap.entry_name);

let part = (q: Typ.t, i: int): Typ.t =>
  is_gap(q)
    ? TypGap.gap : TypGap.at(q, [i]) |> Option.value(~default=TypGap.gap);

let slot = (q: Typ.t, i: int): TypGap.entry =>
  List.nth(TypGap.entries(q), i) |> Option.value(~default=TypGap.gap_entry);

let shaped = (ctx: Ctx.t, shape: Typ.t): Typ.t => {
  let s = TypGap.unparen(shape);
  switch (Typ.term_of(s)) {
  | ProdExtension(_)
  | ProdProjection(_)
  | TypParamAp(_) => TypGap.unparen(Typ.weak_head_normalize(ctx, s))
  | _ when List.is_empty(TypGap.children(s)) =>
    TypGap.unparen(Typ.weak_head_normalize(ctx, s))
  | _ => s
  };
};

let element = (ctx: Ctx.t, q: Typ.t): Typ.t =>
  is_gap(q) ? TypGap.gap : part(shaped(ctx, q), 0);

let wrap = (ctx: Ctx.t, shape: Typ.t, i: int, sub: Typ.t): Typ.t =>
  if (is_gap(sub)) {
    TypGap.gap;
  } else {
    let s = shaped(ctx, shape);
    if (Typ.is_syn_switch(s)) {
      sub;
    } else {
      List.length(TypGap.children(s)) <= i
        ? TypGap.gap : TypGap.rebuild(s, (j, _) => j == i ? sub : TypGap.gap);
    };
  };

let wrap_entry =
    (ctx: Ctx.t, shape: Typ.t, i: int, entry: TypGap.entry => TypGap.entry)
    : Typ.t => {
  let s = shaped(ctx, shape);
  List.length(TypGap.entries(s)) <= i
    ? TypGap.gap
    : TypGap.rebuild_entries(s, (j, e) =>
        j == i ? entry(e) : TypGap.gap_entry
      )
      |> TypGap.or_gap;
};

let wrap_slot = (ctx: Ctx.t, shape: Typ.t, i: int, sub: Typ.t): Typ.t => {
  let s = shaped(ctx, shape);
  let given_whole =
    switch (Typ.term_of(s)) {
    | Prod(_) => false
    | _ => i == 0
    };
  is_gap(sub)
    ? TypGap.gap
    : Typ.is_syn_switch(s) || given_whole
        ? sub : wrap_entry(ctx, shape, i, TypGap.with_value(_, sub));
};

let outermost = (ty: Typ.t): Typ.t =>
  is_gap(TypGap.known(ty))
    ? TypGap.gap
    : TypGap.rebuild_entries(
        TypGap.rebuild(TypGap.unparen(ty), (_, _) => TypGap.gap), (_, _) =>
        TypGap.gap_entry
      );

let closed_entry = (item: TypGap.entry): TypGap.entry =>
  Option.is_some(TypGap.written_label(item))
    ? TypGap.without_value(item)
    : TypGap.with_value(item, outermost(TupleEntry.value(item)));

let extension =
    (ctx: Ctx.t, ty1: Typ.t, ty2: Typ.t, q: Typ.t): option((Typ.t, Typ.t)) => {
  let s1 = Typ.strip_wrappers(Typ.weak_head_normalize(ctx, ty1));
  let s2 = Typ.strip_wrappers(Typ.weak_head_normalize(ctx, ty2));
  switch (Typ.term_of(s1), Typ.term_of(s2)) {
  | (Prod(es1), Prod(es2)) =>
    let placed = (first, es) =>
      List.mapi(es, ~f=(i, e) => TupleEntry.map(_ => (first, i), e));
    let sources =
      TupleEntry.extension(placed(true, es1), placed(false, es2))
      |> List.map(~f=TupleEntry.value);
    let named = List.exists(~f=e => Option.is_some(TypGap.written_label(e)));
    let unasked = (first: bool, item: TypGap.entry): TypGap.entry =>
      named(first ? es2 : es1) || first && !named(es1)
        ? closed_entry(item) : TypGap.gap_entry;
    let side = (first: bool, shape: Typ.t): Typ.t =>
      is_gap(q)
        ? TypGap.gap
        : TypGap.rebuild_entries(shape, (i, item) =>
            switch (
              List.findi(sources, ~f=(_, (f, j)) =>
                Bool.equal(f, first) && j == i
              )
            ) {
            | Some((k, _)) =>
              let qk = slot(q, k);
              TypGap.is_gap_entry(qk)
                ? unasked(first, item)
                : TypGap.with_value(item, TupleEntry.value(qk));
            | None => unasked(first, item)
            }
          );
    Some((side(true, s1), side(false, s2)));
  | _ => None
  };
};

let list_of = (sub: Typ.t): Typ.t =>
  is_gap(sub) ? TypGap.gap : Typ.temp(List(sub));

let rec laid_out_differently = (shape: Typ.t, q: Typ.t): bool => {
  let (names, asked) = (TypGap.entries(shape), TypGap.entries(q));
  let named_differently = (e1, e2) =>
    switch (TypGap.entry_name(e1), TypGap.entry_name(e2)) {
    | (Some(name1), Some(name2)) => !String.equal(name1, name2)
    | _ => false
    };
  let differs = (f, xs, ys) =>
    switch (List.exists2(xs, ys, ~f)) {
    | Ok(found) => found
    | Unequal_lengths => false
    };
  differs(named_differently, names, asked)
  || differs(
       laid_out_differently,
       TypGap.children(shape),
       TypGap.children(q),
     );
};

let within = (ctx: Ctx.t, ty: Typ.t, q: Typ.t): Typ.t =>
  if (is_gap(q)) {
    TypGap.gap;
  } else {
    let known = TypGap.known(ty);
    let shared = TypGap.slice_meet(ctx, q, known);
    let shared =
      !TypGap.leq(ctx, q, shared) && TypGap.leq(ctx, q, known) ? q : shared;
    laid_out_differently(known, shared)
      ? TypGap.slice_meet(ctx, known, shared) : shared;
  };

let rec both_quantify = (own: Typ.t, given: Typ.t): bool => {
  let own = TypGap.unparen(own);
  let given = TypGap.unparen(given);
  switch (Typ.term_of(own), Typ.term_of(given)) {
  | (Poly(_), Poly(_)) => true
  | _ =>
    switch (
      List.exists2(
        TypGap.children(own),
        TypGap.children(given),
        ~f=both_quantify,
      )
    ) {
    | Ok(found) => found
    | Unequal_lengths => false
    }
  };
};

let beyond = (ctx: Ctx.t, ty: Typ.t, q: Typ.t): Typ.t =>
  is_gap(q) ? TypGap.gap : TypGap.slice_diff(ctx, q, within(ctx, ty, q));

let is_unknown = (q: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(q))) {
  | Unknown(_) => true
  | _ => false
  };

let asks_only_unknowns = (ctx: Ctx.t, ty: Typ.t, q: Typ.t): bool => {
  let rec beyond = (ty, q): (bool, bool) =>
    if (is_gap(q)) {
      (false, true);
    } else if (TypGap.is_marker(q)) {
      (false, false);
    } else if (is_unknown(ty)) {
      (true, true);
    } else {
      let ty = TypGap.unparen(Typ.weak_head_normalize(ctx, ty));
      let q = TypGap.unparen(q);
      switch (Typ.term_of(ty), Typ.term_of(q)) {
      | (Prod(es), Prod(qs)) when List.length(es) == List.length(qs) =>
        List.map2_exn(es, qs, ~f=(e, q) =>
          beyond(TupleEntry.value(e), TupleEntry.value(q))
        )
        |> List.fold(~init=(false, true), ~f=((some, all), (s, a)) =>
             (some || s, all && a)
           )
      | _ => (false, false)
      };
    };
  let (some, all) = beyond(ty, q);
  some && all;
};

let rec only_shape = (t: Typ.t): bool =>
  is_unknown(t)
  || {
    let parts = TypGap.children(TypGap.unparen(t));
    !List.is_empty(parts) && List.for_all(parts, ~f=only_shape);
  };

let without_markers: Typ.t => Typ.t =
  Typ.map_term(
    ~f_typ=
      TypWalk.once((continue, t) =>
        TypGap.is_marker(t) ? TypGap.gap : continue(t)
      ),
  );

let given_by = (ctx: Ctx.t, ty: Typ.t, q: Typ.t): Typ.t => {
  let shared = within(ctx, ty, q);
  only_shape(shared) && !TypGap.leq(ctx, without_markers(q), shared)
    ? TypGap.gap : shared;
};

let written_parts: Typ.t => Typ.t = TypGap.known;

let covers = (ctx: Ctx.t, ty: Typ.t, q: Typ.t): bool =>
  !is_gap(q) && is_gap(beyond(ctx, ty, q));

let mine = (me: Id.t, outs: list(out)): out => keep([me], outs);

let labelled = (entry: TypGap.entry): bool =>
  Option.is_some(TypGap.written_label(entry));

let rec entries_relabelled =
        (ctx: Ctx.t, ~beside: Typ.t, whole: Typ.t, q: Typ.t): Typ.t =>
  if (is_gap(q)) {
    q;
  } else {
    let q = Typ.strip_wrappers(q);
    let whole = Typ.strip_wrappers(Typ.weak_head_normalize(ctx, whole));
    let beside = Typ.strip_wrappers(Typ.weak_head_normalize(ctx, beside));
    let found =
      switch (Typ.term_of(whole), Typ.term_of(beside), Typ.term_of(q)) {
      | (Prod(parts), Prod(given), Prod(asked))
          when
            List.length(parts) == List.length(given)
            && List.length(parts) == List.length(asked) =>
        TypGap.rebuild_entries(
          q,
          (i, sub) => {
            let part = List.nth_exn(parts, i);
            let across =
              Option.bind(TypGap.entry_name(part), ~f=name =>
                List.find(given, ~f=e =>
                  Option.exists(TypGap.entry_name(e), ~f=String.equal(name))
                )
              )
              |> Option.value(~default=List.nth_exn(given, i));
            let unknown = e =>
              !labelled(e) && is_unknown(TupleEntry.value(e));
            if (TypGap.is_gap_entry(sub) || unknown(part) || unknown(across)) {
              TypGap.gap_entry;
            } else if (!Bool.equal(labelled(part), labelled(sub))) {
              TypGap.gap_entry;
            } else if (Bool.equal(labelled(part), labelled(across))) {
              let inner =
                entries_relabelled(
                  ctx,
                  ~beside=TupleEntry.value(across),
                  TupleEntry.value(part),
                  TupleEntry.value(sub),
                );
              is_gap(inner)
                ? TypGap.gap_entry : TypGap.with_value(sub, inner);
            } else {
              sub;
            };
          },
        )
      | (Prod(_), _, _)
      | (_, Prod(_), _)
      | (_, _, Prod(_)) => TypGap.gap
      | _ =>
        let (parts, given) = (
          TypGap.children(whole),
          TypGap.children(beside),
        );
        let width = List.length(TypGap.children(q));
        List.length(parts) == width && List.length(given) == width
          ? TypGap.rebuild(
              q,
              (i, sub) => {
                let (part, across) = (
                  List.nth_exn(parts, i),
                  List.nth_exn(given, i),
                );
                is_unknown(part) || is_unknown(across)
                  ? TypGap.gap
                  : entries_relabelled(ctx, ~beside=across, part, sub);
              },
            )
          : TypGap.gap;
      };
    TypGap.or_gap(found);
  };

let outermost = (t: Typ.t): Typ.t =>
  switch (Typ.term_of(TypGap.unparen(t))) {
  | Rec(_)
  | Var(_) => t
  | Prod([_]) =>
    TypGap.rebuild_entries(TypGap.unparen(t), (_, e) =>
      TypGap.without_value(e)
    )
  | _ => TypGap.hollow(TypGap.unparen(t))
  };

let closing_entry = (entry: TypGap.entry): TypGap.entry =>
  Typ.is_closed(entry)
    ? TupleEntry.map(
        value =>
          switch (Typ.term_of(TypGap.unparen(value))) {
          | Unknown(_) => TypGap.kept_marker
          | _ => outermost(value)
          },
        entry,
      )
    : TypGap.gap_entry;

let unfold_application = (ctx: Ctx.t, t: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(Typ.strip_wrappers(t))) {
  | TypParamAp(_) => Typ.unfold_once(ctx, t)
  | _ => None
  };

let made = (me: Id.t): fn => (_, q) => is_gap(q) ? gap : mine(me, []);

let aligned = (shape: Typ.t, q: Typ.t): Typ.t => {
  let q = TypGap.unparen(q);
  switch (Typ.term_of(TypGap.unparen(shape)), Typ.term_of(q)) {
  | (Sum(vs), Sum(qvs)) =>
    let (_, rewrap) = Typ.unwrap(q);
    let entry = (k, v) =>
      switch (v) {
      | ConstructorMap.Variant(n, _, _) =>
        List.find(
          qvs,
          ~f=
            fun
            | ConstructorMap.Variant(m, _, _) => String.equal(n, m)
            | ConstructorMap.BadEntry(_) => false,
        )
      | ConstructorMap.BadEntry(_) =>
        switch (List.nth(qvs, k)) {
        | Some(ConstructorMap.BadEntry(_)) as qv => qv
        | _ => None
        }
      };
    let term: Typ.term =
      Sum(
        List.mapi(vs, ~f=(k, v) =>
          entry(k, v) |> Option.value(~default=TypGap.gap_row)
        ),
      );
    rewrap(term);
  | _ => q
  };
};

let unrolled = (ctx: Ctx.t, t: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(t)) {
  | Rec(_) =>
    Typ.unroll(ctx, t)
    |> Option.map(~f=TypGap.unparen)
    |> Option.filter(~f=t =>
         switch (Typ.term_of(t)) {
         | Rec(_) => false
         | _ => true
         }
       )
  | _ => None
  };

let rec occurrences =
        (
          ~ctx: Ctx.t,
          ~body_ctx: Ctx.t,
          binders: list(TyVar.t),
          body: Typ.t,
          q: Typ.t,
        )
        : (Typ.t, list((int, Typ.t))) =>
  if (is_gap(q)) {
    (TypGap.gap, []);
  } else if (List.for_all(Typ.free_vars(body), ~f=x =>
               !List.mem(binders, x, ~equal=TyVar.equal)
             )) {
    (q, []);
  } else {
    let body = TypGap.unparen(body);
    switch (Typ.term_of(body)) {
    | Var(a) when List.mem(binders, a, ~equal=TyVar.equal) =>
      let i = List.findi_exn(binders, ~f=(_, b) => TyVar.equal(a, b)) |> fst;
      (body, [(i, q)]);
    | _ =>
      let q = aligned(body, q);
      let bs = TypGap.children(body);
      let qs = TypGap.children(q);
      let cls = t => Typ.cls_of_term(Typ.term_of(t));
      if (!List.is_empty(bs)
          && List.length(bs) == List.length(qs)
          && Poly.equal(cls(body), cls(q))) {
        let bound = (t: Typ.t) =>
          switch (Typ.term_of(t)) {
          | TypAbs(tp, _)
          | Rec(tp, _)
          | Poly(tp, _) => Some(tp)
          | _ => None
          };
        let under = (ctx, t) =>
          Option.value_map(bound(t), ~default=ctx, ~f=Typ.bind_apart(ctx));
        let shadowed =
          Option.value_map(bound(body), ~default=[], ~f=TPat.tyvars_of);
        let binders =
          List.map(binders, ~f=b =>
            List.mem(shadowed, b, ~equal=TyVar.equal)
              ? TyVar.of_written("") : b
          );
        let parts =
          List.map2_exn(
            bs,
            qs,
            ~f=
              occurrences(
                ~ctx=under(ctx, q),
                ~body_ctx=under(body_ctx, body),
                binders,
              ),
          );
        let found = List.concat_map(parts, ~f=snd);
        (TypGap.rebuild(q, (j, _) => fst(List.nth_exn(parts, j))), found);
      } else {
        let body' = TypGap.unparen(Typ.weak_head_normalize(body_ctx, body));
        let q' = TypGap.unparen(Typ.weak_head_normalize(ctx, q));
        if (!Typ.fast_equal(body', body) || !Typ.fast_equal(q', q)) {
          occurrences(~ctx, ~body_ctx, binders, body', q');
        } else {
          switch (
            unfold_application(body_ctx, body'),
            unfold_application(ctx, q'),
          ) {
          | (Some(unfolded), None) =>
            occurrences(~ctx, ~body_ctx, binders, unfolded, q')
          | (None, Some(unfolded)) =>
            occurrences(~ctx, ~body_ctx, binders, body', unfolded)
          | _ =>
            switch (unrolled(body_ctx, body'), unrolled(ctx, q')) {
            | (Some(unrolled), None) =>
              occurrences(~ctx, ~body_ctx, binders, unrolled, q')
            | (None, Some(unrolled)) =>
              occurrences(~ctx, ~body_ctx, binders, body', unrolled)
            | _ => (q, [])
            }
          };
        };
      };
    };
  };

let instance =
    (ctx: Ctx.t, binders: list(TyVar.t), body: Typ.t, q: Typ.t)
    : (Typ.t, list(Typ.t)) => {
  let body_ctx =
    List.fold(binders, ~init=ctx, ~f=(ctx, name) =>
      Typ.bind_apart(ctx, TPat.temp(Var(name)))
    );
  let (q_body, found) = occurrences(~ctx, ~body_ctx, binders, body, q);
  (
    q_body,
    List.mapi(binders, ~f=(i, _) =>
      List.filter_map(found, ~f=((j, q)) => i == j ? Some(q) : None)
      |> TypGap.slice_join_all(ctx)
      |> Option.value(~default=TypGap.gap)
    ),
  );
};

type ctr = {
  name: string,
  head: option(TyVar.t),
};

let without_parens = (t: Typ.t): Typ.t =>
  Typ.map_term(~f_typ=(continue, t) => continue(TypGap.unparen(t)), t);

let refolded = (ctx: Ctx.t, name: TyVar.t, q: Typ.t): Typ.t =>
  switch (Ctx.lookup_alias(ctx, name)) {
  | Some(def) =>
    let def = without_parens(def);
    Typ.map_term(
      ~f_typ=
        (continue, t) =>
          switch (Typ.term_of(t)) {
          | TypParamAp(family, arg)
              when TypGap.equal(without_parens(family), def) =>
            Typ.temp(TypParamAp(Typ.temp(Var(name): Typ.term), arg))
          | _ => continue(t)
          },
      q,
    );
  | None => q
  };

let variant = (ctx: Ctx.t, whole: Typ.t, ctr: ctr, qa: Typ.t): Typ.t => {
  let qa =
    switch (ctr.head) {
    | Some(name) => refolded(ctx, name, qa)
    | None => qa
    };
  let rec into = (t: Typ.t): option(Typ.t) => {
    let t = TypGap.unparen(t);
    switch (Typ.term_of(t)) {
    | Rec(p, body) =>
      let (inner, abstracted) =
        switch (Typ.term_of(body)) {
        | TypAbs(_, inner) => (
            inner,
            (b => TypGap.rebuild(body, (_, _) => b)),
          )
        | _ => (body, Fn.id)
        };
      into(inner)
      |> Option.map(~f=applied => {
           let (b, qs) =
             instance(ctx, TPat.tyvars_of(p), body, abstracted(applied));
           if (List.for_all(qs, ~f=is_gap)) {
             applied;
           } else {
             let folded = TypGap.rebuild(t, (_, _) => b);
             TypGap.slice_join_all(ctx, [folded, ...qs])
             |> Option.value(~default=folded);
           };
         });
    | TypParamAp({ term: Rec(_), _ }, _) =>
      Option.bind(unfold_application(ctx, t), ~f=into)
    | Sum(variants) =>
      List.findi(variants, ~f=(_, v) =>
        switch (v) {
        | ConstructorMap.Variant(n, _, _) => String.equal(n, ctr.name)
        | ConstructorMap.BadEntry(_) => false
        }
      )
      |> Option.map(~f=((k, _)) =>
           TypGap.rebuild(t, (j, c) =>
             j == 2 * k ? c : j == 2 * k + 1 ? qa : TypGap.gap
           )
         )
    | _ => None
    };
  };
  let head = Typ.weak_head_normalize(ctx, whole);
  (
    switch (Typ.term_of(head)) {
    | TypAbs(_, body) => into(body)
    | _ => into(head)
    }
  )
  |> Option.value(~default=whole);
};

let sum_head = (ctx: Ctx.t, ana: Typ.t, ctr: ctr): Typ.t =>
  switch (Typ.term_of(TypGap.unparen(ana))) {
  | Var(_)
  | Sum(_)
  | ProdProjection(_)
  | TypParamAp(_) => variant(ctx, ana, ctr, TypGap.gap)
  | _ => TypGap.gap
  };

let body_under = (tp: TPat.t, q: Typ.t): Typ.t =>
  switch (Typ.term_of(TypGap.unparen(q))) {
  | Poly(tp', body) =>
    let (own, given) = (TPat.binders_of(tp), TPat.binders_of(tp'));
    let named =
      List.zip(own, given)
      |> (
        fun
        | List.Or_unequal_lengths.Ok(pairs) => pairs
        | Unequal_lengths => []
      )
      |> List.filter_map(~f=((own, given)) =>
           switch (TPat.tyvar_of_utpat(own), TPat.tyvar_of_utpat(given)) {
           | (Some(x), Some(y)) when !TyVar.equal(x, y) =>
             Some(((Var(x): Typ.term) |> Typ.temp, given))
           | _ => None
           }
         );
    List.is_empty(named)
      ? body
      : Typ.subst_many(
          List.map(named, ~f=fst),
          List.map(named, ~f=snd),
          body,
        );
  | _ => part(q, 0)
  };

let up = (me: Id.t, f: Typ.t => Typ.t): fn =>
  (eng, q) => mine(me, [ask(eng, me, Ana, f(q))]);

let pass = (me: Id.t, child: Id.t): t => {
  syn: (eng, q) => mine(me, [ask(eng, child, Syn, q)]),
  ana_of: [(child, up(me, q => q))],
};

let claim_only = (entry: TypGap.entry): TypGap.entry =>
  labelled(entry) ? TypGap.without_value(entry) : closing_entry(entry);

let claims_no_place = (entry: TypGap.entry): bool =>
  switch (Typ.label_claim(entry)) {
  | Open => true
  | Closed
  | Written(_) => false
  };

let meeting_at =
    (i: int, xs: list(TypGap.entry), ys: list(TypGap.entry)): list(int) => {
  let meet = beside => {
    let claims =
      List.mapi(_, ~f=(j, entry) =>
        (
          j == i || List.mem(beside, j, ~equal=Int.equal)
            ? Typ.label_claim(entry) : TupleEntry.Open,
          j,
        )
      );
    let lands = (places, entries) =>
      TupleEntry.arrange(
        ~place=fst,
        ~entry=fst,
        claims(places),
        claims(entries),
      )
      |> List.nth(_, i)
      |> Option.exists(~f=((_, j)) => j == i);
    lands(xs, ys) && lands(ys, xs);
  };
  let others = List.filter(List.range(0, List.length(xs)), ~f=j => j != i);
  meet([])
    ? []
    : List.fold(
        others,
        ~init=others,
        ~f=(beside, j) => {
          let without = List.filter(beside, ~f=k => k != j);
          meet(without) ? without : beside;
        },
      );
};

let rec conflict_evidence = (ctx: Ctx.t, ana: Typ.t, syn: Typ.t): Typ.t => {
  let reduced = ty => {
    let ty = TypGap.unparen(ty);
    switch (Typ.term_of(ty)) {
    | ProdExtension(_) => TypGap.unparen(Typ.weak_head_normalize(ctx, ty))
    | _ => ty
    };
  };
  let (a, b) = (reduced(ana), reduced(syn));
  let only = (i, parts, others) =>
    TypGap.rebuild(b, (j, _) =>
      j == i
        ? conflict_evidence(
            ctx,
            List.nth_exn(parts, i),
            List.nth_exn(others, i),
          )
        : TypGap.gap
    );
  switch (Typ.term_of(a), Typ.term_of(b)) {
  | (Prod(expected), Prod(given))
      when List.length(expected) == List.length(given) =>
    let (order, expected) =
      TupleEntry.arrange(
        ~place=Typ.label_claim,
        ~entry=((_, entry)) => Typ.label_claim(entry),
        given,
        List.mapi(expected, ~f=(i, entry) => (i, entry)),
      )
      |> List.unzip;
    let reordered = List.existsi(order, ~f=(i, k) => i != k);
    let agree = (x, y) =>
      Typ.may_line_up(x, y)
      && Typ.is_consistent(ctx, TupleEntry.value(x), TupleEntry.value(y));
    switch (
      List.findi(List.zip_exn(expected, given), ~f=(_, (x, y)) =>
        !agree(x, y)
      )
    ) {
    | None => b
    | Some((i, (x, y))) =>
      let evidence =
        if (Typ.may_line_up(x, y)) {
          TypGap.with_value(
            y,
            conflict_evidence(
              ctx,
              TupleEntry.value(x),
              TupleEntry.value(y),
            ),
          );
        } else {
          claim_only(y);
        };
      let beside =
        Typ.may_line_up(x, y) ? [] : meeting_at(i, expected, given);
      TypGap.rebuild_entries(b, (j, entry) =>
        j == i
          ? evidence
          : (List.mem(beside, j, ~equal=Int.equal) || reordered)
            && !claims_no_place(entry)
              ? claim_only(entry) : TypGap.gap_entry
      );
    };
  | (Arrow(a1, a2), Arrow(b1, b2)) =>
    if (!Typ.is_consistent(ctx, a1, b1)) {
      only(0, [a1, a2], [b1, b2]);
    } else if (!Typ.is_consistent(ctx, a2, b2)) {
      only(1, [a1, a2], [b1, b2]);
    } else {
      b;
    }
  | (List(x), List(y)) =>
    Typ.is_consistent(ctx, x, y) ? b : only(0, [x], [y])
  | _ when List.is_empty(TypGap.children(b)) => b
  | (Prod(_), _) => outermost(b)
  | _ => TypGap.hollow(b)
  };
};

let members_annotated = (ctx: Ctx.t, head: Typ.t, own: Typ.t): bool =>
  switch (Typ.term_of(head)) {
  | Prod([_, _, ..._] as entries) =>
    List.for_all(entries, ~f=labelled)
    && covers(ctx, head, written_parts(own))
  | _ => false
  };

let conflicting_pair =
    (ctx: Ctx.t, arms: list((Id.t, Typ.t)))
    : option(((Id.t, Typ.t, Typ.t), (Id.t, Typ.t, Typ.t))) => {
  let alike = (a, b) =>
    Poly.equal(
      Typ.cls_of_term(Typ.term_of(TypGap.unparen(a))),
      Typ.cls_of_term(Typ.term_of(TypGap.unparen(b))),
    );
  let evidence = (a, b) =>
    alike(a, b) ? conflict_evidence(ctx, a, b) : outermost(b);
  let rec go =
    fun
    | [] => None
    | [(i, a), ...rest] =>
      switch (List.find(rest, ~f=((_, b)) => !Typ.is_consistent(ctx, a, b))) {
      | Some((j, b)) =>
        Some(((i, a, evidence(b, a)), (j, b, evidence(a, b))))
      | None => go(rest)
      };
  go(arms);
};

let first_conflict =
    (ctx: Ctx.t, arms: list((Id.t, Typ.t))): list((Id.t, Typ.t)) =>
  switch (conflicting_pair(ctx, arms)) {
  | None => []
  | Some((a, b)) =>
    let kept = List.map(~f=((id, _, evidence)) => (id, evidence));
    let labelled =
      List.filter([a, b], ~f=((_, t, _)) => List.length(labels(t)) == 1);
    List.length(labelled) == 1 ? kept(labelled) : kept([a, b]);
  };

let not_lone = (x: Var.t, ~names: list(TypGap.entry), q: Typ.t): Typ.t => {
  let is_x = e => Option.exists(TypGap.entry_name(e), ~f=String.equal(x));
  let other =
    List.findi(names, ~f=(_, name) => labelled(name) && !is_x(name));
  switch (other) {
  | Some((i, name)) when List.exists(TypGap.entries(q), ~f=is_x) =>
    TypGap.rebuild_entries(q, (j, sub) =>
      i == j && TypGap.is_gap_entry(sub) ? name : sub
    )
  | _ => q
  };
};

let rec matched_width = (p: Pat.t, ~named: Typ.t, q: Typ.t): Typ.t => {
  let q' = TypGap.unparen(q);
  let names = TypGap.children(named);
  let at = (i, sub, f) =>
    Option.value_map(List.nth(names, i), ~default=sub, ~f);
  switch (Pat.term_of(p), Typ.term_of(q')) {
  | (Parens(p), _) => matched_width(p, ~named, q)
  | (Asc(p, ann), _) =>
    switch (Pat.term_of(Pat.strip_wrappers(p))) {
    | Var(_) => is_unknown(ann) ? q : named
    | _ => matched_width(p, ~named, q)
    }
  | (Var(x), Prod(_)) => not_lone(x, ~names=TypGap.entries(named), q')
  | (Tuple(ps), Prod(_)) =>
    let names = TypGap.entries(named);
    let binder = (i, sub: TypGap.entry) =>
      switch (
        List.find(ps, ~f=p =>
          Option.is_some(TypGap.entry_name(sub))
          && Option.equal(
               String.equal,
               TupleEntry.known_label_name(p),
               TypGap.entry_name(sub),
             )
        )
      ) {
      | Some(p) => Some(p)
      | None => List.nth(ps, i)
      };
    TypGap.rebuild_entries(q', (i, sub) =>
      switch (List.nth(names, i), binder(i, sub)) {
      | (None, _) => sub
      | (Some(name), _) when TypGap.is_gap_entry(sub) => name
      | (Some(_), None) => sub
      | (Some(name), Some(p)) =>
        TypGap.with_value(
          sub,
          matched_width(
            TupleEntry.value(p),
            ~named=TupleEntry.value(name),
            TupleEntry.value(sub),
          ),
        )
      }
    );
  | (ListLit(ps), List(_)) =>
    TypGap.rebuild(q', (i, sub) =>
      at(i, sub, name =>
        List.fold(ps, ~init=sub, ~f=(sub, p) =>
          matched_width(p, ~named=name, sub)
        )
      )
    )
  | (Cons(p, rest), List(_)) =>
    let q =
      TypGap.rebuild(q', (i, sub) =>
        at(i, sub, name => matched_width(p, ~named=name, sub))
      );
    matched_width(rest, ~named, q);
  | _ => q
  };
};

let rec inferred_part = (ana: Typ.t, given: Typ.t, q: Typ.t): Typ.t => {
  let ana = TypGap.unparen(ana);
  let given = TypGap.unparen(given);
  let (parts, givens) = (TypGap.children(ana), TypGap.children(given));
  let width = List.length(TypGap.children(q));
  switch (Typ.term_of(ana), Typ.term_of(given), Typ.term_of(q)) {
  | _ when is_gap(q) => q
  | (Unknown(SynSwitch), _, _) => q
  | (Poly(_), Poly(_), _) =>
    TypWalk.somewhere(Typ.is_syn_switch, ana) ? q : TypGap.gap
  | (Prod(parts), Prod(givens), Prod(asked))
      when
        List.length(parts) == List.length(asked)
        && List.length(givens) == List.length(asked) =>
    TypGap.rebuild_entries(
      q,
      (i, sub) => {
        let value =
          inferred_part(
            TupleEntry.value(List.nth_exn(parts, i)),
            TupleEntry.value(List.nth_exn(givens, i)),
            TupleEntry.value(sub),
          );
        is_gap(value) ? TypGap.gap_entry : TypGap.with_value(sub, value);
      },
    )
    |> TypGap.or_gap
  | _ when List.length(parts) == width && List.length(givens) == width =>
    TypGap.rebuild(q, (i, sub) =>
      inferred_part(List.nth_exn(parts, i), List.nth_exn(givens, i), sub)
    )
    |> TypGap.or_gap
  | _ => TypGap.gap
  };
};

let when_inherited = (me: Id.t, decided: fn, s: t): t => {
  let deciding = (f: fn): fn =>
    (eng, q) => {
      let inherits = ref(false);
      let o =
        f(
          {
            ...eng,
            query: (i, side, q') => {
              if (Id.equal(i, me) && equal_side(side, Ana)) {
                inherits := true;
              };
              eng.query(i, side, q');
            },
          },
          q,
        );
      inherits^ ? union([o, decided(eng, q)]) : o;
    };
  let own = Option.value(ana_of(s, me), ~default=(_, _) => gap);
  {
    ...s,
    ana_of: [
      (me, own),
      ...List.filter(s.ana_of, ~f=((c, _)) => !Id.equal(c, me))
         |> List.map(~f=((c, f)) => (c, deciding(f))),
    ],
  };
};

let split =
    (eng, ~case: Id.t, ~whole: Typ.t, arms: list((Id.t, Typ.t)), q: Typ.t)
    : list(out) =>
  if (is_gap(q)) {
    [];
  } else {
    let qs = eng.split(~case, ~whole, arms, q);
    List.map2_exn(arms, qs, ~f=((id, _), q) => ask(eng, id, Syn, q));
  };

let label_index =
    (ctx: Ctx.t, ana: Typ.t, i: int, label: option(string)): int =>
  Option.bind(label, ~f=l =>
    List.findi(TypGap.entries(shaped(ctx, ana)), ~f=(_, e) =>
      Option.exists(TypGap.entry_name(e), ~f=String.equal(l))
    )
  )
  |> Option.value_map(~default=i, ~f=fst);

let only_name = (entry: TypGap.entry): bool =>
  labelled(entry) && is_gap(TupleEntry.value(entry));

type written_entry = TupleEntry.t(Id.t);

let exp_entry: TupleEntry.t(Exp.t) => written_entry =
  TupleEntry.map(Exp.rep_id);
let pat_entry: TupleEntry.t(Pat.t) => written_entry =
  TupleEntry.map(Pat.rep_id);

let label_marks = (entry: TupleEntry.t('e)): list(Id.t) =>
  switch (entry) {
  | Labeled(eq, label, _) => eq.ids @ [Label.rep_id(label)]
  | Unlabeled(_) => []
  };

let slots_by =
    (
      ~claim: TupleEntry.t('e) => TupleEntry.claim,
      ctx: Ctx.t,
      ana: Typ.t,
      written: list(TupleEntry.t('e)),
    )
    : list(int) => {
  let expected = TypGap.entries(shaped(ctx, ana));
  List.length(expected) == List.length(written)
    ? TupleEntry.arrange(
        ~place=Typ.label_claim,
        ~entry=fst,
        expected,
        List.mapi(written, ~f=(i, e) => (claim(e), i)),
      )
      |> List.map(~f=snd)
    : [];
};

let slots =
    (ctx: Ctx.t, ana: Typ.t, written: list(TupleEntry.t('e))): list(int) =>
  slots_by(~claim=TupleEntry.term_claim, ctx, ana, written);

let written_at = (order: list(int), slot: int): option(int) =>
  List.nth(order, slot);

let moved =
    (ctx: Ctx.t, ana: Typ.t, written: list(written_entry), slot: int): bool =>
  Option.exists(written_at(slots(ctx, ana, written), slot), ~f=at =>
    at != slot
  );

let labels_placing =
    (ctx: Ctx.t, ana: Typ.t, written: list(written_entry), slot: int)
    : list((int, list(Id.t))) => {
  let expected = TypGap.entries(shaped(ctx, ana));
  let order = slots(ctx, ana, written);
  let slot_of = at =>
    List.findi(order, ~f=(_, k) => k == at)
    |> Option.value_map(~default=at, ~f=fst);
  let past_names = (k, entry) => {
    let to_ = slot_of(k);
    List.filter_mapi(expected, ~f=(j, e) =>
      labelled(e) && (k < to_ ? k <= j && j < to_ : to_ < j && j <= k)
        ? Some((j, label_marks(entry))) : None
    );
  };
  switch (written_at(order, slot)) {
  | Some(at) when at != slot =>
    let own = List.nth_exn(written, at);
    Option.is_some(TupleEntry.known_label_name(own))
      ? []
      : TupleEntry.is_explicit_nonlabel(own)
          ? past_names(at, own)
          : List.concat_mapi(
              written,
              ~f=(k, entry) => {
                let to_ = slot_of(k);
                let passes =
                  at < slot ? k > at && to_ < slot : k < at && to_ > slot;
                let named =
                  Option.is_some(TupleEntry.known_label_name(entry));
                passes && named
                  ? [(to_, label_marks(entry))]
                  : passes && TupleEntry.is_explicit_nonlabel(entry)
                      ? past_names(k, entry) : [];
              },
            )
            |> List.take(_, Int.abs(slot - at));
  | _ => []
  };
};

type placing =
  | PlaceLabel(int)
  | PlaceShape(int)
  | EntryLabel(int);

let placing_evidence =
    (
      ctx: Ctx.t,
      ana: Typ.t,
      ~claim: TupleEntry.t('e) => TupleEntry.claim,
      written: list(TupleEntry.t('e)),
      slot: int,
    )
    : list(placing) => {
  let expected = TypGap.entries(shaped(ctx, ana));
  let order = slots_by(~claim, ctx, ana, written);
  let at = Option.value(written_at(order, slot), ~default=slot);
  let has = (pieces, piece) => List.mem(pieces, piece, ~equal=Poly.equal);
  let place = (pieces, j, e) =>
    has(pieces, PlaceLabel(j)) || has(pieces, PlaceShape(j))
      ? Typ.label_claim(e)
      : j == slot
          ? Typ.label_claim(Unlabeled(TupleEntry.value(e)))
          : TupleEntry.Open;
  let entry = (pieces, k, e) =>
    k == at || has(pieces, EntryLabel(k)) ? claim(e) : TupleEntry.Open;
  let lands = pieces =>
    List.nth(
      TupleEntry.arrange(
        ~place=Fn.id,
        ~entry=fst,
        List.mapi(expected, ~f=place(pieces)),
        List.mapi(written, ~f=(k, e) => (entry(pieces, k, e), k)),
      ),
      slot,
    )
    |> Option.exists(~f=((_, k)) => k == at);
  let entry_labels =
    List.filter_mapi(written, ~f=(k, e) =>
      k != at && !List.is_empty(label_marks(e))
        ? Some(EntryLabel(k)) : None
    );
  let places =
    List.filter_mapi(expected, ~f=(j, e) =>
      j == slot
        ? None
        : labelled(e)
            ? Some(PlaceLabel(j))
            : Typ.is_closed(e) ? Some(PlaceShape(j)) : None
    );
  let own =
    List.nth(expected, slot) |> Option.exists(~f=labelled)
      ? [PlaceLabel(slot)] : [];
  let all = entry_labels @ places @ own;
  if (List.length(expected) != List.length(written) || lands([])) {
    [];
  } else {
    let needed =
      List.fold(
        all,
        ~init=all,
        ~f=(pieces, piece) => {
          let without =
            List.filter(pieces, ~f=other => !Poly.equal(piece, other));
          lands(without) ? without : pieces;
        },
      );
    List.for_all(all, ~f=piece => lands([piece, ...needed])) ? needed : all;
  };
};

let kept_marker = TypGap.kept_marker;
let is_marker = TypGap.is_marker;

let rec label_evidence = (ctx: Ctx.t, ty: Typ.t): option(Typ.t) => {
  let s = Typ.strip_wrappers(Typ.weak_head_normalize(ctx, ty));
  let closed_entry = entry =>
    closed_entry(TupleEntry.map(Typ.weak_head_normalize(ctx), entry));
  let inner = () => {
    let parts = TypGap.children(s);
    List.find_mapi(parts, ~f=(i, part) =>
      label_evidence(ctx, part) |> Option.map(~f=found => (i, found))
    )
    |> Option.map(~f=((i, found)) =>
         TypGap.rebuild(s, (j, _) => i == j ? found : TypGap.gap)
       );
  };
  let closed = {
    let entries = TypGap.entries(s);
    let plain = entry =>
      labelled(entry)
      || (
        switch (Typ.term_of(TypGap.unparen(TupleEntry.value(entry)))) {
        | Var(_) => false
        | _ => true
        }
      );
    let first = f =>
      List.findi(entries, ~f=(_, entry) =>
        f(entry) && !Typ.is_open_entry(entry)
      );
    let informative = entry => !TypGap.is_gap_entry(closed_entry(entry));
    [entry => plain(entry) && informative(entry), informative, _ => true]
    |> List.find_map(~f=first);
  };
  switch (closed) {
  | Some((i, _)) =>
    Some(
      TypGap.rebuild_entries(s, (j, entry) =>
        if (i != j) {
          TypGap.gap_entry;
        } else if (TypGap.is_gap_entry(closed_entry(entry))) {
          TypGap.is_gap_entry(TupleEntry.map(TypGap.known, entry))
            ? TypGap.with_value(entry, kept_marker) : entry;
        } else {
          closed_entry(entry);
        }
      ),
    )
  | None => inner()
  };
};

let rec family = (t: Typ.t): (list(TyVar.t), Typ.t) => {
  let t = TypGap.unparen(t);
  switch (Typ.term_of(t)) {
  | Rec(_, body) => family(body)
  | TypAbs(p, body) =>
    let (ps, sum) = family(body);
    (TPat.tyvars_of(p) @ ps, sum);
  | _ => ([], t)
  };
};

let rec family_named =
        (ctx: Ctx.t, name: TyVar.t): option((list(TyVar.t), Typ.t)) =>
  Option.bind(Ctx.lookup_alias(ctx, name), ~f=alias =>
    switch (Typ.term_of(TypGap.unparen(alias))) {
    | Var(source) when !TyVar.equal(source, name) =>
      family_named(ctx, source)
    | _ => Some(family(alias))
    }
  );

let instance_demand = (ctx: Ctx.t, name: TyVar.t, q: Typ.t): option(Typ.t) => {
  let params =
    Option.value_map(family_named(ctx, name), ~default=[], ~f=fst);
  let own = (t: Typ.t) =>
    switch (Typ.term_of(TypGap.unparen(t))) {
    | TypParamAp({ term: Var(x), _ }, _) => TyVar.equal(x, name)
    | _ => false
    };
  let q = TypGap.unparen(q);
  if (List.is_empty(params)) {
    None;
  } else {
    switch (Typ.term_of(q)) {
    | TypParamAp(_) when own(q) => Some(q)
    | Arrow(qa, qr) when is_gap(qa) && own(qr) => Some(TypGap.unparen(qr))
    | Arrow(qa, qr) when is_gap(qa) && is_gap(qr) =>
      let unread =
        switch (params) {
        | [_] => TypGap.gap
        | _ => Typ.temp(TypTuple(List.map(params, ~f=_ => TypGap.gap)))
        };
      Some(Typ.temp(TypParamAp(Typ.temp(Var(name): Typ.term), unread)));
    | _ => None
    };
  };
};

let is_sum = (t: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(t))) {
  | Sum(_) => true
  | _ => false
  };

let argument = (ctr: ctr, sum: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(sum)) {
  | Sum(variants) =>
    List.find_map(
      variants,
      ~f=
        fun
        | ConstructorMap.Variant(c, _, arg) when String.equal(c, ctr.name) => arg
        | _ => None,
    )
  | _ => None
  };

let reads_no_parameter = (ctx: Ctx.t, ctr: ctr, name: TyVar.t, q: Typ.t): bool =>
  switch (family_named(ctx, name)) {
  | Some((params, sum)) when !List.is_empty(params) =>
    let reads = (body, q) =>
      !
        List.for_all(
          snd(instance(ctx, params, body, TypGap.known(q))),
          ~f=is_gap,
        );
    switch (Typ.term_of(TypGap.unparen(q))) {
    | Arrow(qa, qr) =>
      is_gap(qr)
      && Option.exists(argument(ctr, sum), ~f=arg => !reads(arg, qa))
      || is_gap(qa)
      && is_sum(qr)
      && !reads(sum, TypGap.unparen(qr))
    | _ => is_sum(q) && !reads(sum, TypGap.unparen(q))
    };
  | _ => false
  };

let whole_family = (ctx: Ctx.t, ctr: ctr, name: TyVar.t, q: Typ.t): Typ.t => {
  let whole: Typ.t = Typ.temp(Var(name));
  let q = refolded(ctx, name, q);
  let (qa, qr) =
    switch (Typ.term_of(TypGap.unparen(q))) {
    | Arrow(qa, qr) => (qa, qr)
    | _ => (TypGap.gap, q)
    };
  switch (family_named(ctx, name), Typ.term_of(TypGap.unparen(qr))) {
  | (
      Some((params, sum)),
      Unknown(_) | Sum(_) | TypParamAp({ term: Var(_) | Rec(_), _ }, _),
    )
      when !List.is_empty(params) =>
    let in_result =
      switch (Typ.term_of(TypGap.unparen(qr))) {
      | TypParamAp(_, arg) =>
        switch (Typ.term_of(TypGap.unparen(arg))) {
        | TypTuple(ts) when List.length(ts) == List.length(params) => ts
        | _ when List.length(params) == 1 => [arg]
        | _ => List.map(params, ~f=_ => whole)
        }
      | Sum(_) => snd(instance(ctx, params, sum, qr))
      | _ => List.map(params, ~f=_ => TypGap.gap)
      };
    let in_argument =
      switch (argument(ctr, sum)) {
      | Some(arg) when !is_gap(qa) => snd(instance(ctx, params, arg, qa))
      | _ => List.map(params, ~f=_ => TypGap.gap)
      };
    let read =
      List.map2_exn(in_result, in_argument, ~f=(a, b) =>
        is_unknown(a) && is_unknown(b) ? TypGap.gap : whole
      );
    if (List.for_all(read, ~f=a => !is_gap(a))) {
      whole;
    } else {
      let args =
        switch (read) {
        | [a] => a
        | _ => Typ.temp(TypTuple(read))
        };
      Typ.temp(TypParamAp(whole, args));
    };
  | _ => whole
  };
};

let rec reads_no_argument = (ctx: Ctx.t, ctr: ctr, q: Typ.t): bool =>
  switch (ctr.head, Typ.term_of(TypGap.unparen(q))) {
  | (Some(_), Arrow(qa, qr)) when !is_gap(qa) && !is_gap(qr) =>
    let reads_none = half => reads_no_argument(ctx, ctr, Typ.temp(half));
    reads_none(Arrow(qa, TypGap.gap)) && reads_none(Arrow(TypGap.gap, qr));
  | (Some(name), _) =>
    switch (Option.map(instance_demand(ctx, name, q), ~f=Typ.term_of)) {
    | Some(TypParamAp(_, arg)) =>
      is_gap(arg)
      || (
        switch (Typ.term_of(TypGap.unparen(arg))) {
        | TypTuple(ts) => List.for_all(ts, ~f=is_gap)
        | _ => false
        }
      )
    | _ => reads_no_parameter(ctx, ctr, name, q)
    }
  | (None, _) => false
  };

let rec applies_type = (t: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(t))) {
  | TypParamAp(_) => true
  | _ => List.exists(TypGap.children(TypGap.unparen(t)), ~f=applies_type)
  };

let rec alias_named = (ctx: Ctx.t, t: Typ.t): option(TyVar.t) => {
  let t = TypGap.unparen(t);
  switch (Typ.term_of(t)) {
  | Var(name) => Option.map(Ctx.lookup_alias(ctx, name), ~f=_ => name)
  | ProdProjection(product, label) =>
    let product = Typ.weak_head_normalize(ctx, product);
    switch (Typ.term_of(TypGap.unparen(product)), Label.name(label)) {
    | (Prod(entries), Some(label)) =>
      Typ.project_type(entries, label) |> Option.bind(~f=alias_named(ctx))
    | _ => None
    };
  | _ => None
  };
};

let rec declared_by = (ctx: Ctx.t, name: TyVar.t): TyVar.t =>
  switch (Ctx.lookup_alias(ctx, name) |> Option.bind(~f=alias_named(ctx))) {
  | Some(source) => declared_by(ctx, source)
  | None => name
  };

let rec under_name = (from: TyVar.t, into: TyVar.t, t: Typ.t): Typ.t =>
  switch (Typ.term_of(TypGap.unparen(t))) {
  | Var(x) when TyVar.equal(x, from) => Typ.temp(Var(into): Typ.term)
  | TypParamAp(_)
  | Arrow(_) =>
    TypGap.rebuild(TypGap.unparen(t), (_, part) =>
      under_name(from, into, part)
    )
  | _ => t
  };

let declared = (ctx: Ctx.t, ctr: ctr, q: Typ.t): list((Id.t, Typ.t)) => {
  let named =
    Option.map(ctr.head, ~f=name => (name, declared_by(ctx, name)));
  let ctr = {
    ...ctr,
    head: Option.map(named, ~f=snd),
  };
  let q =
    Option.value_map(named, ~default=q, ~f=((from, into)) =>
      TyVar.equal(from, into) ? q : under_name(from, into, q)
    );
  switch (ctr.head) {
  | Some(name) =>
    switch (Ctx.lookup_tvar_id(ctx, name)) {
    | Some(id) =>
      let q = TypGap.unparen(q);
      let recursive =
        switch (Option.map(Ctx.lookup_alias(ctx, name), ~f=Typ.term_of)) {
        | Some(Rec(_)) => true
        | _ => false
        };
      let demand =
        switch (Typ.term_of(q), instance_demand(ctx, name, q)) {
        | (Arrow(qa, qr), _) when is_gap(qa) && is_gap(qr) =>
          variant(ctx, Typ.temp(Var(name)), ctr, TypGap.gap)
        | (_, Some(demand)) when !recursive => demand
        | (Arrow(qa, qr), _) =>
          if (recursive && applies_type(q)) {
            whole_family(ctx, ctr, name, q);
          } else {
            let v = variant(ctx, Typ.temp(Var(name)), ctr, qa);
            TypGap.slice_join(ctx, v, qr) |> Option.value(~default=v);
          }
        | (Var(_) | TypParamAp(_) | Poly(_), _) =>
          whole_family(ctx, ctr, name, q)
        | _ =>
          let v = variant(ctx, Typ.temp(Var(name)), ctr, TypGap.gap);
          TypGap.slice_join(ctx, v, q) |> Option.value(~default=v);
        };
      [(id, demand)];
    | None => []
    }
  | None => []
  };
};

let instantiated =
    (ctx: Ctx.t, binders: list(TyVar.t), body: Typ.t, ana: Typ.t, q: Typ.t)
    : Typ.t => {
  let qs = snd(instance(ctx, binders, body, q));
  let rec into = (t: Typ.t): Typ.t => {
    let t = TypGap.unparen(t);
    switch (Typ.term_of(t)) {
    | Arrow(_, r) => Typ.temp(Arrow(TypGap.gap, into(r)))
    | TypParamAp(f, a) =>
      let a = TypGap.unparen(a);
      let a' =
        switch (Typ.term_of(a), qs) {
        | (TypTuple(ts), _) when List.length(ts) == List.length(qs) =>
          TypGap.rebuild(a, (i, _) => List.nth_exn(qs, i))
        | (_, [qa]) => qa
        | _ => TypGap.known(a)
        };
      Typ.temp(TypParamAp(f, a'));
    | _ => TypGap.known(t)
    };
  };
  List.for_all(qs, ~f=is_gap) ? TypGap.gap : into(ana);
};

type type_member = {
  name: string,
  binder: Id.t,
  typ: Typ.t,
  nested: bool,
};

type type_members =
  | Declared(list(type_member))
  | Renamed(Id.t, Id.t, Typ.t);

let has_members = (source: type_members): bool =>
  switch (source) {
  | Declared(ms) => !List.is_empty(ms)
  | Renamed(_) => true
  };

let rec has_marker = (ty: Typ.t): bool =>
  is_marker(ty)
  || List.exists(TypGap.children(TypGap.unparen(ty)), ~f=has_marker);

let marked_members = (ctx: Ctx.t, alias: Typ.t, q: Typ.t): Typ.t => {
  let fields = TypGap.entries(Typ.weak_head_normalize(ctx, alias));
  let marked = TypGap.with_value(_, kept_marker);
  List.length(TypGap.entries(q)) == List.length(fields)
    ? TypGap.rebuild_entries(
        TypGap.unparen(q),
        (i, field) => {
          let whole = List.nth_exn(fields, i);
          switch (labelled(field), labelled(whole)) {
          | (true, _) when is_gap(TupleEntry.value(field)) => marked(field)
          | (false, true) => marked(whole)
          | _ => field
          };
        },
      )
    : q;
};

let member = (name: string, part: Typ.t): Typ.t =>
  Typ.temp(
    Prod([Typ.labeled_entry(name, is_gap(part) ? kept_marker : part)]),
  );

let names_member = (~types: Typ.t, ~values: Typ.t, q: Typ.t): bool => {
  let width = ty => List.length(TypGap.entries(ty));
  switch (labels(q)) {
  | [l] =>
    width(q) == 1
    && width(types) != 1
    && List.mem(labels(types), l, ~equal=String.equal)
    && !List.mem(labels(values), l, ~equal=String.equal)
  | _ => false
  };
};

let demands_types =
    (ctx: Ctx.t, ~name: TyVar.t, ~types: Typ.t, ~values: Typ.t, q: Typ.t)
    : bool => {
  let is_function = l =>
    switch (Option.map(TypGap.named_value(types, l), ~f=Typ.term_of)) {
    | Some(TypAbs(_) | Rec(_, { term: TypAbs(_), _ })) => true
    | _ => false
    };
  let names_value = entry =>
    Option.exists(TypGap.entry_name(entry), ~f=l =>
      List.mem(labels(values), l, ~equal=String.equal)
      && !List.mem(labels(types), l, ~equal=String.equal)
    );
  let q = TypGap.unparen(q);
  switch (Typ.term_of(q)) {
  | Var(x) => TyVar.equal(x, name)
  | _
      when
        List.exists(TypGap.entries(q), ~f=e =>
          has_marker(TupleEntry.value(e)) && !names_value(e)
        ) =>
    true
  | _ when names_member(~types, ~values, q) => true
  | _ =>
    let q =
      TypGap.rebuild_entries(q, (_, field) =>
        switch (TypGap.entry_name(field)) {
        | Some(l)
            when TypGap.computed(TupleEntry.value(field)) || is_function(l) =>
          TypGap.without_value(field)
        | _ => field
        }
      );
    TypGap.leq(ctx, q, TypGap.known(types))
    && !TypGap.leq(ctx, q, TypGap.known(values));
  };
};

let distinct = (ms: list(type_member)): list(type_member) =>
  List.rev(ms)
  |> List.fold(~init=[], ~f=(kept, m) =>
       List.exists(kept, ~f=k => String.equal(k.name, m.name))
         ? kept : [m, ...kept]
     );

let exports_type = (source: type_members): Typ.t =>
  switch (source) {
  | Declared(ms) =>
    distinct(ms)
    |> List.map(~f=m => Typ.labeled_entry(m.name, m.typ))
    |> (fields => Typ.temp(Prod(fields)))
  | Renamed(_, _, ty) => ty
  };

let members =
    (~name: TyVar.t, ~source: type_members, eng, q: Typ.t): list(out) => {
  let whole = (q: Typ.t) =>
    switch (Typ.term_of(TypGap.unparen(q))) {
    | Var(x) => TyVar.equal(x, name)
    | _ => false
    };
  switch (source) {
  | Declared(all) =>
    let ms = distinct(all);
    let first_label = ty =>
      List.hd(TypGap.entries(ty))
      |> Option.map(~f=field =>
           Typ.temp(Prod([TypGap.with_value(field, kept_marker)]))
         );
    let declared = m =>
      keep(
        [m.binder],
        m.nested
          ? Option.to_list(first_label(m.typ))
            |> List.map(~f=ask(eng, m.binder, Syn))
          : [],
      );
    whole(q)
      ? List.concat_map(ms, ~f=m =>
          [declared(m), ask(eng, m.binder, Syn, m.typ)]
        )
      : TypGap.entries(q)
        |> List.concat_mapi(~f=(i, field) =>
             switch (TypGap.entry_name(field)) {
             | Some(l) =>
               let part = TupleEntry.value(field);
               List.find(ms, ~f=m => String.equal(l, m.name))
               |> Option.value_map(~default=[], ~f=m =>
                    [
                      is_gap(part) || is_marker(part)
                        ? declared(m)
                        : keep(
                            [m.binder],
                            [
                              ask(
                                eng,
                                m.binder,
                                Syn,
                                TypGap.computed(part) ? m.typ : part,
                              ),
                            ],
                          ),
                    ]
                  );
             | None =>
               List.nth(ms, i)
               |> Option.value_map(~default=[], ~f=m => [declared(m)])
             }
           );
  | Renamed(def, id, ty) => [
      {
        kept: Id.Set.singleton(def),
        gamma: [(id, whole(q) ? ty : q)],
      },
    ]
  };
};

let folded = (q: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(q))) {
  | Var(_)
  | TypParamAp(_) => true
  | _ => false
  };

let closed_rec = (q: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(q))) {
  | Rec(_) => true
  | _ => false
  };

let rec binder_shape = (tp: TPat.t): list(Id.t) =>
  switch (tp.term) {
  | Tuple(tps) => [
      TPat.rep_id(tp),
      ...List.concat_map(tps, ~f=binder_shape),
    ]
  | Parens(inner) =>
    switch (binder_shape(inner)) {
    | [] => []
    | shape => [TPat.rep_id(tp), ...shape]
    }
  | _ => []
  };

let rec alias_head = (tp: TPat.t): list(Id.t) => [
  TPat.rep_id(tp),
  ...switch (tp.term) {
     | Parens(inner) => alias_head(inner)
     | Param(head, params) =>
       alias_head(head) @ List.concat_map(params, ~f=binder_shape)
     | _ => []
     },
];

let rec alias_params = (tp: TPat.t): list(Id.t) =>
  switch (tp.term) {
  | Parens(inner) => alias_params(inner)
  | Param(_, params) =>
    List.concat_map(params, ~f=TPat.binders_of) |> List.map(~f=TPat.rep_id)
  | _ => []
  };

let arguments = (arg: Typ.t): list(Typ.t) =>
  switch (Typ.term_of(TypGap.unparen(arg))) {
  | TypTuple(ts) => ts
  | _ => [arg]
  };

let self_arguments = (typat: TPat.t, def: Typ.t): list(list(Typ.t)) => {
  let rec head = (tp: TPat.t): option(TyVar.t) =>
    switch (tp.term) {
    | Parens(inner)
    | Param(inner, _) => head(inner)
    | _ => TPat.tyvar_of_utpat(tp)
    };
  let rec go = (t: Typ.t): list(list(Typ.t)) => {
    let t = TypGap.unparen(t);
    let nested = List.concat_map(TypGap.children(t), ~f=go);
    switch (Typ.term_of(t)) {
    | TypParamAp({ term: Var(x), _ }, arg)
        when Option.equal(TyVar.equal, head(typat), Some(x)) => [
        arguments(arg),
        ...nested,
      ]
    | _ => nested
    };
  };
  go(def);
};

let rec head_params = (tp: TPat.t): list(TPat.t) =>
  switch (tp.term) {
  | Parens(inner) => head_params(inner)
  | Param(_, ps) => List.concat_map(ps, ~f=TPat.binders_of)
  | _ => []
  };

let without_params = (typat: TPat.t, a: Typ.t): Typ.t =>
  switch (head_params(typat), Typ.term_of(TypGap.unparen(a))) {
  | ([_, ..._] as params, TypAbs(tp, body)) =>
    let names = List.filter_map(params, ~f=TPat.tyvar_of_utpat);
    switch (List.zip(names, TPat.binders_of(tp))) {
    | Ok(pairs) =>
      Typ.subst_many(
        List.map(pairs, ~f=((name, _)) =>
          (Var(name): Typ.term) |> Typ.temp
        ),
        List.map(pairs, ~f=snd),
        body,
      )
    | Unequal_lengths => a
    };
  | _ => a
  };

let applied = (typat: TPat.t, def: Typ.t, a: Typ.t): Typ.t => {
  let params = head_params(typat);
  let args =
    switch (Typ.term_of(TypGap.unparen(a))) {
    | TypParamAp(_, arg) =>
      switch (Typ.term_of(TypGap.unparen(arg))) {
      | TypTuple(ts) => ts
      | _ => [arg]
      }
    | _ => []
    };
  switch (List.zip(params, args)) {
  | Unequal_lengths when List.is_empty(params) =>
    switch (
      Typ.term_of(TypGap.unparen(def)),
      Typ.term_of(TypGap.unparen(a)),
    ) {
    | (Var(_), TypParamAp(_, arg)) => Typ.temp(TypParamAp(def, arg))
    | (TypAbs(tp, body), TypParamAp(_)) =>
      switch (List.zip(TPat.binders_of(tp), args)) {
      | Ok(pairs) =>
        let unread =
          List.filter(pairs, ~f=((_, arg)) => is_unknown(arg))
          |> List.map(~f=fst);
        Typ.temp(
          TypAbs(
            tp,
            Typ.subst_many(
              List.map(unread, ~f=_ => TypGap.gap),
              unread,
              body,
            ),
          ),
        );
      | Unequal_lengths => def
      }
    | _ => def
    }
  | Ok(pairs) =>
    let passed = self_arguments(typat, def);
    let names = List.filter_map(params, ~f=TPat.tyvar_of_utpat);
    let mem = List.mem(~equal=TyVar.equal);
    let rec closed = (used: list(TyVar.t)): list(TyVar.t) => {
      let informative = arg =>
        switch (Typ.term_of(TypGap.unparen(arg))) {
        | Unknown(_) => false
        | Var(x) => !mem(names, x) || mem(used, x)
        | _ => true
        };
      let reached =
        List.concat_map(passed, ~f=args =>
          switch (List.zip(params, args)) {
          | Ok(pairs) =>
            List.filter_map(pairs, ~f=((p, arg)) =>
              informative(arg) ? TPat.tyvar_of_utpat(p) : None
            )
          | Unequal_lengths => []
          }
        );
      let grown = List.dedup_and_sort(used @ reached, ~compare=TyVar.compare);
      List.length(grown) == List.length(used) ? used : closed(grown);
    };
    let used =
      List.filter_map(pairs, ~f=((p, q)) =>
        is_unknown(q) ? None : TPat.tyvar_of_utpat(p)
      )
      |> List.dedup_and_sort(~compare=TyVar.compare)
      |> closed;
    let unused =
      List.filter(params, ~f=p =>
        !
          List.exists(TPat.tyvars_of(p), ~f=x =>
            List.mem(used, x, ~equal=TyVar.equal)
          )
      );
    Typ.subst_many(List.map(unused, ~f=_ => TypGap.gap), unused, def);
  | Unequal_lengths => def
  };
};

let projection = (name: string, entries: list(TypGap.entry), q: Typ.t): Typ.t =>
  is_gap(q)
    ? TypGap.gap
    : Prod(
        List.map(entries, ~f=e =>
          Option.exists(TypGap.entry_name(e), ~f=String.equal(name))
            ? TypGap.with_value(e, q) : TypGap.gap_entry
        ),
      )
      |> Typ.temp;

let pp = (fmt, _: t) => Format.pp_print_string(fmt, "<slicer>");
let show = (_: t) => "<slicer>";
let sexp_of_t = (_: t): Sexplib.Sexp.t => Sexplib.Sexp.List([]);
let t_of_sexp = (_: Sexplib.Sexp.t): t => opaque;
let yojson_of_t = (_: t): Yojson.Safe.t => `Null;
let t_of_yojson = (_: Yojson.Safe.t): t => opaque;
let equal = (_: t, _: t) => true;

type parent_ana =
  | Made
  | Written(int, fn);

let pp_parent_ana = (fmt, _: parent_ana) =>
  Format.pp_print_string(fmt, "<ana slicer>");
let show_parent_ana = (_: parent_ana) => "<ana slicer>";
let sexp_of_parent_ana = (_: parent_ana): Sexplib.Sexp.t =>
  Sexplib.Sexp.List([]);
let parent_ana_of_sexp = (_: Sexplib.Sexp.t): parent_ana => Made;
let yojson_of_parent_ana = (_: parent_ana): Yojson.Safe.t => `Null;
let parent_ana_of_yojson = (_: Yojson.Safe.t): parent_ana => Made;

let overrides = (rank: int, current: parent_ana): bool =>
  switch (current) {
  | Made => true
  | Written(r, _) => rank <= r
  };

let ana =
    (~me: Id.t, ~parent: option(Id.t), rule: option(t), written: parent_ana)
    : fn => {
  let own_entry = k => Option.bind(rule, ~f=s => ana_of(s, k));
  let inherited =
    switch (written, parent) {
    | (Written(_, fn), _) => fn
    | (Made, Some(p)) => made(p)
    | (Made, None) => ((_, _) => gap)
    };
  let lifted =
    switch (Option.bind(parent, ~f=own_entry)) {
    | Some(lift) => (
        (eng, q) =>
          lift(
            {
              ...eng,
              query: (i, s, q') =>
                Id.equal(i, me) && equal_side(s, Ana)
                  ? inherited(eng, q') : eng.query(i, s, q'),
            },
            q,
          )
      )
    | None => inherited
    };
  switch (own_entry(me)) {
  | Some(own) => ((eng, q) => union([lifted(eng, q), own(eng, q)]))
  | None => lifted
  };
};

let rename = (from: Id.t, into: Id.t, s: t): t => {
  let id = i => Id.equal(i, from) ? into : i;
  let out = (o: out): out => {
    ...o,
    kept:
      Id.Set.mem(o.kept, from)
        ? Id.Set.add(Id.Set.remove(o.kept, from), into) : o.kept,
  };
  let eng = (e: engine): engine => {
    ...e,
    query: (i, side, q) => e.query(id(i), side, q),
    demand: (i, side, q) => e.demand(id(i), side, q),
  };
  let fn = (f: fn): fn => (e, q) => out(f(eng(e), q));
  {
    syn: fn(s.syn),
    ana_of: List.map(s.ana_of, ~f=((c, f)) => (id(c), fn(f))),
  };
};
