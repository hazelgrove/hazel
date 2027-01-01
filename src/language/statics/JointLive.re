/* Joint slicing over pinned probes: shared step memo, per-probe contributions and arm orders. */

open Util;
open Slicer;

type node = JointProbe.node;

type probe =
  JointProbe.probe = {
    id: Id.t,
    side,
    query: TypSlice.t,
  };

type policy =
  | Full
  | Additive
  | Explored
  | Refined;

type ordered = {
  order: list(int),
  held: list(int),
  own: list(TypSlice.t),
  carry: list(TypSlice.t),
};

type signature =
  | Everywhere
  | Ordered(ordered);

let same_signature = (a: signature, b: signature): bool =>
  switch (a, b) {
  | (Everywhere, Everywhere) => true
  | (Ordered(a), Ordered(b)) =>
    List.equal(Int.equal, a.order, b.order)
    && List.equal(Int.equal, a.held, b.held)
    && List.equal(TypSlice.equal, a.own, b.own)
    && List.equal(TypSlice.equal, a.carry, b.carry)
  | (Everywhere, Ordered(_))
  | (Ordered(_), Everywhere) => false
  };

type orders = list((Id.t, signature));

type event =
  | Note(node, TypSlice.t)
  | Child(node, TypSlice.t);

type entry = {
  asked: TypSlice.t,
  out,
  log: list(event),
  orders,
};

type contribution = {
  demand: Stdlib.Hashtbl.t(node, TypSlice.t),
  kept: Id.Set.t,
  asked_ids: Id.Set.t,
  hosting: Lazy.t(Id.Set.t),
  orders,
  context: list((Id.t, TypSlice.t)),
};

type facts = {
  is_module: Lazy.t(Typ.t => bool),
  is_any_module: Lazy.t(Typ.t => bool),
  is_unexpected_module: Lazy.t(Typ.t => bool),
  mutable signings: option(Lazy.t(list(SliceMap.signing))),
  untyped_items: Lazy.t(list((Id.t, Id.Set.t))),
  exports: Lazy.t(Id.Map.t(Id.t)),
  definitions: Lazy.t(SliceMap.definitions),
  own_typings: Lazy.t(list(SliceMap.own_typing)),
  joint_recursions: Lazy.t(Id.Map.t(list(Id.t))),
  circular_arms: Stdlib.Hashtbl.t((Id.t, Id.t), bool),
  quantifiers: Lazy.t(list(SliceMap.quantifier)),
  mutable shifted_entries: option(Lazy.t(list(SliceMap.shifted))),
  checked_labels: Lazy.t(list(SliceMap.checked_label)),
  shared_arities: Lazy.t(list(SliceMap.shared_arity)),
  label_evidence: Lazy.t(list(SliceMap.label_evidence)),
  written_labels: Lazy.t(list((Id.t, Id.t))),
  written: Lazy.t(Id.Set.t),
  last_retyped: ref(list((Id.Set.t, option(SliceMap.t)))),
  alone: Stdlib.Hashtbl.t((node, string), Id.Set.t),
};

type state = {
  r: SliceMap.t,
  is_module: Lazy.t(Typ.t => bool),
  is_any_module: Lazy.t(Typ.t => bool),
  is_unexpected_module: Lazy.t(Typ.t => bool),
  signings: Lazy.t(list(SliceMap.signing)),
  untyped_items: Lazy.t(list((Id.t, Id.Set.t))),
  exports: Lazy.t(Id.Map.t(Id.t)),
  definitions: Lazy.t(SliceMap.definitions),
  own_typings: Lazy.t(list(SliceMap.own_typing)),
  joint_recursions: Lazy.t(Id.Map.t(list(Id.t))),
  circular_arms: Stdlib.Hashtbl.t((Id.t, Id.t), bool),
  quantifiers: Lazy.t(list(SliceMap.quantifier)),
  shifted_entries: Lazy.t(list(SliceMap.shifted)),
  checked_labels: Lazy.t(list(SliceMap.checked_label)),
  shared_arities: Lazy.t(list(SliceMap.shared_arity)),
  label_evidence: Lazy.t(list(SliceMap.label_evidence)),
  written_labels: Lazy.t(list((Id.t, Id.t))),
  written: Lazy.t(Id.Set.t),
  mutable closed: option((Id.Set.t, Id.Set.t)),
  last_retyped: ref(list((Id.Set.t, option(SliceMap.t)))),
  alone: Stdlib.Hashtbl.t((node, string), Id.Set.t),
  mutable policy,
  memo: Stdlib.Hashtbl.t(node, list(entry)),
  mutable probes: list(probe),
  contrib: Stdlib.Hashtbl.t(node, contribution),
  counts: Stdlib.Hashtbl.t(Id.t, int),
  arms: Stdlib.Hashtbl.t(Id.t, list(Id.t)),
  stamps: Stdlib.Hashtbl.t((Id.t, int), int),
  mutable clock: int,
  mutable steps: int,
  mutable rounds: int,
  mutable converged: bool,
  observe: node => unit,
  override: node => option(Slicer.fn),
  repairs: bool,
};

let round_cap = 6;

let facts_of = (r: SliceMap.t): facts => {
  let definitions = lazy(SliceMap.unannotated_definitions(r.map));
  {
    is_module: lazy(SliceMap.module_sources(r.map, ~annotated=false, ())),
    is_any_module: lazy(SliceMap.module_sources(r.map, ~annotated=true, ())),
    is_unexpected_module:
      lazy(
        SliceMap.module_sources(r.map, ~annotated=false, ~expected=false, ())
      ),
    signings: None,
    untyped_items: lazy(SliceMap.untyped_items(r)),
    exports: lazy(SliceMap.exports(r.map)),
    definitions,
    own_typings: lazy(SliceMap.own_typings(r.map, Lazy.force(definitions))),
    joint_recursions: lazy(SliceMap.joint_recursions(r.map)),
    circular_arms: Stdlib.Hashtbl.create(16),
    quantifiers: lazy(SliceMap.quantifiers(r.map)),
    shifted_entries: None,
    checked_labels: lazy(SliceMap.checked_labels(r.map)),
    shared_arities: lazy(SliceMap.shared_arities(r.map)),
    label_evidence:
      lazy({
        let written = SliceMap.written_ids(r.term);
        SliceMap.label_evidence(r.map)
        |> List.filter(~f=(c: SliceMap.label_evidence) =>
             List.for_all(c.decides, ~f=Id.Set.mem(written))
           );
      }),
    written_labels: lazy(SliceMap.written_labels(r)),
    written: lazy(SliceMap.written_ids(r.term)),
    last_retyped: ref([]),
    alone: Stdlib.Hashtbl.create(16),
  };
};

let known_facts: ref(list((SliceMap.t, facts))) = ref([]);

let facts = (r: SliceMap.t): facts =>
  switch (
    List.find(known_facts^, ~f=((r': SliceMap.t, _)) =>
      phys_equal(r'.map, r.map) && phys_equal(r'.term, r.term)
    )
  ) {
  | Some((_, known)) => known
  | None =>
    let known = facts_of(r);
    known_facts := [(r, known), ...List.take(known_facts^, 3)];
    known;
  };

let fresh =
    (
      ~policy=Refined,
      ~observe=(_: node) => (),
      ~override=(_: node) => None,
      ~repairs=true,
      r: SliceMap.t,
    )
    : state => {
  let f = facts(r);
  {
    r,
    is_module: f.is_module,
    is_any_module: f.is_any_module,
    is_unexpected_module: f.is_unexpected_module,
    untyped_items: f.untyped_items,
    exports: f.exports,
    definitions: f.definitions,
    own_typings: f.own_typings,
    joint_recursions: f.joint_recursions,
    circular_arms: f.circular_arms,
    quantifiers: f.quantifiers,
    shifted_entries: lazy([]),
    checked_labels: f.checked_labels,
    shared_arities: f.shared_arities,
    label_evidence: f.label_evidence,
    written_labels: f.written_labels,
    written: f.written,
    last_retyped: f.last_retyped,
    alone: f.alone,
    signings: lazy([]),
    closed: None,
    policy,
    memo: Stdlib.Hashtbl.create(256),
    probes: [],
    contrib: Stdlib.Hashtbl.create(16),
    counts: Stdlib.Hashtbl.create(256),
    arms: Stdlib.Hashtbl.create(16),
    stamps: Stdlib.Hashtbl.create(16),
    clock: 0,
    steps: 0,
    rounds: 0,
    converged: true,
    observe,
    override,
    repairs,
  };
};

let key = JointProbe.key;

let same_node = ((i1, s1): node, (i2, s2): node): bool =>
  Id.equal(i1, i2) && equal_side(s1, s2);

let ctx = (st: state, id: Id.t): Ctx.t => SliceMap.ctx_at(st.r, id);

let whole = (r: SliceMap.t, (id, _) as n: node): TypSlice.t =>
  switch (SliceMap.view(r, n)) {
  | Some(ty) => TypSlice.of_typ(TypGap.reduced(SliceMap.ctx_at(r, id), ty))
  | None => TypSlice.bot
  };

let slice_of_typ = TypSlice.of_typ;

let to_typ = (_: SliceMap.t, _: node, s: TypSlice.t): Typ.t =>
  TypSlice.typ(s);

let demand_in = (c: contribution, n: node): TypSlice.t =>
  Stdlib.Hashtbl.find_opt(c.demand, n) |> Option.value(~default=TypSlice.bot);

let others = (st: state, p: node): list(contribution) =>
  st.probes
  |> List.filter(~f=q => !same_node(key(q), p))
  |> List.filter_map(~f=q => Stdlib.Hashtbl.find_opt(st.contrib, key(q)));

let rec unparenthesised = (r: SliceMap.t, id: Id.t): list(Id.t) =>
  switch (Id.Map.find(r.map, id)) {
  | Some(InfoExp({ user_term: { term: Parens(inner), _ }, _ })) => [
      id,
      ...unparenthesised(r, Exp.rep_id(inner)),
    ]
  | _ => [id]
  };

let split_query = (st: state, case: Id.t, asked: TypSlice.t): TypSlice.t =>
  switch (Id.Map.find(st.r.map, case)) {
  | Some(InfoExp({ user_term: { term: ListLit(_), _ }, _ })) =>
    TypSlice.typ(asked)
    |> SliceMap.shaped_for(st.r, (case, Syn))
    |> Slicer.part(_, 0)
    |> TypSlice.of_typ
  | _ => asked
  };

let one_label = (st: state, case: Id.t): option((string, Typ.t => Typ.t)) => {
  let shape =
    TypSlice.typ(split_query(st, case, whole(st.r, (case, Syn))))
    |> Slicer.shaped(ctx(st, case));
  switch (TypGap.entries(shape)) {
  | [entry] =>
    TypGap.entry_name(entry)
    |> Option.map(~f=name =>
         (
           name,
           (
             value =>
               TypGap.rebuild_entries(shape, (_, e) =>
                 TypGap.with_value(e, value)
               )
           ),
         )
       )
  | _ => None
  };
};

let in_shape_of =
    (st: state, case: Id.t, arm: Id.t, asked: TypSlice.t): TypSlice.t =>
  if (TypSlice.is_bot(asked) || !SliceMap.given_label(st.r.map, arm)) {
    asked;
  } else {
    let asked_labels = Slicer.labels(TypSlice.typ(asked));
    switch (one_label(st, case)) {
    | Some((name, labelling))
        when !List.mem(asked_labels, name, ~equal=String.equal) =>
      TypSlice.of_typ(labelling(TypSlice.typ(asked)))
    | _ => asked
    };
  };

let carried =
    (st: state, case: Id.t, others: list(contribution), arm: Id.t)
    : TypSlice.t =>
  TypSlice.joins(
    ctx(st, arm),
    List.concat_map(unparenthesised(st.r, arm), ~f=id =>
      List.map(others, ~f=c => demand_in(c, (id, Syn)))
    ),
  )
  |> in_shape_of(st, case, arm);

let is_circular = (st: state, case: Id.t, arm: Id.t): bool =>
  switch (Stdlib.Hashtbl.find_opt(st.circular_arms, (case, arm))) {
  | Some(known) => known
  | None =>
    let found =
      SliceMap.rests_on_itself(
        st.r.map,
        Lazy.force(st.definitions),
        ~case,
        arm,
      );
    Stdlib.Hashtbl.replace(st.circular_arms, (case, arm), found);
    found;
  };

let assign_among =
    (
      ~share,
      ctx: Ctx.t,
      arms: list((Id.t, Typ.t)),
      signature: signature,
      q: TypSlice.t,
    )
    : list(TypSlice.t) => {
  let knowns =
    List.map(arms, ~f=((_, t)) => TypSlice.of_typ(TypGap.known(t)));
  switch (signature) {
  | Everywhere => List.map(knowns, ~f=TypSlice.meet(ctx, q))
  | Ordered({ order, held, own, carry }) =>
    let tier = (slices, i) =>
      List.nth(slices, i) |> Option.value(~default=TypSlice.bot);
    let take_tier = ((assigned, rest), slices) =>
      List.fold(order, ~init=(assigned, rest), ~f=((assigned, rest), i) =>
        if (TypSlice.is_bot(rest)) {
          (assigned, rest);
        } else {
          let take = TypSlice.meet(ctx, rest, tier(slices, i));
          TypSlice.is_bot(take)
            ? (assigned, rest)
            : (
              List.mapi(assigned, ~f=(j, a) =>
                j == i ? TypSlice.join(ctx, a, take) : a
              ),
              TypSlice.diff(ctx, rest, take),
            );
        }
      );
    let used = List.exists(carry, ~f=c => !TypSlice.is_bot(c));
    let gathering = candidates =>
      List.find(candidates, ~f=i =>
        List.for_all([q, ...carry], ~f=c =>
          TypSlice.leq(ctx, c, tier(knowns, i))
        )
      );
    let carrying = () =>
      List.find(order, ~f=i =>
        !TypSlice.is_bot(tier(carry, i))
        && TypSlice.leq(ctx, q, tier(knowns, i))
      );
    let shared =
      share && used
        ? switch (gathering(held)) {
          | Some(_) as i => i
          | None =>
            switch (carrying()) {
            | Some(_) as i => i
            | None => List.is_empty(held) ? gathering(order) : None
            }
          }
        : None;
    switch (shared) {
    | Some(i) => List.mapi(arms, ~f=(j, _) => j == i ? q : TypSlice.bot)
    | None =>
      let kept = List.map(arms, ~f=_ => TypSlice.bot);
      let held =
        List.mapi(kept, ~f=(i, _) => TypSlice.meet(ctx, q, tier(own, i)));
      let rest = TypSlice.diff(ctx, q, TypSlice.joins(ctx, held));
      let (carried, rest) = take_tier((held, rest), carry);
      let covering =
        share && used && !TypSlice.is_bot(rest)
          ? List.find(order, ~f=i =>
              TypSlice.leq(ctx, rest, tier(knowns, i))
            )
          : None;
      switch (covering) {
      | Some(i) =>
        List.mapi(carried, ~f=(j, a) =>
          j == i ? TypSlice.join(ctx, a, rest) : a
        )
      | None => fst(take_tier((carried, rest), knowns))
      };
    };
  };
};

let assign =
    (
      ~share=false,
      ~circular: Id.t => bool,
      ctx: Ctx.t,
      arms: list((Id.t, Typ.t)),
      signature: signature,
      q: TypSlice.t,
    )
    : list(TypSlice.t) => {
  let among = assign_among(~share, ctx, arms);
  let circular = List.map(arms, ~f=((arm, _)) => circular(arm));
  switch (signature) {
  | Ordered({ order, held, own, carry }) when List.exists(circular, ~f=Fn.id) =>
    let only = (~circular as wanted, q) => {
      let is_wanted = i =>
        Bool.equal(Poly.equal(List.nth(circular, i), Some(true)), wanted);
      let slices = List.mapi(~f=(i, s) => is_wanted(i) ? s : TypSlice.bot);
      among(
        Ordered({
          order: List.filter(order, ~f=is_wanted),
          held: List.filter(held, ~f=is_wanted),
          own: slices(own),
          carry: slices(carry),
        }),
        q,
      );
    };
    let supported = only(~circular=false, q);
    let rest = TypSlice.diff(ctx, q, TypSlice.joins(ctx, supported));
    TypSlice.is_bot(rest)
      ? supported
      : List.map2_exn(
          supported,
          only(~circular=true, rest),
          ~f=TypSlice.join(ctx),
        );
  | _ => among(signature, q)
  };
};

let hosted_by = (others: list(contribution)): Lazy.t(Id.Set.t) =>
  lazy(
    List.fold(others, ~init=Id.Set.empty, ~f=(acc, c: contribution) =>
      Id.Set.union(acc, Lazy.force(c.hosting))
    )
  );

let holds_probe = (st: state, arm: Id.t): bool =>
  List.exists(st.probes, ~f=p =>
    Id.equal(p.id, arm)
    || (
      switch (Id.Map.find(st.r.map, p.id)) {
      | Some(info) =>
        List.mem(Info.ancestors_of(info), arm, ~equal=Id.equal)
      | None => false
      }
    )
  );

let order_for =
    (
      st: state,
      ~prior: option(contribution),
      ~others: list(contribution),
      ~hosted: Lazy.t(Id.Set.t),
      case: Id.t,
      arms: list(Id.t),
    )
    : signature => {
  let all = List.init(List.length(arms), ~f=i => i);
  switch (st.policy) {
  | Full => Everywhere
  | Additive =>
    Ordered({
      order: all,
      held: [],
      own: [],
      carry: [],
    })
  | Explored
  | Refined =>
    let own =
      switch (
        Option.bind(prior, ~f=(c: contribution) =>
          List.Assoc.find(c.orders, case, ~equal=Id.equal)
          |> Option.map(~f=signature => (c, signature))
        )
      ) {
      | Some((c, Ordered(_) as signature)) =>
        let ty = n =>
          SliceMap.view(st.r, n) |> Option.value(~default=TypGap.gap);
        let cx = ctx(st, case);
        let supplied =
          List.map(arms, ~f=a =>
            (
              a,
              TypSlice.of_typ(ty((a, Syn)))
              |> in_shape_of(st, case, a)
              |> TypSlice.typ,
            )
          );
        let asked = split_query(st, case, demand_in(c, (case, Syn)));
        assign(
          ~circular=is_circular(st, case),
          cx,
          supplied,
          signature,
          List.map(supplied, ~f=((_, t)) =>
            TypSlice.meet(cx, asked, TypSlice.of_typ(TypGap.known(t)))
          )
          |> TypSlice.joins(cx),
        );
      | _ => List.map(arms, ~f=carried(st, case, Option.to_list(prior)))
      };
    let carry = List.map(arms, ~f=carried(st, case, others));
    let own_size = i => TypSlice.size(List.nth_exn(own, i));
    let size = i => TypSlice.size(List.nth_exn(carry, i));
    let host = i =>
      Id.Set.mem(Lazy.force(hosted), List.nth_exn(arms, i)) ? 0 : 1;
    let stamp = i =>
      Stdlib.Hashtbl.find_opt(st.stamps, (case, i))
      |> Option.value(~default=Int.max_value);
    let rank = i => (- own_size(i), - size(i), host(i), stamp(i), i);
    let first =
      List.filter(all, ~f=i =>
        own_size(i) > 0 || size(i) > 0 || host(i) == 0
      )
      |> List.stable_sort(~compare=(i, j) =>
           Stdlib.compare(rank(i), rank(j))
         );
    let held =
      List.filter(all, ~f=i => holds_probe(st, List.nth_exn(arms, i)));
    Ordered({
      order:
        first
        @ List.filter(all, ~f=i => !List.mem(first, i, ~equal=Int.equal)),
      held,
      own,
      carry,
    });
  };
};

type frame = {
  log: ref(list(event)),
  seen: ref(orders),
  cut: ref(list((node, string))),
};

let frame = () => {
  log: ref([]),
  seen: ref([]),
  cut: ref([]),
};

let written_type = (map: Statics.Map.t, t: Typ.t): option(Id.t) =>
  TypSource.nodes(map, Typ.valid_ids(IdTagged.ids(t)))
  |> List.find(~f=id =>
       switch (Id.Map.find(map, id)) {
       | Some(InfoTyp(_)) => true
       | _ => false
       }
     );

let rec annotation =
        (
          map: Statics.Map.t,
          query: (Id.t, Slicer.side, Typ.t) => out,
          t: Typ.t,
          q: Typ.t,
        )
        : out =>
  TypGap.is_gap(q)
    ? Slicer.gap
    : (
      switch (written_type(map, t), Typ.term_of(t)) {
      | (Some(id), _) => query(id, Syn, q)
      | (None, Parens(inner)) => annotation(map, query, inner, q)
      | (None, _) =>
        let ts = TypGap.children(t);
        let qs = TypGap.children(TypGap.unparen(q));
        List.length(ts) == List.length(qs)
          ? List.map2_exn(ts, qs, ~f=annotation(map, query)) |> Slicer.union
          : Slicer.gap;
      }
    );

let compositional =
    (st: state, ~prior=?, ~naming=true, p: probe): contribution => {
  let p = {
    ...p,
    query:
      TypSlice.typ(p.query)
      |> JointProbe.with_argument_gaps(ctx(st, p.id))
      |> JointProbe.only_known(ctx(st, p.id))
      |> TypSlice.of_typ,
  };
  let others = others(st, key(p));
  let hosted = hosted_by(others);
  let current: Stdlib.Hashtbl.t(Id.t, signature) = Stdlib.Hashtbl.create(8);
  let order = (case, arms) =>
    switch (Stdlib.Hashtbl.find_opt(current, case)) {
    | Some(o) => o
    | None =>
      let o = order_for(st, ~prior, ~others, ~hosted, case, arms);
      Stdlib.Hashtbl.replace(current, case, o);
      o;
    };
  let valid = (e: entry) =>
    List.for_all(e.orders, ~f=((c, o)) =>
      switch (Stdlib.Hashtbl.find_opt(st.arms, c)) {
      | Some(arms) => same_signature(order(c, arms), o)
      | None => false
      }
    );
  let demand: Stdlib.Hashtbl.t(node, TypSlice.t) = Stdlib.Hashtbl.create(64);
  let done_: Stdlib.Hashtbl.t((node, string), out) =
    Stdlib.Hashtbl.create(64);
  let in_progress: Stdlib.Hashtbl.t((node, string), unit) =
    Stdlib.Hashtbl.create(16);
  let frames = ref([frame()]);
  let top = () => List.hd_exn(frames^);
  let log = ev => top().log := [ev, ...top().log^];
  let saw = os =>
    List.iter(os, ~f=((c, o)) =>
      if (!List.Assoc.mem(top().seen^, c, ~equal=Id.equal)) {
        top().seen := [(c, o), ...top().seen^];
      }
    );
  let inside = (~closes=_ => false, f) => {
    let fr = frame();
    frames := [fr, ...frames^];
    let o = f();
    frames := List.tl_exn(frames^);
    saw(fr.seen^);
    fr.cut := List.filter(fr.cut^, ~f=k => !closes(k));
    top().cut := fr.cut^ @ top().cut^;
    (o, fr);
  };
  let note = ((id, _) as n: node, s: TypSlice.t) =>
    if (!TypSlice.is_bot(s)) {
      let old =
        Stdlib.Hashtbl.find_opt(demand, n)
        |> Option.value(~default=TypSlice.bot);
      Stdlib.Hashtbl.replace(demand, n, TypSlice.join(ctx(st, id), old, s));
    };
  let noted = (n, s) => {
    note(n, s);
    log(Note(n, s));
  };
  let unknown_once_sliced =
    lazy(
      Poly.equal(p.side, Ana) && SliceMap.unknown_once_sliced(st.r.map, p.id)
    );
  let only_label = s =>
    switch (TypGap.entries(TypSlice.typ(s))) {
    | [entry] => Slicer.only_name(entry)
    | _ => false
    };
  let rec run = (n: node, s: TypSlice.t): out => {
    let s =
      TypSlice.of_typ(
        SliceMap.oriented(st.r, n, TypGap.known(TypSlice.typ(s))),
      );
    if (TypSlice.is_bot(s)) {
      Slicer.gap;
    } else if (Poly.equal(n, (p.id, Slicer.Syn))
               && only_label(s)
               && Lazy.force(unknown_once_sliced)) {
      top().cut := [(n, "own type"), ...top().cut^];
      Slicer.gap;
    } else {
      note(n, s);
      let k = (n, s.key);
      switch (Stdlib.Hashtbl.find_opt(done_, k)) {
      | Some(o) => o
      | None when Stdlib.Hashtbl.mem(in_progress, k) =>
        top().cut := [k, ...top().cut^];
        Slicer.gap;
      | None =>
        Stdlib.Hashtbl.replace(in_progress, k, ());
        let (o, fr) = inside(~closes=Poly.equal(k), () => cached(n, s));
        Stdlib.Hashtbl.remove(in_progress, k);
        if (List.is_empty(fr.cut^)) {
          Stdlib.Hashtbl.replace(done_, k, o);
        };
        o;
      };
    };
  }
  and fresh = (n: node, s: TypSlice.t): out => {
    st.steps = st.steps + 1;
    st.observe(n);
    let f =
      switch (st.override(n)) {
      | Some(f) => f
      | None => SliceMap.slicer(st.r, n)
      };
    f(engine, TypSlice.typ(s));
  }
  and recorded = (n: node, s: TypSlice.t): out => {
    let (o, fr) =
      inside(~closes=((n', _)) => Poly.equal(n, n'), () => fresh(n, s));
    if (List.is_empty(fr.cut^)) {
      let old =
        Stdlib.Hashtbl.find_opt(st.memo, n) |> Option.value(~default=[]);
      let e = {
        asked: s,
        out: o,
        log: List.rev(fr.log^),
        orders: fr.seen^,
      };
      Stdlib.Hashtbl.replace(st.memo, n, [e, ...old]);
    };
    o;
  }
  and replay = (e: entry): out => {
    let _ =
      inside(() => {
        saw(e.orders);
        List.iter(
          e.log,
          ~f=
            fun
            | Note(n, s) => note(n, s)
            | Child(n, s) => ignore(run(n, s)),
        );
      });
    e.out;
  }
  and cached = ((id, _) as n: node, s: TypSlice.t): out => {
    let cx = ctx(st, id);
    let entries =
      Stdlib.Hashtbl.find_opt(st.memo, n)
      |> Option.value(~default=[])
      |> List.filter(~f=valid);
    switch (List.find(entries, ~f=e => TypSlice.equal(e.asked, s))) {
    | Some(e) => replay(e)
    | None =>
      let additive = (e: entry) =>
        switch (st.policy) {
        | Refined => List.is_empty(e.orders)
        | Full
        | Additive
        | Explored => true
        };
      let parts =
        List.filter(entries, ~f=e =>
          additive(e)
          && TypSlice.written_alike(e.asked, s)
          && TypSlice.leq(cx, e.asked, s)
        );
      let covered = TypSlice.joins(cx, List.map(parts, ~f=e => e.asked));
      let rest = TypSlice.diff(cx, s, covered);
      let outs = List.map(parts, ~f=replay);
      TypSlice.is_bot(rest)
        ? Slicer.union(outs) : Slicer.union(outs @ [recorded(n, rest)]);
    };
  }
  and named_when_joined = (arms, asked) => {
    let inside = arm =>
      Id.Map.find(st.r.map, p.id)
      |> Option.exists(~f=info =>
           List.mem(Info.ancestors_of(info), arm, ~equal=Id.equal)
         );
    let present = ((arm, _), q) => !TypSlice.is_bot(q) || inside(arm);
    List.count(List.map2_exn(arms, asked, ~f=present), ~f=Fn.id) > 1
      ? List.map2_exn(arms, asked, ~f=((_, ty), q) =>
          SliceMap.naming_entries(
            ~is_module=Lazy.force(st.is_module),
            ty,
            TypSlice.typ(q),
          )
        )
      : List.map(asked, ~f=TypSlice.typ);
  }
  and engine: Slicer.engine = {
    query: (id, side, q) => {
      let s = TypSlice.of_typ(q);
      if (!TypSlice.is_bot(s)) {
        log(Child((id, side), s));
      };
      run((id, side), s);
    },
    demand: (id, side, q) => noted((id, side), TypSlice.of_typ(q)),
    probed: _ => false,
    named: (ty, q) =>
      SliceMap.naming_entries(
        ~is_module=Lazy.force(st.is_unexpected_module),
        ty,
        q,
      ),
    annotation: (t, q) => annotation(st.r.map, engine.query, t, q),
    split: (~case, ~whole as _, arms, q) => {
      let ids = List.map(arms, ~f=fst);
      Stdlib.Hashtbl.replace(st.arms, case, ids);
      let o = order(case, ids);
      saw([(case, o)]);
      assign(
        ~share=Poly.equal(st.policy, Refined),
        ~circular=is_circular(st, case),
        ctx(st, case),
        arms,
        o,
        TypSlice.of_typ(q),
      )
      |> named_when_joined(arms);
    },
  };
  let asked_directly = (n, s) => {
    let s = TypSlice.of_typ(SliceMap.oriented(st.r, n, TypSlice.typ(s)));
    note(n, s);
    let rule = SliceMap.slicer(st.r, n);
    fst(
      inside(() =>
        rule(
          {
            ...engine,
            probed: Id.equal(p.id),
          },
          TypSlice.typ(s),
        )
      ),
    );
  };
  let ask =
    Poly.equal(p.side, Syn)
    && (
      SliceMap.annotated_module(st.r.map, p.id)
      || SliceMap.mismatched(st.r.map, p.id)
    )
      ? asked_directly : run;
  let from_module =
    SliceMap.module_of_items(st.r.map, p.id)
    |> Option.exists(~f=SliceMap.annotated_module(st.r.map))
      ? st.is_any_module : st.is_module;
  let start =
    ask(
      key(p),
      switch (SliceMap.view(st.r, key(p))) {
      | Some(ty) when naming =>
        TypSlice.of_typ(
          SliceMap.naming_entries(
            ~is_module=
              t =>
                Lazy.force(from_module, t)
                || phys_equal(t, TypGap.unparen(ty))
                && SliceMap.item(st.r.map, p.id),
            ty,
            TypSlice.typ(p.query),
          ),
        )
      | _ => p.query
      },
    );
  let reached: Stdlib.Hashtbl.t(Id.t, list(TypSlice.t)) =
    Stdlib.Hashtbl.create(16);
  let rec expand = (~reached=reached, kept, pending) =>
    switch (pending) {
    | [] => kept
    | [(b, _), ..._] =>
      let cx = ctx(st, b);
      let (waiting, rest) =
        List.partition_tf(pending, ~f=((b', _)) => Id.equal(b, b'));
      let demands =
        List.fold(waiting, ~init=[], ~f=(qs, (_, q)) =>
          TypGap.is_gap(q)
            ? qs
            : TypGap.slice_join_into(
                cx,
                qs,
                SliceMap.oriented(st.r, (b, Syn), q),
              )
        );
      let (q, later) =
        switch (demands) {
        | [] => (TypSlice.bot, [])
        | [q, ...later] => (TypSlice.of_typ(q), later)
        };
      let rest = List.map(later, ~f=q => (b, q)) @ rest;
      let (joinable, apart) =
        Stdlib.Hashtbl.find_opt(reached, b)
        |> Option.value(~default=[])
        |> List.partition_tf(~f=TypSlice.joinable(cx, q));
      let (old, apart) =
        switch (joinable) {
        | [] => (TypSlice.bot, apart)
        | [old, ...others] => (old, others @ apart)
        };
      let s = TypSlice.join(cx, old, q);
      if (TypSlice.equal(s, old)) {
        expand(~reached, kept, rest);
      } else {
        Stdlib.Hashtbl.replace(reached, b, [s, ...apart]);
        let o = run((b, Syn), TypSlice.diff(cx, s, old));
        expand(~reached, Id.Set.union(kept, o.kept), rest @ o.gamma);
      };
    };
  let probe = fst(key(p));
  let hosts =
    Id.Map.find(st.r.map, probe)
    |> Option.value_map(~default=[], ~f=SliceMap.hosts_of(st.r.map))
    |> List.filter(~f=a => !Id.equal(a, probe));
  let shows_missing_label = () =>
    SliceMap.label_decided(st.r.map, [probe, ...hosts])
    |> List.filter_map(~f=h =>
         Stdlib.Hashtbl.find_opt(demand, (h, Slicer.Syn))
         |> Option.map(~f=q => (h, TypSlice.typ(q)))
       )
    |> expand(~reached=Stdlib.Hashtbl.create(4), Id.Set.empty);
  let without_own_parts = kept =>
    Id.Set.union(
      SliceMap.without_own_parts(st.r.map, ~probe, kept),
      shows_missing_label(),
    );
  let own_typings = Lazy.force(st.own_typings);
  let in_own_typing =
    List.exists(own_typings, ~f=t =>
      List.exists(
        t.within,
        ~f=List.mem([probe, ...hosts], _, ~equal=Id.equal),
      )
    );
  let by_rules = expand(start.kept, start.gamma);
  let by_rules =
    SliceMap.own_typing_uses(own_typings, ~expected=id =>
      Stdlib.Hashtbl.find_opt(demand, (id, Slicer.Ana))
      |> Option.value_map(~default=TypGap.gap, ~f=TypSlice.typ)
    )
    |> Id.Set.fold(
         ~init=by_rules,
         ~f=(acc, use) => {
           let o =
             SliceMap.view(st.r, (use, Syn))
             |> Option.value_map(~default=TypGap.gap, ~f=TypGap.known)
             |> TypSlice.of_typ
             |> run((use, Syn));
           Id.Set.add(expand(Id.Set.union(acc, o.kept), o.gamma), use);
         },
       );
  let asked_ids =
    by_rules
    |> SliceMap.at_written(Lazy.force(st.exports))
    |> SliceMap.with_named_binders(st.r.map)
    |> (
      Poly.equal(snd(key(p)), Ana) && !in_own_typing
        ? without_own_parts : Fn.id
    )
    |> SliceMap.without_idle_items(st.r.map, ~probe)
    |> SliceMap.without_idle_binders(st.r.map, ~probe, ~signed=id =>
         Stdlib.Hashtbl.find_opt(demand, (id, Ana))
         |> Option.exists(~f=q => !TypSlice.is_bot(q))
       )
    |> SliceMap.with_joint_recursions(Lazy.force(st.joint_recursions))
    |> SliceMap.with_quantifiers(
         Lazy.force(st.quantifiers),
         ~checked=Id.Set.mem(by_rules),
         ~whole=
           SliceMap.view(st.r, key(p)) |> Option.value(~default=TypGap.gap),
         ~query=TypSlice.typ(p.query),
       );
  let kept = List.fold(hosts, ~init=asked_ids, ~f=Id.Set.add);
  let context =
    Stdlib.Hashtbl.fold(
      (b, ss, acc) =>
        Id.Map.mem(st.r.map, b) ? acc : List.map(ss, ~f=s => (b, s)) @ acc,
      reached,
      [],
    );
  {
    demand,
    kept,
    asked_ids,
    hosting: lazy(SliceMap.ancestors_closed(st.r.map, kept)),
    orders: List.hd_exn(frames^).seen^,
    context,
  };
};

let evaluate = (st: state, ~prior=?, p: probe): contribution =>
  compositional(st, ~prior?, p);

let count = (st: state, delta: int, kept: Id.Set.t) => {
  st.closed = None;
  Id.Set.iter(
    kept,
    ~f=id => {
      let c =
        (Stdlib.Hashtbl.find_opt(st.counts, id) |> Option.value(~default=0))
        + delta;
      c <= 0
        ? Stdlib.Hashtbl.remove(st.counts, id)
        : Stdlib.Hashtbl.replace(st.counts, id, c);
    },
  );
};

let stamp = (st: state, c: contribution) =>
  List.iter(c.orders, ~f=((case, _)) =>
    switch (Stdlib.Hashtbl.find_opt(st.arms, case)) {
    | Some(arms) =>
      List.iteri(arms, ~f=(i, a) =>
        if (!TypSlice.is_bot(demand_in(c, (a, Syn)))
            && !Stdlib.Hashtbl.mem(st.stamps, (case, i))) {
          Stdlib.Hashtbl.replace(st.stamps, (case, i), st.clock);
          st.clock = st.clock + 1;
        }
      )
    | None => ()
    }
  );

let unstamp = (st: state) => {
  let live = (case, i) =>
    switch (Stdlib.Hashtbl.find_opt(st.arms, case)) {
    | Some(arms) =>
      let a = (List.nth_exn(arms, i), Syn);
      Stdlib.Hashtbl.fold(
        (_, c, acc) => acc || !TypSlice.is_bot(demand_in(c, a)),
        st.contrib,
        false,
      );
    | None => false
    };
  let dead =
    Stdlib.Hashtbl.fold(
      ((case, i), _, acc) => live(case, i) ? acc : [(case, i), ...acc],
      st.stamps,
      [],
    );
  List.iter(dead, ~f=Stdlib.Hashtbl.remove(st.stamps));
};

let install = (st: state, ~keep_arms=false, p: probe) => {
  let old = Stdlib.Hashtbl.find_opt(st.contrib, key(p));
  switch (old) {
  | Some(old) => count(st, -1, old.kept)
  | None => ()
  };
  let c = evaluate(st, ~prior=?keep_arms ? old : None, p);
  Stdlib.Hashtbl.replace(st.contrib, key(p), c);
  count(st, 1, c.kept);
  stamp(st, c);
};

let stale = (st: state, p: probe): bool =>
  switch (Stdlib.Hashtbl.find_opt(st.contrib, key(p))) {
  | None => true
  | Some(c) =>
    let others = others(st, key(p));
    let hosted = hosted_by(others);
    List.exists(c.orders, ~f=((case, o)) =>
      switch (Stdlib.Hashtbl.find_opt(st.arms, case)) {
      | Some(arms) =>
        !
          same_signature(
            order_for(st, ~prior=None, ~others, ~hosted, case, arms),
            o,
          )
      | None => true
      }
    );
  };

let settle = (st: state) =>
  switch (st.policy) {
  | Refined =>
    let rec go = n => {
      let changed =
        List.fold(st.probes, ~init=false, ~f=(changed, p) =>
          if (stale(st, p)) {
            install(st, p);
            true;
          } else {
            changed;
          }
        );
      unstamp(st);
      if (changed && n < round_cap) {
        go(n + 1);
      } else {
        st.rounds = n;
        st.converged = !changed;
      };
    };
    go(1);
  | Full
  | Additive
  | Explored =>
    unstamp(st);
    st.rounds = 0;
    st.converged = true;
  };

let pin = (st: state, p: probe) => {
  st.probes =
    List.exists(st.probes, ~f=q => same_node(key(q), key(p)))
      ? List.map(st.probes, ~f=q => same_node(key(q), key(p)) ? p : q)
      : st.probes @ [p];
  install(st, ~keep_arms=true, p);
  settle(st);
};

let unpin = (st: state, n: node) => {
  switch (Stdlib.Hashtbl.find_opt(st.contrib, n)) {
  | Some(c) => count(st, -1, c.kept)
  | None => ()
  };
  Stdlib.Hashtbl.remove(st.contrib, n);
  st.probes = List.filter(st.probes, ~f=q => !same_node(key(q), n));
  unstamp(st);
  settle(st);
};

let set_policy = (st: state, policy: policy) =>
  if (!Poly.equal(st.policy, policy)) {
    st.policy = policy;
    Stdlib.Hashtbl.reset(st.stamps);
    Stdlib.Hashtbl.reset(st.contrib);
    Stdlib.Hashtbl.reset(st.counts);
    st.closed = None;
    st.clock = 0;
    List.iter(st.probes, ~f=p => install(st, p));
    settle(st);
  };

let copy = (st: state): state => {
  ...st,
  memo: Stdlib.Hashtbl.copy(st.memo),
  contrib: Stdlib.Hashtbl.copy(st.contrib),
  counts: Stdlib.Hashtbl.copy(st.counts),
  arms: Stdlib.Hashtbl.copy(st.arms),
  stamps: Stdlib.Hashtbl.copy(st.stamps),
};

let raw_kept = (st: state): Id.Set.t =>
  Stdlib.Hashtbl.fold(
    (id, _, acc) => Id.Set.add(acc, id),
    st.counts,
    Id.Set.empty,
  );

let create =
    (~policy=?, ~observe=?, ~override=?, ~repairs=?, r: SliceMap.t): state => {
  let f = facts(r);
  let asking = ((id, side), q) =>
    compositional(
      fresh(~policy=Additive, r),
      ~naming=false,
      {
        id,
        side,
        query: TypSlice.of_typ(q),
      },
    ).
      kept;
  let signings =
    switch (f.signings) {
    | Some(signings) => signings
    | None =>
      let signings = lazy(SliceMap.signings(r.map, ~asking));
      f.signings = Some(signings);
      signings;
    };
  let shifted_entries =
    switch (f.shifted_entries) {
    | Some(entries) => entries
    | None =>
      let entries = lazy(SliceMap.shifted_entries(r.map, ~asking));
      f.shifted_entries = Some(entries);
      entries;
    };
  {
    ...fresh(~policy?, ~observe?, ~override?, ~repairs?, r),
    signings,
    shifted_entries,
  };
};

let retyped = (st: state, omitted: Id.Set.t): option(SliceMap.t) => {
  let recent = List.take(st.last_retyped^, 3);
  switch (List.find(recent, ~f=((o, _)) => Id.Set.equal(o, omitted))) {
  | Some((_, slice)) => slice
  | None =>
    let slice = JointProbe.retyped(st.r, omitted);
    st.last_retyped := [(omitted, slice), ...recent];
    slice;
  };
};

let sliced_alone =
    (st: state, (id, side) as n: node, query: TypSlice.t): Id.Set.t =>
  switch (Stdlib.Hashtbl.find_opt(st.alone, (n, query.key))) {
  | Some(kept) => kept
  | None =>
    let c =
      compositional(
        fresh(~policy=Additive, st.r),
        ~naming=false,
        {
          id,
          side,
          query,
        },
      );
    Stdlib.Hashtbl.replace(st.alone, (n, query.key), c.kept);
    c.kept;
  };

let names_asked =
    (st: state, id: Id.t, q: TypSlice.t, ~is_module: Typ.t => bool)
    : list((option(string), Id.Set.t)) =>
  switch (SliceMap.view(st.r, (id, Syn))) {
  | None => []
  | Some(ty) =>
    let names = SliceMap.only_names(~is_module, ty, TypSlice.typ(q));
    let one_by_one =
      switch (TypGap.entries(names)) {
      | [] => [(None, names)]
      | entries =>
        List.mapi(entries, ~f=(i, entry) =>
          (
            TypGap.entry_name(entry),
            TypGap.rebuild_entries(TypGap.unparen(names), (j, entry) =>
              i == j ? entry : TypGap.gap_entry
            ),
          )
        )
      };
    List.map(one_by_one, ~f=((name, ty)) => (name, TypSlice.of_typ(ty)))
    |> List.filter(~f=((_, q)) => !TypSlice.is_bot(q))
    |> List.map(~f=((name, q)) => (name, sliced_alone(st, (id, Syn), q)));
  };

let every_name = (st: state, id: Id.t): list((option(string), Id.Set.t)) =>
  switch (SliceMap.view(st.r, (id, Syn))) {
  | Some(ty) =>
    TypGap.rebuild_entries(TypGap.unparen(ty), (_, entry) =>
      TypGap.without_value(entry)
    )
    |> TypSlice.of_typ
    |> names_asked(st, id, ~is_module=_ => true)
  | None => []
  };

let rec meeting_groups =
        (st: state, arms: list(Id.t), q: Typ.t)
        : list((list(Id.t), TypSlice.t)) => {
  let leaves = List.concat_map(arms, ~f=SliceMap.value_leaves_of(st.r.map));
  let deeper = (parts, q) =>
    List.length(parts) > 1
      ? meeting_groups(st, List.map(parts, ~f=Exp.rep_id), q) : [];
  let bodies =
    List.filter_map(leaves, ~f=leaf =>
      switch (Exp.term_of(leaf)) {
      | Fun(_, body, _, _) => Some(body)
      | _ => None
      }
    );
  let quantified =
    List.filter_map(leaves, ~f=leaf =>
      switch (Exp.term_of(leaf)) {
      | TypFun(_, body, _) => Some(body)
      | _ => None
      }
    );
  let elements =
    List.concat_map(leaves, ~f=leaf =>
      switch (Exp.term_of(leaf)) {
      | ListLit((elements, _)) => elements
      | _ => []
      }
    );
  let entries =
    List.concat_map(leaves, ~f=leaf =>
      LabeledTupleStaticsHelpers.literal_entries(leaf)
      |> Option.value(~default=[])
      |> List.mapi(~f=(i, entry) =>
           (
             (TupleEntry.known_label_name(entry), i),
             TupleEntry.value(entry),
           )
         )
      |> List.append(
           _,
           SliceMap.member_values(leaf)
           |> List.map(~f=((name, value)) => ((Some(name), 0), value)),
         )
    );
  let places =
    List.map(entries, ~f=(((name, i), _)) =>
      Option.is_some(name) ? (name, 0) : (None, i)
    )
    |> List.dedup_and_sort(~compare=Poly.compare);
  let entry_groups =
    List.concat_map(
      places,
      ~f=((name, i)) => {
        let parts =
          List.filter(entries, ~f=(((name', i'), _)) =>
            Option.equal(String.equal, name, name')
            && (Option.is_some(name) || i == i')
          )
          |> List.map(~f=snd);
        let asked = TypGap.entries(TypGap.unparen(q));
        let part =
          switch (name) {
          | Some(name) =>
            List.find(asked, ~f=entry =>
              Option.exists(TypGap.entry_name(entry), ~f=String.equal(name))
            )
          | None => List.nth(asked, i)
          };
        deeper(
          parts,
          Option.value_map(part, ~default=TypGap.gap, ~f=TupleEntry.value),
        );
      },
    );
  [(arms, TypSlice.of_typ(q))]
  @ deeper(bodies, Slicer.part(TypGap.unparen(q), 1))
  @ deeper(quantified, Slicer.part(TypGap.unparen(q), 0))
  @ deeper(elements, Slicer.part(TypGap.unparen(q), 0))
  @ entry_groups;
};

type meeting_leaf =
  | Tuple_leaf({plain_shown: bool})
  | Module_leaf
  | Other_leaf({unlabelled_entries: bool});

let met_names =
    (st: state, arms: list(Id.t), q: TypSlice.t, ~hosted: Id.Set.t): Id.Set.t => {
  let leaves =
    List.concat_map(arms, ~f=SliceMap.value_leaves_of(st.r.map))
    |> List.filter(~f=leaf => Id.Set.mem(hosted, Exp.rep_id(leaf)));
  let kind = (leaf: Exp.t) =>
    switch (Exp.term_of(leaf)) {
    | Tuple([_, _, ..._] as entries) =>
      Tuple_leaf({
        plain_shown:
          List.exists(entries, ~f=entry =>
            Option.is_none(TupleEntry.known_label_name(entry))
            && SliceMap.shown(TupleEntry.value(entry), ~kept=hosted)
          ),
      })
    | Module(_) => Module_leaf
    | _ =>
      let entries =
        SliceMap.view(st.r, (Exp.rep_id(leaf), Syn))
        |> Option.value_map(~default=[], ~f=ty =>
             TypGap.entries(Slicer.shaped(ctx(st, Exp.rep_id(leaf)), ty))
           );
      Other_leaf({
        unlabelled_entries:
          List.length(entries) > 1
          && !List.for_all(entries, ~f=Slicer.labelled),
      });
    };
  let leaves =
    List.map(leaves, ~f=leaf =>
      (Exp.rep_id(leaf), kind(leaf), every_name(st, Exp.rep_id(leaf)))
    );
  let in_hosted_module = id =>
    Id.Map.find(st.r.map, id)
    |> Option.value_map(~default=[], ~f=Info.ancestors_of)
    |> List.exists(~f=a =>
         SliceMap.is_module(st.r.map, a) && Id.Set.mem(hosted, a)
       );
  let is_name = id =>
    switch (Id.Map.find(st.r.map, id)) {
    | Some(InfoLabel(_) as info) => Id.equal(Info.id_of(info), id)
    | Some(InfoPat({ user_term: { term: Var(_), _ }, _ })) => true
    | _ => false
    };
  let shown_beside = (leaf, name) =>
    List.exists(leaves, ~f=((other, _, names)) =>
      !Id.equal(other, leaf)
      && List.exists(names, ~f=((name', kept)) =>
           Option.equal(String.equal, name, name')
           && Id.Set.exists(kept, ~f=id =>
                is_name(id) && Id.Set.mem(hosted, id)
              )
         )
    );
  let beside_a_tuple = leaf =>
    List.exists(leaves, ~f=((other, kind, _)) =>
      switch (kind) {
      | Tuple_leaf(_)
      | Other_leaf({ unlabelled_entries: true }) => !Id.equal(other, leaf)
      | Module_leaf
      | Other_leaf({ unlabelled_entries: false }) => false
      }
    );
  let shown_names = (leaf, names) =>
    List.filter(names, ~f=((name, _)) => shown_beside(leaf, name))
    |> List.map(~f=snd);
  let shows_members = leaf =>
    Id.Set.exists(hosted, ~f=id =>
      !Id.equal(id, leaf) && SliceMap.within(st.r.map, ~outer=leaf, id)
    );
  List.concat_map(leaves, ~f=((leaf, kind, names)) =>
    switch (kind) {
    | Module_leaf when !beside_a_tuple(leaf) && !shows_members(leaf) => []
    | Module_leaf =>
      (
        beside_a_tuple(leaf)
          ? List.map(names, ~f=snd) : shown_names(leaf, names)
      )
      @ shown_names(
          leaf,
          names_asked(st, leaf, q, ~is_module=Lazy.force(st.is_module)),
        )
      |> List.map(~f=Id.Set.filter(~f=in_hosted_module))
    | Tuple_leaf({ plain_shown: true }) => shown_names(leaf, names)
    | Tuple_leaf({ plain_shown: false }) => []
    | Other_leaf(_) =>
      names_asked(st, leaf, q, ~is_module=Lazy.force(st.is_module))
      |> shown_names(leaf)
      |> List.map(~f=Id.Set.filter(~f=in_hosted_module))
    }
  )
  |> Id.Set.union_list;
};

let expectation_shown =
    (st: state, c: SliceMap.label_evidence, kept: Id.Set.t): bool => {
  let labels =
    sliced_alone(st, (c.expecting, Ana), TypSlice.of_typ(c.expected))
    |> Id.Set.filter(~f=id =>
         !SliceMap.within(st.r.map, ~outer=c.expecting, id)
         && Id.Map.find(st.r.map, id)
         |> Option.exists(~f=SliceMap.is_label)
       );
  let entry_shown = label =>
    Id.Map.find(st.r.map, label)
    |> Option.value_map(~default=[], ~f=SliceMap.hosts_of(st.r.map))
    |> List.find(~f=host => !Id.equal(host, label))
    |> Option.exists(~f=Id.Set.mem(kept));
  Id.Set.is_empty(labels)
  || !Id.Set.is_empty(Id.Set.inter(labels, kept))
  || Id.Set.exists(labels, ~f=entry_shown);
};

let label_evidence = (~written, st: state, kept: Id.Set.t): Id.Set.t =>
  Lazy.force(st.label_evidence)
  |> List.filter(~f=(c: SliceMap.label_evidence) =>
       Bool.equal(c.written, written)
       && List.exists(c.decides, ~f=Id.Set.mem(kept))
       && Option.for_all(c.annotation, ~f=nodes =>
            !Id.Set.is_empty(Id.Set.inter(nodes, kept))
          )
       && expectation_shown(st, c, kept)
     )
  |> List.concat_map(~f=(c: SliceMap.label_evidence) => c.evidence)
  |> List.fold(~init=Id.Set.empty, ~f=(acc, (arm, q)) =>
       Id.Set.union(acc, sliced_alone(st, (arm, Syn), TypSlice.of_typ(q)))
     );

let label_put_around = (st: state, id: Id.t): option(Typ.t) =>
  switch (Id.Map.find(st.r.map, id)) {
  | Some(
      InfoExp({
        label_inference: Some(SingletonLabelInference({ label, _ })),
        _,
      }),
    ) =>
    Some(Typ.temp(Prod([Typ.labeled_entry(label, TypGap.gap)])))
  | _ => None
  };

let label_sources = (st: state, kept: Id.Set.t): Id.Set.t =>
  Stdlib.Hashtbl.fold(
    (case, arms, acc) => {
      let (filled, written) =
        List.filter(arms, ~f=Id.Set.mem(kept))
        |> List.partition_tf(~f=SliceMap.given_label(st.r.map));
      switch (filled, written, one_label(st, case)) {
      | ([arm, ..._], [_, ..._], Some((_, labelling))) =>
        Id.Set.union(
          acc,
          sliced_alone(
            st,
            (arm, Ana),
            TypSlice.of_typ(labelling(TypGap.gap)),
          ),
        )
      | _ => acc
      };
    },
    st.arms,
    Id.Set.empty,
  );

let hole_labels = (st: state, kept: Id.Set.t): Id.Set.t =>
  Lazy.force(st.written_labels)
  |> List.filter(~f=((entry, _)) => Id.Set.mem(kept, entry))
  |> List.map(~f=snd)
  |> Id.Set.of_list;

let deciding_labels = (st: state): Id.Set.t => {
  let map = st.r.map;
  let probed_inside = arm => {
    let outer = SliceMap.label_passed_from(map, arm);
    List.exists(st.probes, ~f=p => SliceMap.within(map, ~outer, p.id));
  };
  Lazy.force(st.label_evidence)
  |> List.concat_map(~f=(c: SliceMap.label_evidence) => c.evidence)
  |> List.filter(~f=((arm, _)) => probed_inside(arm))
  |> List.fold(~init=Id.Set.empty, ~f=(acc, (arm, q)) =>
       sliced_alone(st, (arm, Syn), TypSlice.of_typ(q))
       |> Id.Set.filter(~f=SliceMap.within(map, ~outer=arm))
       |> Id.Set.union(_, Id.Set.of_list(SliceMap.path_to_label(map, arm)))
       |> Id.Set.union(acc)
     );
};

let lifted_at = (st: state, id: Id.t): option((Id.t, Typ.t)) => {
  let rec climb = (id, hosts) =>
    switch (label_put_around(st, id), hosts) {
    | (Some(label), _) => Some((id, label))
    | (None, [host, ...hosts])
        when SliceMap.gives_value(st.r.map, ~host, id) =>
      climb(host, hosts)
    | (None, _) => None
    };
  Id.Map.find(st.r.map, id)
  |> Option.bind(~f=info => climb(id, SliceMap.hosts_of(st.r.map, info)));
};

let lifted_branches =
    (st: state, ~asked: list(Id.t), kept: Id.Set.t): Id.Set.t =>
  List.filter(asked, ~f=id =>
    !List.is_empty(SliceMap.branch_leaves(st.r.map, id))
  )
  |> List.filter_map(~f=lifted_at(st))
  |> List.dedup_and_sort(~compare=((a, _), (b, _)) => Id.compare(a, b))
  |> List.filter(~f=((id, label)) =>
       Id.Set.is_subset(
         sliced_alone(st, (id, Ana), TypSlice.of_typ(label))
         |> Id.Set.filter(~f=part =>
              !SliceMap.within(st.r.map, ~outer=id, part)
              && !(
                   Id.Map.find(st.r.map, part)
                   |> Option.exists(~f=SliceMap.is_label)
                 )
            ),
         ~of_=kept,
       )
     )
  |> List.concat_map(~f=((id, _)) => SliceMap.branch_leaves(st.r.map, id))
  |> List.fold(~init=Id.Set.empty, ~f=(acc, (leaf, ty)) =>
       Id.Set.union(
         acc,
         sliced_alone(
           st,
           (leaf, Syn),
           TypSlice.of_typ(Slicer.outermost(ty)),
         ),
       )
     );

let label_choices = (st: state, kept: Id.Set.t): Id.Set.t => {
  let kept = Id.Set.union(kept, label_evidence(~written=true, st, kept));
  let kept = Id.Set.union(kept, label_evidence(~written=false, st, kept));
  Id.Set.union(kept, label_sources(st, kept))
  |> SliceMap.ancestors_closed(st.r.map);
};

let names_variable: Typ.t => bool =
  TypWalk.somewhere(t =>
    switch (Typ.term_of(t)) {
    | Var(_) => true
    | _ => false
    }
  );

let quantified_alike =
    (st: state, ~asked: Id.t => list(Typ.t), kept: Id.Set.t): Id.Set.t =>
  SliceMap.requantified_fixes(st.r.map, kept)
  |> List.filter(~f=((id, _)) =>
       List.exists(asked(id), ~f=names_variable)
     )
  |> List.map(~f=((id, shown)) =>
       sliced_alone(
         st,
         (id, Ana),
         SliceMap.view(st.r, (id, Ana))
         |> Option.value_map(~default=TypGap.gap, ~f=ana =>
              Slicer.within(ctx(st, id), ana, shown)
            )
         |> TypSlice.of_typ,
       )
     )
  |> Id.Set.union_list;

let quantified_alike_in = (st: state, kept: Id.Set.t): Id.Set.t =>
  quantified_alike(st, kept, ~asked=id =>
    Stdlib.Hashtbl.fold(
      (_, c, acc) => [TypSlice.typ(demand_in(c, (id, Ana))), ...acc],
      st.contrib,
      [],
    )
  );

let closed = (st: state): (Id.Set.t, Id.Set.t) =>
  switch (st.closed) {
  | Some(closed) => closed
  | None =>
    let hosted = SliceMap.ancestors_closed(st.r.map, raw_kept(st));
    let joint = List.length(st.probes) > 1;
    let in_module =
      List.exists(st.probes, ~f=p => SliceMap.item(st.r.map, p.id));
    let joins =
      Stdlib.Hashtbl.fold(
        (case, arms, found) =>
          found
          || Id.Set.mem(hosted, case)
          && List.count(arms, ~f=Id.Set.mem(hosted)) > 1,
        st.arms,
        false,
      );
    let asks_module =
      Stdlib.Hashtbl.fold(
        (_, c, found) =>
          found
          || Stdlib.Hashtbl.fold(
               ((id, side), _, found) =>
                 found
                 || Poly.equal(side, Syn)
                 && SliceMap.is_module(st.r.map, id),
               c.demand,
               false,
             ),
        st.contrib,
        false,
      );
    let asks_slot = (~named, tuple, slot) =>
      Stdlib.Hashtbl.fold(
        (_, c, found) =>
          found
          || {
            let part =
              Slicer.slot(
                Slicer.shaped(
                  ctx(st, tuple),
                  TypSlice.typ(demand_in(c, (tuple, Syn))),
                ),
                slot,
              );
            !TypGap.is_gap_entry(part) && (named || !Slicer.only_name(part));
          },
        st.contrib,
        false,
      );
    let synthesised =
      lazy(
        Stdlib.Hashtbl.fold(
          (_, c: contribution, acc) =>
            Stdlib.Hashtbl.fold(
              ((id, side), q, acc) =>
                equal_side(side, Syn) && !TypSlice.is_bot(q)
                  ? [id, ...acc] : acc,
              c.demand,
              acc,
            ),
          st.contrib,
          [],
        )
        |> List.dedup_and_sort(~compare=Id.compare)
      );
    let (added, spread) =
      if (joint || in_module || asks_module || joins) {
        let signings = Lazy.force(st.signings);
        let parts =
          Stdlib.Hashtbl.fold(
            (_, c, acc) =>
              [(c, SliceMap.ancestors_closed(st.r.map, c.kept)), ...acc],
            st.contrib,
            [],
          );
        let named = s =>
          parts
          |> List.concat_map(~f=((c, _)) =>
               Slicer.labels(
                 TypSlice.typ(demand_in(c, (s.SliceMap.signed, Syn))),
               )
             );
        let expected = id =>
          List.exists(parts, ~f=((c, kept)) =>
            !Id.Set.mem(kept, id)
            && !TypSlice.is_bot(demand_in(c, (id, Ana)))
          );
        let asked = id =>
          List.exists(parts, ~f=((c, _)) =>
            !TypSlice.is_bot(demand_in(c, (id, Syn)))
          );
        let met_arms = (~init, ~f) =>
          Stdlib.Hashtbl.fold(
            (case, arms, acc) => {
              let q =
                TypSlice.joins(
                  ctx(st, case),
                  List.map(parts, ~f=((c, _)) =>
                    demand_in(c, (case, Syn))
                  ),
                );
              let q = SliceMap.at_arms(st.r.map, case, q);
              TypSlice.is_bot(q)
              || List.count(arms, ~f=Id.Set.mem(hosted)) < 2
                ? acc
                : f(acc, ~case, List.filter(arms, ~f=Id.Set.mem(hosted)), q);
            },
            st.arms,
            init,
          );
        let asked_names =
          lazy(
            List.concat_map(parts, ~f=((c, _)) =>
              Stdlib.Hashtbl.fold(
                ((id, _), q, acc) =>
                  Slicer.labels(
                    Slicer.shaped(ctx(st, id), TypSlice.typ(q)),
                  )
                  @ acc,
                c.demand,
                [],
              )
            )
          );
        let facing_labels = kept =>
          Id.Set.union(
            SliceMap.labels_of_shaped_entries(
              st.r.map,
              ~asked=
                (
                  joint || joins
                    ? Lazy.force(asked_names)
                    : SliceMap.member_names(st.r.map, kept)
                )
                @ SliceMap.label_names(st.r.map, kept),
              kept,
            ),
            met_arms(~init=Id.Set.empty, ~f=(acc, ~case as _, arms, q) =>
              meeting_groups(st, arms, TypSlice.typ(q))
              |> List.concat_map(~f=((arms, q)) =>
                   [
                     met_names(st, arms, q, ~hosted=kept),
                     ...List.map(arms, ~f=arm =>
                          SliceMap.labels_of_kept_entries(
                            st.r.map,
                            ~arm,
                            ~asked=TypGap.unparen(TypSlice.typ(q)),
                            kept,
                          )
                        ),
                   ]
                 )
              |> List.fold(~init=acc, ~f=Id.Set.union)
            ),
          );
        let rec spread_labels = kept => {
          let more = facing_labels(kept);
          Id.Set.is_subset(more, ~of_=kept)
            ? Id.Set.empty
            : Id.Set.union(
                more,
                spread_labels(
                  SliceMap.ancestors_closed(
                    st.r.map,
                    Id.Set.union(kept, more),
                  ),
                ),
              );
        };
        let unlike_arms = () =>
          SliceMap.unlike_kept_parts(
            st.r.map,
            ~arms=
              met_arms(~init=[], ~f=(acc, ~case as _, arms, _) => arms @ acc),
            hosted,
          );
        let nested_clashes = () =>
          met_arms(
            ~init=[],
            ~f=(acc, ~case, arms, _) => {
              let joined =
                SliceMap.view(st.r, (case, Syn))
                |> Option.value(~default=TypGap.gap)
                |> TypSlice.of_typ
                |> SliceMap.at_arms(st.r.map, case)
                |> TypSlice.typ;
              List.concat_map(
                arms,
                ~f=SliceMap.nested_clashes(st.r.map, ~joined),
              )
              @ acc;
            },
          )
          |> List.filter(~f=(c: SliceMap.nested_clash) => {
               let leaves = SliceMap.value_leaves_of(st.r.map);
               let shown = arm =>
                 List.exists(leaves(arm), ~f=SliceMap.shown(~kept=hosted));
               let shown_beyond = ((arm, joined)) =>
                 List.exists(leaves(arm), ~f=leaf =>
                   !
                     Slicer.is_gap(
                       Slicer.beyond(
                         ctx(st, Exp.rep_id(leaf)),
                         joined,
                         SliceMap.type_shown(st.r.map, leaf, ~kept=hosted),
                       ),
                     )
                 );
               let asked_beyond = ((arm, joined)) =>
                 List.exists(
                   [arm, ...List.map(leaves(arm), ~f=Exp.rep_id)], ~f=id =>
                   List.exists(parts, ~f=((c, _)) =>
                     !
                       Slicer.is_gap(
                         Slicer.beyond(
                           ctx(st, id),
                           joined,
                           TypSlice.typ(demand_in(c, (id, Syn))),
                         ),
                       )
                   )
                 );
               List.exists(c.clashing, ~f=shown)
               || List.exists(c.met, ~f=met =>
                    asked_beyond(met) || shown_beyond(met)
                  );
             })
          |> List.concat_map(~f=(c: SliceMap.nested_clash) => c.evidence)
          |> List.map(~f=((n, ty)) =>
               sliced_alone(st, n, TypSlice.of_typ(ty))
             )
          |> Id.Set.union_list;
        let steps =
          [SliceMap.named_entries(st.r.map, signings, ~named, hosted)]
          @ (
            joint
              ? [
                SliceMap.binders_signed(
                  st.r.map,
                  Lazy.force(st.quantifiers),
                  ~queried=
                    List.map(st.probes, ~f=p =>
                      SliceMap.view(st.r, key(p))
                      |> Option.value_map(~default=Id.Set.empty, ~f=whole =>
                           SliceMap.quantified_in(
                             whole,
                             TypSlice.typ(p.query),
                           )
                         )
                    )
                    |> Id.Set.union_list,
                  hosted,
                ),
                List.map(st.probes, ~f=p =>
                  SliceMap.names_around_type(st.r.map, p.id)
                )
                |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union),
                SliceMap.with_shared_arities(
                  Lazy.force(st.shared_arities),
                  ~asked=Lazy.force(synthesised),
                  hosted,
                ),
                unlike_arms(),
                nested_clashes(),
                quantified_alike_in(st, hosted),
                SliceMap.lone_names(
                  signings,
                  ~written=Lazy.force(st.written),
                  ~expected,
                  hosted,
                ),
                SliceMap.lone_signature_names(
                  st.r.map,
                  signings,
                  ~asked,
                  hosted,
                ),
              ]
              : []
          )
          |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);
        (
          steps,
          joint || joins || asks_module ? spread_labels : (_ => Id.Set.empty),
        );
      } else {
        (Id.Set.empty, (_ => Id.Set.empty));
      };
    let expects = value =>
      Stdlib.Hashtbl.fold(
        (_, c, found) =>
          found || !TypSlice.is_bot(demand_in(c, (value, Ana))),
        st.contrib,
        false,
      );
    let placing = kept =>
      switch (Lazy.force(st.shifted_entries)) {
      | [] => Id.Set.empty
      | entries =>
        SliceMap.placing_labels(entries, ~asks_slot, ~expects, kept)
        |> Id.Set.filter(~f=Id.Map.mem(st.r.map))
      };
    let settling_order_of = (contributions, kept) =>
      SliceMap.labels_agreeing(Lazy.force(st.checked_labels), kept)
      |> Id.Set.union(
           switch (Lazy.force(st.shifted_entries)) {
           | [] => Id.Set.empty
           | entries =>
             SliceMap.labels_settling_order(
               st.r.map,
               entries,
               ~meets=
                 Stdlib.Hashtbl.fold(
                   (case, arms, acc) => {
                     let arms = List.filter(arms, ~f=Id.Set.mem(kept));
                     let asked =
                       List.exists(contributions, ~f=c =>
                         !TypSlice.is_bot(demand_in(c, (case, Slicer.Syn)))
                       );
                     asked && List.length(arms) > 1 ? [arms, ...acc] : acc;
                   },
                   st.arms,
                   [],
                 ),
               kept,
             )
             |> Id.Set.filter(~f=Id.Map.mem(st.r.map))
           },
         );
    let contributions =
      Stdlib.Hashtbl.fold((_, c, acc) => [c, ...acc], st.contrib, []);
    let settling_order = settling_order_of(contributions);
    let settling_each_alone = _ =>
      List.map(contributions, ~f=c =>
        settling_order_of([c], SliceMap.ancestors_closed(st.r.map, c.kept))
      )
      |> Id.Set.union_list;
    let closed_with = added =>
      SliceMap.ancestors_closed(st.r.map, Id.Set.union(hosted, added));
    let failing = added =>
      JointProbe.failing_in(
        st.r,
        List.filter(st.probes, ~f=p =>
          Id.Set.mem(Lazy.force(st.written), p.id)
        ),
        retyped(st, SliceMap.omitted_of(st.r.map, closed_with(added))),
      )
      |> List.length;
    let missing = (added, evidence) => {
      let kept = closed_with(added);
      let more = evidence(kept);
      Id.Set.is_subset(more, ~of_=kept) ? Id.Set.empty : more;
    };
    let added = Id.Set.union(added, missing(added, spread));
    let whole_lifts = lifted_branches(st, ~asked=Lazy.force(synthesised));
    let deciding = [
      whole_lifts,
      label_evidence(~written=true, st),
      label_evidence(~written=false, st),
      label_sources(st),
      whole_lifts,
      spread,
    ];
    let always = joint && !Poly.equal(st.policy, Refined);
    let settled =
      always
        ? List.fold(
            [settling_each_alone, placing, settling_order, ...deciding],
            ~init=added,
            ~f=(added, evidence) =>
            Id.Set.union(added, missing(added, evidence))
          )
        : joint
            ? added
            : List.fold(
                [settling_order, spread], ~init=added, ~f=(added, evidence) =>
                Id.Set.union(added, missing(added, evidence))
              );
    let repaired =
      List.fold(
        st.repairs
          ? (always ? [] : [placing, settling_order, ...deciding])
            @ [hole_labels(st)]
          : [],
        ~init=settled,
        ~f=(added, evidence) => {
          let more = missing(added, evidence);
          Id.Set.is_empty(more) || failing(added) == 0
            ? added : Id.Set.union(added, more);
        },
      );
    let added =
      Id.Set.equal(repaired, settled)
      || failing(repaired) < failing(settled)
        ? repaired : settled;
    let kept =
      Id.Set.is_empty(added)
        ? hosted
        : SliceMap.ancestors_closed(st.r.map, Id.Set.union(hosted, added));
    let settled_by = Id.Set.inter(settling_order(kept), kept);
    let added = Id.Set.union(added, settled_by);
    st.closed = Some((added, kept));
    (added, kept);
  };

let kept = (st: state): Id.Set.t => snd(closed(st));

let asked = (st: state): Id.Set.t =>
  Stdlib.Hashtbl.fold(
    (_, c, acc) => Id.Set.union(acc, c.asked_ids),
    st.contrib,
    fst(closed(st)),
  );

let omitted = (st: state): Id.Set.t =>
  Id.Set.union(
    SliceMap.omitted_of(st.r.map, kept(st)),
    SliceMap.idle_items(Lazy.force(st.untyped_items), kept(st)),
  );

let contribution = (st: state, n: node): option(contribution) =>
  Stdlib.Hashtbl.find_opt(st.contrib, n);

let joint_demand = (st: state, (id, _) as n: node): TypSlice.t =>
  Stdlib.Hashtbl.fold(
    (_, c, acc) => TypSlice.join(ctx(st, id), acc, demand_in(c, n)),
    st.contrib,
    TypSlice.bot,
  );

let context = (st: state): list((Id.t, TypSlice.t)) =>
  Stdlib.Hashtbl.fold(
    (_, c, acc) =>
      List.fold(c.context, ~init=acc, ~f=(acc, (b, s)) =>
        switch (List.Assoc.find(acc, b, ~equal=Id.equal)) {
        | Some(old) => [
            (b, TypSlice.join(ctx(st, b), old, s)),
            ...List.Assoc.remove(acc, b, ~equal=Id.equal),
          ]
        | None => [(b, s), ...acc]
        }
      ),
    st.contrib,
    [],
  );

type share = {
  own: Id.Set.t,
  shared: Id.Set.t,
};

let hover = (st: state, n: node): share =>
  switch (Stdlib.Hashtbl.find_opt(st.contrib, n)) {
  | None => {
      own: Id.Set.empty,
      shared: Id.Set.empty,
    }
  | Some(c) =>
    let elsewhere =
      others(st, n)
      |> List.fold(~init=Id.Set.empty, ~f=(acc, o: contribution) =>
           Id.Set.union(acc, o.kept)
         );
    {
      own: Id.Set.diff(c.kept, elsewhere),
      shared: Id.Set.inter(c.kept, elsewhere),
    };
  };

type relevance = {
  probe,
  part: TypSlice.t,
  here: TypSlice.t,
};

let reaches = (c: contribution, id: Id.t): bool =>
  Id.Set.mem(c.kept, id)
  || !TypSlice.is_bot(demand_in(c, (id, Syn)))
  || !TypSlice.is_bot(demand_in(c, (id, Ana)));

let relevant = (st: state, id: Id.t): list(relevance) =>
  st.probes
  |> List.filter_map(~f=p =>
       switch (Stdlib.Hashtbl.find_opt(st.contrib, key(p))) {
       | Some(c) when reaches(c, id) =>
         let part =
           TypSlice.atoms(p.query)
           |> List.filter(~f=a =>
                reaches(
                  evaluate(
                    st,
                    {
                      ...p,
                      query: a,
                    },
                  ),
                  id,
                )
              )
           |> TypSlice.joins(ctx(st, p.id));
         let here =
           TypSlice.join(
             ctx(st, id),
             demand_in(c, (id, Syn)),
             demand_in(c, (id, Ana)),
           );
         Some({
           probe: p,
           part,
           here,
         });
       | _ => None
       }
     );
