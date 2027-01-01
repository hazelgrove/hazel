/* Explanation modes over joint probes: full, minimal efforts, and a monotone lattice history. */

open Poly;
open Util;

type effort =
  | Min
  | Med
  | Max;

type mode =
  | Full
  | Minimal(effort);

type settings = {
  mode,
  monotonic: bool,
};

let default = {
  mode: Minimal(Min),
  monotonic: true,
};

let efforts = [Min, Med, Max];

let modes = [Full, ...List.map(efforts, ~f=e => Minimal(e))];

let monotone_by_construction =
  fun
  | Full
  | Minimal(Min) => true
  | Minimal(Med | Max) => false;

let toggleable = (m: mode): bool => !monotone_by_construction(m);

let monotonic = (s: settings): bool =>
  monotone_by_construction(s.mode) || s.monotonic;

let effort_name =
  fun
  | Min => "min"
  | Med => "med"
  | Max => "max";

let mode_name =
  fun
  | Full => "full"
  | Minimal(e) => effort_name(e);

let settings_name = (s: settings): string =>
  mode_name(s.mode)
  ++ (toggleable(s.mode) && s.monotonic ? " monotonic" : "");

type query = list(JointLive.probe);

let find = (q: query, n: JointLive.node): TypSlice.t =>
  switch (List.find(q, ~f=p => JointLive.key(p) == n)) {
  | Some(p) => p.query
  | None => TypSlice.bot
  };

let normal = (r: SliceMap.t, q: query): query => {
  let keys = List.dedup_and_sort(List.map(q, ~f=JointLive.key), ~compare);
  List.filter_map(
    keys,
    ~f=((id, side) as n): option(JointLive.probe) => {
      let s =
        TypSlice.joins(
          SliceMap.ctx_at(r, id),
          List.filter_map(q, ~f=(p: JointLive.probe) =>
            JointLive.key(p) == n ? Some(p.query) : None
          ),
        );
      TypSlice.is_bot(s)
        ? None
        : Some({
            id,
            side,
            query: s,
          });
    },
  );
};

let leq = (r: SliceMap.t, a: query, b: query): bool =>
  List.for_all(a, ~f=(p: JointLive.probe) =>
    TypSlice.leq(
      SliceMap.ctx_at(r, p.id),
      p.query,
      find(b, JointLive.key(p)),
    )
  );

let meet = (r: SliceMap.t, a: query, b: query): query =>
  normal(
    r,
    List.map(a, ~f=(p: JointLive.probe) =>
      {
        ...p,
        query:
          TypSlice.meet(
            SliceMap.ctx_at(r, p.id),
            p.query,
            find(b, JointLive.key(p)),
          ),
      }
    ),
  );

let same = (a: query, b: query): bool =>
  List.equal(
    (p: JointLive.probe, x: JointLive.probe) =>
      JointLive.key(p) == JointLive.key(x)
      && TypSlice.equal(p.query, x.query),
    a,
    b,
  );

let join = (r: SliceMap.t, a: query, b: query): query => normal(r, a @ b);

type pending = {
  locked: Id.Set.t,
  tried: Id.Set.t,
};

type slice = {
  omitted: Id.Set.t,
  present: Id.Set.t,
  structural: Id.Set.t,
  pending: option(pending),
};

type step = {
  query,
  slice,
};

type t = {
  r: SliceMap.t,
  mutable settings,
  mutable current: option(step),
  mutable live: option(JointLive.state),
  budget: (unit, unit) => bool,
};

let create = (~settings=default, ~budget=((), ()) => false, r): t => {
  r,
  settings,
  current: None,
  live: None,
  budget,
};

let reset = (t: t) => {
  t.current = None;
  t.live = None;
};

let set_settings = (t: t, s: settings) =>
  if (t.settings != s) {
    t.settings = s;
    reset(t);
  };

let of_omitted = (r: SliceMap.t, omitted: Id.Set.t): slice => {
  omitted,
  present: JointMinimise.present(r, omitted),
  structural: Id.Set.empty,
  pending: None,
};

let needed = (s: slice): Id.Set.t => Id.Set.diff(s.present, s.structural);

let within = (a: slice, b: slice): bool =>
  Id.Set.is_subset(a.present, ~of_=b.present);

let valid = (t: t, q: query, s: slice): bool =>
  JointMinimise.satisfied(t.r, q, s.omitted);

let policy = (s: settings): JointLive.policy =>
  switch (s.mode) {
  | Full => JointLive.Full
  | Minimal(Min) => JointLive.Additive
  | Minimal(Med | Max) => s.monotonic ? JointLive.Explored : JointLive.Refined
  };

let refine =
    (t: t, ~keep=Id.Set.empty, ~tried=?, q: query, from: slice): slice => {
  let start =
    JointMinimise.satisfied(t.r, q, from.omitted)
      ? from.omitted : Id.Set.empty;
  let d =
    JointMinimise.descend(~stop=t.budget(), ~keep, ~tried?, t.r, q, start);
  let o = d.omitted;
  let held = JointMinimise.present(t.r, o);
  let pruned =
    Id.Set.union(o, Id.Set.diff(SliceMap.omitted_of(t.r.map, held), keep));
  {
    ...of_omitted(t.r, JointMinimise.satisfied(t.r, q, pruned) ? pruned : o),
    pending:
      Option.map(d.interrupted, ~f=tried =>
        {
          locked: keep,
          tried,
        }
      ),
  };
};

let sync = (t: t, q: query): JointLive.state => {
  let st =
    switch (t.live) {
    | Some(st) => st
    | None =>
      let st = JointLive.create(~policy=policy(t.settings), t.r);
      t.live = Some(st);
      st;
    };
  let gone =
    List.filter(st.probes, ~f=(p: JointLive.probe) =>
      TypSlice.is_bot(find(q, JointLive.key(p)))
    );
  List.iter(gone, ~f=p => JointLive.unpin(st, JointLive.key(p)));
  List.iter(q, ~f=(p: JointLive.probe) =>
    if (!
          List.exists(st.probes, ~f=(x: JointLive.probe) =>
            JointLive.key(x) == JointLive.key(p)
            && TypSlice.equal(x.query, p.query)
          )) {
      JointLive.pin(st, p);
    }
  );
  st;
};

let union = (r, a: slice, b: slice): slice =>
  of_omitted(r, Id.Set.inter(a.omitted, b.omitted));

let max_slice = (t: t, q: query, med: slice): slice =>
  switch (t.current) {
  | Some({ query, slice: { pending: Some({ locked, tried }), _ } as slice })
      when same(query, q) =>
    refine(t, ~keep=locked, ~tried, q, slice)
  | Some(prev)
      when
        monotonic(t.settings)
        && (
          same(prev.query, q)
          || leq(t.r, q, prev.query)
          && leq(t.r, prev.query, q)
          && JointMinimise.satisfied(t.r, q, prev.slice.omitted)
        ) =>
    prev.slice
  | Some(prev) when monotonic(t.settings) && leq(t.r, q, prev.query) =>
    refine(t, q, prev.slice)
  | Some(prev) when monotonic(t.settings) && leq(t.r, prev.query, q) =>
    let keep =
      switch (prev.slice.pending) {
      | Some({ locked, _ }) => locked
      | None => prev.slice.present
      };
    refine(t, ~keep, q, union(t.r, med, prev.slice));
  | _ => refine(t, q, med)
  };

let within_slice = (t: t, q: query, s: slice): option(JointLive.state) =>
  switch (
    SliceMap.trace(
      t.r.ctx,
      SliceReconstruct.reconstruct(s.omitted, t.r.term),
    )
  ) {
  | exception _ => None
  | r =>
    let st = JointLive.create(~policy=policy(t.settings), r);
    List.iter(q, ~f=JointLive.pin(st));
    Some(st);
  };

let solve = (t: t, q: query): slice => {
  let q = normal(t.r, q);
  let st = sync(t, q);
  let s = of_omitted(t.r, JointLive.omitted(st));
  let is_max = t.settings.mode == Minimal(Max) && q != [];
  let earlier =
    switch (t.current) {
    | Some(prev)
        when is_max && monotonic(t.settings) && leq(t.r, prev.query, q) =>
      needed(prev.slice)
    | _ => Id.Set.empty
    };
  let relied =
    List.concat_map(q, ~f=(p: JointLive.probe) =>
      (
        Slicer.equal_side(p.side, Ana)
        && (
          SliceMap.takes_label(t.r.map, p.id)
          || Option.is_some(JointLive.lifted_at(st, p.id))
        )
          ? [p.id] : []
      )
      @ SliceMap.label_holders(t.r.map, p.id)
      @ SliceMap.recursion_heads(t.r.map, p.id)
    )
    |> Id.Set.of_list;
  let med = s;
  let s = is_max ? max_slice(t, q, s) : s;
  let asked =
    Id.Set.equal(s.present, med.present)
      ? JointLive.asked(st)
      : within_slice(t, q, s)
        |> Option.value_map(~default=Id.Set.empty, ~f=JointLive.asked)
        |> Id.Set.union(JointLive.asked(st));
  let lone_entries =
    Id.Set.to_list(asked)
    |> List.concat_map(~f=SliceMap.label_holders(t.r.map))
    |> List.filter(~f=SliceMap.lone_entry(t.r.map))
    |> Id.Set.of_list;
  let recursive_definitions =
    Id.Set.to_list(asked)
    |> List.concat_map(~f=SliceMap.recursion_heads(t.r.map))
    |> Id.Set.of_list;
  let relied =
    Id.Set.union(relied, lone_entries)
    |> Id.Set.union(recursive_definitions)
    |> Id.Set.union(JointLive.deciding_labels(st));
  let s = {
    ...s,
    structural:
      SliceMap.structural(
        t.r.map,
        ~kept=is_max ? JointLive.kept(st) : s.present,
        ~asked=Id.Set.union(Id.Set.union(asked, earlier), relied),
        s.present,
      ),
  };
  t.current =
    Some({
      query: q,
      slice: s,
    });
  s;
};

let resume = (t: t, q: query, slice: slice): slice => {
  let t = create(~settings=t.settings, ~budget=t.budget, t.r);
  t.current =
    Some({
      query: normal(t.r, q),
      slice,
    });
  solve(t, q);
};

let solo = (t: t, p: JointLive.probe): slice =>
  solve(create(~settings=t.settings, ~budget=t.budget, t.r), [p]);

let atom = (r: SliceMap.t, n: JointLive.node, pos: list(int)): TypSlice.t => {
  let whole = JointLive.whole(r, n);
  TypSlice.of_paths(
    TypSlice.typ(whole),
    List.filter(TypSlice.paths(whole), ~f=TypGap.is_prefix(pos)),
  );
};

let source_display =
    (~region: option(Id.Set.t), sources: list(Id.t)): list((Id.t, bool)) =>
  switch (region) {
  | Some(region) when List.exists(sources, ~f=Id.Set.mem(region)) =>
    List.map(sources, ~f=id => (id, Id.Set.mem(region, id)))
  | _ => List.map(sources, ~f=id => (id, true))
  };

let candidates =
    (r: SliceMap.t, (id, side): JointLive.node, pos): list(Id.t) =>
  switch (
    SliceMap.view(r, (id, side)) |> Option.bind(~f=ty => TypGap.at(ty, pos))
  ) {
  | Some(t) =>
    TypSource.sources(
      r.map,
      Typ.valid_ids(IdTagged.ids(Typ.strip_wrappers(t))),
    )
  | None => []
  };
