/* Joint slicing over the editor's statics probes: explanation settings, pinned and unpinned probes, hover. */

open Poly;
open Js_of_ocaml;
open Haz3lcore;
open Language;

type entry = {
  id: Id.t,
  side: Slicer.side,
  pinned: bool,
  folds: list(TypFold.t),
};

type trial = {
  base: JointExplain.query,
  probe: JointLive.probe,
  tried: JointExplain.t,
  slice: JointExplain.slice,
};

type live = {
  map: Statics.Map.t,
  r: SliceMap.t,
  mutable ex: JointExplain.t,
  mutable solved: option((JointExplain.query, JointExplain.slice)),
  solos: Stdlib.Hashtbl.t((JointLive.node, TypSlice.t), JointExplain.slice),
  mutable trial: option(trial),
  mutable parts:
    list((JointExplain.slice, JointLive.probe, JointExplain.slice)),
  mutable demand: option((JointExplain.query, JointLive.state)),
};

let live: ref(option(live)) = ref(None);
let settings: ref(JointExplain.settings) = ref(JointExplain.default);
let fold_mode: ref(bool) = ref(false);
let hovered: ref(option(JointLive.node)) = ref(None);
let cursor: ref(option(Id.t)) = ref(None);

let released: ref(list(JointLive.node)) = ref([]);

let release = (ks: list(JointLive.node)): unit => released := ks;

let () = JointProbeMarks.release := release;

let set_cursor = (id: option(Id.t)): unit =>
  if (cursor^ != id) {
    cursor := id;
    released := [];
  };
let rerender: ref(unit => unit) = ref(() => ());

let now = (): float => Js.to_float(Js.date##now);

let budget = (ms: float, ()) => {
  let start = now();
  () => now() -. start > ms;
};

let entries = (z: Zipper.t, info_map: Statics.Map.t): list(entry) =>
  z.refractors.manuals
  |> List.rev
  |> List.concat_map(~f=((id, e: Refractors.entry)) =>
       e.kind == Statics
         ? TypeProj.decode(e.model)
           |> TypeProj.distinct(Statics.Map.lookup(id, info_map))
           |> List.map(~f=snd)
           |> List.filter_map(~f=(p: TypeProj.probe) =>
                TypeProj.to_side(
                  TypeProj.effective(
                    Statics.Map.lookup(id, info_map),
                    p.side,
                  ),
                )
                |> Option.map(~f=side =>
                     {
                       id,
                       side,
                       pinned: p.pinned,
                       folds: p.folds,
                     }
                   )
              )
         : []
     );

let key = (e: entry): JointLive.node => (e.id, e.side);

let probe_of = (r: SliceMap.t, e: entry): option(JointLive.probe) => {
  let whole = JointLive.whole(r, key(e));
  let query = TypFold.query(whole, e.folds);
  TypSlice.is_bot(query)
    ? None
    : Some({
        id: e.id,
        side: e.side,
        query,
      });
};

let ids_of = (m: Statics.Map.t): list(Id.t) =>
  Id.Map.fold(m, ~init=[], ~f=(~key, ~data, acc) =>
    ((id, _, acc) => [id, ...acc])(key, data, acc)
  );

let fresh_live = (info_map: Statics.Map.t, r: SliceMap.t): live => {
  map: info_map,
  r,
  ex: JointExplain.create(~settings=settings^, ~budget=budget(400.), r),
  solved: None,
  solos: Stdlib.Hashtbl.create(16),
  trial: None,
  parts: [],
  demand: None,
};

let state = (info_map: Statics.Map.t): option(live) => {
  let l =
    switch (live^) {
    | Some(l) when phys_equal(l.map, info_map) => Some(l)
    | Some(l) when ids_of(l.map) == ids_of(info_map) =>
      let l = {
        ...l,
        map: info_map,
      };
      live := Some(l);
      Some(l);
    | _ =>
      let l =
        Option.map(SliceMap.of_map(info_map), ~f=fresh_live(info_map));
      live := l;
      l;
    };
  Option.iter(l, ~f=(l: live) =>
    if (l.ex.settings != settings^) {
      JointExplain.set_settings(l.ex, settings^);
      l.solved = None;
      l.demand = None;
      l.trial = None;
      l.parts = [];
      Stdlib.Hashtbl.reset(l.solos);
    }
  );
  l;
};

let pinned_query = (l: live, es: list(entry)): JointExplain.query =>
  es |> List.filter(~f=e => e.pinned) |> List.filter_map(~f=probe_of(l.r));

let resumed: ref(float) = ref(0.);

let resuming =
    (s: JointExplain.slice, continue: unit => JointExplain.slice)
    : JointExplain.slice =>
  if (Option.is_some(s.pending) && now() -. resumed^ > 500.) {
    let s = continue();
    resumed := now();
    s;
  } else {
    s;
  };

let joint = (l: live, q: JointExplain.query): JointExplain.slice => {
  let normal = JointExplain.normal(l.r);
  switch (l.solved, l.trial) {
  | (Some((q', s)), _) when JointExplain.same(q', q) =>
    let s' = resuming(s, () => JointExplain.solve(l.ex, q));
    if (!phys_equal(s, s')) {
      l.solved = Some((q, s'));
    };
    s';
  | (_, Some({ base, probe, tried, slice }))
      when JointExplain.same(normal(q), normal(base @ [probe])) =>
    l.ex = tried;
    l.solved = Some((q, slice));
    slice;
  | _ =>
    let s = JointExplain.solve(l.ex, q);
    resumed := now();
    l.solved = Some((q, s));
    s;
  };
};

let part =
    (
      l: live,
      ex: JointExplain.t,
      whole: JointExplain.slice,
      p: JointLive.probe,
    )
    : JointExplain.slice => {
  let known =
    List.find_map(l.parts, ~f=((w, q, s)) =>
      phys_equal(w, whole) && JointExplain.same([q], [p]) ? Some(s) : None
    );
  switch (known) {
  | Some(s) => s
  | None =>
    let s =
      switch (ex.settings.mode, ex.live) {
      | (Minimal(Max), _)
      | (_, None) => JointExplain.refine(ex, [p], whole)
      | (Full | Minimal(Min | Med), Some(st)) =>
        let { own, shared }: JointLive.share =
          JointLive.hover(st, JointLive.key(p));
        JointExplain.of_omitted(
          l.r,
          SliceMap.omitted_of(l.r.map, Id.Set.union(own, shared)),
        );
      };
    l.parts = List.take([(whole, p, s), ...l.parts], 32);
    s;
  };
};

let solo = (l: live, p: JointLive.probe): JointExplain.slice => {
  let k = (JointLive.key(p), p.query);
  switch (Stdlib.Hashtbl.find_opt(l.solos, k)) {
  | Some(s) =>
    let s = resuming(s, () => JointExplain.resume(l.ex, [p], s));
    Stdlib.Hashtbl.replace(l.solos, k, s);
    s;
  | None =>
    let s = JointExplain.solo(l.ex, p);
    resumed := now();
    Stdlib.Hashtbl.replace(l.solos, k, s);
    s;
  };
};

let with_trial_pin =
    (l: live, pinned: JointExplain.query, p: JointLive.probe): trial =>
  switch (l.trial) {
  | Some(t)
      when
        JointExplain.same(t.base, pinned)
        && JointExplain.same([t.probe], [p]) =>
    let slice =
      resuming(t.slice, () => JointExplain.solve(t.tried, pinned @ [p]));
    if (phys_equal(slice, t.slice)) {
      t;
    } else {
      let t = {
        ...t,
        slice,
      };
      l.trial = Some(t);
      t;
    };
  | _ =>
    let slice = joint(l, pinned);
    let tried =
      JointExplain.create(~settings=l.ex.settings, ~budget=l.ex.budget, l.r);
    let q = JointExplain.normal(l.r, pinned);
    let _ = JointExplain.sync(tried, q);
    tried.current =
      Some({
        query: q,
        slice,
      });
    let t = {
      base: pinned,
      probe: p,
      tried,
      slice: JointExplain.solve(tried, pinned @ [p]),
    };
    resumed := now();
    l.trial = Some(t);
    t;
  };

type view = {
  l: live,
  es: list(entry),
  pinned: JointExplain.query,
  slice: option(JointExplain.slice),
};

let current = (z: Zipper.t, info_map: Statics.Map.t): option(view) =>
  switch (state(info_map)) {
  | None => None
  | Some(l) =>
    let es = entries(z, info_map);
    let pinned = pinned_query(l, es);
    Some({
      l,
      es,
      pinned,
      slice: pinned == [] ? None : Some(joint(l, pinned)),
    });
  };

let has_probes = (z: Zipper.t): bool =>
  List.exists(z.refractors.manuals, ~f=((_, e: Refractors.entry)) =>
    e.kind == Statics
  );

let omitted = (z: Zipper.t, info_map: Statics.Map.t): Id.Set.t =>
  switch (fold_mode^, current(z, info_map)) {
  | (true, Some({ slice: Some(s), _ })) => s.omitted
  | (true, Some({ slice: None, l, _ })) => Id.Set.of_list(ids_of(l.map))
  | _ => Id.Set.empty
  };

let is_hovered = (e: entry): bool => hovered^ == Some(key(e));

let find = (es: list(entry), n: JointLive.node): option(entry) =>
  List.find(es, ~f=e => key(e) == n);

let is_released = (e: entry): bool =>
  List.mem(released^, key(e), ~equal=Poly.equal);

let target = (v: view): option(entry) =>
  switch (Option.bind(hovered^, ~f=find(v.es))) {
  | Some(e) when !is_released(e) => Some(e)
  | _ =>
    switch (cursor^) {
    | Some(id) when List.exists(released^, ~f=((r, _)) => Id.equal(r, id)) =>
      None
    | Some(id) =>
      switch (List.filter(v.es, ~f=e => e.id == id)) {
      | [_, _, ..._] as es when List.for_all(es, ~f=e => e.pinned) => None
      | es => List.hd(es)
      }
    | None => None
    }
  };

let targeted = (v: view): option((entry, JointLive.probe)) =>
  switch (target(v)) {
  | Some(e) => Option.map(probe_of(v.l.r, e), ~f=p => (e, p))
  | None => None
  };

let shown_with = (v: view): option((JointExplain.t, JointExplain.slice)) =>
  switch (targeted(v), v.pinned) {
  | (Some((e, p)), []) when !e.pinned => Some((v.l.ex, solo(v.l, p)))
  | (Some((e, p)), _) when !e.pinned =>
    let t = with_trial_pin(v.l, v.pinned, p);
    Some((t.tried, t.slice));
  | _ => Option.map(v.slice, ~f=s => (v.l.ex, s))
  };

let shown_slice = (v: view): option(JointExplain.slice) =>
  Option.map(shown_with(v), ~f=snd);

let rec tiles_outside = (omitted: Id.Set.t, seg: Segment.t): list(Id.t) =>
  List.concat_map(
    seg,
    ~f=
      fun
      | Piece.Tile(t) when !Id.Set.mem(omitted, t.id) => [
          t.id,
          ...List.concat_map(t.children, ~f=tiles_outside(omitted)),
        ]
      | Piece.Projector(p)
          when
            !Id.Set.mem(omitted, p.id)
            && !FoldRegion.is_open(p)
            && !
                 List.is_empty(
                   tiles_outside(omitted, Piece.unparenthesize(p.syntax)),
                 ) => [
          p.id,
        ]
      | _ => [],
  );

let shown_tiles =
    (map: Statics.Map.t, omitted: Id.Set.t, seg: Segment.t): list(Id.t) =>
  tiles_outside(omitted, seg)
  |> List.filter(~f=id =>
       switch (Id.Map.find(map, id)) {
       | Some(info) =>
         !List.exists(Info.ancestors_of(info), ~f=Id.Set.mem(omitted))
       | None => true
       }
     );

let shown_memo:
  ref(option((Zipper.t, Statics.Map.t, JointExplain.slice, list(Id.t)))) =
  ref(None);

let shown =
    (z: Zipper.t, map: Statics.Map.t, s: JointExplain.slice): list(Id.t) =>
  switch (shown_memo^) {
  | Some((z', map', s', ids))
      when phys_equal(z, z') && phys_equal(map, map') && phys_equal(s, s') => ids
  | _ =>
    let ids = shown_tiles(map, s.omitted, Zipper.unselect_and_zip(z));
    shown_memo := Some((z, map, s, ids));
    ids;
  };

let term_at = (map: Statics.Map.t, id: Id.t): Id.t =>
  Id.Map.find(map, id) |> Option.value_map(~default=id, ~f=Info.id_of);

let lit =
    (z: Zipper.t, map: Statics.Map.t, s: JointExplain.slice): list(Id.t) =>
  shown(z, map, s)
  |> List.filter(~f=id => !Id.Set.mem(s.structural, term_at(map, id)));

let query_memo: ref(option((live, JointExplain.query, Id.Set.t))) =
  ref(None);

let query_sources = (v: view, ps: JointExplain.query): Id.Set.t =>
  switch (query_memo^) {
  | Some((l, q, s)) when phys_equal(l, v.l) && JointExplain.same(q, ps) => s
  | _ =>
    let s =
      ps
      |> List.concat_map(~f=(p: JointLive.probe) =>
           TypSlice.paths(p.query)
           |> List.concat_map(
                ~f=JointExplain.candidates(v.l.r, JointLive.key(p)),
              )
         )
      |> Id.Set.of_list;
    query_memo := Some((v.l, ps, s));
    s;
  };

let side_class: Slicer.side => string =
  fun
  | Syn => "probe-syn"
  | Ana => "probe-ana";

let sides_class = (sides: list(Slicer.side)): list(string) =>
  switch (List.dedup_and_sort(sides, ~compare=Poly.compare)) {
  | [] => []
  | [side] => [side_class(side)]
  | _ => ["probe-mixed"]
  };

let pinned_class = (v: view): list(string) =>
  sides_class(List.map(v.pinned, ~f=(p: JointLive.probe) => p.side));

let term_class =
    (z: Zipper.t, info_map: Statics.Map.t, id: Id.t): list(string) =>
  entries(z, info_map)
  |> List.filter_map(~f=(e: entry) => e.id == id ? Some(e.side) : None)
  |> sides_class;

let term_mark =
    (z: Zipper.t, info_map: Statics.Map.t, id: Id.t)
    : option((list(string), list(string))) =>
  switch (ProbePerform.statics_probes(id, z)) {
  | Some(ps) =>
    let info = Statics.Map.lookup(id, info_map);
    let arrow = (p: TypeProj.probe) =>
      switch (TypeProj.effective(info, p.side)) {
      | Expected => "⇐"
      | Self => "⇒"
      | Dynamic => "⇓"
      };
    let ps = TypeProj.distinct(info, ps) |> List.map(~f=snd);
    Some((term_class(z, info_map, id), List.map(ps, ~f=arrow)));
  | None =>
    ProbePerform.refractor_kind(id, z) == Some(ProjectorCore.Kind.Probe)
      ? Some((["value-probe"], ["▾"])) : None
  };

let slice_class = (v: view): list(string) =>
  switch (v.pinned, targeted(v)) {
  | ([], Some((e, _))) => [side_class(e.side)]
  | _ => pinned_class(v)
  };

let highlight_class = (z: Zipper.t, info_map: Statics.Map.t): list(string) =>
  switch (current(z, info_map)) {
  | None => []
  | Some(v) => slice_class(v)
  };

type need = {
  kept: Id.Set.t,
  needed: Id.Set.t,
};

let alone =
    (st: JointLive.state, p: JointLive.probe): option(JointLive.state) => {
  let n = JointLive.key(p);
  Option.map(
    JointLive.contribution(st, n),
    ~f=c => {
      let contrib = Stdlib.Hashtbl.create(1);
      Stdlib.Hashtbl.replace(contrib, n, c);
      let counts = Stdlib.Hashtbl.create(64);
      Id.Set.iter(c.kept, ~f=id => Stdlib.Hashtbl.replace(counts, id, 1));
      {
        ...st,
        probes: [p],
        contrib,
        counts,
      };
    },
  );
};

let need_memo:
  ref(list((JointExplain.slice, JointLive.probe, option(need)))) =
  ref([]);

let need_of =
    (
      l: live,
      ex: JointExplain.t,
      whole: JointExplain.slice,
      p: JointLive.probe,
    )
    : option(need) => {
  let known =
    List.find_map(need_memo^, ~f=((w, q, n)) =>
      phys_equal(w, whole) && JointExplain.same([q], [p]) ? Some(n) : None
    );
  switch (known) {
  | Some(n) => n
  | None =>
    let n =
      Option.bind(ex.live, ~f=st => alone(st, p))
      |> Option.map(~f=st => {
           let kept = JointLive.kept(st);
           {
             kept,
             needed:
               Id.Set.inter(
                 kept,
                 SliceMap.with_holders(l.r.map, JointLive.asked(st)),
               ),
           };
         });
    need_memo := List.take([(whole, p, n), ...need_memo^], 32);
    n;
  };
};

let belongs =
    (
      l: live,
      ex: JointExplain.t,
      whole: JointExplain.slice,
      p: JointLive.probe,
    )
    : (Id.t => bool) =>
  switch (need_of(l, ex, whole, p), ex.settings.mode) {
  | (None, _) => (_ => true)
  | (Some(n), Minimal(Max)) =>
    let own = part(l, ex, whole, p);
    (
      id =>
        Id.Set.mem(own.present, id)
        && (Id.Set.mem(n.needed, id) || !Id.Set.mem(n.kept, id))
    );
  | (Some(n), _) => (id => Id.Set.mem(n.needed, id))
  };

let sides_of =
    (
      l: live,
      ex: JointExplain.t,
      whole: JointExplain.slice,
      active: list(JointLive.probe),
    )
    : (Id.t => list(Slicer.side)) => {
  let needs =
    List.map(active, ~f=(p: JointLive.probe) =>
      (p.side, need_of(l, ex, whole, p))
    );
  let having = f =>
    List.filter_map(needs, ~f=((side, n)) =>
      Option.value_map(n, ~default=true, ~f) ? Some(side) : None
    );
  id =>
    switch (having(n => Id.Set.mem(n.needed, id))) {
    | [_, ..._] as sides => sides
    | [] =>
      switch (having(n => Id.Set.mem(n.kept, id)), needs) {
      | ([side, ..._], _)
      | ([], [(side, _), ..._]) => [side]
      | ([], []) => []
      }
    };
};

let highlights =
    (z: Zipper.t, info_map: Statics.Map.t): list((Id.t, list(string))) =>
  switch (current(z, info_map)) {
  | None => []
  | Some(v) =>
    switch (shown_with(v)) {
    | None => []
    | Some((ex, s)) =>
      let focus = targeted(v);
      let active =
        switch (focus) {
        | Some((e, p)) when !e.pinned => v.pinned @ [p]
        | _ => v.pinned
        };
      let own =
        switch (focus, v.pinned) {
        | (None, _)
        | (_, []) => (_ => false)
        | (Some((_, p)), _) => belongs(v.l, ex, s, p)
        };
      let sides = sides_of(v.l, ex, s, active);
      let look = id =>
        switch (focus) {
        | Some((e, _)) when own(id) => ["joint-own", side_class(e.side)]
        | _ => sides_class(sides(id))
        };
      let qs = query_sources(v, active);
      lit(z, info_map, s)
      |> List.map(~f=id =>
           (
             id,
             ["joint-hl"]
             @ look(term_at(info_map, id))
             @ (Id.Set.mem(qs, id) ? ["joint-qsrc"] : []),
           )
         );
    }
  };

let sources =
    (z: Zipper.t, info_map: Statics.Map.t, n: JointLive.node, pos)
    : list(Id.t) =>
  switch (current(z, info_map)) {
  | None => []
  | Some(v) => JointExplain.candidates(v.l.r, n, pos)
  };

let region = (z: Zipper.t, info_map: Statics.Map.t): option(Id.Set.t) =>
  switch (current(z, info_map)) {
  | None => None
  | Some(v) =>
    Option.map(shown_slice(v), ~f=(s: JointExplain.slice) => s.present)
  };

let held: ref(list((Id.t, string))) = ref([]);

let hold = (sources: list((Id.t, string))): unit =>
  if (held^ != sources) {
    held := sources;
    JointProbeMarks.bump();
  };

let faded = (z: Zipper.t, info_map: Statics.Map.t, source: Id.t): bool =>
  switch (List.Assoc.find(held^, source, ~equal=Poly.equal)) {
  | None => false
  | Some(tint) =>
    let group =
      List.filter_map(held^, ~f=((id, t)) => t == tint ? Some(id) : None);
    switch (
      List.Assoc.find(
        JointExplain.source_display(~region=region(z, info_map), group),
        source,
        ~equal=Poly.equal,
      )
    ) {
    | Some(full) => !full
    | None => false
    };
  };

let demand =
    (z: Zipper.t, info_map: Statics.Map.t, n: JointLive.node)
    : option(TypSlice.t) =>
  switch (current(z, info_map)) {
  | Some({ pinned: [_, ..._] as q, l, slice: Some(s), _ })
      when List.mem(shown(z, info_map, s), fst(n), ~equal=Poly.equal) =>
    let st =
      switch (l.demand, l.ex.live) {
      | (_, Some(st))
          when JointExplain.(same(normal(l.r, st.probes), normal(l.r, q))) => st
      | (Some((q', st)), _) when JointExplain.same(q', q) => st
      | _ =>
        let st =
          JointLive.create(~policy=JointExplain.policy(settings^), l.r);
        List.iter(q, ~f=JointLive.pin(st));
        l.demand = Some((q, st));
        st;
      };
    Some(JointLive.joint_demand(st, n));
  | _ => None
  };

let influence_memo:
  ref(option((JointExplain.slice, Id.t, list(JointLive.node)))) =
  ref(None);

let influencing = (v: view, id: Id.t): list(JointLive.node) =>
  switch (v.slice, influence_memo^) {
  | (Some(s), _) when !Id.Set.mem(s.present, id) => []
  | (Some(s), Some((of_, at, ns)))
      when phys_equal(of_, s) && Id.equal(at, id) => ns
  | (Some(s), _) =>
    let ns =
      v.pinned
      |> List.filter(~f=p =>
           Id.Set.mem(part(v.l, v.l.ex, s, p).present, id)
         )
      |> List.map(~f=JointLive.key);
    influence_memo := Some((s, id, ns));
    ns;
  | (None, _) => []
  };

let influenced = (v: view): list(JointLive.node) =>
  switch (cursor^) {
  | Some(id) => influencing(v, id)
  | None => []
  };

let core_type = (n: JointLive.node, fallback: Typ.t): Typ.t =>
  switch (live^) {
  | Some(l) =>
    switch (SliceMap.view(l.r, n)) {
    | Some(ty) => ty
    | None => fallback
    }
  | None => fallback
  };

let tint_of = (ty: Typ.t, held: list((Id.t, string)), p): option(string) =>
  switch (TypGap.at(ty, p)) {
  | Some(t) =>
    let ids = Typ.valid_ids(IdTagged.ids(Typ.strip_wrappers(t)));
    List.find_map(
      held,
      ~f=((source, name)) => {
        let marked = TypSource.marks([source]);
        List.exists(ids, ~f=id => Id.Set.mem(marked, id))
          ? Some(name) : None;
      },
    );
  | None => None
  };

let looks = (z: Zipper.t, info_map: Statics.Map.t): unit => {
  let ls =
    switch (current(z, info_map)) {
    | None => []
    | Some(v) =>
      let inf = influenced(v);
      List.map(v.es, ~f=(e: entry) =>
        (
          key(e),
          JointProbeMarks.{
            pinned: e.pinned,
            hovered: hovered^ == Some(key(e)),
            influenced: e.pinned && List.mem(inf, key(e), ~equal=Poly.equal),
            shade: None,
          },
        )
      );
    };
  if (ls != JointProbeMarks.looks^) {
    JointProbeMarks.looks := ls;
    JointProbeMarks.bump();
  };
};

let set_hover = (k: option(JointLive.node)): unit =>
  if (hovered^ != k) {
    if (Option.is_some(k)) {
      released := [];
    };
    hovered := k;
    rerender^();
  };

let () = JointProbeMarks.hover := set_hover;

let editor: ref(option((Zipper.t, Statics.Map.t))) = ref(None);
let probe: ref(Action.probe => Ui_effect.t(unit)) =
  ref(_ => Ui_effect.Ignore);

let faded_here = (source: Id.t): bool =>
  switch (editor^) {
  | Some((z, m)) => faded(z, m, source)
  | None => false
  };

let () = JointProbeMarks.faded := faded_here;

let class_here = (): list(string) =>
  switch (editor^) {
  | Some((z, m)) => highlight_class(z, m)
  | None => []
  };

let entry_at = (n: JointLive.node): option(entry) =>
  switch (editor^) {
  | Some((z, m)) => find(entries(z, m), n)
  | None => None
  };

let sources_here = (n: JointLive.node, pos): list(Id.t) =>
  switch (editor^) {
  | Some((z, m)) => sources(z, m, n, pos)
  | None => []
  };

let demand_here = (n: JointLive.node): option(TypSlice.t) =>
  switch (editor^) {
  | Some((z, m)) => demand(z, m, n)
  | None => None
  };

let used_here = ((id, _) as n: JointLive.node): option(TypSlice.t) => {
  let query =
    switch (live^, entry_at(n)) {
    | (Some(l), Some(e)) =>
      Option.map(probe_of(l.r, e), ~f=(p: JointLive.probe) =>
        (SliceMap.ctx_at(l.r, id), p.query)
      )
    | _ => None
    };
  switch (query, demand_here(n)) {
  | (Some((ctx, q)), Some(d)) => Some(TypSlice.join(ctx, q, d))
  | (Some((_, s)), None) => Some(s)
  | (None, Some(s)) => Some(s)
  | (None, None) => None
  };
};

let folded_here = (ids: list(Id.t)): list(JointProbeMarks.key) =>
  switch (editor^) {
  | Some((z, m)) =>
    entries(z, m)
    |> List.filter(~f=(e: entry) =>
         !e.pinned && List.mem(ids, e.id, ~equal=Id.equal)
       )
    |> List.map(~f=key)
  | None => []
  };

let () = JointProbeMarks.folded := folded_here;

let () =
  JointProbeMarks.pin :=
    (
      k =>
        switch (entry_at(k)) {
        | Some(e) =>
          probe^(SetStatics([(e.id, e.side, Some((true, e.folds)))]))
        | None => Ui_effect.Ignore
        }
    );

let () =
  JointProbeMarks.remove :=
    (((id, side)) => probe^(SetStatics([(id, side, None)])));

let () =
  JointProbeMarks.remove_dynamic := (id => probe^(RemoveDynamicType(id)));

let probe_shape =
    (ty: Typ.t, folds: list(TypFold.t))
    : (option(TypSlice.t), list(TypFold.t)) =>
  fold_mode^
    ? (None, folds)
    : (Some(TypFold.query(TypSlice.of_typ(ty), folds)), []);

let conflicting = (info: Info.t): list(Typ.source) => {
  let marks =
    switch (info) {
    | InfoExp({ marks, _ })
    | InfoPat({ marks, _ }) => marks
    | _ => []
    };
  List.find_map(
    marks,
    ~f=
      fun
      | Mark.NoMeet(_, tys) => Some(tys)
      | _ => None,
  )
  |> Option.value(~default=[]);
};

let conflict_queries =
    (r: SliceMap.t, ctx: Ctx.t, tys: list(Typ.source))
    : list((JointLive.node, TypSlice.t)) => {
  let typ = (s: Typ.source) =>
    SliceMap.view(r, (s.id, Syn)) |> Option.value(~default=s.ty);
  List.filter_map(
    tys,
    ~f=s => {
      let q =
        List.filter_map(tys, ~f=other =>
          Id.equal(other.id, s.id)
            ? None
            : ErrorQuery.of_types(ctx, typ(s), typ(other))
              |> Option.map(~f=fst)
        )
        |> TypSlice.joins(ctx);
      TypSlice.is_bot(q) ? None : Some(((s.id, Slicer.Syn), q));
    },
  );
};

let mismatch_queries =
    (r: SliceMap.t, ctx: Ctx.t, id: Id.t, info: Info.t)
    : option(list((JointLive.node, TypSlice.t))) => {
  open Util.OptUtil.Syntax;
  let* syn =
    switch (info) {
    | InfoExp(e) => Some(e.syn_ty)
    | _ => SliceMap.view(r, (id, Syn))
    };
  let* ana = SliceMap.view(r, (id, Ana));
  let+ (qs, qa) = ErrorQuery.of_types(ctx, syn, ana);
  TypeProj.sides(Some(info))
  |> List.filter_map(~f=TypeProj.to_side)
  |> List.map(~f=(side: Slicer.side) =>
       switch (side) {
       | Syn => ((id, side), qs)
       | Ana => ((id, side), qa)
       }
     );
};

let error_probes =
    (id: Id.t)
    : option(list((Id.t, Slicer.side, option((bool, list(TypFold.t)))))) =>
  switch (editor^) {
  | Some((z, m)) =>
    open Util.OptUtil.Syntax;
    let* r = SliceMap.of_map(m);
    let* info = Statics.Map.lookup(id, m);
    let ctx = SliceMap.ctx_at(r, id);
    let+ queries =
      switch (conflict_queries(r, ctx, conflicting(info))) {
      | [] => mismatch_queries(r, ctx, id, info)
      | qs => Some(qs)
      };
    let present =
      entries(z, m)
      |> List.filter(~f=(e: entry) => e.pinned)
      |> List.map(~f=key);
    let shown =
      List.for_all(queries, ~f=((n, _)) =>
        List.mem(present, n, ~equal=Poly.equal)
      );
    List.map(
      queries,
      ~f=(((id, side) as n, q)) => {
        let whole = JointLive.whole(r, n);
        (
          id,
          side,
          shown
            ? None
            : Some((
                true,
                TypFold.of_query(
                  whole,
                  TypSlice.meet(SliceMap.ctx_at(r, id), whole, q),
                ),
              )),
        );
      },
    );
  | None => None
  };

let error_shown = (id: Id.t): bool =>
  switch (error_probes(id)) {
  | Some([(_, _, None), ..._]) => true
  | _ => false
  };
