/* Explanation mode properties over random probe walks: validity, monotonicity, minimality, source agreement, coverage. */

open Language;
open Test_Slicing_Prelude;
open Poly;
module P = Slicing_Harness;
module C = Slicing_Corpus;
module X = JointExplain;

type probe = JointLive.probe;

let atom = (r: SliceMap.t, n: JointLive.node, pos: list(int)): TypSlice.t => {
  let whole = JointLive.whole(r, n);
  TypSlice.of_paths(
    TypSlice.typ(whole),
    List.filter(TypSlice.paths(whole), ~f=TypGap.is_prefix(pos)),
  );
};

let set = (mode, monotonic): X.settings => {
  mode,
  monotonic,
};

let env_int = TypedGen.env_int;
let walks_per = env_int("EXPLAIN_WALKS", 1);
let every_probe = env_int("EXPLAIN_EVERY_PROBE", 0) > 0;

let pair_source = "case C0(1) | C0(a) => (1, true) | _ => (2, false) end";

type origin =
  | UnitTest
  | Gen
  | Ovl;

let origin_of = (p: P.prog): origin =>
  switch (p.truth) {
  | Some(_) => Gen
  | None => p.unit_test ? UnitTest : Ovl
  };

let property = (~random=100, ~part=?, ~before=?, ~after=?, name, body) =>
  P.property(~random, ~part?, ~before?, ~after?, name, body);

let candidates: P.prog => list(probe) = Test_Joint.probes;

let sub_queries_tbl = P.table();

let sub_queries = (p: P.prog, q: probe): list(TypSlice.t) =>
  P.memo(
    sub_queries_tbl,
    (p.root, JointLive.key(q), q.query.key),
    () => {
      let refolded =
        Slicing_Queries.families(
          SliceMap.ctx_at(p.sm, q.id),
          ~sources=[],
          TypSlice.typ(q.query),
        )
        |> List.filter_map(~f=((family, s)) =>
             switch (family) {
             | Slicing_Queries.Alias
             | Unroll
             | Hole => Some(s)
             | _ => None
             }
           );
      P.linear(q.query)
      @ refolded
      |> List.filter(~f=s => !TypSlice.is_bot(s));
    },
  );

let every_query = (p: P.prog): list(X.query) =>
  List.concat_map(candidates(p), ~f=c =>
    List.map([c.query, ...sub_queries(p, c)], ~f=query =>
      [
        {
          ...c,
          query,
        },
      ]
    )
  );

type move =
  | Pin(probe)
  | Unpin(JointLive.node)
  | Retarget(probe);

type kind =
  | Same
  | Up
  | Down
  | Across;

let kind_name =
  fun
  | Same => "same"
  | Up => "up"
  | Down => "down"
  | Across => "across";

let classify = (r: SliceMap.t, a: X.query, b: X.query): kind =>
  switch (X.leq(r, a, b), X.leq(r, b, a)) {
  | (true, true) => Same
  | (true, false) => Up
  | (false, true) => Down
  | (false, false) => Across
  };

let apply = (r: SliceMap.t, q: X.query, m: move): X.query =>
  switch (m) {
  | Pin(p)
  | Retarget(p) =>
    X.normal(
      r,
      [p, ...List.filter(q, ~f=x => JointLive.key(x) != JointLive.key(p))],
    )
  | Unpin(n) => List.filter(q, ~f=x => JointLive.key(x) != n)
  };

let random_move =
    (rand, p: P.prog, uncovered: ref(Stdlib.Seq.t(P.check)), cands, q): move => {
  let pinned = n => List.exists(q, ~f=x => JointLive.key(x) == n);
  let free = List.filter(cands, ~f=c => !pinned(JointLive.key(c)));
  let sized = (c: probe) => {
    let subs = sub_queries(p, c);
    {
      ...c,
      query: subs == [] ? c.query : P.pick(rand, [c.query, ...subs]),
    };
  };
  let choice = Stdlib.Random.State.int(rand, 10);
  if (q == [] || free != [] && choice < 3) {
    switch (Stdlib.Seq.uncons(uncovered^)) {
    | Some((check, rest)) when !pinned(JointLive.key(check.probe)) =>
      uncovered := rest;
      Pin(check.probe);
    | _ => Pin(sized(P.pick(rand, free == [] ? cands : free)))
    };
  } else if (choice < 5) {
    Unpin(JointLive.key(P.pick(rand, q)));
  } else {
    let x = P.pick(rand, q);
    let whole =
      List.find(cands, ~f=c => JointLive.key(c) == JointLive.key(x))
      |> Option.value(~default=x);
    Retarget(sized(whole));
  };
};

let walks_tbl = P.table();

let walks = (p: P.prog): list(list(X.query)) =>
  P.memo(
    walks_tbl,
    p.root,
    () => {
      let cands = candidates(p);
      if (cands == []) {
        [];
      } else {
        let rand =
          Stdlib.Random.State.make([|
            Stdlib.Hashtbl.hash(show_exp_src(p.e)) land 0xffff,
            TypedGen.seed,
          |]);
        let uncovered = ref(Stdlib.Seq.drop(1, P.spots(p)));
        List.map(P.root_check(p), ~f=(c: P.check) => [[c.probe]])
        @ List.init(
            TypedGen.long && p.unit_test ? 6 * walks_per : walks_per,
            ~f=_ => {
              let rec go = (n, q, acc) =>
                n == 0
                  ? List.rev(acc)
                  : {
                    let q' =
                      apply(
                        p.sm,
                        q,
                        random_move(rand, p, uncovered, cands, q),
                      );
                    go(n - 1, q', [q', ...acc]);
                  };
              go(P.questions(p), [], []);
            },
          );
      };
    },
  );

let all_settings: list(X.settings) =
  List.concat_map(X.modes, ~f=m =>
    X.toggleable(m) ? [set(m, true), set(m, false)] : [set(m, true)]
  );

let monotone_settings = List.filter(all_settings, ~f=X.monotonic);

let max_settings =
  List.filter(all_settings, ~f=(s: X.settings) => s.mode == Minimal(Max));

let describe_query = (p: P.prog, q: X.query) =>
  q == [] ? "(none)" : Test_Joint.describe(p, q);

let text = (p: P.prog, s: X.slice) =>
  show_exp_src(reconstruct(s.X.omitted, p.e));

type trace = {
  settings: X.settings,
  steps: list((kind, X.query, X.slice)),
};

let run_walk = (p: P.prog, settings: X.settings, w: list(X.query)): trace => {
  let t = X.create(~settings, p.sm);
  let (_, steps) =
    List.fold(
      w,
      ~init=([], []),
      ~f=((prev, acc), q) => {
        let s = X.solve(t, q);
        (q, [(classify(p.sm, prev, q), q, s), ...acc]);
      },
    );
  {
    settings,
    steps: List.rev(steps),
  };
};

let traces_tbl = P.table();

let traces = (~among=all_settings, ~steps=?, p: P.prog): list(trace) =>
  List.concat_map(P.in_rotation(p, among), ~f=settings =>
    P.memo(traces_tbl, (p.root, settings), () =>
      List.map(walks(p), ~f=w =>
        run_walk(
          p,
          settings,
          Option.value_map(steps, ~default=w, ~f=List.take(w)),
        )
      )
    )
  );

let removable_terms = (p: P.prog, q: X.query, s: X.slice): list(Id.t) => {
  let written = Id.Set.of_list(P.every_node(p.e));
  P.every_node(reconstruct(s.X.omitted, p.e))
  |> List.filter(~f=Id.Set.mem(written))
  |> List.filter(~f=id =>
       JointMinimise.satisfied(p.sm, q, Id.Set.add(s.X.omitted, id))
     );
};

let show_ids = (p: P.prog, ids) =>
  String.concat(
    ~sep="; ",
    List.map(ids, ~f=id =>
      switch (Id.Map.find(p.sm.map, id)) {
      | Some(InfoExp({ user_term, _ })) => show_exp_src(user_term)
      | Some(InfoTyp({ user_term, _ })) => Typ.pretty_print(user_term)
      | Some(InfoTPat({ user_term: { term: Var(name), _ }, _ })) =>
        "type name " ++ TyVar.written(name)
      | Some(info) => Cls.show(Info.cls_of(info))
      | None => "?"
      }
    ),
  );

let e1_valid = (t, p: P.prog) =>
  List.iter(traces(p), ~f=tr =>
    List.iter(tr.steps, ~f=((_, q, s)) =>
      P.expect(
        t, ~theorem=true, p, JointMinimise.satisfied(p.sm, q, s.X.omitted), () =>
        Printf.sprintf(
          "INVALID under %s at %s: %s\n  failing %s",
          X.settings_name(tr.settings),
          describe_query(p, q),
          text(p, s),
          String.concat(
            ~sep="; ",
            List.map(
              JointMinimise.failing(p.sm, q, s.X.omitted), ~f=((probe, ty)) =>
              Printf.sprintf(
                "%s gets %s",
                describe_query(p, [probe]),
                Option.value_map(ty, ~default="nothing", ~f=Typ.pretty_print),
              )
            ),
          ),
        )
      )
    )
  );

let changing_settings = (t, p: P.prog) =>
  List.iteri(
    walks(p),
    ~f=(w, walk) => {
      let x = X.create(~settings=List.hd_exn(all_settings), p.sm);
      List.iteri(
        walk,
        ~f=(i, q) => {
          let settings =
            List.nth_exn(all_settings, (w + i) % List.length(all_settings));
          X.set_settings(x, settings);
          let s = X.solve(x, q);
          P.expect(
            t,
            ~theorem=true,
            p,
            JointMinimise.satisfied(p.sm, q, s.X.omitted),
            () =>
            Printf.sprintf(
              "INVALID after changing to %s at %s: %s",
              X.settings_name(settings),
              describe_query(p, q),
              text(p, s),
            )
          );
        },
      );
    },
  );

let e2_step_monotone = (t, p: P.prog) =>
  List.iter(traces(~among=monotone_settings, p), ~f=tr =>
    if (X.monotonic(tr.settings)) {
      ignore(
        List.fold(
          tr.steps,
          ~init=None,
          ~f=(prev: option((X.query, X.slice)), (k, q, s: X.slice)) => {
            switch (prev) {
            | Some((pq, ps)) =>
              let ok =
                switch (k) {
                | Same => Id.Set.equal(ps.X.present, s.X.present)
                | Up => X.within(ps, s)
                | Down => X.within(s, ps)
                | Across => true
                };
              P.expect(t, ~theorem=true, p, ok, () =>
                Printf.sprintf(
                  "NOT MONOTONE (%s step) under %s\n  from %s: %s\n  to   %s: %s\n  lost %s",
                  kind_name(k),
                  X.settings_name(tr.settings),
                  describe_query(p, pq),
                  text(p, ps),
                  describe_query(p, q),
                  text(p, s),
                  show_ids(
                    p,
                    Id.Set.to_list(Id.Set.diff(ps.X.present, s.X.present)),
                  ),
                )
              );
            | None => ()
            };
            Some((q, s));
          },
        ),
      );
    }
  );

let fresh = (p: P.prog, settings, q) =>
  X.solve(X.create(~settings, p.sm), q);

let functional: list(X.settings) = [
  set(Full, true),
  set(Minimal(Min), true),
];

let e3_functional_monotone = (t, p: P.prog) =>
  List.iter(P.in_rotation(p, functional), ~f=settings =>
    List.iter(
      walks(p),
      ~f=w => {
        let qs = List.filter(w, ~f=q => q != []);
        List.iter(qs, ~f=a =>
          List.iter(qs, ~f=b =>
            if (a != b && X.leq(p.sm, a, b)) {
              let sa = fresh(p, settings, a);
              let sb = fresh(p, settings, b);
              P.expect(t, ~theorem=true, p, X.within(sa, sb), () =>
                Printf.sprintf(
                  "NOT A MONOTONE FUNCTION under %s\n  %s: %s\n  %s: %s",
                  X.settings_name(settings),
                  describe_query(p, a),
                  text(p, sa),
                  describe_query(p, b),
                  text(p, sb),
                )
              );
            }
          )
        );
      },
    )
  );

let max_steps = (p: P.prog): int =>
  TypedGen.long ? P.questions(p) : Int.max(2, P.questions(p) / 3);

let e7_max_minimal = (t, p: P.prog) =>
  List.iter(traces(~among=max_settings, ~steps=max_steps(p), p), ~f=tr =>
    switch (tr.settings.mode) {
    | Minimal(Max) =>
      ignore(
        List.fold(
          tr.steps,
          ~init=(None, Id.Set.empty),
          ~f=((prev: option(X.slice), held), (k, q, s: X.slice)) => {
            let keep =
              switch (prev, tr.settings.monotonic, k) {
              | (Some(ps), true, Up | Across) => ps.X.present
              | (Some(_), true, Same) => held
              | _ => Id.Set.empty
              };
            let extra =
              removable_terms(p, q, s)
              |> List.filter(~f=id => !Id.Set.mem(keep, id));
            P.expect(t, ~theorem=true, p, extra == [], () =>
              Printf.sprintf(
                "MAX NOT MINIMAL under %s (%s step) at %s: %s\n  removable %s",
                X.settings_name(tr.settings),
                switch (k) {
                | Up => "up"
                | Down => "down"
                | Across => "across"
                | Same => "same"
                },
                describe_query(p, q),
                text(p, s),
                show_ids(p, extra),
              )
            );
            (Some(s), keep);
          },
        ),
      )
    | _ => ()
    }
  );

type minimality_tally = {
  mutable checked: int,
  mutable failed: int,
  mutable unsplit: int,
  mutable unsplit_failed: int,
  mutable unsplit_branching: int,
  mutable branching: int,
  mutable cased: int,
  mutable by_point: list((string, (int, int))),
};

let mt = {
  checked: 0,
  failed: 0,
  unsplit: 0,
  unsplit_failed: 0,
  unsplit_branching: 0,
  branching: 0,
  cased: 0,
  by_point: [],
};

let shrink_points =
    (sm: SliceMap.t, x: X.t, p: probe, present: Id.Set.t): list(Id.t) =>
  switch (x.live) {
  | None => [JointLive.key(p) |> fst]
  | Some(st) =>
    switch (Stdlib.Hashtbl.find_opt(st.contrib, JointLive.key(p))) {
    | None => [JointLive.key(p) |> fst]
    | Some(c) =>
      List.filter_map(P.cases(sm), ~f=((id, cs)) =>
        Option.some_if(
          Id.Set.mem(present, id)
          && !Stdlib.Hashtbl.mem(st.arms, id)
          && !Option.exists(cs, ~f=P.earlier_arms_cover)
          && {
            let expected = JointLive.demand_in(c, (id, Ana));
            switch (cs, P.written_labels(sm, id)) {
            | (None, Some(written)) =>
              List.exists(
                [
                  TypSlice.typ(expected),
                  P.enclosing_fun(sm, id)
                  |> Option.value_map(~default=TypGap.gap, ~f=f =>
                       JointLive.demand_in(c, (f, Ana))
                       |> TypSlice.typ
                       |> Slicer.part(_, 0)
                     ),
                ],
                ~f=P.label_kept_twice(written, present),
              )
            | _ =>
              JointLive.key(p) == (id, Ana) || !TypSlice.is_bot(expected)
            };
          },
          id,
        )
      )
      @ Stdlib.Hashtbl.fold(
          (case, arms, acc) =>
            Id.Set.mem(present, case)
            && {
              let cx = JointLive.ctx(st, case);
              let known = a =>
                TypSlice.of_typ(
                  TypGap.known(
                    SliceMap.view(st.r, (a, Syn))
                    |> Option.value(~default=TypGap.gap),
                  ),
                );
              let got =
                List.filter(arms, ~f=a =>
                  !TypSlice.is_bot(JointLive.demand_in(c, (a, Syn)))
                );
              let recursive_around_probe =
                List.filter(arms, ~f=a =>
                  Id.Set.mem(present, a)
                  && JointLive.is_circular(st, case, a)
                );
              let expected =
                JointLive.key(p) == (case, Ana)
                  ? p.query : JointLive.demand_in(c, (case, Ana));
              let writes = (arm, name) =>
                SliceMap.value_leaves_of(sm.map, arm)
                |> List.exists(~f=leaf =>
                     LabeledTupleStaticsHelpers.literal_entries(leaf)
                     |> Option.value(~default=[])
                     |> List.exists(~f=entry =>
                          Option.exists(
                            TupleEntry.known_label_name(entry),
                            ~f=String.equal(name),
                          )
                        )
                   );
              let name_written_by_another_arm =
                List.exists(got, ~f=a =>
                  Slicer.labels(
                    TypSlice.typ(JointLive.demand_in(c, (a, Syn))),
                  )
                  |> List.exists(~f=name =>
                       !writes(a, name)
                       && List.exists(got, ~f=b =>
                            !Id.equal(a, b) && writes(b, name)
                          )
                     )
                );
              name_written_by_another_arm
              || !List.is_empty(got)
              && !List.is_empty(recursive_around_probe)
              || List.exists(got, ~f=a =>
                   !
                     TypSlice.is_bot(
                       TypSlice.meet(
                         cx,
                         JointLive.demand_in(c, (a, Syn)),
                         TypSlice.joins(
                           cx,
                           [
                             expected,
                             ...List.filter(got, ~f=b => !Id.equal(a, b))
                                |> List.map(~f=known),
                           ],
                         ),
                       ),
                     )
                 );
            }
              ? [case, ...acc] : acc,
          st.arms,
          [],
        )
    }
  };

let point_kind = (sm: SliceMap.t, id: Id.t): string =>
  switch (Id.Map.find(sm.map, id)) {
  | Some(InfoExp({ user_term: { term, _ }, _ })) =>
    switch (term) {
    | If(_)
    | Match(_) => "if/case"
    | ListLit(_)
    | Cons(_)
    | ListConcat(_) => "list"
    | Tuple(_) => "labels"
    | Module(_) => "module"
    | Fun(_)
    | FixF(_) => "annotated fun"
    | _ => "lone label"
    }
  | Some(InfoPat(_)) => "pattern labels"
  | _ => "probe"
  };

let branching = (sm: SliceMap.t, id: Id.t): bool =>
  switch (Id.Map.find(sm.map, id)) {
  | Some(
      InfoExp({
        user_term:
          {
            term: If(_) | Match(_) | ListLit(_) | Cons(_) | ListConcat(_),
            _,
          },
        _,
      }),
    ) =>
    true
  | _ => false
  };

let shrinkable = (p: P.prog, x: X.t, probe: probe, s: X.slice): list(Id.t) =>
  shrink_points(p.sm, x, probe, s.X.present)
  |> List.filter(~f=branching(p.sm));

let rec lone_label = (q: Typ.t): option(string) =>
  switch (Typ.term_of(TypGap.unparen(q))) {
  | Label(name) => Some(name)
  | Prod(entries) =>
    switch (
      List.filter(entries, ~f=entry =>
        Option.is_some(TypGap.entry_name(entry))
        || !Slicer.is_unknown(TupleEntry.value(entry))
      )
    ) {
    | [Unlabeled(item)] => lone_label(item)
    | [Labeled(_, _, rest) as entry] when Slicer.is_unknown(rest) =>
      TypGap.entry_name(entry)
    | _ => None
    }
  | _ => None
  };

let names_member = (sm: SliceMap.t, info: Info.t): bool =>
  SliceMap.hosts_of(sm.map, info)
  |> List.find(~f=a =>
       switch (Id.Map.find(sm.map, a)) {
       | Some(InfoPat(_)) => false
       | _ => true
       }
     )
  |> Option.exists(~f=SliceMap.item(sm.map));

let writes_label = (sm: SliceMap.t, name: string, id: Id.t): bool =>
  switch (Id.Map.find(sm.map, id)) {
  | Some(InfoPat({ user_term: { term: Var(x), _ }, _ }) as info) =>
    String.equal(x, name) && names_member(sm, info)
  | Some(InfoLabel({ user_term, _ })) =>
    Option.equal(String.equal, Label.name(user_term), Some(name))
  | _ => false
  };

let label_written = (sm: SliceMap.t, id: Id.t): option(string) => {
  let name = id =>
    switch (Id.Map.find(sm.map, id)) {
    | Some(InfoLabel({ user_term, _ })) => Label.name(user_term)
    | _ => None
    };
  switch (name(id)) {
  | Some(_) as written => written
  | None =>
    SliceMap.marked_entry(sm.map, id)
    |> Option.bind(~f=(entry: SliceMap.labelled) =>
         List.find_map(entry.marks, ~f=name)
       )
  };
};

let entry_labels = (sm: SliceMap.t, x: probe): list(string) => {
  let hosts =
    Id.Map.find(sm.map, x.id)
    |> Option.value_map(~default=[], ~f=SliceMap.hosts_of(sm.map))
    |> List.cons(x.id);
  List.filter_map(hosts, ~f=Id.Map.find(sm.map))
  |> List.concat_map(~f=SliceMap.labelled_entries)
  |> List.filter(~f=(entry: SliceMap.labelled) =>
       List.mem(hosts, entry.value, ~equal=Id.equal)
     )
  |> List.filter_map(~f=(entry: SliceMap.labelled) =>
       List.find_map(entry.marks, ~f=label_written(sm))
     );
};

let paired_label = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let names = entry_labels(p.sm, x);
  extra != []
  && List.for_all(extra, ~f=id =>
       List.exists(names, ~f=name => writes_label(p.sm, name, id))
     );
};

let repeated_label =
    (p: P.prog, x: probe, s: X.slice, extra: list(Id.t)): bool => {
  let copies = name =>
    Id.Set.filter(s.X.present, ~f=id =>
      Option.equal(String.equal, label_written(p.sm, id), Some(name))
    );
  let replaced = id =>
    switch (label_written(p.sm, id)) {
    | Some(name) =>
      !
        JointMinimise.satisfied(
          p.sm,
          [x],
          Id.Set.union(s.X.omitted, copies(name)),
        )
    | None => false
    };
  extra != [] && List.for_all(extra, ~f=replaced);
};

let rec every_label = (q: Typ.t): list(string) =>
  Slicer.is_gap(q)
    ? []
    : Slicer.labels(q)
      @ List.concat_map(TypGap.children(TypGap.unparen(q)), ~f=every_label);

let rec label_paths = (ty: Typ.t): list(list(string)) => {
  let ty = TypGap.unparen(ty);
  switch (TypGap.entries(ty)) {
  | [] => List.concat_map(TypGap.children(ty), ~f=label_paths)
  | entries =>
    List.concat_map(
      entries,
      ~f=entry => {
        let inner = label_paths(TupleEntry.value(entry));
        switch (TypGap.entry_name(entry)) {
        | Some(l) => [[l], ...List.map(inner, ~f=path => path @ [l])]
        | None => inner
        };
      },
    )
  };
};

let hosts_in = (p: P.prog, id: Id.t): list(Id.t) =>
  Id.Map.find(p.sm.map, id)
  |> Option.value_map(~default=[], ~f=SliceMap.hosts_of(p.sm.map));

let names_for_width = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let asked = TypSlice.typ(x.query);
  let own = label_paths(asked);
  let unasked =
    SliceMap.view(p.sm, JointLive.key(x))
    |> Option.value_map(~default=[], ~f=ty =>
         SliceMap.naming_entries(
           ~is_module=SliceMap.module_sources(p.sm.map, ~annotated=true, ()),
           ty,
           asked,
         )
         |> label_paths
       )
    |> List.filter(~f=path =>
         !List.mem(own, path, ~equal=List.equal(String.equal))
       )
    |> List.filter_map(~f=List.hd);
  extra != []
  && List.for_all(extra, ~f=id =>
       label_written(p.sm, id)
       |> Option.exists(~f=List.mem(unasked, ~equal=String.equal))
     );
};

let named_by_pattern =
    (p: P.prog, x: probe, s: X.slice, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let mixed_arms = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term: { term: If(_, a, b), _ }, _ })) => [a, b]
    | Some(InfoExp({ user_term: { term: Match(_, rules), _ }, _ })) =>
      List.map(rules, ~f=snd)
    | _ => []
    };
  let filled = arm => SliceMap.given_label(map, Exp.rep_id(arm));
  let definition = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ }))
        when
          List.mem(
            [x.id, ...hosts_in(p, x.id)],
            Pat.rep_id(pat),
            ~equal=Id.equal,
          ) =>
      Some(SliceMap.present_ids(def))
    | _ => None
    };
  let labelled_arms =
    List.filter_map(hosts_in(p, x.id), ~f=definition)
    |> List.concat_map(~f=Id.Set.to_list)
    |> List.map(~f=mixed_arms)
    |> List.filter(~f=List.exists(~f=filled))
    |> List.concat_map(~f=List.filter(~f=arm => !filled(arm)))
    |> List.map(~f=SliceMap.present_ids)
    |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);
  let only_name = id =>
    switch (Id.Map.find(map, id)) {
    | Some(
        InfoExp({
          user_term: { term: Tuple(_) | Parens(_) | If(_) | Match(_), _ },
          _,
        }),
      )
    | Some(InfoLabel(_)) => true
    | _ => false
    };
  extra != []
  && List.for_all(extra, ~f=Id.Set.mem(labelled_arms))
  && List.for_all(
       Id.Set.to_list(Id.Set.inter(labelled_arms, s.X.present)),
       ~f=only_name,
     );
};

let typed_twice = (p: P.prog, s: X.slice, extra: list(Id.t)): bool => {
  let twice = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(
        InfoExp({
          user_term: { term: Fun(param, _, _, _), _ },
          ana,
          ctx,
          _,
        }),
      ) =>
      let (expected, _) = MatchedTyp.arrow_tolerant(ctx, ana);
      !Slicer.is_unknown(expected) && !Statics.unannotated(param);
    | Some(InfoExp({ user_term: { term: FixF(param, _, _), _ }, ana, _ })) =>
      !Slicer.is_unknown(ana) && !Statics.unannotated(param)
    | _ => false
    };
  let in_type_or_pattern = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoTyp(_) | InfoPat(_)) => true
    | _ => false
    };
  extra != []
  && List.for_all(extra, ~f=in_type_or_pattern)
  && Id.Set.exists(s.X.present, ~f=twice);
};

let mixed_branch = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let arms = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term: { term: If(_, a, b), _ }, _ })) => [a, b]
    | Some(InfoExp({ user_term: { term: Match(_, rules), _ }, _ })) =>
      List.map(rules, ~f=snd)
    | _ => []
    };
  let filled = arm => SliceMap.given_label(map, Exp.rep_id(arm));
  let labelled =
    Id.Map.find(map, x.id)
    |> Option.value_map(~default=[], ~f=SliceMap.hosts_of(map))
    |> List.map(~f=arms)
    |> List.filter(~f=List.exists(~f=filled))
    |> List.concat_map(~f=List.filter(~f=arm => !filled(arm)))
    |> List.map(~f=SliceMap.present_ids)
    |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);
  x.side == Ana
  && extra != []
  && List.for_all(extra, ~f=Id.Set.mem(labelled));
};

let lone_entry = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let lone = id =>
    !Id.equal(id, x.id)
    && (
      switch (Id.Map.find(p.sm.map, id)) {
      | Some(InfoExp({ user_term: { term: Module(_), _ }, ana, ctx, _ })) =>
        List.length(Slicer.labels(MatchedTyp.head(ctx, ana))) == 1
      | _ => false
      }
    );
  extra != []
  && List.for_all(extra, ~f=id =>
       Id.Map.find(p.sm.map, id)
       |> Option.exists(~f=info =>
            List.exists(SliceMap.hosts_of(p.sm.map, info), ~f=lone)
          )
     );
};

let listed_twice = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let rec polymorphic = (ty: Typ.t): bool =>
    switch (Typ.term_of(TypGap.unparen(ty))) {
    | Poly(_) => true
    | _ => List.exists(TypGap.children(TypGap.unparen(ty)), ~f=polymorphic)
    };
  let heads =
    List.filter_map([x.id, ...hosts_in(p, x.id)], ~f=a =>
      switch (Id.Map.find(map, a)) {
      | Some(InfoExp({ ancestors, _ })) =>
        List.find(ancestors, ~f=b => !Id.equal(a, b))
        |> Option.bind(~f=Id.Map.find(map))
        |> Option.bind(~f=(host: Info.t) =>
             switch (host) {
             | InfoExp({
                 user_term: { term: Cons(head, tail, _), _ },
                 ana,
                 _,
               })
                 when Id.equal(Exp.rep_id(tail), a) && polymorphic(ana) =>
               Some(Exp.rep_id(head))
             | _ => None
             }
           )
      | _ => None
      }
    );
  let written_type_or_head = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoTyp(_) | InfoPat(_) | InfoSig(_)) => true
    | Some(_) =>
      List.exists([id, ...hosts_in(p, id)], ~f=h =>
        List.mem(heads, h, ~equal=Id.equal)
      )
    | None => false
    };
  extra != []
  && !List.is_empty(heads)
  && List.for_all(extra, ~f=written_type_or_head);
};

let without_markers = (p: P.prog, extra: list(Id.t)): list(Id.t) =>
  List.filter(extra, ~f=id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoLabel({ user_term: { term: ExplicitNonlabel, _ }, _ })) =>
      false
    | _ => true
    }
  );

let context_typed =
    (p: P.prog, x: X.t, probe: probe, extra: list(Id.t)): bool => {
  let context_typed_id = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoExp({ ana, syn_ty, user_term, marks, _ })) =>
      let ctx = SliceMap.ctx_at(p.sm, id);
      let by_context =
        List.mem(extra, id, ~equal=Id.equal)
        || Slicer.is_unknown(syn_ty)
        || marks != []
        || Poly.equal(Exp.cls_of_term(user_term.term), Exp.EmptyHole);
      let typed_as_expected =
        SliceMap.given_label(p.sm.map, id)
        || LabeledTupleStaticsHelpers.asks_for_labels(ctx, ana)
        || (
          switch (MatchedTyp.head(ctx, ana).term) {
          | Poly(_) => true
          | _ => false
          }
        );
      by_context && typed_as_expected;
    | _ => false
    };
  let demanded =
    Option.bind(x.live, ~f=(st: JointLive.state) =>
      Stdlib.Hashtbl.find_opt(st.contrib, JointLive.key(probe))
    )
    |> Option.value_map(~default=[], ~f=(c: JointLive.contribution) =>
         Stdlib.Hashtbl.fold(
           ((id, _), _, ids) => [id, ...ids],
           c.demand,
           [],
         )
       );
  extra != [] && List.exists(demanded, ~f=context_typed_id);
};

let names_a_quantifier = (p: P.prog, s: X.slice, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let names = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoTyp({ user_term: { term: Var(x), _ }, ctx, _ })) =>
      Ctx.lookup_tvar_id(ctx, x)
      |> Option.filter(~f=Id.is_implicit)
      |> Option.map(~f=_ => TyVar.written(x))
    | _ => None
    };
  let written =
    Id.Set.to_list(s.X.present)
    |> List.filter_map(~f=id => names(id) |> Option.map(~f=x => (x, id)));
  let written_again = ((x, id)) =>
    List.exists(written, ~f=((y, other)) =>
      String.equal(x, y) && !Id.equal(id, other)
    );
  let in_signature = ((_, use)) =>
    Id.Map.find(map, use)
    |> Option.exists(~f=info =>
         List.exists(SliceMap.hosts_of(map, info), ~f=a =>
           switch (Id.Map.find(map, a)) {
           | Some(InfoSig(_)) => true
           | _ => false
           }
         )
       );
  let around = ((_, use), id) =>
    Id.equal(use, id)
    || (
      switch (Id.Map.find(map, id), Id.Map.find(map, use)) {
      | (Some(InfoTyp(_) | InfoPat(_)), Some(info)) =>
        List.mem(SliceMap.hosts_of(map, info), id, ~equal=Id.equal)
      | _ => false
      }
    );
  extra != []
  && List.for_all(extra, ~f=id =>
       List.exists(written, ~f=use =>
         (written_again(use) || in_signature(use)) && around(use, id)
       )
     );
};

let shaped_like_expected_element = (p: P.prog, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let is_element = info =>
    List.exists(SliceMap.hosts_of(map, info), ~f=host =>
      switch (Id.Map.find(map, host)) {
      | Some(InfoExp({ user_term: { term: ListLit(_) | Cons(_), _ }, _ })) =>
        true
      | _ => false
      }
    );
  let shaped = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term, ana, ctx, _ }) as info)
        when
          switch (Exp.term_of(Exp.strip_wrappers(user_term))) {
          | Fun(_) => true
          | _ => false
          } =>
      !Slicer.is_unknown(fst(MatchedTyp.arrow_tolerant(ctx, ana)))
      && is_element(info)
    | _ => false
    };
  extra != [] && List.for_all(extra, ~f=shaped);
};

let list_by_pattern = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let is_pattern = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(
        InfoPat({
          user_term: { term: Cons(_) | ListLit(_) | Parens(_), _ },
          _,
        }),
      ) =>
      true
    | _ => false
    };
  let asks_only_a_list =
    switch (Typ.term_of(TypGap.unparen(TypSlice.typ(x.query)))) {
    | List(elem) => TypGap.is_gap(elem)
    | _ => false
    };
  x.side == Ana
  && asks_only_a_list
  && extra != []
  && List.for_all(extra, ~f=is_pattern);
};

let signed_as_empty = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let in_annotation = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoPat(_) | InfoTyp(_) | InfoSig(_)) => true
    | _ => false
    };
  let asks_no_member =
    switch (Typ.term_of(TypGap.unparen(TypSlice.typ(x.query)))) {
    | Prod([]) => true
    | _ => false
    };
  asks_no_member && extra != [] && List.for_all(extra, ~f=in_annotation);
};

let lets_a_typfun_be_omitted = (p: P.prog, extra: list(Id.t)): bool => {
  let expected_binders = (info: Info.t): list(Id.t) =>
    switch (info) {
    | InfoExp({ user_term, ana, ctx, _ })
        when
          Option.is_some(
            ImplicitQuantification.split_implicit_typfun(user_term),
          ) =>
      switch (Typ.term_of(MatchedTyp.head(ctx, ana))) {
      | Poly(tp, _) => List.concat_map(TPat.binders_of(tp), ~f=IdTagged.ids)
      | _ => []
      }
    | _ => []
    };
  extra != []
  && {
    let binders =
      List.concat_map(Id.Map.to_alist(p.sm.map), ~f=((_, info)) =>
        expected_binders(info)
      );
    List.for_all(extra, ~f=id => List.mem(binders, id, ~equal=Id.equal));
  };
};

let passes_on_a_parameter = (p: P.prog, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let ancestors = id =>
    Id.Map.find(map, id)
    |> Option.value_map(~default=[], ~f=Info.ancestors_of);
  let binder_of = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoTyp({ user_term: { term: Var(x), _ }, ctx, _ })) =>
      Ctx.lookup_tvar_id(ctx, x)
    | Some(InfoTPat(_)) => Some(id)
    | _ => None
    };
  let declared_with = (binder, family) =>
    List.find(ancestors(family), ~f=alias =>
      List.mem(ancestors(binder), alias, ~equal=Id.equal)
    );
  let passed_on_by = id =>
    switch (Id.Map.find(map, id), binder_of(id)) {
    | (Some(InfoTyp(_) as info), Some(binder)) =>
      List.find_map(SliceMap.hosts_of(map, info), ~f=host =>
        switch (Id.Map.find(map, host)) {
        | Some(
            InfoTyp({
              user_term:
                { term: TypParamAp({ term: Var(family), _ }, _), _ },
              ctx,
              _,
            }),
          ) =>
          Ctx.lookup_tvar_id(ctx, family)
          |> Option.bind(~f=declared_with(binder))
        | _ => None
        }
      )
    | _ => None
    };
  let recursive_families = List.filter_map(extra, ~f=passed_on_by);
  let of_recursive_family = id =>
    binder_of(id)
    |> Option.exists(~f=binder =>
         List.exists(recursive_families, ~f=alias =>
           List.mem(ancestors(binder), alias, ~equal=Id.equal)
         )
       );
  !List.is_empty(recursive_families)
  && List.for_all(extra, ~f=of_recursive_family);
};

let lifted_branches = (p: P.prog, x: X.t, probe: probe): bool =>
  Option.bind(x.live, ~f=(st: JointLive.state) =>
    Stdlib.Hashtbl.find_opt(st.contrib, JointLive.key(probe))
  )
  |> Option.exists(~f=(c: JointLive.contribution) =>
       Stdlib.Hashtbl.fold(
         ((id, side), _, found) =>
           found
           || Poly.equal(side, Slicer.Ana)
           && SliceMap.given_label(p.sm.map, id)
           && (
             switch (Id.Map.find(p.sm.map, id)) {
             | Some(InfoExp({ user_term, _ })) =>
               List.length(
                 LabeledTupleStaticsHelpers.value_leaves(user_term),
               )
               > 1
             | _ => false
             }
           ),
         c.demand,
         false,
       )
     );

let list_shape_only = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let rec bare_list = (q: Typ.t) =>
    switch (Typ.term_of(TypGap.unparen(q))) {
    | List(element) => Slicer.is_unknown(element) || bare_list(element)
    | _ => false
    };
  let in_annotation = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoTyp(_) | InfoSig(_) | InfoMPat(_))
    | Some(
        InfoPat({ user_term: { term: Asc(_) | Parens(_) | Var(_), _ }, _ }),
      ) =>
      true
    | _ => false
    };
  let is_tail =
    List.exists([x.id, ...hosts_in(p, x.id)], ~f=id =>
      switch (Id.Map.find(p.sm.map, id)) {
      | Some(InfoExp({ user_term: { term: Cons(_), _ }, _ })) => true
      | _ => false
      }
    );
  extra != []
  && x.side == Ana
  && is_tail
  && bare_list(TypSlice.typ(x.query))
  && List.for_all(extra, ~f=in_annotation);
};

let annotated_list_pattern = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let rec annotated = (head: Pat.t) =>
    switch (Pat.term_of(head)) {
    | Parens(inner) => annotated(inner)
    | Asc(_) => true
    | _ => false
    };
  let patterns =
    List.filter([x.id, ...hosts_in(p, x.id)], ~f=id =>
      switch (Id.Map.find(p.sm.map, id)) {
      | Some(InfoPat({ user_term: { term: Cons(head, _), _ }, _ })) =>
        annotated(head)
      | _ => false
      }
    );
  extra != []
  && !List.is_empty(patterns)
  && List.for_all(extra, ~f=id =>
       switch (Id.Map.find(p.sm.map, id)) {
       | Some(InfoExp(_)) =>
         !List.mem(hosts_in(p, x.id), id, ~equal=Id.equal)
       | _ => false
       }
     );
};

let emptied_module = (p: P.prog, s: X.slice, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let unit = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoTyp({ user_term, _ })) =>
      switch (Typ.term_of(TypGap.unparen(user_term))) {
      | Prod([]) => true
      | _ => false
      }
    | _ => false
    };
  let emptied = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term: { term: Module(items), _ }, ana, ctx, _ })) =>
      List.length(Slicer.labels(MatchedTyp.head(ctx, ana))) == 1
      && !
           List.exists(items, ~f=item =>
             Id.Set.mem(s.X.present, IdTagged.rep_id(item))
           )
    | _ => false
    };
  extra != []
  && List.for_all(extra, ~f=unit)
  && Id.Set.exists(s.X.present, ~f=emptied);
};

let defined_name = (p: P.prog, x: probe, extra: list(Id.t)): bool =>
  List.equal(Id.equal, extra, [x.id])
  && (
    switch (Id.Map.find(p.sm.map, x.id)) {
    | Some(InfoPat(_) as info) =>
      List.exists(Info.ancestors_of(info), ~f=a =>
        switch (Id.Map.find(p.sm.map, a)) {
        | Some(InfoExp({ user_term: { term: Let(pat, _, _), _ }, _ })) =>
          Option.is_some(FunctionSugar.detect(pat))
        | _ => false
        }
      )
    | _ => false
    }
  );

let reuses_outer_name = (p: P.prog, extra: list(Id.t)): bool => {
  let bound_around = (info: Info.t, name) =>
    Info.ancestors_of(info)
    |> List.find_map(~f=a =>
         switch (Id.Map.find(p.sm.map, a)) {
         | Some(InfoExp({ ctx, _ })) => Some(ctx)
         | _ => None
         }
       )
    |> Option.exists(~f=ctx => Option.is_some(Ctx.lookup_var(ctx, name)));
  let reuses = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoPat({ user_term: { term: Var(name), _ }, _ }) as info) =>
      bound_around(info, name)
    | _ => false
    };
  extra != [] && List.for_all(extra, ~f=reuses);
};

let second_member = (p: P.prog, s: X.slice, extra: list(Id.t)): bool => {
  let map = p.sm.map;
  let seconds =
    Id.Set.to_list(s.X.present)
    |> List.filter_map(~f=id =>
         switch (Id.Map.find(map, id)) {
         | Some(InfoPat({ user_term: { term: Var(x), _ }, ana, ctx, _ })) =>
           let names = Slicer.labels(MatchedTyp.head(ctx, ana));
           List.mem(names, x, ~equal=String.equal)
             ? List.find(names, ~f=name => !String.equal(name, x)) : None;
         | _ => None
         }
       );
  let binding = (pat: Pat.t): list(Id.t) => {
    let found = ref([]);
    let _ =
      Pat.map_term(
        ~f_pat=
          (continue, t) => {
            switch (Pat.term_of(t)) {
            | Var(_)
            | Parens(_)
            | Asc(_)
            | Ap(_) => found := [Pat.rep_id(t), ...found^]
            | _ => ()
            };
            continue(t);
          },
        pat,
      );
    found^;
  };
  let naming = (item: Mod.t) =>
    List.exists(
      ModuleHelpers.value_exports([item]),
      ~f=(member: ModuleHelpers.value_export) =>
      List.mem(seconds, member.name, ~equal=String.equal)
    )
      ? Id.Set.of_list([
          IdTagged.rep_id(item),
          ...switch (item.term) {
             | ModLet(pat, _) => binding(pat)
             | ModuleMod(mp, _) => [IdTagged.rep_id(mp)]
             | _ => []
             },
        ])
      : Id.Set.empty;
  let named =
    Id.Map.fold(map, ~init=Id.Set.empty, ~f=(~key as _, ~data, acc) =>
      switch (data) {
      | InfoExp({ user_term: { term: Module(items), _ }, _ }) =>
        List.map(items, ~f=naming) |> List.fold(~init=acc, ~f=Id.Set.union)
      | _ => acc
      }
    );
  extra != [] && List.for_all(extra, ~f=Id.Set.mem(named));
};

let label_choice = (p: P.prog, x: probe, s: X.slice): bool =>
  switch (lone_label(TypSlice.typ(x.query))) {
  | Some(name) =>
    Id.Set.length(Id.Set.filter(s.X.present, ~f=writes_label(p.sm, name)))
    > 1
  | None => false
  };

let expected_from_own_typing = (p: P.prog, xs: X.t, x: probe): bool =>
  switch (xs.live) {
  | None => false
  | Some(st) =>
    Stdlib.Hashtbl.find_opt(st.contrib, JointLive.key(x))
    |> Option.exists(~f=c =>
         SliceMap.own_typing_uses(
           SliceMap.own_typings(
             p.sm.map,
             SliceMap.unannotated_definitions(p.sm.map),
           ),
           ~expected=id =>
           TypSlice.typ(JointLive.demand_in(c, (id, Ana)))
         )
         |> Id.Set.is_empty
         |> (!)
       )
  };

let settled_on_expected = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let is_deferral = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoExp({ user_term, _ })) => Exp.is_deferral(user_term)
    | _ => false
    };
  let known = q => TypSlice.of_typ(TypGap.known(TypSlice.typ(q)));
  extra != []
  && List.for_all(extra, ~f=is_deferral)
  && TypSlice.leq(
       SliceMap.ctx_at(p.sm, x.id),
       known(x.query),
       known(JointLive.whole(p.sm, (x.id, Ana))),
     );
};

let pattern_as_expected = (p: P.prog, x: probe, extra: list(Id.t)): bool =>
  (
    List.mem(extra, x.id, ~equal=Id.equal)
    || extra != []
    && List.for_all(extra, ~f=id =>
         List.mem(hosts_in(p, id), x.id, ~equal=Id.equal)
       )
  )
  && Slicer.equal_side(x.side, Syn)
  && (
    switch (Id.Map.find(p.sm.map, x.id)) {
    | Some(InfoPat({ user_term: { term: Var(_), _ }, _ })) => false
    | Some(InfoPat({ syn_ty, _ })) =>
      !Slicer.is_unknown(syn_ty)
      && TypSlice.leq(
           SliceMap.ctx_at(p.sm, x.id),
           x.query,
           JointLive.whole(p.sm, (x.id, Ana)),
         )
    | _ => false
    }
  );

let reuses_builtin_constructor =
    (p: P.prog, s: X.slice, extra: list(Id.t)): bool => {
  let reuses = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(
        InfoExp({ user_term: { term: Constructor(name, _), _ }, ana, _ }),
      ) =>
      switch (Ctx.lookup_ctr(p.sm.ctx, name)) {
      | Some(builtin) =>
        !Slicer.is_unknown(ana)
        && !
             Option.equal(
               TyVar.equal,
               Ctx.result_head_name_of(builtin.typ),
               Ctx.result_head_name_of(ana),
             )
      | None => false
      }
    | _ => false
    };
  extra != [] && Id.Set.exists(s.X.present, ~f=reuses);
};

let arity_through_name = (p: P.prog, extra: list(Id.t)): bool => {
  let groups_parameters = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoTPat({ user_term: { term: Tuple(_), _ }, ancestors, _ })) =>
      let applied =
        List.exists(ancestors, ~f=a =>
          switch (Id.Map.find(p.sm.map, a)) {
          | Some(InfoExp({ user_term: { term: TypAp(f, _), _ }, _ })) =>
            switch (Exp.term_of(Exp.strip_wrappers(f))) {
            | TypFun(tp, _, _) => Id.equal(TPat.rep_id(tp), id)
            | _ => false
            }
          | _ => false
          }
        );
      !applied;
    | _ => false
    };
  extra != [] && List.for_all(extra, ~f=groups_parameters);
};

let item_types_itself = (p: P.prog, x: probe, extra: list(Id.t)): bool => {
  let info = Id.Map.find(p.sm.map);
  let hosts = id => [id, ...hosts_in(p, id)];
  let rec items = chain =>
    switch (chain) {
    | [item, host, ...rest] =>
      let is_item =
        switch (info(host), info(item)) {
        | (
            Some(
              InfoPat({ user_term: { term: ListLit(_) | Cons(_), _ }, _ }),
            ),
            Some(InfoPat({ syn_ty, _ })),
          ) =>
          !Slicer.is_unknown(syn_ty)
        | _ => false
        };
      (is_item ? [item] : []) @ items([host, ...rest]);
    | _ => []
    };
  let is_pattern =
    switch (info(x.id)) {
    | Some(InfoPat(_)) => true
    | _ => false
    };
  is_pattern
  && Slicer.equal_side(x.side, Ana)
  && extra != []
  && List.exists(items(hosts(x.id)), ~f=item =>
       List.for_all(extra, ~f=id =>
         !List.mem(hosts(id), item, ~equal=Id.equal)
       )
     );
};

let listed_before = (p: P.prog, s: X.slice, extra: list(Id.t)): bool => {
  let hosts = id => [id, ...hosts_in(p, id)];
  let inside = (item, id) => List.mem(hosts(id), item, ~equal=Id.equal);
  let kept_items = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoPat({ user_term: { term: ListLit(items), _ }, _ })) =>
      List.map(items, ~f=Pat.rep_id)
      |> List.filter(~f=Id.Set.mem(s.X.present))
    | _ => []
    };
  List.hd(extra)
  |> Option.exists(~f=first =>
       List.exists(
         hosts(first),
         ~f=host => {
           let items = kept_items(host);
           let (spare, needed) =
             List.partition_tf(items, ~f=item =>
               List.exists(extra, ~f=inside(item))
             );
           !List.is_empty(needed)
           && List.for_all(extra, ~f=id =>
                List.exists(spare, ~f=inside(_, id))
              );
         },
       )
     );
};

let arguments_expected = (p: P.prog, extra: list(Id.t)): bool => {
  let completed = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(
        InfoExp({ user_term: { term: Constructor(_), _ }, syn_ty, ana, _ }),
      ) =>
      let is_applied =
        switch (Typ.term_of(TypGap.unparen(syn_ty))) {
        | TypParamAp(_) => true
        | _ => false
        };
      is_applied && !Slicer.is_unknown(ana);
    | _ => false
    };
  extra != [] && List.for_all(extra, ~f=completed);
};

let member_named_by_typed_pattern =
    (p: P.prog, s: X.slice, extra: list(Id.t)): bool => {
  let typed_labels =
    SliceMap.labels_of_shaped_entries(
      p.sm.map,
      ~asked=SliceMap.label_names(p.sm.map, s.X.present),
      Id.Set.filter(s.X.present, ~f=id =>
        switch (Id.Map.find(p.sm.map, id)) {
        | Some(InfoPat(_) | InfoTyp(_)) => true
        | _ => false
        }
      ),
    );
  let typed_names =
    SliceMap.label_names(p.sm.map, Id.Set.inter(typed_labels, s.X.present));
  let spare = Id.Set.of_list(extra);
  let named_so =
    Id.Set.to_list(s.X.present)
    |> List.concat_map(~f=id =>
         switch (Id.Map.find(p.sm.map, id)) {
         | Some(InfoExp({ user_term: { term: Module(items), _ }, _ })) =>
           List.concat_map(items, ~f=(item: Mod.t) =>
             ModuleHelpers.value_exports([item])
             |> List.filter(~f=(e: ModuleHelpers.value_export) =>
                  List.mem(typed_names, e.name, ~equal=String.equal)
                )
             |> List.concat_map(~f=(e: ModuleHelpers.value_export) =>
                  [IdTagged.rep_id(item), Pat.rep_id(e.name_pat)]
                )
           )
         | _ => []
         }
       )
    |> Id.Set.of_list;
  !Id.Set.is_empty(spare) && Id.Set.is_subset(spare, ~of_=named_so);
};

let min_code_order_minimal = (t, p: P.prog) => {
  let has_case = !p.case_free;
  let seen = Stdlib.Hashtbl.create(16);
  let asked = every_probe ? [every_query(p)] : walks(p);
  List.iter(asked, ~f=w =>
    List.iter(w, ~f=q =>
      List.iter(q, ~f=(x: probe) =>
        if (!Stdlib.Hashtbl.mem(seen, (JointLive.key(x), x.query))) {
          Stdlib.Hashtbl.add(seen, (JointLive.key(x), x.query), ());
          let xs = X.create(~settings=set(Minimal(Min), false), p.sm);
          let s = X.solve(xs, [x]);
          let points = shrinkable(p, xs, x, s);
          mt.branching = mt.branching + (has_case ? 1 : 0);
          let extra = removable_terms(p, [x], s);
          let rest = without_markers(p, extra);
          let filters = [
            ("label choice", () => label_choice(p, x, s)),
            ("context typed", () => context_typed(p, xs, x, extra)),
            ("names a quantifier", () => names_a_quantifier(p, s, extra)),
            (
              "lets a typfun be omitted",
              () => lets_a_typfun_be_omitted(p, extra),
            ),
            ("passes on a parameter", () => passes_on_a_parameter(p, extra)),
            ("list by pattern", () => list_by_pattern(p, x, rest)),
            ("signed as empty", () => signed_as_empty(p, x, rest)),
            (
              "shaped like expected element",
              () => shaped_like_expected_element(p, rest),
            ),
            ("lifted branches", () => lifted_branches(p, xs, x)),
            ("paired label", () => paired_label(p, x, rest)),
            ("repeated label", () => repeated_label(p, x, s, rest)),
            ("names for width", () => names_for_width(p, x, rest)),
            ("typed twice", () => typed_twice(p, s, rest)),
            ("mixed branch", () => mixed_branch(p, x, rest)),
            ("named by pattern", () => named_by_pattern(p, x, s, rest)),
            ("lone entry", () => lone_entry(p, x, rest)),
            ("second member", () => second_member(p, s, rest)),
            ("emptied module", () => emptied_module(p, s, rest)),
            ("listed twice", () => listed_twice(p, x, rest)),
            (
              "annotated list pattern",
              () => annotated_list_pattern(p, x, rest),
            ),
            ("list shape only", () => list_shape_only(p, x, rest)),
            ("defined name", () => defined_name(p, x, rest)),
            (
              "expected from own typing",
              () => expected_from_own_typing(p, xs, x),
            ),
            ("settled on expected", () => settled_on_expected(p, x, extra)),
            (
              "member named by typed pattern",
              () => member_named_by_typed_pattern(p, s, extra),
            ),
            ("arguments expected", () => arguments_expected(p, extra)),
            ("pattern as expected", () => pattern_as_expected(p, x, extra)),
            ("item types itself", () => item_types_itself(p, x, extra)),
            ("listed before", () => listed_before(p, s, extra)),
            ("reuses an outer name", () => reuses_outer_name(p, extra)),
            ("arity through a name", () => arity_through_name(p, extra)),
            (
              "reuses a built-in constructor",
              () => reuses_builtin_constructor(p, s, extra),
            ),
            ("only markers", () => rest == [] && extra != []),
          ];
          let filter =
            points == []
              ? List.find(filters, ~f=((_, applies)) => applies()) : None;
          let theorem = points == [] && Option.is_none(filter);
          if (theorem) {
            mt.checked = mt.checked + 1;
            mt.cased = mt.cased + (has_case ? 1 : 0);
            mt.failed = mt.failed + (extra == [] ? 0 : 1);
          } else {
            mt.unsplit = mt.unsplit + 1;
            mt.unsplit_branching = mt.unsplit_branching + (has_case ? 1 : 0);
            mt.unsplit_failed = mt.unsplit_failed + (extra == [] ? 0 : 1);
            List.iter(
              List.dedup_and_sort(
                List.map(points, ~f=point_kind(p.sm))
                @ (Option.map(filter, ~f=fst) |> Option.to_list),
                ~compare=String.compare,
              ),
              ~f=k => {
                let (n, bad) =
                  List.Assoc.find(mt.by_point, k, ~equal=String.equal)
                  |> Option.value(~default=(0, 0));
                mt.by_point =
                  List.Assoc.add(
                    mt.by_point,
                    k,
                    (n + 1, bad + (extra == [] ? 0 : 1)),
                    ~equal=String.equal,
                  );
              },
            );
          };
          P.expect(t, ~theorem, p, extra == [], () =>
            Printf.sprintf(
              "MIN NOT MINIMAL where no case split can shrink at %s %s: %s\n  removable %s\n  got %s",
              P.node_name(p.sm, JointLive.key(x)),
              describe_query(p, [x]),
              text(p, s),
              show_ids(p, extra),
              String.concat(
                ~sep=" | ",
                List.map(
                  extra,
                  ~f=id => {
                    let r' =
                      SliceMap.trace(
                        p.sm.ctx,
                        SliceReconstruct.reconstruct(
                          Id.Set.add(s.X.omitted, id),
                          p.sm.term,
                        ),
                      );
                    let ctx' = SliceMap.ctx_at(r', x.id);
                    let q = TypSlice.typ(x.query);
                    switch (SliceMap.view(r', JointLive.key(x))) {
                    | Some(ty) =>
                      Typ.pretty_print(ty)
                      ++ " ~ "
                      ++ Typ.pretty_print(Typ.normalize(ctx', ty))
                      ++ " q "
                      ++ Typ.pretty_print(q)
                    | None => "NONE"
                    };
                  },
                ),
              ),
            )
          );
        }
      )
    )
  );
};

let by_text = (p: P.prog, src: string): probe =>
  Test_Joint.find_probe(p, src);

let pair_walk =
  Alcotest.test_case(
    "E9 (Int, Bool) walk stays monotone in every monotone setting", `Quick, () =>
    switch (P.load(~unit_test=true, parse_exp(pair_source))) {
    | None => Alcotest.fail("program failed to load")
    | Some(p) =>
      let root = by_text(p, show_exp_src(p.e));
      let at = path => atom(p.sm, JointLive.key(root), path);
      let q = s => [
        {
          ...root,
          query: s,
        },
      ];
      let whole = root.query;
      let left = at([0]);
      let right = at([1]);
      let ctx = SliceMap.ctx_at(p.sm, root.id);
      let shape = TypSlice.of_paths(TypSlice.typ(whole), [[]]);
      let walk = [
        q(whole),
        q(TypSlice.join(ctx, shape, left)),
        q(shape),
        q(TypSlice.join(ctx, shape, right)),
      ];
      List.iter(
        monotone_settings,
        ~f=settings => {
          let tr = run_walk(p, settings, walk);
          let slices = List.map(tr.steps, ~f=((_, _, s)) => s);
          switch (slices) {
          | [s0, s1, s2, s3] =>
            let ok =
              X.within(s1, s0)
              && X.within(s2, s1)
              && X.within(s2, s3)
              && (!X.toggleable(settings.mode) || X.within(s3, s0));
            if (!ok) {
              Alcotest.failf(
                "%s: %s | %s | %s | %s",
                X.settings_name(settings),
                text(p, s0),
                text(p, s1),
                text(p, s2),
                text(p, s3),
              );
            };
          | _ => Alcotest.fail("walk length")
          };
        },
      );
    }
  );

let narrowed_binder =
  Alcotest.test_case(
    "E16 narrowing a monotone max slice leaves no unused binder",
    `Quick,
    () => {
      let f = "fun (o : Option(Int)) -> case o | Some(n) => if n > 0 then (n, true) else (0, false) | None => (1, true) end";
      let source =
        "type Option(A) = None + Some(A) in let opt = " ++ f ++ " in opt";
      switch (P.load(~unit_test=true, parse_exp(source))) {
      | None => Alcotest.fail("program failed to load")
      | Some(p) =>
        let fn = by_text(p, show_exp_src(parse_exp(f)));
        let arm = by_text(p, show_exp_src(parse_exp("(1, true)")));
        let narrow = {
          ...fn,
          query:
            TypSlice.of_typ(
              TypGap.rebuild(TypSlice.typ(fn.query), (i, sub) =>
                i == 0 ? TypGap.gap : sub
              ),
            ),
        };
        let tr =
          run_walk(
            p,
            set(Minimal(Max), true),
            [[fn], [narrow], [narrow, arm]],
          );
        switch (List.map(tr.steps, ~f=((_, _, s)) => s)) {
        | [first, second, third] =>
          let left = removable_terms(p, [narrow], second);
          if (left != []) {
            Alcotest.failf(
              "%s still holds %s",
              text(p, second),
              show_ids(p, left),
            );
          };
          let added =
            removable_terms(p, [narrow, arm], third)
            |> List.filter(~f=id => !Id.Set.mem(second.X.present, id));
          if (added != []) {
            Alcotest.failf(
              "%s adds %s",
              text(p, third),
              show_ids(p, added),
            );
          };
          if (!(X.within(second, first) && X.within(second, third))) {
            Alcotest.fail("not monotone");
          };
        | _ => Alcotest.fail("walk length")
        };
      };
    },
  );

let unpinned_binder =
  Alcotest.test_case(
    "E18 unpinning a probe drops what only it needed", `Quick, () =>
    switch (
      P.load(
        ~unit_test=true,
        parse_exp("let _n = string_length(\"abc\") in 1"),
      )
    ) {
    | None => Alcotest.fail("program failed to load")
    | Some(p) =>
      let call =
        by_text(p, show_exp_src(parse_exp("string_length(\"abc\")")));
      let call = {
        ...call,
        side: Syn,
        query: JointLive.whole(p.sm, (call.id, Syn)),
      };
      let binder =
        Id.Map.to_alist(p.sm.map)
        |> List.find_map(~f=((id, info: Info.t)) =>
             switch (info) {
             | InfoPat({ user_term: { term: Var("_n"), _ }, _ }) => Some(id)
             | _ => None
             }
           )
        |> Option.value_exn;
      let binder: probe = {
        id: binder,
        side: Ana,
        query: JointLive.whole(p.sm, (binder, Ana)),
      };
      List.iter(
        X.efforts,
        ~f=effort => {
          let settings = set(Minimal(effort), true);
          let tr = run_walk(p, settings, [[binder, call], [call]]);
          let alone = X.solve(X.create(~settings, p.sm), [call]);
          switch (List.map(tr.steps, ~f=((_, _, s)) => s)) {
          | [_, second] =>
            let left =
              Id.Set.diff(X.needed(second), X.needed(alone))
              |> Id.Set.to_list;
            if (left != []) {
              Alcotest.failf(
                "%s still lights %s",
                X.settings_name(settings),
                show_ids(p, left),
              );
            };
          | _ => Alcotest.fail("walk length")
          };
        },
      );
    }
  );

let interrupted_search =
  Alcotest.test_case(
    "E17 a max search cut short finishes later and locks nothing",
    `Quick,
    () => {
      let f = "fun (o : Option(Int)) -> case o | Some(n) => if n > 0 then (n, true) else (0, false) | None => (1, true) end";
      let source =
        "type Option(A) = None + Some(A) in type Unused = Bool in let opt = "
        ++ f
        ++ " in opt";
      switch (P.load(~unit_test=true, parse_exp(source))) {
      | None => Alcotest.fail("program failed to load")
      | Some(p) =>
        let fn = by_text(p, show_exp_src(parse_exp(f)));
        let arm = by_text(p, show_exp_src(parse_exp("(1, true)")));
        let short = () => {
          let left = ref(2);
          (
            () => {
              left := left^ - 1;
              left^ < 0;
            }
          );
        };
        let rec finish = (t, q, n) => {
          let s = X.solve(t, q);
          switch (s.X.pending) {
          | None => s
          | Some(_) when n > 0 => finish(t, q, n - 1)
          | Some(_) => Alcotest.fail("the search never finishes")
          };
        };
        let minimal = (what, q, s: X.slice, ~within) => {
          let left =
            removable_terms(p, q, s)
            |> List.filter(~f=id => !Id.Set.mem(within, id));
          if (left != []) {
            Alcotest.failf(
              "%s: %s still holds %s",
              what,
              text(p, s),
              show_ids(p, left),
            );
          };
        };
        List.iter(
          [true, false],
          ~f=monotonic => {
            let t =
              X.create(
                ~settings=set(Minimal(Max), monotonic),
                ~budget=short,
                p.sm,
              );
            let first = X.solve(t, [fn]);
            Alcotest.(check(bool))(
              "the first search is cut short",
              true,
              Option.is_some(first.X.pending),
            );
            let s = finish(t, [fn], 500);
            minimal("one probe", [fn], s, ~within=Id.Set.empty);
            let t =
              X.create(
                ~settings=set(Minimal(Max), monotonic),
                ~budget=short,
                p.sm,
              );
            ignore(X.solve(t, [fn]));
            let s = finish(t, [fn, arm], 500);
            minimal("a pin added early", [fn, arm], s, ~within=Id.Set.empty);
          },
        );
      };
    },
  );

let tags =
  Alcotest.test_case(
    "E10 effort tags and the monotonic toggle",
    `Quick,
    () => {
      Alcotest.(check(bool))(
        "full is monotone",
        true,
        X.monotone_by_construction(Full),
      );
      Alcotest.(check(bool))(
        "min is monotone",
        true,
        X.monotone_by_construction(Minimal(Min)),
      );
      Alcotest.(check(bool))(
        "min cannot toggle",
        false,
        X.toggleable(Minimal(Min)),
      );
      Alcotest.(check(bool))(
        "med toggles",
        true,
        X.toggleable(Minimal(Med)),
      );
      Alcotest.(check(bool))(
        "max toggles",
        true,
        X.toggleable(Minimal(Max)),
      );
      Alcotest.(check(bool))(
        "min stays monotonic with the toggle off",
        true,
        X.monotonic(set(Minimal(Min), false)),
      );
      Alcotest.(check(bool))(
        "max off is not monotonic",
        false,
        X.monotonic(set(Minimal(Max), false)),
      );
    },
  );

type coverage = {
  mutable progs: int,
  mutable by_origin: list((origin, int)),
  mutable with_case: int,
  mutable with_typap: int,
  mutable weak: int,
  mutable clean: int,
  mutable steps: list((kind, int)),
  mutable pins: int,
  mutable unpins: int,
  mutable max_probes: int,
  mutable sizes: list((int, int)),
  mutable repairs: int,
  mutable repaired_kinds: list((kind, int)),
  mutable source_multi: int,
};

let bump = (l, k) =>
  List.Assoc.mem(l, k, ~equal=Poly.equal)
    ? List.map(l, ~f=((k', n)) => k' == k ? (k', n + 1) : (k', n))
    : [(k, 1), ...l];

let typaps = (p: P.prog) =>
  P.reps(p)
  |> List.exists(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term: { term: TypAp(_), _ }, _ }) => true
       | _ => false
       }
     );

let coverage =
  Alcotest.test_case(
    "E0 the corpus and walks cover the state space",
    `Slow,
    () => {
      let c = {
        progs: 0,
        by_origin: [],
        with_case: 0,
        with_typap: 0,
        weak: 0,
        clean: 0,
        steps: [],
        pins: 0,
        unpins: 0,
        max_probes: 0,
        sizes: [],
        repairs: 0,
        repaired_kinds: [],
        source_multi: 0,
      };
      let _ =
        P.each(
          ~random=100,
          "coverage",
          (p: P.prog) => {
            c.progs = c.progs + 1;
            c.by_origin = bump(c.by_origin, origin_of(p));
            c.with_case = c.with_case + (p.case_free ? 0 : 1);
            c.with_typap = c.with_typap + (typaps(p) ? 1 : 0);
            let weak = P.weakly_aliased(p);
            c.weak = c.weak + (weak ? 1 : 0);
            c.clean = c.clean + (weak ? 0 : 1);
            let ws = walks(p);
            List.iter(
              ws,
              ~f=w => {
                ignore(
                  List.fold(
                    w,
                    ~init=[],
                    ~f=(prev, q) => {
                      c.steps = bump(c.steps, classify(p.sm, prev, q));
                      if (List.length(q) > List.length(prev)) {
                        c.pins = c.pins + 1;
                      };
                      if (List.length(q) < List.length(prev)) {
                        c.unpins = c.unpins + 1;
                      };
                      c.max_probes = max(c.max_probes, List.length(q));
                      c.sizes = bump(c.sizes, List.length(q));
                      q;
                    },
                  ),
                );
                let tr = run_walk(p, set(Minimal(Med), true), w);
                ignore(
                  List.fold(
                    tr.steps,
                    ~init=None,
                    ~f=(prev: option(X.slice), (k, q, s: X.slice)) => {
                      switch (prev) {
                      | Some(ps) =>
                        let f = fresh(p, set(Minimal(Med), false), q);
                        let broken =
                          switch (k) {
                          | Up => !X.within(ps, f)
                          | Down => !X.within(f, ps)
                          | _ => false
                          };
                        if (broken && !Id.Set.equal(f.X.present, s.X.present)) {
                          c.repairs = c.repairs + 1;
                          c.repaired_kinds = bump(c.repaired_kinds, k);
                        };
                      | None => ()
                      };
                      Some(s);
                    },
                  ),
                );
              },
            );
            List.iter(candidates(p), ~f=(x: probe) =>
              List.iter(TypSlice.paths(x.query), ~f=pos =>
                if (List.length(X.candidates(p.sm, JointLive.key(x), pos))
                    >= 2) {
                  c.source_multi = c.source_multi + 1;
                }
              )
            );
          },
        );
      let count = (l, k) =>
        List.Assoc.find(l, k, ~equal=Poly.equal) |> Option.value(~default=0);
      Printf.printf(
        "\n==== E0 coverage\n  programs %d (unit %d, gen %d, ovl %d), case %d, type application %d, weakly aliased %d, clean %d\n  steps same %d up %d down %d across %d, pins %d, unpins %d, max probes %d\n  probe counts %s\n  monotone med repairs %d (up %d, down %d), positions with several sources %d\n",
        c.progs,
        count(c.by_origin, UnitTest),
        count(c.by_origin, Gen),
        count(c.by_origin, Ovl),
        c.with_case,
        c.with_typap,
        c.weak,
        c.clean,
        count(c.steps, Same),
        count(c.steps, Up),
        count(c.steps, Down),
        count(c.steps, Across),
        c.pins,
        c.unpins,
        c.max_probes,
        String.concat(
          ~sep=" ",
          List.map(List.sort(c.sizes, ~compare), ~f=((n, k)) =>
            Printf.sprintf("%d:%d", n, k)
          ),
        ),
        c.repairs,
        count(c.repaired_kinds, Up),
        count(c.repaired_kinds, Down),
        c.source_multi,
      );
      let need = (what, ok) =>
        if (!ok) {
          Alcotest.failf("coverage: %s", what);
        };
      need(
        "unit, generated and overlap programs all load",
        List.length(c.by_origin) == 3,
      );
      need("weakly aliased programs exist", c.weak >= 3);
      need("programs without weak aliasing exist", c.clean >= 10);
      need(
        "every step kind appears",
        List.for_all([Same, Up, Down, Across], ~f=k =>
          count(c.steps, k) >= 5
        ),
      );
      need("walks pin and unpin", c.pins >= 20 && c.unpins >= 10);
      need("walks reach three probes", c.max_probes >= 3);
      need("monotone med repairs a fresh slice", c.repairs >= 1);
      need("positions with several sources exist", c.source_multi >= 3);
    },
  );

let distractors =
  Alcotest.test_case(
    "S2 distractors and frames each mode keeps, logged",
    `Slow,
    () => {
      let rows =
        List.map(
          X.modes,
          ~f=mode => {
            let foci = ref(0);
            let ds = ref(0);
            let ds_kept = ref(0);
            let frames = ref(0);
            let frames_kept = ref(0);
            let present = ref(0);
            let terms = ref(0);
            let _ =
              P.each(~random=100, "distractors", (p: P.prog) =>
                switch (p.truth) {
                | None => ()
                | Some(c) =>
                  List.iter(
                    c.foci,
                    ~f=(f: C.focus) => {
                      let whole = JointLive.whole(p.sm, (f.at, f.side));
                      if (!TypSlice.is_bot(whole)) {
                        let q: probe = {
                          id: f.at,
                          side: f.side,
                          query: whole,
                        };
                        let s = fresh(p, set(mode, true), [q]);
                        let has = id => Id.Set.mem(s.present, id);
                        incr(foci);
                        ds := ds^ + List.length(f.distractors);
                        ds_kept :=
                          ds_kept^ + List.count(f.distractors, ~f=has);
                        frames := frames^ + List.length(f.frames);
                        frames_kept :=
                          frames_kept^
                          + List.count(f.frames, ~f=((id, _)) => has(id));
                        present := present^ + Id.Set.length(s.present);
                        terms :=
                          terms^
                          + Id.Set.length(Id.Set.union(s.present, s.omitted));
                      };
                    },
                  )
                }
              );
            Printf.sprintf(
              "  %s: foci %d, distractors kept %d of %d, frames kept %d of %d, terms kept %d of %d",
              X.mode_name(mode),
              foci^,
              ds_kept^,
              ds^,
              frames_kept^,
              frames^,
              present^,
              terms^,
            );
          },
        );
      Printf.printf("\n==== S2\n%s\n", String.concat(~sep="\n", rows));
    },
  );

type source_tally = {
  mutable groups: int,
  mutable inside: int,
};

let st = {
  groups: 0,
  inside: 0,
};

let source_reset = () => {
  st.groups = 0;
  st.inside = 0;
};

let source_tally = () => {
  Printf.printf(
    "\n==== source display\n  %d source groups checked, %d with a source in the active region\n",
    st.groups,
    st.inside,
  );
  Alcotest.(check(bool))(
    "source display covers groups with an active source",
    true,
    st.inside >= 10,
  );
};

let e12_source_display = (t, p: P.prog) =>
  List.iter(traces(p), ~f=tr =>
    List.iter(
      tr.steps,
      ~f=((_, q, s: X.slice)) => {
        let session = X.create(~settings=tr.settings, p.sm);
        let regions = [
          (q == [] ? None : Some(s.present), "pinned"),
          ...List.map(q, ~f=(h: JointLive.probe) =>
               (
                 Some(Id.Set.union(s.present, X.solo(session, h).present)),
                 "hovering " ++ describe_query(p, [h]),
               )
             ),
        ];
        List.iter(
          q,
          ~f=(probe: JointLive.probe) => {
            let node = JointLive.key(probe);
            List.iter(
              TypSlice.paths(JointLive.whole(p.sm, node)),
              ~f=pos => {
                let group = X.candidates(p.sm, node, pos);
                List.iter(
                  regions,
                  ~f=((region, label)) => {
                    let shown =
                      X.source_display(~region, group)
                      |> List.filter_map(~f=((id, full)) =>
                           full ? Some(id) : None
                         );
                    let active =
                      switch (region) {
                      | Some(r) => List.filter(group, ~f=Id.Set.mem(r))
                      | None => []
                      };
                    st.groups = st.groups + 1;
                    if (active != []) {
                      st.inside = st.inside + 1;
                    };
                    let ok =
                      active == []
                        ? List.length(shown) == List.length(group)
                        : shown != []
                          && List.for_all(shown, ~f=id =>
                               List.mem(active, id, ~equal=Id.equal)
                             );
                    P.expect(t, ~theorem=true, p, ok, () =>
                      Printf.sprintf(
                        "SOURCE DISPLAY under %s, %s, at %s: sources %s, active %s, shown %s",
                        X.settings_name(tr.settings),
                        label,
                        describe_query(p, q),
                        show_ids(p, group),
                        show_ids(p, active),
                        show_ids(p, shown),
                      )
                    );
                  },
                );
              },
            );
          },
        );
      },
    )
  );

let min_filter_on = (src: string, pick: P.prog => probe) =>
  switch (P.load(~unit_test=true, parse_exp(src))) {
  | None => Alcotest.failf("%s failed to load", src)
  | Some(p) =>
    let x = pick(p);
    let xs = X.create(~settings=set(Minimal(Min), false), p.sm);
    let s = X.solve(xs, [x]);
    (
      shrinkable(p, xs, x, s) != []
      || label_choice(p, x, s)
      || lifted_branches(p, xs, x),
      removable_terms(p, [x], s) != [],
      text(p, s),
    );
  };

let hole_ana = (p: P.prog): probe =>
  switch (
    P.pin_nodes(p)
    |> List.find(~f=((id, _)) =>
         switch (Id.Map.find(p.sm.map, id)) {
         | Some(InfoExp({ user_term: { term: EmptyHole, _ }, _ })) => true
         | _ => false
         }
       )
  ) {
  | Some((id, _)) => {
      id,
      side: Ana,
      query: JointLive.whole(p.sm, (id, Ana)),
    }
  | None => Alcotest.fail("no hole")
  };

let root = (p: P.prog): probe => by_text(p, show_exp_src(p.e));

type share_tally = {
  mutable shareable: int,
  mutable shared: int,
};

let sh = {
  shareable: 0,
  shared: 0,
};

let share_reset = () => {
  sh.shareable = 0;
  sh.shared = 0;
};

let share_tally = () => {
  Printf.printf(
    "\n==== med sharing\n  splits where one arm supplies every probe: %d, med opened no needless arm at %d\n",
    sh.shareable,
    sh.shared,
  );
  Alcotest.(check(bool))(
    "med sharing covers joint queries at splits",
    true,
    sh.shareable >= 10,
  );
};

let lifted_as_one = (p: P.prog, case: Id.t, arms: list(Id.t)): bool => {
  let leaves = id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoExp({ user_term, _ })) =>
      LabeledTupleStaticsHelpers.value_leaves(user_term)
      |> List.map(~f=Exp.rep_id)
    | _ => []
    };
  let within = List.concat_map(arms, ~f=leaves);
  List.exists([case, ...hosts_in(p, case)], ~f=host =>
    SliceMap.given_label(p.sm.map, host)
    && List.exists(leaves(host), ~f=List.mem(within, _, ~equal=Id.equal))
  );
};

let pinned = (p: P.prog, q: X.query): JointLive.state => {
  let st = JointLive.create(~policy=JointLive.Refined, p.sm);
  List.iter(q, ~f=JointLive.pin(st));
  st;
};

let meeting_singles = 60;

let meeting_queries = (p: P.prog): list(X.query) => {
  let joins =
    P.reps(p)
    |> List.filter_map(~f=((id, info)) =>
         P.is_join(info) ? Some(id) : None
       );
  let rand =
    Stdlib.Random.State.make([|
      TypedGen.seed,
      Stdlib.Hashtbl.hash(show_exp_src(p.e)),
    |]);
  let some_of = (n, xs) =>
    List.map(xs, ~f=x => (Stdlib.Random.State.bits(rand), x))
    |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
    |> List.map(~f=snd)
    |> List.take(_, n);
  let around =
    List.concat_map(joins, ~f=join => [join, ...hosts_in(p, join)]);
  let (near, far) =
    List.partition_tf(candidates(p), ~f=(x: probe) =>
      List.mem(around, x.id, ~equal=Id.equal)
    );
  let asking = (n, xs) =>
    List.concat_map(xs, ~f=(x: probe) =>
      [
        x,
        ...some_of(n, sub_queries(p, x))
           |> List.map(~f=query =>
                {
                  ...x,
                  query,
                }
              ),
      ]
    );
  let splits = (x: probe): list(Id.t) => {
    let st = pinned(p, [x]);
    switch (Stdlib.Hashtbl.find_opt(st.contrib, JointLive.key(x))) {
    | None => []
    | Some(c) =>
      Stdlib.Hashtbl.fold(
        (case, arms, acc) =>
          List.exists(arms, ~f=a =>
            !TypSlice.is_bot(JointLive.demand_in(c, (a, Syn)))
          )
            ? [case, ...acc] : acc,
        st.arms,
        [],
      )
    };
  };
  let singles =
    joins == []
      ? []
      : some_of(meeting_singles / 2, asking(2, near))
        @ some_of(meeting_singles / 2, asking(1, far))
        |> List.map(~f=x => (x, splits(x)));
  List.concat_map(joins, ~f=join =>
    List.filter_map(singles, ~f=((x, splits)) =>
      List.mem(splits, join, ~equal=Id.equal) ? Some(x) : None
    )
    |> Test_Joint.pairs_of
    |> List.filter(~f=((a, b)) => JointLive.key(a) != JointLive.key(b))
    |> some_of(P.questions(p))
    |> List.map(~f=((a, b)) => [a, b])
  );
};

let med_shares_arms = (t, p: P.prog) => {
  let seen = Stdlib.Hashtbl.create(16);
  List.iter([meeting_queries(p), ...walks(p)], ~f=w =>
    List.iter(
      w,
      ~f=q => {
        let sig_ =
          List.map(q, ~f=(x: probe) => (JointLive.key(x), x.query));
        if (List.length(q) >= 2 && !Stdlib.Hashtbl.mem(seen, sig_)) {
          Stdlib.Hashtbl.add(seen, sig_, ());
          List.iter(
            [q, List.rev(q)],
            ~f=q => {
              let st = pinned(p, q);
              let s = X.of_omitted(p.sm, JointLive.omitted(st));
              let cs =
                List.filter_map(q, ~f=x =>
                  Stdlib.Hashtbl.find_opt(st.contrib, JointLive.key(x))
                );
              Stdlib.Hashtbl.iter(
                (case, arms) =>
                  if (Id.Set.mem(s.X.present, case)
                      && !lifted_as_one(p, case, arms)) {
                    let cx = JointLive.ctx(st, case);
                    let into = (c, a) => JointLive.demand_in(c, (a, Syn));
                    let demanding =
                      List.filter(cs, ~f=c =>
                        List.exists(arms, ~f=a =>
                          !TypSlice.is_bot(into(c, a))
                        )
                      );
                    if (List.length(demanding) >= 2) {
                      let need =
                        TypSlice.joins(
                          cx,
                          List.concat_map(demanding, ~f=c =>
                            List.map(arms, ~f=into(c))
                          ),
                        );
                      let known = a =>
                        TypSlice.of_typ(
                          TypGap.known(
                            SliceMap.view(st.r, (a, Syn))
                            |> Option.value(~default=TypGap.gap),
                          ),
                        );
                      let hosted = a =>
                        List.exists(q, ~f=(x: probe) =>
                          Id.equal(fst(JointLive.key(x)), a)
                          || (
                            switch (
                              Id.Map.find(st.r.map, fst(JointLive.key(x)))
                            ) {
                            | Some(info) =>
                              List.mem(
                                Info.ancestors_of(info),
                                a,
                                ~equal=Id.equal,
                              )
                            | None => false
                            }
                          )
                        );
                      let covering =
                        List.filter(arms, ~f=a =>
                          TypSlice.leq(cx, need, known(a))
                          && !JointLive.is_circular(st, case, a)
                        );
                      if (covering != []) {
                        sh.shareable = sh.shareable + 1;
                        let opened =
                          List.filter(arms, ~f=a =>
                            List.exists(demanding, ~f=c =>
                              !TypSlice.is_bot(into(c, a))
                            )
                          );
                        let bare_arms =
                          List.filter(opened, ~f=a => !hosted(a));
                        let bare = List.length(bare_arms);
                        let needed = a =>
                          !
                            JointMinimise.satisfied(
                              p.sm,
                              q,
                              Id.Set.add(s.X.omitted, a),
                            );
                        let ok =
                          bare <= (List.exists(covering, ~f=hosted) ? 0 : 1)
                          || List.for_all(bare_arms, ~f=needed);
                        sh.shared = sh.shared + (ok ? 1 : 0);
                        P.expect(t, ~theorem=true, p, ok, () =>
                          Printf.sprintf(
                            "MED OPENED %d ARMS NO PROBE HOLDS where one supplies every probe at %s: %s",
                            bare,
                            describe_query(p, q),
                            text(p, s),
                          )
                        );
                      };
                    };
                  },
                st.arms,
              );
            },
          );
        };
      },
    )
  );
};

let min_filter_unit =
  Alcotest.test_case(
    "E7b the shrink filter skips an approximated if and keeps exact ones",
    `Quick,
    () => {
      let expect = (name, src, pick, expected, slice) => {
        let (skipped, not_minimal, shown) = min_filter_on(src, pick);
        Alcotest.(check(string))(name ++ " min slice", slice, shown);
        Alcotest.(check(pair(bool, bool)))(
          name ++ ": " ++ shown,
          expected,
          (skipped, not_minimal),
        );
      };
      expect(
        "the annotation already supplies the hole",
        "(fun (z : (a = Bool)) -> 1)(if true then ? else (a = false))",
        hole_ana,
        (false, false),
        "(fun (?:(a=Bool)) -> ?)(if ? then ? else ?)",
      );
      expect(
        "each branch known, one enough",
        "(if true then 1 else 2) : (c = Int)",
        p => {
          let { id, _ }: probe = by_text(p, "2");
          {
            id,
            side: Ana,
            query: JointLive.whole(p.sm, (id, Ana)),
          };
        },
        (true, true),
        "(if ? then 1 else 2):(c=Int)",
      );
      expect(
        "the first arm alone supplies Int",
        "if true then 1 else 2",
        root,
        (false, false),
        "if ? then 1 else ?",
      );
      expect(
        "no branching",
        "let f = fun (z : Bool) -> 1 in f(true)",
        root,
        (false, false),
        "let f = fun ? -> 1 in f(?)",
      );
      expect(
        "written labels need no annotation",
        "let r : (a = Int, b = Bool) = (b = true, a = 1) in r.a",
        p => by_text(p, "(b=true, a=1)"),
        (false, false),
        "let ? = (b=true, a=1) in ?",
      );
    },
  );

let tally = () => {
  Printf.printf(
    "\n==== minimality\n  min where no case split can shrink: %d checked (%d with a case), %d not minimal; skipped as shrinkable %d, %d not minimal, %d in programs with a join; %d slices in programs with a join\n",
    mt.checked,
    mt.cased,
    mt.failed,
    mt.unsplit,
    mt.unsplit_failed,
    mt.unsplit_branching,
    mt.branching,
  );
  List.iter(
    List.sort(mt.by_point, ~compare=Poly.compare), ~f=((k, (n, bad))) =>
    Printf.printf("    skipped at %s: %d, %d not minimal\n", k, n, bad)
  );
  Alcotest.(check(bool))(
    "min theorem covers programs with a case",
    true,
    mt.cased >= 10,
  );
  Alcotest.(check(bool))(
    "min slices skipped as shrinkable are few",
    true,
    mt.unsplit * 100 < 15 * (mt.checked + mt.unsplit),
  );
};

let reset = () => {
  mt.checked = 0;
  mt.failed = 0;
  mt.unsplit = 0;
  mt.unsplit_failed = 0;
  mt.unsplit_branching = 0;
  mt.branching = 0;
  mt.cased = 0;
  mt.by_point = [];
};

let enclosing = (sm: SliceMap.t, id: Id.t): list(Id.t) =>
  Id.Map.find(sm.map, id)
  |> Option.value_map(~default=[], ~f=SliceMap.hosts_of(sm.map));

let parent_of = (sm: SliceMap.t, id: Id.t): option(Id.t) =>
  Id.Map.find(sm.map, id)
  |> Option.bind(~f=info =>
       SliceMap.hosts_of(sm.map, info) |> List.find(~f=a => !Id.equal(a, id))
     );

let cls_at = (sm: SliceMap.t, id: Id.t): string =>
  Id.Map.find(sm.map, id)
  |> Option.value_map(~default="?", ~f=info => Cls.show(Info.cls_of(info)));

let is_exp_node = (sm: SliceMap.t, id: Id.t): bool =>
  switch (Id.Map.find(sm.map, id)) {
  | Some(InfoExp({ cls: Exp(_), _ })) => true
  | _ => false
  };

let splice_child =
    (sm: SliceMap.t, probe: Id.t, present: Id.Set.t, id: Id.t): option(Id.t) => {
  let path =
    enclosing(sm, probe)
    |> List.fold(~init=[probe], ~f=(path, a) =>
         List.mem(path, a, ~equal=Id.equal) ? path : [a, ...path]
       );
  let below = List.drop_while(path, ~f=a => !Id.equal(a, id)) |> List.tl;
  let children =
    switch (below) {
    | Some([child, ..._]) => [child]
    | _ =>
      Id.Set.to_list(present)
      |> List.filter(~f=c =>
           is_exp_node(sm, c)
           && Option.exists(parent_of(sm, c), ~f=Id.equal(id))
         )
    };
  switch (children) {
  | [child] when is_exp_node(sm, id) && is_exp_node(sm, child) =>
    Some(child)
  | _ => None
  };
};

let subterm = (e: Exp.t, id: Id.t): option(Exp.t) => {
  let found = ref(None);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          if (Id.equal(Exp.rep_id(e), id)) {
            found := Some(e);
          };
          continue(e);
        },
      e,
    );
  found^;
};

let splice = (~hide_type=false, e: Exp.t, drops: list((Id.t, Id.t))): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let rec settle = e =>
          switch (List.Assoc.find(drops, Exp.rep_id(e), ~equal=Id.equal)) {
          | Some(child) =>
            Option.value_map(subterm(e, child), ~default=e, ~f=settle)
          | None => e
          };
        let settled = settle(e);
        hide_type && !Id.equal(Exp.rep_id(settled), Exp.rep_id(e))
          ? Exp.fresh(
              Asc(continue(settled), Typ.fresh(Unknown(Hole(EmptyHole)))),
            )
          : continue(settled);
      },
    e,
  );

type spliced =
  | Holds
  | HoldsAlone
  | Fails;

let imposed_by =
    (p: P.prog, whole: SliceMap.t, e: Exp.t, x: probe, ~at: Id.t, id: Id.t)
    : bool =>
  switch (subterm(e, id)) {
  | None => false
  | Some(part) =>
    switch (SliceMap.trace(SliceMap.ctx_at(whole, id), part)) {
    | exception _ => false
    | alone =>
      switch (SliceMap.view(alone, (at, x.side))) {
      | Some(ty) =>
        JointMinimise.supplies(p.sm, x, SliceMap.ctx_at(alone, at), ty)
      | None => false
      }
    }
  };

let by_place = (r: SliceMap.t, t: Typ.t): Typ.t => {
  let place = id =>
    switch (Id.Map.find(r.map, id)) {
    | Some(InfoTPat({ user_term, _ })) =>
      List.find(IdTagged.ids(user_term), ~f=i => !Id.is_implicit(i))
    | _ => None
    };
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        switch (Typ.term_of(t)) {
        | Var(x) =>
          switch (TyVar.site(x)) {
          | Some(Binder(id)) when Id.is_implicit(id) =>
            Option.value_map(place(id), ~default=t, ~f=place =>
              Typ.temp(Var(TyVar.at(TyVar.written(x), Binder(place))))
            )
          | _ => t
          }
        | _ => continue(t)
        },
    t,
  );
};

let supplies_by_place =
    (p: P.prog, r': SliceMap.t, x: probe, ctx': Ctx.t, ty: Typ.t): bool =>
  JointMinimise.supplies(p.sm, x, ctx', ty)
  || JointMinimise.supplies(
       p.sm,
       {
         ...x,
         query: TypSlice.of_typ(by_place(p.sm, TypSlice.typ(x.query))),
       },
       ctx',
       by_place(r', ty),
     );

let holds_spliced =
    (~hide_type, p: P.prog, s: X.slice, x: probe, drops: list((Id.t, Id.t)))
    : spliced => {
  let rec survivor = id =>
    switch (List.Assoc.find(drops, id, ~equal=Id.equal)) {
    | Some(child) => survivor(child)
    | None => id
    };
  let at = survivor(x.id);
  let e = splice(~hide_type, reconstruct(s.X.omitted, p.e), drops);
  switch (SliceMap.trace(p.sm.ctx, e)) {
  | exception _ => Fails
  | r' =>
    let vacuous =
      supplies_by_place(p, r', x, r'.ctx, Typ.temp(Unknown(Internal)));
    switch (SliceMap.view(r', (at, x.side))) {
    | None when vacuous => Holds
    | Some(ty) when supplies_by_place(p, r', x, SliceMap.ctx_at(r', at), ty) =>
      Holds
    | _ =>
      [at, ...enclosing(r', at)]
      |> List.exists(~f=imposed_by(p, r', e, x, ~at))
        ? HoldsAlone : Fails
    };
  };
};

let holds_without =
    (p: P.prog, s: X.slice, x: probe, drops: list((Id.t, Id.t))): spliced =>
  switch (holds_spliced(~hide_type=false, p, s, x, drops)) {
  | Fails => holds_spliced(~hide_type=true, p, s, x, drops)
  | held => held
  };

let holds_blank = (p: P.prog, s: X.slice, x: probe): bool =>
  JointMinimise.satisfied(p.sm, [x], Id.Set.add(s.X.omitted, x.id))
  || JointMinimise.supplies(
       p.sm,
       x,
       SliceMap.ctx_at(p.sm, x.id),
       Typ.temp(Unknown(Internal)),
     );

let minimal_scope = (p: P.prog, s: X.slice, x: probe): option(list(Id.t)) => {
  let e = reconstruct(s.X.omitted, p.e);
  switch (SliceMap.trace(p.sm.ctx, e)) {
  | exception _ => None
  | whole =>
    let imposes = id =>
      switch (subterm(e, id)) {
      | Some(part) =>
        switch (SliceMap.trace(SliceMap.ctx_at(whole, id), part)) {
        | exception _ => false
        | r' => JointMinimise.agrees(p.sm, r', x)
        }
      | None => false
      };
    let rec climb = (inside, path) =>
      switch (path) {
      | [] => None
      | [a, ...rest] when Id.equal(a, x.id) => climb(inside, rest)
      | [a, ..._]
          when Id.Map.find(p.sm.map, a) |> Option.exists(~f=SliceMap.is_item) =>
        None
      | [a, ..._] when imposes(a) => Some([a, ...inside])
      | [a, ...rest] => climb([a, ...inside], rest)
      };
    climb([], enclosing(p.sm, x.id));
  };
};

type splice_tally = {
  mutable scoped: int,
  mutable unscoped: int,
  mutable conflicts: list((string, int)),
  mutable spliced: int,
  mutable unspliceable: list((string, int)),
  mutable idle: list((string, int)),
  mutable structural_seen: list((string, int)),
};

let sp = {
  scoped: 0,
  unscoped: 0,
  conflicts: [],
  spliced: 0,
  unspliceable: [],
  idle: [],
  structural_seen: [],
};

let tally_line = (l: list((string, int))): string =>
  List.sort(l, ~compare=((_, a), (_, b)) => Int.compare(b, a))
  |> List.map(~f=((k, n)) => Printf.sprintf("%s %d", k, n))
  |> String.concat(~sep=", ");

let splice_reset = () => {
  sp.spliced = 0;
  sp.scoped = 0;
  sp.unscoped = 0;
  sp.conflicts = [];
  sp.unspliceable = [];
  sp.idle = [];
  sp.structural_seen = [];
};

let splice_report = () =>
  Printf.printf(
    "  spliced %d, scopes %d (unmeasured %d), splices that hold only in the probe's own scope: %s\n  structural %s\n  structural, not spliceable %s\n  needed though a splice holds %s\n",
    sp.spliced,
    sp.scoped,
    sp.unscoped,
    tally_line(sp.conflicts),
    tally_line(sp.structural_seen),
    tally_line(sp.unspliceable),
    tally_line(sp.idle),
  );

let structural_splices = (t, p: P.prog) => {
  let singles =
    List.concat_map(walks(p), ~f=w => List.concat(w))
    |> List.dedup_and_sort(~compare=(a: probe, b: probe) =>
         Poly.compare(
           (JointLive.key(a), a.query.key),
           (JointLive.key(b), b.query.key),
         )
       )
    |> List.map(~f=x => [x]);
  let joint = List.filter_map(walks(p), ~f=List.last);
  List.iter(P.in_rotation(p, X.modes), ~f=mode =>
    List.iter(
      singles @ joint,
      ~f=q => {
        let s = X.solve(X.create(~settings=set(mode, false), p.sm), q);
        let settled = (outcome, msg) => {
          if (outcome == HoldsAlone) {
            sp.conflicts =
              bump(
                sp.conflicts,
                List.length(q) == 1 ? "alone" : "with other probes",
              );
          };
          P.expect(t, ~theorem=true, p, outcome != Fails, msg);
        };
        let bad = (what, x, ids) =>
          Printf.sprintf(
            "STRUCTURAL BUT %s under %s at %s: %s\n  nodes %s",
            what,
            X.mode_name(mode),
            describe_query(p, [x]),
            text(p, s),
            show_ids(p, ids),
          );
        P.expect(
          t,
          ~theorem=true,
          p,
          Id.Set.is_subset(s.X.structural, ~of_=s.X.present),
          () =>
          "structural nodes outside the slice"
        );
        List.iter(
          q,
          ~f=x => {
            let drops =
              Id.Set.to_list(s.X.structural)
              |> List.filter_map(~f=id => {
                   sp.structural_seen =
                     bump(sp.structural_seen, cls_at(p.sm, id));
                   switch (splice_child(p.sm, x.id, s.X.present, id)) {
                   | Some(child) when !(Id.equal(id, x.id) && x.side == Ana) =>
                     Some((id, child))
                   | _ when Id.equal(id, x.id) =>
                     P.expect(t, ~theorem=true, p, holds_blank(p, s, x), () =>
                       bad("NEEDED BY ITS OWN PROBE", x, [id])
                     );
                     None;
                   | _ =>
                     sp.unspliceable =
                       bump(sp.unspliceable, cls_at(p.sm, id));
                     None;
                   };
                 });
            List.iter(
              drops,
              ~f=((id, _) as d) => {
                sp.spliced = sp.spliced + 1;
                settled(holds_without(p, s, x, [d]), () =>
                  bad("NEEDED", x, [id])
                );
              },
            );
            if (List.length(drops) > 1) {
              settled(holds_without(p, s, x, drops), () =>
                bad("NEEDED TOGETHER", x, List.map(drops, ~f=fst))
              );
            };
            let vacuous =
              JointMinimise.supplies(
                p.sm,
                x,
                SliceMap.ctx_at(p.sm, x.id),
                Typ.temp(Unknown(Internal)),
              );
            if (x.side == Ana && !vacuous) {
              switch (minimal_scope(p, s, x)) {
              | None => sp.unscoped = sp.unscoped + 1
              | Some(scope) =>
                let hidden =
                  List.filter(scope, ~f=Id.Set.mem(s.X.structural));
                sp.scoped = sp.scoped + 1;
                P.expect(t, ~theorem=true, p, hidden == [], () =>
                  bad("INSIDE THE MINIMAL SCOPE", x, hidden)
                );
              };
            };
            if (mode == Minimal(Max) && List.length(q) == 1) {
              Id.Set.iter(X.needed(s), ~f=id =>
                switch (splice_child(p.sm, x.id, s.X.present, id)) {
                | Some(child)
                    when
                      !Id.equal(id, x.id)
                      && holds_without(p, s, x, [(id, child)]) == Holds =>
                  sp.idle = bump(sp.idle, cls_at(p.sm, id));
                  P.note(p, () => bad("IDLE", x, [id]));
                | _ => ()
                }
              );
            };
          },
        );
      },
    )
  );
};

type spine_case = {
  name: string,
  program: string,
  at: string,
  side: Slicer.side,
  slice: string,
  shown: string,
};

let spine_cases = [
  {
    name: "unused aliases and an unused tail",
    program: "type A = Int in type B = Bool in let x::xs = [1, 2] in x",
    at: "x",
    side: Syn,
    slice: "type ? = ? in type ? = ? in let x::? = [1, ?] in x",
    shown: "let x::? = [1, ?] in x",
  },
  {
    name: "a used alias keeps its name",
    program: "type T = Int in type U = Bool in ([1, 2] : [T])",
    at: "[1, 2]",
    side: Ana,
    slice: "type T = Int in type ? = ? in (? : [T])",
    shown: "type T = Int in ? : [T]",
  },
  {
    name: "a parameter annotation the body uses",
    program: "fun (x : Int) -> x",
    at: "x",
    side: Syn,
    slice: "fun (x : Int) -> x",
    shown: "fun (x : Int) -> x",
  },
  {
    name: "a function around an unrelated probe",
    program: "fun x -> 1",
    at: "1",
    side: Syn,
    slice: "fun ? -> 1",
    shown: "1",
  },
  {
    name: "an if around an unrelated probe",
    program: "if true then 1 else 2",
    at: "1",
    side: Syn,
    slice: "if ? then 1 else ?",
    shown: "1",
  },
  {
    name: "an alias around an unrelated probe",
    program: "type T = Int in 1",
    at: "1",
    side: Syn,
    slice: "type ? = ? in 1",
    shown: "1",
  },
  {
    name: "an if handing an expected type down",
    program: "(if true then 1 else 2) : Int",
    at: "1",
    side: Ana,
    slice: "(if ? then ? else ?) : Int",
    shown: "(if ? then ? else ?) : Int",
  },
  {
    name: "a list taking an expected type apart",
    program: "[?, 2] : [Int]",
    at: "?",
    side: Ana,
    slice: "[?, ?] : [Int]",
    shown: "[?, ?] : [Int]",
  },
  {
    name: "nested lists taking an expected type apart",
    program: "[[?]] : [[Int]]",
    at: "?",
    side: Ana,
    slice: "[[?]] : [[Int]]",
    shown: "[[?]] : [[Int]]",
  },
  {
    name: "a literal in an ascribed list",
    program: "[1, 2] : [Int]",
    at: "1",
    side: Syn,
    slice: "[1, ?] : ?",
    shown: "1",
  },
  {
    name: "a scrutinee through its pattern",
    program: "type O = + None + Some(Int) in case Some(1) | Some(n) => n | None => 0 end",
    at: "n",
    side: Syn,
    slice: "type O = + ? + Some(Int) in case ? | Some(n) => n | ? => ? end",
    shown: "type O = + ? + Some(Int) in case ? | Some(n) => n | ? => ? end",
  },
  {
    name: "an argument against its function",
    program: "let f = fun (x : Int) -> true in f(2)",
    at: "2",
    side: Ana,
    slice: "let f = fun (? : Int) -> ? in f(?)",
    shown: "let f = fun (? : Int) -> ? in f(?)",
  },
  {
    name: "bindings that pass the probed type through",
    program: "type A = Bool in let y = 2 in 1",
    at: "type A = Bool in let y = 2 in 1",
    side: Syn,
    slice: "type ? = ? in let ? = ? in 1",
    shown: "type ? = ? in let ? = ? in 1",
  },
  {
    name: "an if outside the annotation that sets the expected type",
    program: "if true then 2 else ((if true then 1 else 0) : Int)",
    at: "1",
    side: Ana,
    slice: "if ? then ? else ((if ? then ? else ?) : Int)",
    shown: "(if ? then ? else ?) : Int",
  },
  {
    name: "an outer annotation behind an inner one",
    program: "((1 : Int) : Int)",
    at: "1",
    side: Ana,
    slice: "((? : Int) : ?)",
    shown: "? : Int",
  },
];

let spine_tests =
  List.map(spine_cases, ~f=c =>
    Alcotest.test_case(
      "E15 " ++ c.name,
      `Quick,
      () => {
        let squash = s =>
          String.filter(s, ~f=ch => !Char.is_whitespace(ch) && ch != '_');
        let e = parse_exp(c.program);
        switch (P.load(~unit_test=true, e)) {
        | None => Alcotest.fail("program failed to load")
        | Some(p) =>
          let at = squash(show_exp_src(parse_exp(c.at)));
          let id =
            P.reps(p)
            |> List.find_map(~f=((id, info: Info.t)) =>
                 switch (info) {
                 | InfoExp({ user_term, _ })
                     when String.equal(squash(show_exp_src(user_term)), at) =>
                   Some(id)
                 | _ => None
                 }
               )
            |> Option.value_exn;
          let x =
            Test_Joint.mk(id, c.side, JointLive.whole(p.sm, (id, c.side)));
          let written = src => squash(show_exp_src(parse_exp(src)));
          List.iter(
            X.efforts,
            ~f=effort => {
              let s =
                X.solve(
                  X.create(~settings=set(Minimal(effort), false), p.sm),
                  [x],
                );
              let drops =
                Id.Set.to_list(s.X.structural)
                |> List.filter_map(~f=id =>
                     Id.equal(id, x.id) && c.side == Ana
                       ? None
                       : splice_child(p.sm, x.id, s.X.present, id)
                         |> Option.map(~f=child => (id, child))
                   );
              let whole = reconstruct(s.X.omitted, e);
              Alcotest.(check(string))(
                X.effort_name(effort) ++ " slice",
                written(c.slice),
                squash(show_exp_src(whole)),
              );
              Alcotest.(check(string))(
                X.effort_name(effort) ++ " without structural nodes",
                written(c.shown),
                squash(show_exp_src(splice(whole, drops))),
              );
            },
          );
        };
      },
    )
  );

let tests = (
  "Joint.Explain",
  [
    coverage,
    tags,
    property(
      ~random=100,
      "E3 full and min are monotone functions",
      e3_functional_monotone,
    ),
    min_filter_unit,
    property(
      ~random=200,
      ~before=share_reset,
      ~after=share_tally,
      "E7c med opens no needless arm where one arm supplies every probe",
      med_shares_arms,
    ),
    property(
      ~random=100,
      ~before=source_reset,
      ~after=source_tally,
      "E12 a source group with a source in the active region shows only those, otherwise all",
      e12_source_display,
    ),
    pair_walk,
  ]
  @ [
    distractors,
    property(
      ~random=100,
      ~before=splice_reset,
      ~after=splice_report,
      "E14 structural nodes splice out",
      structural_splices,
    ),
  ]
  @ spine_tests
  @ [
    narrowed_binder,
    interrupted_search,
    unpinned_binder,
    property(
      ~random=100,
      "E19 slices stay valid when the settings change along a walk",
      changing_settings,
    ),
  ]
  @ P.in_parts(20, part =>
      property(
        ~random=400,
        ~part,
        "E1 every mode is valid along walks",
        e1_valid,
      )
    )
  @ P.in_parts(10, part =>
      property(
        ~random=900,
        ~part,
        "E2 monotone settings are step monotone",
        e2_step_monotone,
      )
    )
  @ P.in_parts(10, part =>
      property(
        ~random=600,
        ~part,
        ~before=reset,
        ~after=tally,
        "E7a min slices each probe minimally unless a case split can shrink",
        min_code_order_minimal,
      )
    )
  @ P.in_parts(10, part =>
      property(
        ~random=500,
        ~part,
        "E7 max is minimal, above the kept slice when monotone",
        e7_max_minimal,
      )
    ),
);
