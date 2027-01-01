/* Joint slicing properties, each for a single probe and for several pinned probes. */

open Language;
open Test_Slicing_Prelude;
open Poly;
module P = Slicing_Harness;
module C = Slicing_Corpus;

type probe =
  JointLive.probe = {
    id: Id.t,
    side: Slicer.side,
    query: TypSlice.t,
  };

let property = (~random=100, ~part=?, ~before=?, ~after=?, name, body) =>
  P.property(~random, ~part?, ~before?, ~after?, name, body);

let mk = (id, side, query): probe => {
  id,
  side,
  query,
};

let probes_tbl = P.table();

let probes = (p: P.prog): list(probe) =>
  P.memo(probes_tbl, p.root, () =>
    P.candidates(p)
    |> List.map(~f=((id, _, side)) =>
         mk(id, side, JointLive.whole(p.sm, (id, side)))
       )
    |> List.filter(~f=(q: probe) => !TypSlice.is_bot(q.query))
  );

let truth_foci = (p: P.prog): list(C.focus) =>
  switch (p.truth) {
  | Some(c) => Option.to_list(c.ill) @ c.foci
  | None => []
  };

let truth_queries = (p: P.prog, q: probe): list(TypSlice.t) =>
  truth_foci(p)
  |> List.filter(~f=(f: C.focus) =>
       Id.equal(f.at, q.id) && f.side == q.side
     )
  |> List.concat_map(~f=(f: C.focus) => {
       let ctx = SliceMap.ctx_at(p.sm, q.id);
       List.map(f.sources, ~f=snd)
       @ [C.overlaps(ctx, f)]
       |> List.map(~f=ks => TypSlice.meet(ctx, q.query, TypSlice.of_typ(ks)));
     });

let queries = (p: P.prog, q: probe): list(TypSlice.t) =>
  [q.query, ...P.linear(q.query) @ truth_queries(p, q)]
  |> List.filter(~f=s => !TypSlice.is_bot(s))
  |> List.dedup_and_sort(~compare=TypSlice.compare);

let probe_at = (p: P.prog, id: Id.t, side: Slicer.side): option(probe) =>
  List.find(probes(p), ~f=q => Id.equal(q.id, id) && q.side == side);

let pairs_of = xs =>
  List.concat(
    List.mapi(xs, ~f=(i, a) =>
      List.filteri(xs, ~f=(j, _) => j > i) |> List.map(~f=b => (a, b))
    ),
  );

let shares = (a: list(Id.t), b: list(Id.t)) =>
  List.exists(a, ~f=x => List.mem(b, x, ~equal=Id.equal));

let arm_pairs = (p: P.prog): list(list(probe)) =>
  P.reps(p)
  |> List.concat_map(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term: { term: Match(_, rules), _ }, _ }) =>
         let bodies = List.map(rules, ~f=((_, b)) => Exp.rep_id(b));
         List.concat_map(pairs_of(bodies), ~f=((a, b)) =>
           List.filter_map([Slicer.Syn, Ana], ~f=side =>
             switch (probe_at(p, a, side), probe_at(p, b, side)) {
             | (Some(x), Some(y)) => Some([x, y])
             | _ => None
             }
           )
         );
       | _ => []
       }
     );

let root_of = (p: P.prog, f: C.focus): option(probe) =>
  List.find_map(
    List.map(f.sources, ~f=fst) @ List.map(f.frames, ~f=fst), ~f=id =>
    probe_at(p, id, Syn)
  );

let truth_sets = (p: P.prog, fs: list(C.focus)): list(list(probe)) => {
  let at = (f: C.focus) => probe_at(p, f.at, f.side);
  let distractors = (f: C.focus) =>
    List.filter_map(f.distractors, ~f=d => probe_at(p, d, Syn));
  let per_focus =
    List.concat_map(fs, ~f=f =>
      switch (at(f)) {
      | None => []
      | Some(x) =>
        let root = Option.to_list(root_of(p, f));
        let ds = distractors(f);
        List.map(root, ~f=r => [x, r])
        @ List.map(ds, ~f=d => [x, d])
        @ (
          switch (root, ds) {
          | ([r], [d, ..._]) => [[x, r, d]]
          | _ => []
          }
        );
      }
    );
  let across =
    List.filter_map(pairs_of(fs), ~f=((f, g): (C.focus, C.focus)) =>
      switch (at(f), at(g)) {
      | (Some(x), Some(y))
          when
            shares(List.map(f.frames, ~f=fst), List.map(g.frames, ~f=fst))
            || shares(
                 List.map(f.sources, ~f=fst),
                 List.map(g.sources, ~f=fst),
               ) =>
        Some([x, y])
      | _ => None
      }
    );
  per_focus @ across;
};

let use_pairs = (c: C.t, p: P.prog): list(list(probe)) =>
  List.filter_map(c.uses, ~f=((u, b)) =>
    switch (probe_at(p, b, Syn), probe_at(p, u, Syn)) {
    | (Some(x), Some(y)) => Some([x, y])
    | _ => None
    }
  );

let in_turn = (~cap=Slicing_Queries.cap, turn: int, xs: list('a)): list('a) => {
  let stride = Int.max(1, (List.length(xs) + cap - 1) / cap);
  List.filteri(xs, ~f=(i, _) => (i + turn) % stride == 0);
};

let pair_cap = TypedGen.env_int("SLICING_PAIR_CAP", TypedGen.long ? 400 : 8);

let absorbed_cap =
  TypedGen.long ? Slicing_Queries.cap : Slicing_Queries.cap / 8;

let sets = (p: P.prog): list(list(probe)) => {
  let base =
    switch (p.truth) {
    | Some(c) => truth_sets(p, truth_foci(p)) @ use_pairs(c, p)
    | None =>
      let ps = probes(p);
      List.map(
        in_turn(~cap=pair_cap, TypedGen.seed, pairs_of(ps)), ~f=((a, b)) =>
        [a, b]
      )
      @ (
        switch (ps) {
        | [a, b, c, ..._] => [[a, b, c]]
        | _ => []
        }
      );
    };
  base
  @ arm_pairs(p)
  |> List.filter(~f=ps =>
       List.length(List.dedup_and_sort(ps, ~compare)) == List.length(ps)
     )
  |> List.stable_dedup(~compare)
  |> P.sampled(p);
};

let joint = (~policy=JointLive.Additive, p: P.prog, ps: list(probe)) => {
  let st = JointLive.create(~policy, p.sm);
  List.iter(ps, ~f=JointLive.pin(st));
  st;
};

let kept = (~policy=JointLive.Additive, p, ps) =>
  JointLive.kept(joint(~policy, p, ps));

let valid = (p: P.prog, ps, st) =>
  JointMinimise.satisfied(p.sm, ps, JointLive.omitted(st));

let describe_probe = (p: P.prog, q: probe) =>
  Printf.sprintf(
    "%s %s %s",
    q.side == Syn ? "syn" : "ana",
    switch (Id.Map.find(p.sm.map, q.id)) {
    | Some(InfoExp({ user_term, _ })) => show_exp_src(user_term)
    | Some(InfoPat({ user_term: { term: Var(x), _ }, _ })) => "binder " ++ x
    | _ => "?"
    },
    Typ.pretty_print(JointLive.to_typ(p.sm, JointLive.key(q), q.query)),
  );

let describe = (p, ps) =>
  String.concat(~sep=" & ", List.map(ps, ~f=describe_probe(p)));

let text_of = (p: P.prog, kept) =>
  show_exp_src(reconstruct(SliceMap.omitted_of(p.sm.map, kept), p.e));

let text = (p: P.prog, st) =>
  show_exp_src(reconstruct(JointLive.omitted(st), p.e));

let singles = (p: P.prog): list(list(probe)) =>
  probes(p)
  |> List.concat_map(~f=q =>
       queries(p, q)
       |> List.map(~f=s =>
            [
              {
                ...q,
                query: s,
              },
            ]
          )
     );

let asked_singles = (p: P.prog): list(list(probe)) =>
  p.unit_test || TypedGen.long
    ? singles(p) : List.map(P.covering(p), ~f=(c: P.check) => [c.probe]);

let terms = (p: P.prog, ids: Id.Set.t) =>
  String.concat(
    ~sep="; ",
    List.map(Id.Set.to_list(ids), ~f=id =>
      switch (Id.Map.find(p.sm.map, id)) {
      | Some(InfoExp({ user_term, _ })) => show_exp_src(user_term)
      | Some(InfoPat({ user_term, _ })) => "pat " ++ Pat.show(user_term)
      | Some(InfoTyp({ user_term, _ })) =>
        "typ " ++ Typ.pretty_print(user_term)
      | _ => "other " ++ Id.show(id)
      }
    ),
  );

let member_names_of_labels = (p: P.prog, kept: Id.Set.t): Id.Set.t => {
  let labels =
    Id.Set.to_list(kept)
    |> List.filter_map(~f=id =>
         switch (Id.Map.find(p.sm.map, id)) {
         | Some(InfoLabel({ user_term, _ })) => Label.name(user_term)
         | _ => None
         }
       );
  Id.Set.filter(kept, ~f=id =>
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoPat({ user_term: { term: Var(x), _ }, ancestors, _ })) =>
      List.mem(labels, x, ~equal=String.equal)
      && List.exists(ancestors, ~f=SliceMap.is_module(p.sm.map))
    | _ => false
    }
  );
};

type union_tally = {
  mutable compared: int,
  mutable extra_label_evidence: int,
};

let ut = {
  compared: 0,
  extra_label_evidence: 0,
};

let union_reset = () => {
  ut.compared = 0;
  ut.extra_label_evidence = 0;
};

let union_tally = () => {
  Printf.printf(
    "\n==== union\n  %d of %d joints keep label evidence their union could do without\n",
    ut.extra_label_evidence,
    ut.compared,
  );
  Alcotest.(check(bool))(
    "joints with spare label evidence are under a twentieth",
    true,
    ut.extra_label_evidence * 20 <= ut.compared,
  );
};

let shows_label = (p: P.prog, kept: Id.Set.t): bool =>
  Id.Set.exists(kept, ~f=id =>
    Id.Map.find(p.sm.map, id) |> Option.exists(~f=SliceMap.is_label)
  );

let names_a_member = (p: P.prog, id: Id.t): bool =>
  switch (Id.Map.find(p.sm.map, id)) {
  | Some(InfoPat({ user_term: { term: Var(_), _ }, ancestors, _ })) =>
    List.exists(ancestors, ~f=a =>
      switch (Id.Map.find(p.sm.map, a)) {
      | Some(InfoSig(_)) => true
      | _ => false
      }
    )
  | _ => false
  };

let shows_arity = (p: P.prog, id: Id.t): bool =>
  switch (Id.Map.find(p.sm.map, id)) {
  | Some(InfoTPat({ user_term: { term: Tuple(_), _ }, _ })) => true
  | Some(InfoExp({ user_term: { term: Deferral(_), _ }, _ })) => true
  | _ => false
  };

let agrees_union = (t, p: P.prog) => {
  let written = Id.Set.of_list(P.every_node(~holes=true, p.e));
  let empty_holes =
    Id.Set.filter(written, ~f=id =>
      switch (Id.Map.find(p.sm.map, id)) {
      | Some(InfoExp({ user_term: { term: EmptyHole, _ }, _ })) => true
      | _ => false
      }
    );
  let whole = kept;
  let kept = (p, ps) => Id.Set.inter(written, whole(p, ps));
  List.iter(
    sets(p),
    ~f=ps => {
      let together = kept(p, ps);
      let apart =
        List.fold(ps, ~init=Id.Set.empty, ~f=(acc, q) =>
          Id.Set.union(acc, kept(p, [q]))
        );
      let apart = Id.Set.union(apart, Id.Set.inter(together, empty_holes));
      let whole_apart =
        List.map(ps, ~f=q => whole(p, [q])) |> Id.Set.union_list;
      let holds =
        Id.Set.equal(together, apart)
        || Id.Set.is_subset(apart, ~of_=together)
        && !
             JointMinimise.satisfied(
               p.sm,
               ps,
               SliceMap.omitted_of(p.sm.map, whole_apart),
             )
        || Id.Set.is_subset(apart, ~of_=together)
        && Id.Set.is_subset(
             together,
             ~of_=
               Id.Set.union(
                 JointLive.label_choices(joint(p, ps), whole_apart),
                 member_names_of_labels(p, whole(p, ps))
                 |> Id.Set.union(
                      SliceMap.lone_signature_names(
                        p.sm.map,
                        Lazy.force(joint(p, ps).signings),
                        ~asked=_ => true,
                        whole_apart,
                      ),
                    )
                 |> Id.Set.union(
                      JointLive.quantified_alike_in(
                        joint(p, ps),
                        whole_apart,
                      ),
                    )
                 |> SliceMap.ancestors_closed(p.sm.map),
               ),
           );
      let spare_label_evidence =
        !holds
        && Id.Set.is_subset(apart, ~of_=together)
        && (
          shows_label(p, whole(p, ps))
          || Id.Set.to_list(Id.Set.diff(together, apart))
          |> List.for_all(~f=id =>
               names_a_member(p, id) || shows_arity(p, id)
             )
        );
      ut.compared = ut.compared + 1;
      if (spare_label_evidence) {
        ut.extra_label_evidence = ut.extra_label_evidence + 1;
      };
      P.expect(t, ~theorem=true, p, holds || spare_label_evidence, () =>
        Printf.sprintf(
          "%s: additive joint %s is not the union of singles %s, which already hold",
          describe(p, ps),
          text_of(p, whole(p, ps)),
          text_of(p, whole_apart),
        )
        ++ "; only together "
        ++ terms(p, Id.Set.diff(together, apart))
        ++ "; only apart "
        ++ terms(p, Id.Set.diff(apart, together))
      );
    },
  );
};

let refined_single = (t, p: P.prog) =>
  List.iter(
    asked_singles(p),
    ~f=ps => {
      let additive = kept(p, ps);
      List.iter([JointLive.Explored, Refined], ~f=policy =>
        P.expect(
          t,
          ~theorem=true,
          p,
          Id.Set.equal(kept(~policy, p, ps), additive),
          () =>
          describe(p, ps)
          ++ (
            policy == Explored
              ? ": explored differs from additive for one probe"
              : ": refined differs from additive for one probe"
          )
        )
      );
    },
  );

let smaller = ref(0);
let equal = ref(0);
let larger = ref(0);

let refined_multi = (t, p: P.prog) =>
  List.iter(
    sets(p),
    ~f=ps => {
      let st = joint(~policy=Refined, p, ps);
      let r = JointLive.kept(st);
      let a = kept(p, ps);
      if (Id.Set.equal(r, a)) {
        incr(equal);
      } else if (Id.Set.is_subset(r, ~of_=a)) {
        incr(smaller);
      } else {
        incr(larger);
      };
      P.expect(t, ~theorem=true, p, st.converged, () =>
        describe(p, ps) ++ ": refinement did not settle"
      );
    },
  );

let node_text = (p: P.prog, (id, side): JointLive.node) =>
  Printf.sprintf(
    "%s %s",
    side == Slicer.Syn ? "syn" : "ana",
    switch (Id.Map.find(p.sm.map, id)) {
    | Some(InfoExp({ user_term, _ })) => show_exp_src(user_term)
    | Some(InfoPat({ user_term: { term: Var(x), _ }, _ })) => "binder " ++ x
    | Some(InfoTyp({ user_term, _ })) =>
      "typ " ++ Typ.pretty_print(user_term)
    | _ => "ctx"
    },
  );

let policies = JointLive.[Full, Additive, Explored, Refined];

let policy_name =
  fun
  | JointLive.Full => "full"
  | Additive => "additive"
  | Explored => "explored"
  | Refined => "refined";

let shrink_source = "let p = case C0(1) | C0(x) => (a = fun (z : Int) -> z, b = ?) | C1(y) => (a = fun (w : Int) -> w, b = true) end in (p.a, p.b)";

let find_probe = (p: P.prog, src: string): probe =>
  switch (
    P.pin_nodes(p)
    |> List.find(~f=((id, _)) =>
         switch (Id.Map.find(p.sm.map, id)) {
         | Some(InfoExp({ user_term, _ })) => show_exp_src(user_term) == src
         | _ => false
         }
       )
  ) {
  | Some((id, _)) => mk(id, Syn, JointLive.whole(p.sm, (id, Syn)))
  | None => Alcotest.failf("no term %s", src)
  };

let asks_only_its_query = (p: P.prog, x: probe): bool => {
  let map = p.sm.map;
  let is_module = SliceMap.module_sources(map, ~annotated=false, ());
  let hosts =
    Id.Map.find(map, x.id)
    |> Option.value_map(~default=[], ~f=SliceMap.hosts_of(map));
  Option.for_all(SliceMap.view(p.sm, JointLive.key(x)), ~f=ty =>
    SliceMap.naming_entries(~is_module, ty, TypSlice.typ(x.query))
    |> TypSlice.of_typ
    |> TypSlice.equal(x.query)
  )
  && (
    switch (x.side) {
    | Syn =>
      !SliceMap.annotated_module(map, x.id)
      && !SliceMap.item(map, x.id)
      && !SliceMap.mismatched(map, x.id)
    | Ana =>
      List.is_empty(SliceMap.label_decided(map, [x.id, ...hosts]))
      && !SliceMap.is_module(map, x.id)
    }
  );
};

let surrounding = (p: P.prog, (id, side): JointLive.node): list(Id.t) =>
  switch (side, Id.Map.find(p.sm.map, id)) {
  | (Ana, Some(info)) => [id, ...SliceMap.hosts_of(p.sm.map, info)]
  | _ => []
  };

let labelled_further_out = (p: P.prog, st: JointLive.state, x: probe): bool => {
  let map = p.sm.map;
  let inside = arm =>
    Id.Map.find(map, arm)
    |> Option.exists(~f=info =>
         List.mem(SliceMap.hosts_of(map, info), x.id, ~equal=Id.equal)
       )
    && SliceMap.within(
         map,
         ~outer=SliceMap.label_passed_from(map, arm),
         x.id,
       );
  Lazy.force(st.label_evidence)
  |> List.exists(~f=(c: SliceMap.label_evidence) =>
       List.exists(c.decides, ~f=inside)
     )
  && !JointMinimise.satisfied(p.sm, [x], JointLive.omitted(st));
};

let is_written = (p: P.prog, id: Id.t): bool =>
  switch (Id.Map.find(p.sm.map, id)) {
  | Some(InfoExp({ user_term, _ })) =>
    Option.is_none(ImplicitQuantification.split_implicit_typfun(user_term))
  | _ => true
  };

let written_kept = (p: P.prog, st: JointLive.state): Id.Set.t =>
  Id.Set.filter(JointLive.kept(st), ~f=is_written(p));

let partly_unknown_join = (p: P.prog, (id, side): JointLive.node): bool =>
  !List.is_empty(SliceMap.branch_leaves(p.sm.map, id))
  && SliceMap.view(p.sm, (id, side))
  |> Option.exists(~f=Typ.has_unknown);

type repin_tally = {
  mutable repinned: int,
  mutable extra_labels: int,
};

let rt = {
  repinned: 0,
  extra_labels: 0,
};

let repin_reset = () => {
  rt.repinned = 0;
  rt.extra_labels = 0;
};

let repin_tally = () => {
  Printf.printf(
    "\n==== repeated probes\n  %d of %d repeated probes add only a label\n",
    rt.extra_labels,
    rt.repinned,
  );
  Alcotest.(check(bool))(
    "repeated probes that add a label are under a hundredth",
    true,
    rt.extra_labels * 100 <= rt.repinned,
  );
};

let adds_only_labels = (p: P.prog, ~before: Id.Set.t, ~after: Id.Set.t): bool => {
  let added = Id.Set.diff(after, before);
  Id.Set.is_subset(before, ~of_=after)
  && List.for_all(Id.Set.to_list(added), ~f=id =>
       switch (Id.Map.find(p.sm.map, id)) {
       | Some(info) =>
         SliceMap.is_label(info) || !Id.equal(Info.id_of(info), id)
       | None => false
       }
     );
};

let explored_absorbs = (t, p: P.prog) =>
  List.iteri(
    sets(p),
    ~f=(turn, ps) => {
      let st = joint(~policy=Explored, p, ps);
      let pinned = List.map(ps, ~f=JointLive.key);
      let asked =
        Stdlib.Hashtbl.fold(
          (probed, c: JointLive.contribution, acc) => {
            let around = surrounding(p, probed);
            Stdlib.Hashtbl.fold(
              (n, _, acc) =>
                snd(n) == Slicer.Syn
                && (
                  List.mem(around, fst(n), ~equal=Id.equal)
                  || !Id.Set.mem(c.kept, fst(n))
                )
                  ? acc : [n, ...acc],
              c.demand,
              acc,
            );
          },
          st.contrib,
          [],
        )
        |> List.dedup_and_sort(~compare)
        |> P.in_source_order(p, _, ~id=fst)
        |> List.filter(~f=((id, _) as n) =>
             !List.mem(pinned, n, ~equal=Poly.equal)
             && P.known_side(p, n)
             && (
               switch (Id.Map.find(p.sm.map, id)) {
               | Some(InfoExp(_)) => is_written(p, id)
               | _ => false
               }
             )
           );
      List.iter(
        in_turn(~cap=absorbed_cap, turn, asked),
        ~f=((id, side) as n) => {
          let x = mk(id, side, JointLive.joint_demand(st, n));
          let st' = JointLive.copy(st);
          JointLive.pin(st', x);
          let theorem =
            !labelled_further_out(p, st, x) && !partly_unknown_join(p, n);
          let absorbed =
            Id.Set.equal(written_kept(p, st'), written_kept(p, st))
            || !asks_only_its_query(p, x)
            && Id.Set.is_subset(
                 JointLive.kept(st),
                 ~of_=JointLive.kept(st'),
               );
          let extra_labels =
            theorem
            && !absorbed
            && adds_only_labels(
                 p,
                 ~before=written_kept(p, st),
                 ~after=written_kept(p, st'),
               );
          rt.repinned = rt.repinned + 1;
          if (extra_labels) {
            rt.extra_labels = rt.extra_labels + 1;
          };
          P.expect(t, ~theorem, p, absorbed || extra_labels, () =>
            Printf.sprintf(
              "%s: pinning %s, already asked, changed the slice from %s to %s, adding %s",
              describe(p, ps),
              describe_probe(p, x),
              text(p, st),
              text(p, st'),
              Id.Set.diff(JointLive.kept(st'), JointLive.kept(st))
              |> Id.Set.to_list
              |> List.map(~f=id => P.node_name(p.sm, (id, Slicer.Syn)))
              |> String.concat(~sep="; "),
            )
          );
        },
      );
    },
  );

let rec bare = (e: Exp.t): Exp.t =>
  switch (Exp.term_of(e)) {
  | Parens(e) => bare(e)
  | _ => e
  };

let rec arms_of = (e: Exp.t): list(Exp.t) =>
  switch (Exp.term_of(bare(e))) {
  | Match(_, rules) => List.map(rules, ~f=snd)
  | Let(_, def, _) => arms_of(def)
  | _ => Alcotest.fail("not a case")
  };

let arm_bodies = (p: P.prog): list(Exp.t) => arms_of(p.e);

let components = (e: Exp.t): list(Id.t) =>
  switch (Exp.term_of(bare(e))) {
  | Tuple(xs) =>
    List.map(xs, ~f=entry => Exp.rep_id(TupleEntry.value(entry)))
  | _ => Alcotest.fail("not a tuple")
  };

let loaded = (src: string): P.prog =>
  switch (P.load(~unit_test=true, parse_exp(src))) {
  | None => Alcotest.failf("program failed to load: %s", src)
  | Some(p) => p
  };

let root_probe = (p: P.prog): probe =>
  mk(p.root, Syn, JointLive.whole(p.sm, (p.root, Syn)));

let kept_ids = (st, ids) =>
  List.for_all(ids, ~f=id => Id.Set.mem(JointLive.kept(st), id));

let full_every_arm =
  Alcotest.test_case(
    "J19 full sends the demand to every arm",
    `Quick,
    () => {
      let p = loaded("case C0(1) | C0(a) => 1 | C1(b) => 2 end");
      let st = joint(~policy=Full, p, [root_probe(p)]);
      Alcotest.(check(bool))(
        "both arm bodies kept: " ++ text(p, st),
        true,
        kept_ids(st, List.map(arm_bodies(p), ~f=Exp.rep_id)),
      );
    },
  );

let full_each_arm_its_part =
  Alcotest.test_case(
    "J20 full keeps the part each arm knows",
    `Quick,
    () => {
      let p = loaded("case C0(1) | C0(a) => (1, ?) | C1(b) => (?, true) end");
      let st = joint(~policy=Full, p, [root_probe(p)]);
      switch (List.map(arm_bodies(p), ~f=components)) {
      | [[one, _], [_, yes]] =>
        Alcotest.(check(bool))(
          "1 and true kept: " ++ text(p, st),
          true,
          kept_ids(st, [one, yes]),
        )
      | _ => Alcotest.fail("arms are not pairs")
      };
    },
  );

let shrink =
  Alcotest.test_case(
    "J13 free med opens only the second arm",
    `Quick,
    () => {
      let p = loaded(shrink_source);
      let probes = [find_probe(p, "p.a"), find_probe(p, "p.b")];
      let (first, second) =
        switch (List.map(arm_bodies(p), ~f=components)) {
        | [[f, _], [g, b]] => ([f], [g, b])
        | _ => Alcotest.fail("arms are not pairs")
        };
      let opened = (st, arm) =>
        List.exists(arm, ~f=id => Id.Set.mem(JointLive.kept(st), id));
      let min = joint(p, probes);
      let med = joint(~policy=Refined, p, probes);
      Alcotest.(check(pair(bool, bool)))(
        "min opens both arms: " ++ text(p, min),
        (true, true),
        (opened(min, first), opened(min, second)),
      );
      Alcotest.(check(pair(bool, bool)))(
        "free med opens only the second: " ++ text(p, med),
        (false, true),
        (opened(med, first), opened(med, second)),
      );
    },
  );

let work_report =
  Alcotest.test_case(
    "J12 work against live demand",
    `Slow,
    () => {
      let runs = ref(0);
      let above = ref(0);
      let worst = ref(0.);
      let _ =
        P.each(~random=100, "J12 work against live demand", (p: P.prog) =>
          List.iter(
            asked_singles(p) @ sets(p),
            ~f=ps => {
              let st = JointLive.create(p.sm);
              List.iter(ps, ~f=JointLive.pin(st));
              let live =
                Stdlib.Hashtbl.fold(
                  (_, c: JointLive.contribution, acc) =>
                    Stdlib.Hashtbl.fold(
                      (_, s, acc) => acc + TypSlice.size(s),
                      c.demand,
                      acc,
                    ),
                  st.contrib,
                  0,
                );
              incr(runs);
              if (st.steps > 4 * live + 4) {
                incr(above);
              };
              worst :=
                Float.max(
                  worst^,
                  Float.of_int(st.steps) /. Float.of_int(live + 1),
                );
            },
          )
        );
      Printf.printf(
        "\n==== %d runs, %d above 4 * live + 4 steps, worst %.2f steps per live demand\n",
        runs^,
        above^,
        worst^,
      );
    },
  );

let supplied_by_outer_annotation = (p: P.prog, ~source: Id.t, query, k): bool =>
  Id.Map.find(p.sm.map, source)
  |> Option.value_map(~default=[], ~f=Info.all_ancestors_of)
  |> Id.Set.of_list
  |> SliceMap.requantified_fixes(p.sm.map)
  |> List.exists(~f=((fix, _)) =>
       Id.Set.is_subset(
         kept(~policy=Full, p, [mk(fix, Slicer.Ana, query)]),
         ~of_=k,
       )
     );

let full_keeps_truth = (t, p: P.prog) =>
  List.iter(
    switch (p.truth) {
    | Some(c) => c.foci
    | None => []
    },
    ~f=(f: C.focus) => {
      let whole = JointLive.whole(p.sm, (f.at, f.side));
      let ctx = SliceMap.ctx_at(p.sm, f.at);
      let supplied = ((_, part)) =>
        TypSlice.meet(ctx, whole, TypSlice.of_typ(part));
      List.iteri(
        f.sources,
        ~f=(i, (src, _) as source) => {
          let sources = [src];
          let query = supplied(source);
          let nearer = List.drop(f.sources, i + 1) |> List.map(~f=supplied);
          let inside =
            !
              TypSlice.is_bot(
                TypSlice.diff(ctx, query, TypSlice.joins(ctx, nearer)),
              );
          let q = mk(f.at, f.side, query);
          let k = kept(~policy=Full, p, [q]);
          let missing =
            List.filter(f.frames, ~f=((id, _)) => !Id.Set.mem(k, id));
          let source_kept =
            sources == []
            || List.exists(sources, ~f=id => Id.Set.mem(k, id))
            || supplied_by_outer_annotation(p, ~source=src, query, k);
          P.expect(
            t,
            ~theorem=inside && sources != [],
            p,
            missing == [] && source_kept,
            () =>
            Printf.sprintf(
              "%s (%s root, part %s): Full misses %s%s\n  slice %s",
              describe_probe(p, q),
              f.root_kind,
              P.show_slice(query),
              source_kept ? "" : "the source, ",
              String.concat(
                ~sep=", ",
                List.map(missing, ~f=((_, kind)) => "frame " ++ kind),
              ),
              text(p, joint(~policy=Full, p, [q])),
            )
          );
        },
      );
    },
  );

let reset = () => {
  smaller := 0;
  equal := 0;
  larger := 0;
};

let refined_tally = () =>
  Printf.printf(
    "\n==== refined smaller %d, equal %d, other %d\n",
    smaller^,
    equal^,
    larger^,
  );

let tests = (
  "Joint.Properties",
  [
    property(
      ~random=200,
      ~before=union_reset,
      ~after=union_tally,
      "J3m additive joint is the union of singles that hold together",
      agrees_union,
    ),
    property(
      "J5s explored and refined are additive for one probe",
      refined_single,
    ),
    property(
      ~random=200,
      ~before=reset,
      ~after=refined_tally,
      "J5m refined settles",
      refined_multi,
    ),
    shrink,
    property(
      ~before=repin_reset,
      ~after=repin_tally,
      "J18 explored absorbs a probe asking what is already asked",
      explored_absorbs,
    ),
    full_every_arm,
    full_each_arm_its_part,
    property(
      "S1 Full keeps each source's part and every frame",
      full_keeps_truth,
    ),
  ]
  @ [work_report],
);
