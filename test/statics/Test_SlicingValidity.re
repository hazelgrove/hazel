/* Slice validity on Statics for every query family and effort, plus alias invariance and gap-free statics. */
open Language;
open Test_Slicing_Prelude;
module P = Slicing_Harness;
module Q = Slicing_Queries;
module X = JointExplain;

let describe = (p: P.prog, c: P.check) =>
  Printf.sprintf(
    "%s %s at %s, query %s",
    Q.show_family(c.family),
    P.node_name(p.sm, JointLive.key(c.probe)),
    switch (find_any(c.probe.id, p.e)) {
    | Some(a) => render_any(a)
    | None => "?"
    },
    P.show_slice(c.probe.query),
  );

let validity = (t, p: P.prog) => {
  let in_every_mode = p.unit_test || TypedGen.long;
  let turn = TypedGen.seed + Id.Map.length(p.sm.map);
  let modes = List.length(P.effort_modes);
  List.iteri(P.some_checks(p), ~f=(i, c: P.check) =>
    List.iteri(P.effort_modes, ~f=(m, mode) =>
      if (in_every_mode || (i + turn) % modes == m) {
        let s = P.slice_at(p, mode, c.probe);
        P.expect(
          t,
          ~theorem=true,
          p,
          JointMinimise.satisfied(p.sm, [c.probe], s.omitted),
          () =>
          Printf.sprintf(
            "INVALID %s: %s\n  slice %s\n  got %s",
            X.mode_name(mode),
            describe(p, c),
            show_exp_src(SliceReconstruct.reconstruct(s.omitted, p.e)),
            JointMinimise.failing(p.sm, [c.probe], s.omitted)
            |> List.map(~f=((_, ty)) =>
                 Option.value_map(ty, ~default="no type", ~f=Typ.pretty_print)
               )
            |> String.concat(~sep=" | "),
          )
        );
      }
    )
  );
};

let rec plain = (q: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(q))) {
  | Unknown(_)
  | Atom(_)
  | Label(_) => true
  | List(_)
  | Arrow(_)
  | Prod(_) => List.for_all(TypGap.children(q), ~f=plain)
  | _ => false
  };

let rec shows = (ty: Typ.t, q: Typ.t): bool => {
  let (ty, q) = (TypGap.unparen(ty), TypGap.unparen(q));
  let inside = () => {
    let (tys, qs) = (TypGap.children(ty), TypGap.children(q));
    List.length(tys) == List.length(qs)
    && List.for_all2_exn(tys, qs, ~f=shows);
  };
  switch (Typ.term_of(ty), Typ.term_of(q)) {
  | (_, Unknown(_)) => true
  | (Rec(_), List(_) | Arrow(_) | Prod(_)) =>
    Typ.unroll(Ctx.empty, ty) |> Option.exists(~f=shows(_, q))
  | (Atom(a), Atom(b)) => Poly.equal(a, b)
  | (Label(a), Label(b)) => String.equal(a, b)
  | (List(_), List(_))
  | (Arrow(_), Arrow(_)) => inside()
  | (Prod(_), Prod(_)) =>
    let (entries, asked) = (TypGap.entries(ty), TypGap.entries(q));
    let unnamed =
      List.filter(_, ~f=e => Option.is_none(TypGap.entry_name(e)));
    let rec in_order = (entries, asked) =>
      switch (entries, asked) {
      | (_, []) => true
      | ([], _) => false
      | ([e, ...entries], [a, ...rest]) =>
        in_order(
          entries,
          shows(TupleEntry.value(e), TupleEntry.value(a)) ? rest : asked,
        )
      };
    List.length(entries) == List.length(asked)
    && in_order(
         unnamed(entries),
         List.filter(unnamed(asked), ~f=e =>
           !Typ.is_unknown(TupleEntry.value(e))
         ),
       )
    && List.for_all(asked, ~f=entry =>
         switch (TypGap.entry_name(entry)) {
         | None => true
         | Some(name) =>
           switch (
             TypGap.named_value(ty, name),
             TypGap.named_value(q, name),
           ) {
           | (Some(shown), Some(asked)) => shows(shown, asked)
           | _ => false
           }
         }
       );
  | _ => false
  };
};

let swapped = (q: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        switch (Typ.term_of(t)) {
        | Atom(Int) => Typ.temp(Atom(Bool))
        | Atom(Bool) => Typ.temp(Atom(Int))
        | _ => continue(t)
        },
    q,
  );

let compared = ref(0);
let rejected = ref(0);

let judged_by_type = (t, p: P.prog) =>
  List.iter(
    P.some_checks(p),
    ~f=(c: P.check) => {
      let ctx = SliceMap.ctx_at(p.sm, c.probe.id);
      let asked = Typ.normalize(ctx, TypSlice.typ(c.probe.query));
      if (plain(asked)) {
        let s = P.slice_at(p, Minimal(Med), c.probe);
        let shown =
          SliceMap.trace(
            p.sm.ctx,
            SliceReconstruct.reconstruct(s.omitted, p.e),
          )
          |> (
            sm' =>
              SliceMap.view(sm', JointLive.key(c.probe))
              |> Option.map(
                   ~f=Typ.normalize(SliceMap.ctx_at(sm', c.probe.id)),
                 )
          );
        incr(compared);
        P.expect(
          t, ~theorem=true, p, Option.exists(shown, ~f=shows(_, asked)), () =>
          Printf.sprintf(
            "NOT SHOWN: %s\n  got %s",
            describe(p, c),
            Option.value_map(shown, ~default="no type", ~f=Typ.pretty_print),
          )
        );
        let wrong = swapped(asked);
        if (!Typ.fast_equal(wrong, asked)) {
          incr(rejected);
          P.expect(
            t,
            ~theorem=true,
            p,
            !
              JointMinimise.satisfied(
                p.sm,
                [
                  {
                    ...c.probe,
                    query: TypSlice.of_typ(wrong),
                  },
                ],
                Id.Set.empty,
              ),
            () =>
            "ACCEPTED A WRONG TYPE "
            ++ Typ.pretty_print(wrong)
            ++ " at "
            ++ describe(p, c)
          );
        };
      };
    },
  );

let alias_invariance = (t, p: P.prog) => {
  let rec pairs =
    fun
    | [a, b, ...rest] => [(a, b), ...pairs(rest)]
    | _ => [];
  let probes =
    List.filter(P.checks(p), ~f=(c: P.check) =>
      Poly.equal(c.family, Q.Alias)
    )
    |> List.map(~f=(c: P.check) => (c.probe.id, c.probe.side))
    |> List.dedup_and_sort(~compare=Poly.compare)
    |> List.concat_map(~f=((id, side)) => {
         let whole = TypSlice.typ(JointLive.whole(p.sm, (id, side)));
         Q.alias_pairs(SliceMap.ctx_at(p.sm, id), whole)
         |> List.map(~f=q => P.probe_of(id, side, TypSlice.of_typ(q)))
         |> pairs;
       });
  List.iter(probes, ~f=((a: JointLive.probe, b: JointLive.probe)) =>
    List.iter(
      P.effort_modes,
      ~f=mode => {
        let sa = P.slice_at(p, mode, a);
        let sb = P.slice_at(p, mode, b);
        P.expect(
          t, ~theorem=true, p, Id.Set.equal(sa.present, sb.present), () =>
          Printf.sprintf(
            "ALIAS %s: folded %s and unfolded %s differ\n  %s\n  %s",
            X.mode_name(mode),
            P.show_slice(a.query),
            P.show_slice(b.query),
            show_exp_src(SliceReconstruct.reconstruct(sa.omitted, p.e)),
            show_exp_src(SliceReconstruct.reconstruct(sb.omitted, p.e)),
          )
        );
      },
    )
  );
};

let gap_free = (t, p: P.prog) => {
  let bad = P.gapped_types(p.sm);
  P.expect(t, ~theorem=true, p, List.is_empty(bad), () =>
    "statics produced a gap: "
    ++ String.concat(~sep=", ", List.map(bad, ~f=Typ.pretty_print))
  );
  List.iter(
    P.some_checks(p),
    ~f=(c: P.check) => {
      let s = P.slice_at(p, Minimal(Min), c.probe);
      let e' = SliceReconstruct.reconstruct(s.omitted, p.e);
      switch (SliceMap.trace(p.sm.ctx, e')) {
      | exception _ => ()
      | sm' =>
        let bad = P.gapped_types(sm');
        P.expect(t, ~theorem=true, p, List.is_empty(bad), () =>
          "statics produced a gap on the slice "
          ++ show_exp_src(e')
          ++ ": "
          ++ String.concat(~sep=", ", List.map(bad, ~f=Typ.pretty_print))
        );
      };
    },
  );
};

let all_load =
  Alcotest.test_case(
    "S00 no generated program raises or fails conversion",
    `Slow,
    () => {
      let programs = P.each(~random=600, "S00", ignore);
      let dropped =
        List.map(Slicing_Corpus.failed^, ~f=e => "corpus: " ++ e)
        @ Stdlib.Hashtbl.fold(
            (what, srcs, acc) =>
              List.map(srcs, ~f=s => what ++ ": " ++ s) @ acc,
            P.failures,
            [],
          );
      if (!List.is_empty(dropped)) {
        Alcotest.failf(
          "%d of %d programs dropped (seed %d):\n%s",
          List.length(dropped),
          List.length(dropped) + programs,
          TypedGen.seed,
          String.concat(~sep="\n", List.take(dropped, 12)),
        );
      };
    },
  );

let tests = (
  "Slicing.Validity",
  [
    all_load,
    P.property(
      ~random=100,
      "S3 folded and unfolded alias queries agree",
      alias_invariance,
    ),
    P.property(~random=100, "S4 statics never produces a gap", gap_free),
    P.property(
      ~random=100,
      "S5 a slice shows the type asked for, and wrong types are rejected",
      ~after=
        () => {
          Printf.printf(
            "  compared %d, wrong types tried %d\n",
            compared^,
            rejected^,
          );
          Alcotest.check(
            Alcotest.bool,
            "types compared",
            true,
            compared^ > 0,
          );
          Alcotest.check(
            Alcotest.bool,
            "wrong types tried",
            true,
            rejected^ > 0,
          );
        },
      judged_by_type,
    ),
  ]
  @ P.in_parts(40, part =>
      P.property(
        ~random=1500,
        ~part,
        "S0 every family and effort gives a valid slice",
        validity,
      )
    ),
);
