/* Joint slicing benchmark: the compositional engine, additive, refined and minimised, over small and large programs. */

open Language;
open Poly;
module P = Slicing_Harness;

let env_float = (name, default) =>
  switch (Sys.getenv(name)) {
  | Some(v) => float_of_string(v)
  | None => default
  };

let env_int = (name, default) =>
  switch (Sys.getenv(name)) {
  | Some(v) => int_of_string(v)
  | None => default
  };

let min_ms = env_float("BENCH_MIN_MS", 150.);
let max_reps = env_int("BENCH_MAX_REPS", 400);
let minimise_ms = env_float("BENCH_MINIMISE_MS", 10000.);
let ks = [1, 4, 16];

let now = Util.JsUtil.precise_timestamp;

let median = (xs: list(float)): float => {
  let a = Array.of_list(xs);
  Array.sort(a, ~compare=Float.compare);
  let n = Array.length(a);
  n == 0 ? 0. : n mod 2 == 1 ? a[n / 2] : (a[n / 2 - 1] +. a[n / 2]) /. 2.;
};

let time_with = (~setup: unit => 'a, f: 'a => unit): (float, int) => {
  f(setup());
  let samples = ref([]);
  let total = ref(0.);
  let reps = ref(0);
  while ((total^ < min_ms || reps^ < 3) && reps^ < max_reps) {
    let x = setup();
    let t0 = now();
    f(x);
    let dt = now() -. t0;
    samples := [dt, ...samples^];
    total := total^ +. dt;
    incr(reps);
  };
  (median(samples^), reps^);
};

let time = (f: unit => unit) => time_with(~setup=() => (), f);

let once = (f: unit => 'a): ('a, float) => {
  let t0 = now();
  let x = f();
  let first = now() -. t0;
  if (first < 50.) {
    let (ms, _) = time(() => ignore(f()));
    (x, ms);
  } else {
    (x, first);
  };
};

type program = {
  name: string,
  size: string,
  p: P.prog,
  terms: int,
};

let load = (~size, name, e: Exp.t): option(program) =>
  switch (P.load(~unit_test=true, e)) {
  | Some(p) =>
    Some({
      name,
      size,
      p,
      terms: Id.Set.length(SliceMap.present_ids(p.e)),
    })
  | None =>
    Printf.eprintf("skip %s: does not load\n%!", name);
    None;
  };

let parse = (src: string): option(Exp.t) =>
  Haz3lcore.Parser.to_term(src, ~root=Exp);

let named = (~size, (name, src)) =>
  switch (parse(src)) {
  | Some(e) => load(~size, name, e)
  | None =>
    Printf.eprintf("skip %s: does not parse\n%!", name);
    None;
  };

let cfg_of = (depth): TypedGen.config =>
  depth <= 3
    ? TypedGen.small
    : {
      size: Int.min(4, depth - 2),
      foci: depth - 2,
      frames: 4,
    };

let generated = (~size, ~depth, ~seed, label) => {
  let rec attempt = n =>
    if (n == 0) {
      None;
    } else {
      let g = TypedGen.generate(~cfg=cfg_of(depth), seed + 104729 * n);
      switch (parse(g.src)) {
      | None => attempt(n - 1)
      | Some(e) =>
        switch (load(~size, label, e)) {
        | Some(pr) when pr.terms > 0 => Some(pr)
        | _ => attempt(n - 1)
        }
      };
    };
  attempt(40);
};

let small_sources = [
  ("case arms", List.nth_exn(Test_Joint.unit_sources, 0)),
  ("shared binder", List.nth_exn(Test_Joint.unit_sources, 1)),
  ("type app twice", List.nth_exn(Test_Joint.unit_sources, 2)),
  ("type app arrow", List.nth_exn(Test_Joint.unit_sources, 3)),
  ("definitions", Web.SlicingExamples.definitions),
  ("type application", Web.SlicingExamples.type_application),
  ("two sources", Web.SlicingExamples.two_sources),
  ("wide", Web.SlicingExamples.wide),
];

let medium_sources = [
  ("parse digit", Web.SlicingExamples.parse_digit),
  ("parse pin", Web.SlicingExamples.parse_pin),
  ("pin parser", Web.SlicingExamples.pin_parser),
];

let branching_src = (~segments, ~branches) => {
  let seg = i => {
    let x = Printf.sprintf("x%d", i);
    i * branches / segments != (i + 1) * branches / segments
      ? Printf.sprintf("if true then %s else %s", x, x)
      : Printf.sprintf("(fun y -> y)(%s)", x);
  };
  List.init(segments, ~f=i =>
    Printf.sprintf("let x%d = %s in\n", i + 1, seg(i))
  )
  |> String.concat
  |> (body => Printf.sprintf("let x0 = 1 in\n%sx%d", body, segments));
};

let branching_sources =
  List.map([0, 12, 24, 36, 48], ~f=b =>
    (
      Printf.sprintf("branch %d of 48", b),
      branching_src(~segments=48, ~branches=b),
    )
  );

let chain_sources =
  List.map([8, 16, 24, 32, 40, 48], ~f=n =>
    (Printf.sprintf("chain %d", n), branching_src(~segments=n, ~branches=n))
  );

let programs = () => {
  let wanted = size =>
    switch (Sys.getenv("BENCH_ONLY")) {
    | Some(s) => String.equal(s, size)
    | None => true
    };
  let named_if = (size, sources) =>
    wanted(size) ? List.filter_map(sources, ~f=named(~size)) : [];
  let branching = named_if("branching", branching_sources);
  let chain = named_if("chain", chain_sources);
  let small = named_if("small", small_sources);
  let medium = named_if("medium", medium_sources);
  let gen = (size, depths) =>
    !wanted(size)
      ? []
      : List.concat_map(depths, ~f=depth =>
          List.filter_map(
            [("a", 11 + depth), ("b", 29 + depth)], ~f=((fname, seed)) =>
            generated(
              ~size,
              ~depth,
              ~seed,
              Printf.sprintf("gen %s d%d", fname, depth),
            )
          )
        );
  small
  @ gen("small", [3])
  @ medium
  @ gen("large", [5, 6, 7])
  @ branching
  @ chain;
};

let candidates = (p: P.prog): list(JointLive.probe) => {
  let syn =
    P.pin_nodes(p)
    |> List.map(~f=((id, _)): JointLive.probe =>
         {
           id,
           side: Syn,
           query: JointLive.whole(p.sm, (id, Syn)),
         }
       );
  let ana =
    P.reps(p)
    |> List.filter_map(~f=((id, info: Info.t)) =>
         switch (info) {
         | InfoExp({ ana, _ }) when !P.is_hole(ana) =>
           Some(
             {
               id,
               side: Ana,
               query: JointLive.whole(p.sm, (id, Ana)),
             }: JointLive.probe,
           )
         | _ => None
         }
       );
  let all =
    List.filter(syn @ ana, ~f=(q: JointLive.probe) =>
      !TypSlice.is_bot(q.query)
    );
  let rand = Stdlib.Random.State.make([|5|]);
  all
  |> List.map(~f=q => (Stdlib.Random.State.bits(rand), q))
  |> List.sort(~compare)
  |> List.map(~f=snd);
};

let take = (n, l) => List.filteri(l, ~f=(i, _) => i < n);

let pin_all = (~policy, r, ps) => {
  let st = JointLive.create(~policy, r);
  List.iter(ps, ~f=JointLive.pin(st));
  st;
};

let card = Id.Set.length;

let row = (cells: list(string)) =>
  print_endline(String.concat(~sep="\t", cells));

let fms = ms => Printf.sprintf("%.3f", ms);

let header = () =>
  row([
    "size",
    "program",
    "terms",
    "probes",
    "engine",
    "method",
    "operation",
    "ms",
    "reps",
    "kept",
    "extra",
  ]);

let bench_program = (pr: program) => {
  let r = pr.p.sm;
  let base = [pr.size, pr.name, Int.to_string(pr.terms)];
  let emit = (k, engine, meth, op, ms, reps, kept, extra) =>
    row(
      base
      @ [
        Int.to_string(k),
        engine,
        meth,
        op,
        fms(ms),
        Int.to_string(reps),
        kept,
        extra,
      ],
    );
  let (trace_ms, trace_reps) =
    time(() => ignore(SliceMap.trace(r.ctx, r.term)));
  emit(0, "statics", "-", "typecheck", trace_ms, trace_reps, "", "");
  let all = candidates(pr.p);
  List.iter(ks, ~f=k =>
    if (k <= List.length(all)) {
      let ps = take(k, all);
      let rest = take(k - 1, ps);
      let last = List.nth_exn(ps, k - 1);
      let comp = (meth, policy) => {
        let (cold, reps) =
          time(() => ignore(JointLive.kept(pin_all(~policy, r, ps))));
        let st = pin_all(~policy, r, ps);
        if (Sys.getenv("BENCH_DEBUG") != None) {
          Printf.eprintf(
            "  %s k=%d steps=%d rounds=%d converged=%b\n%!",
            meth,
            k,
            st.steps,
            st.rounds,
            st.converged,
          );
        };
        let valid = JointMinimise.satisfied(r, ps, JointLive.omitted(st));
        emit(
          k,
          "compositional",
          meth,
          "slice",
          cold,
          reps,
          Int.to_string(
            card(JointMinimise.present(r, JointLive.omitted(st))),
          ),
          valid ? "valid" : "INVALID",
        );
        if (k > 1) {
          let (pin_ms, pin_reps) =
            time_with(
              ~setup=() => pin_all(~policy, r, rest),
              st => {
                JointLive.pin(st, last);
                ignore(JointLive.kept(st));
              },
            );
          emit(
            k,
            "compositional",
            meth,
            "pin one more",
            pin_ms,
            pin_reps,
            "",
            "",
          );
          let (unpin_ms, unpin_reps) =
            time_with(
              ~setup=() => pin_all(~policy, r, ps),
              st => {
                JointLive.unpin(st, JointLive.key(List.hd_exn(ps)));
                ignore(JointLive.kept(st));
              },
            );
          emit(
            k,
            "compositional",
            meth,
            "unpin one",
            unpin_ms,
            unpin_reps,
            "",
            "",
          );
        };
        JointLive.omitted(st);
      };
      let _ = comp("additive", JointLive.Additive);
      let comp_refined = comp("refined", JointLive.Refined);
      let minimal = (engine, from) =>
        if (JointMinimise.satisfied(r, ps, from)) {
          let start = card(JointMinimise.present(r, from));
          let g_deadline = now() +. minimise_ms;
          let g_cut = ref(false);
          let ((g_omitted, g_checks), g_ms) =
            once(() =>
              JointMinimise.greedy(
                ~stop=
                  () =>
                    now() > g_deadline
                    && {
                      g_cut := true;
                      true;
                    },
                r,
                ps,
                from,
              )
            );
          emit(
            k,
            engine,
            "minimal (greedy)",
            "minimise",
            g_ms,
            1,
            Int.to_string(card(JointMinimise.present(r, g_omitted))),
            Printf.sprintf(
              "from=%d checks=%d%s",
              start,
              g_checks,
              g_cut^ ? " CUT" : "",
            ),
          );
          let deadline = now() +. minimise_ms;
          let (m, ms) =
            once(() =>
              JointMinimise.minimise(
                ~stop=() => now() > deadline,
                r,
                ps,
                from,
              )
            );
          switch (m) {
          | Some(m) =>
            emit(
              k,
              engine,
              "minimum (brute force)",
              "minimise",
              ms,
              1,
              Int.to_string(card(m.present)),
              Printf.sprintf(
                "from=%d checks=%d %s",
                start,
                m.checks,
                m.exhaustive ? "exhaustive" : "CUT",
              ),
            )
          | None => ()
          };
        } else {
          emit(
            k,
            engine,
            "minimal",
            "minimise",
            0.,
            0,
            "",
            "start slice invalid",
          );
        };
      minimal("compositional", comp_refined);
    }
  );
};

type ty =
  | TI
  | TB
  | TF;

let pick = (rand, xs) =>
  List.nth_exn(xs, Stdlib.Random.State.int(rand, List.length(xs)));

let ovl_source = (~blocks, rand): string => {
  let env = ref([]);
  let rec component = (t, depth) => {
    let reuse =
      List.filter(env^, ~f=((_, t')) => t' == t) |> List.map(~f=fst);
    let base =
      switch (t) {
      | TI => [
          "1",
          "?",
          "id@<Int>(3)",
          "fst(pair@<Int>(4))",
          "twice@<Int>(fun z -> z)(5)",
        ]
      | TB => ["true", "?", "id@<Bool>(false)", "snd(pair@<Bool>(true))"]
      | TF => [
          "fun (z : Int) -> z",
          "fun z -> 1",
          "?",
          "id@<Int -> Int>(fun w -> w)",
          "fun z -> id@<Int>(z)",
          "twice@<Int -> Int>(fun g -> g)",
        ]
      };
    if (reuse != [] && depth > 0 && Stdlib.Random.State.int(rand, 3) == 0) {
      pick(rand, reuse);
    } else if (t == TI && depth > 0 && Stdlib.Random.State.int(rand, 5) == 0) {
      component(TF, depth - 1) |> (f => "(" ++ f ++ ")(2)");
    } else {
      pick(rand, base);
    };
  };
  let ty_name = t =>
    switch (t) {
    | TI => "Int"
    | TB => "Bool"
    | TF => "Int -> Int"
    };
  let _ = ty_name;
  let block = i => {
    let t1 = pick(rand, [TI, TB, TF]);
    let t2 = pick(rand, [TI, TB, TF]);
    let n = 2 + Stdlib.Random.State.int(rand, 3);
    let arm = k => {
      let pat =
        k == n - 1
          ? "_" : "C" ++ Int.to_string(k) ++ "(a" ++ Int.to_string(k) ++ ")";
      pat ++ " => (" ++ component(t1, 2) ++ ", " ++ component(t2, 2) ++ ")";
    };
    let name = "b" ++ Int.to_string(i);
    let src =
      "let "
      ++ name
      ++ " = case C0(1) | "
      ++ String.concat(~sep=" | ", List.init(n, ~f=arm))
      ++ " end in ";
    env :=
      [("fst(" ++ name ++ ")", t1), ("snd(" ++ name ++ ")", t2), ...env^];
    src;
  };
  let prelude = "let id = typfun a -> fun (x : a) -> x in let pair = typfun a -> fun (x : a) -> (x, x) in let twice = typfun a -> fun (f : a -> a) -> fun (x : a) -> f(f(x)) in ";
  let defs = String.concat(~sep="", List.init(blocks, ~f=block));
  let uses = List.init(max(2, blocks / 2), ~f=_ => fst(pick(rand, env^)));
  prelude ++ defs ++ "(" ++ String.concat(~sep=", ", uses) ++ ")";
};

let ovl_program = (~blocks, ~seed) => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let rec attempt = n =>
    if (n == 0) {
      None;
    } else {
      let src = ovl_source(~blocks, rand);
      switch (parse(src)) {
      | Some(e) =>
        switch (
          load(
            ~size="overlap",
            Printf.sprintf("ovl b%d s%d", blocks, seed),
            e,
          )
        ) {
        | Some(pr) => Some(pr)
        | None => attempt(n - 1)
        }
      | None => attempt(n - 1)
      };
    };
  attempt(10);
};

let overlap_corpus = () => {
  let seeds = env_int("BENCH_SEEDS", 6);
  let units =
    List.filter_map(
      List.mapi(
        Test_Joint.unit_sources @ [Test_Joint.shrink_source], ~f=(i, s) =>
        (Printf.sprintf("unit %d", i), s)
      )
      @ [
        ("definitions", Web.SlicingExamples.definitions),
        ("type application", Web.SlicingExamples.type_application),
        ("wide", Web.SlicingExamples.wide),
      ],
      ~f=named(~size="unit"),
    );
  let gen = (size, offset, fname, depths) =>
    List.concat_map(depths, ~f=depth =>
      List.filter_map(List.init(seeds, ~f=s => s), ~f=s =>
        generated(
          ~size,
          ~depth,
          ~seed=offset + 1000 * depth + s,
          Printf.sprintf("%s d%d s%d", fname, depth, s),
        )
      )
    );
  let ovl =
    List.concat_map([3, 6, 10, 16], ~f=blocks =>
      List.filter_map(List.init(seeds, ~f=s => s), ~f=s =>
        ovl_program(~blocks, ~seed=7000 + 31 * blocks + s)
      )
    );
  units
  @ gen("gen", 0, "a", [4, 5, 6, 7])
  @ gen("gen", 500, "b", [4, 5, 6, 7])
  @ ovl;
};

let typaps = (p: P.prog): Id.Set.t =>
  P.reps(p)
  |> List.filter_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term: { term: TypAp(_), _ }, _ }) => Some(id)
       | _ => None
       }
     )
  |> Id.Set.of_list;

type point =
  | Case(Id.t)
  | TypAp(Id.t);

type reach = {
  passes: list((Id.t, list(Id.t))),
  apps: list(Id.t),
  touched: Id.Set.t,
};

let reach = (r, tas, q: JointLive.probe): reach => {
  let st = pin_all(~policy=JointLive.Additive, r, [q]);
  switch (JointLive.contribution(st, JointLive.key(q))) {
  | None => {
      passes: [],
      apps: [],
      touched: Id.Set.empty,
    }
  | Some(c) =>
    let touched =
      Stdlib.Hashtbl.fold(
        ((id, _), s, acc) =>
          TypSlice.is_bot(s) ? acc : Id.Set.add(acc, id),
        c.demand,
        Id.Set.empty,
      );
    {
      passes:
        c.orders
        |> List.filter_map(~f=((id, _)) =>
             switch (Stdlib.Hashtbl.find_opt(st.arms, id)) {
             | Some([_, _, ..._] as arms) => Some((id, arms))
             | _ => None
             }
           )
        |> List.dedup_and_sort(~compare),
      apps: Id.Set.to_list(Id.Set.inter(touched, tas)),
      touched,
    };
  };
};

let meets = (a: reach, b: reach): list(point) => {
  let into = (x, y) =>
    List.filter_map(x.passes, ~f=((case, arms)) =>
      List.exists(arms, ~f=arm => Id.Set.mem(y.touched, arm))
        ? Some(Case(case)) : None
    );
  let apps =
    List.filter_map(a.apps, ~f=id =>
      List.mem(b.apps, id, ~equal=Poly.equal) ? Some(TypAp(id)) : None
    );
  List.dedup_and_sort(into(a, b) @ into(b, a) @ apps, ~compare);
};

let at = (x: reach): list(point) =>
  List.map(x.passes, ~f=((c, _)) => Case(c))
  @ List.map(x.apps, ~f=id => TypAp(id));

let partials = (rand, cands: list(JointLive.probe)) =>
  List.filter_map(cands, ~f=(q: JointLive.probe) =>
    switch (TypSlice.atoms(q.query)) {
    | [_, _, ..._] as atoms =>
      Some({
        ...q,
        query: pick(rand, atoms),
      })
    | _ => None
    }
  );

let shuffle = (rand, l) =>
  l
  |> List.map(~f=x => (Stdlib.Random.State.bits(rand), x))
  |> List.sort(~compare=(a, b) => compare(fst(a), fst(b)))
  |> List.map(~f=snd);

let overlap_sets = (pr: program) => {
  let rand = Stdlib.Random.State.make([|17|]);
  let root: JointLive.probe = {
    id: pr.p.root,
    side: Syn,
    query: JointLive.whole(pr.p.sm, (pr.p.root, Syn)),
  };
  let whole =
    [root, ...take(env_int("BENCH_CANDS", 80), candidates(pr.p))]
    |> List.filter(~f=(q: JointLive.probe) => !TypSlice.is_bot(q.query))
    |> List.dedup_and_sort(~compare=(a: JointLive.probe, b: JointLive.probe) =>
         compare(JointLive.key(a), JointLive.key(b))
       );
  let cands = whole @ partials(rand, whole);
  let tas = typaps(pr.p);
  let pts = List.map(cands, ~f=q => (q, reach(pr.p.sm, tas, q)));
  if (Sys.getenv("BENCH_DEBUG") != None) {
    List.iter(pts, ~f=((q, x)) =>
      Printf.eprintf(
        "  %s passes=%d apps=%d touched=%d\n%!",
        Test_Joint.describe_probe(pr.p, q),
        List.length(x.passes),
        List.length(x.apps),
        Id.Set.length(x.touched),
      )
    );
  };
  let arms_of = Stdlib.Hashtbl.create(16);
  List.iter(pts, ~f=((_, x)) =>
    List.iter(x.passes, ~f=((c, arms)) =>
      Stdlib.Hashtbl.replace(arms_of, c, arms)
    )
  );
  let involved = (pt, x) =>
    switch (pt) {
    | Case(c) =>
      List.Assoc.mem(x.passes, c, ~equal=Poly.equal)
      || List.exists(
           Stdlib.Hashtbl.find_opt(arms_of, c) |> Option.value(~default=[]),
           ~f=arm =>
           Id.Set.mem(x.touched, arm)
         )
    | TypAp(id) => List.mem(x.apps, id, ~equal=Poly.equal)
    };
  let kind = sh =>
    switch (
      List.exists(sh, ~f=x =>
        switch (x) {
        | Case(_) => true
        | _ => false
        }
      ),
      List.exists(sh, ~f=x =>
        switch (x) {
        | TypAp(_) => true
        | _ => false
        }
      ),
    ) {
    | (true, true) => "case+tyap"
    | (true, false) => "case"
    | (false, true) => "tyap"
    | _ => "none"
    };
  let arr = Array.of_list(pts);
  let n = Array.length(arr);
  let pairs = ref([]);
  for (i in 0 to n - 1) {
    for (j in i + 1 to n - 1) {
      let (qa, pa) = arr[i];
      let (qb, pb) = arr[j];
      let sh = meets(pa, pb);
      if (sh != [] && JointLive.key(qa) != JointLive.key(qb)) {
        pairs := [("pair", kind(sh), [qa, qb]), ...pairs^];
      };
    };
  };
  let pairs = take(env_int("BENCH_PAIRS", 40), shuffle(rand, pairs^));
  let all_points =
    List.dedup_and_sort(
      List.concat_map(pts, ~f=((_, x)) => at(x)),
      ~compare,
    );
  let clusters =
    all_points
    |> List.filter_map(~f=pt => {
         let members =
           pts
           |> List.filter(~f=((_, x)) => involved(pt, x))
           |> List.map(~f=fst)
           |> List.dedup_and_sort(
                ~compare=(a: JointLive.probe, b: JointLive.probe) =>
                compare(JointLive.key(a), JointLive.key(b))
              );
         List.length(members) >= 3
           ? Some((
               "cluster",
               kind([pt]),
               take(6, shuffle(rand, members)),
             ))
           : None;
       })
    |> shuffle(rand)
    |> take(env_int("BENCH_CLUSTERS", 12));
  pairs @ clusters;
};

let overlap_header = () =>
  row([
    "corpus",
    "program",
    "terms",
    "set",
    "shares",
    "probes",
    "order",
    "c_add",
    "c_ref",
    "greedy",
    "c_add_ok",
    "c_ref_ok",
    "c_add_ms",
    "c_ref_ms",
    "c_add_pin_ms",
    "c_ref_pin_ms",
  ]);

let greedy_every = env_int("BENCH_GREEDY_EVERY", 4);
let greedy_ms = env_float("BENCH_GREEDY_MS", 3000.);
let set_counter = ref(0);

let bench_set = (pr: program, set, shares, order, ps: list(JointLive.probe)) => {
  let r = pr.p.sm;
  let k = List.length(ps);
  let size_of = o => Int.to_string(card(JointMinimise.present(r, o)));
  let ok = o => JointMinimise.satisfied(r, ps, o) ? "1" : "0";
  let comp = policy => {
    let (ms, _) =
      time(() => ignore(JointLive.kept(pin_all(~policy, r, ps))));
    let (pin_ms, _) =
      time_with(
        ~setup=() => pin_all(~policy, r, take(k - 1, ps)),
        st => {
          JointLive.pin(st, List.nth_exn(ps, k - 1));
          ignore(JointLive.kept(st));
        },
      );
    (JointLive.omitted(pin_all(~policy, r, ps)), ms, pin_ms);
  };
  let (ca, ca_ms, ca_pin) = comp(JointLive.Additive);
  let (cr, cr_ms, cr_pin) = comp(JointLive.Refined);
  if (!JointMinimise.satisfied(r, ps, ca)
      && Sys.getenv("BENCH_DEBUG") != None) {
    let text = o =>
      Test_Slicing_Prelude.show_exp_src(
        Test_Slicing_Prelude.reconstruct(o, pr.p.e),
      );
    let unmet =
      List.filter(ps, ~f=q => !JointMinimise.satisfied(r, [q], ca));
    let solo =
      List.map(ps, ~f=q =>
        JointMinimise.satisfied(
          r,
          [q],
          JointLive.omitted(pin_all(~policy=JointLive.Additive, r, [q])),
        )
          ? "ok" : "BAD"
      );
    Printf.eprintf(
      "INVALID comp %s\n probes: %s\n unmet: %s\n solo: %s\n program: %s\n comp:  %s\n%!",
      pr.name,
      Test_Joint.describe(pr.p, ps),
      Test_Joint.describe(pr.p, unmet),
      String.concat(~sep=" ", solo),
      text(Id.Set.empty),
      text(ca),
    );
  };
  incr(set_counter);
  let greedy =
    if (set_counter^
        mod greedy_every == 0
        && JointMinimise.satisfied(r, ps, cr)) {
      let deadline = now() +. greedy_ms;
      let cut = ref(false);
      let (o, _) =
        JointMinimise.greedy(
          ~stop=
            () =>
              now() > deadline
              && {
                cut := true;
                true;
              },
          r,
          ps,
          cr,
        );
      cut^ ? "cut" : size_of(o);
    } else {
      "";
    };
  row([
    pr.size,
    pr.name,
    Int.to_string(pr.terms),
    set,
    shares,
    Int.to_string(k),
    order,
    size_of(ca),
    size_of(cr),
    greedy,
    ok(ca),
    ok(cr),
    fms(ca_ms),
    fms(cr_ms),
    fms(ca_pin),
    fms(cr_pin),
  ]);
};

let overlap_main = () => {
  let progs = overlap_corpus();
  Printf.eprintf("%d programs\n%!", List.length(progs));
  overlap_header();
  List.iter(progs, ~f=pr =>
    switch (Sys.getenv("BENCH_PROGRAM")) {
    | Some(name) when name != pr.name => ()
    | _ =>
      let sets = overlap_sets(pr);
      Printf.eprintf(
        "bench %s (%d terms): %d sets\n%!",
        pr.name,
        pr.terms,
        List.length(sets),
      );
      List.iter(
        sets,
        ~f=((set, shares, ps)) => {
          bench_set(pr, set, shares, "fwd", ps);
          bench_set(pr, set, shares, "rev", List.rev(ps));
        },
      );
    }
  );
};

let standard_main = () => {
  let only = Sys.getenv("BENCH_ONLY");
  let progs = programs();
  Printf.eprintf(
    "%d programs: %s\n%!",
    List.length(progs),
    String.concat(
      ~sep=", ",
      List.map(progs, ~f=pr => Printf.sprintf("%s (%d)", pr.name, pr.terms)),
    ),
  );
  header();
  List.iter(progs, ~f=pr =>
    switch (only) {
    | Some(s) when s != pr.size => ()
    | _
        when
          Option.exists(Sys.getenv("BENCH_PROGRAM"), ~f=name =>
            name != pr.name
          ) =>
      ()
    | _ =>
      Printf.eprintf("bench %s\n%!", pr.name);
      bench_program(pr);
    }
  );
};

let () = {
  Sys.getenv("BENCH_MODE") == Some("overlap")
    ? overlap_main() : standard_main();
};
