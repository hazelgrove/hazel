/* Static gradual guarantee (DSGG) and its pointwise strengthening */
open Language;
open Poly;

type mode =
  | Syn
  | Ana;

let ctx0 = () => Builtins.ctx_init(Some(Int));

let unknown = Typ.temp(Unknown(Internal));

let env_int = (name, default) =>
  Option.value_map(Sys.getenv(name), ~default, ~f=Int.of_string);

let lowerings = env_int("DSGG_LOWERINGS", 24);
let random_programs = TypedGen.scaled_count("DSGG_RANDOM_PROGRAMS", 600);

let statics = (e: Exp.t): option(Statics.Map.t) =>
  switch (SliceMap.trace(ctx0(), e)) {
  | { map, _ } => Some(map)
  | exception _ => None
  };

let error_free = m => List.is_empty(Statics.Map.error_ids(m));

let rec plain_binder = (p: Pat.t): bool =>
  switch (Pat.term_of(p)) {
  | Parens(p) => plain_binder(p)
  | Var(_)
  | EmptyHole => true
  | _ => false
  };

let core_typ = (t: Typ.t): bool => {
  let core = ref(true);
  let _ =
    Typ.map_term(
      ~f_typ=
        (continue, t) => {
          switch (Typ.term_of(t)) {
          | ProdExtension(_)
          | ProdProjection(_)
          | TypParamAp(_)
          | TypAbs(_)
          | TypTuple(_)
          | Sig(_) => core := false
          | _ => ()
          };
          continue(t);
        },
      ~f_label=
        (continue, label) => {
          core := false;
          continue(label);
        },
      t,
    );
  core^;
};

let rec binder = (p: Pat.t): bool =>
  switch (Pat.term_of(p)) {
  | Parens(p) => binder(p)
  | Asc(inner, t) => plain_binder(inner) && core_typ(t)
  | _ => plain_binder(p)
  };

let rec annotated = (p: Pat.t): bool =>
  switch (Pat.term_of(p)) {
  | Parens(p) => annotated(p)
  | Asc(_) => true
  | _ => false
  };

let rec arm = (p: Pat.t): bool =>
  switch (Pat.term_of(p)) {
  | Parens(p) => arm(p)
  | Wild
  | Var(_)
  | EmptyHole => true
  | _ => false
  };

let rec core_exp = (~synth, e: Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | Parens(e) => core_exp(~synth, e)
  | Invalid(_)
  | EmptyHole
  | Tuple([])
  | Atom(_)
  | Var(_) => true
  | Fun(p, body, _, _) =>
    binder(p) && (!synth || annotated(p)) && core_exp(~synth, body)
  | TypFun(tp, body, _) =>
    Option.is_some(TPat.tyvar_of_utpat(tp)) && core_exp(~synth, body)
  | Let(p, def, body) =>
    plain_binder(p) && core_exp(~synth=true, def) && core_exp(~synth, body)
  | Ap(_, fn, arg) =>
    core_exp(~synth=true, fn) && core_exp(~synth=false, arg)
  | TypAp(fn, t) => core_exp(~synth=true, fn) && core_typ(t)
  | Tuple(es) =>
    List.for_all(es, ~f=entry =>
      switch (entry) {
      | Labeled(_) => false
      | Unlabeled(e) => core_exp(~synth, e)
      }
    )
  | ListLit((es, _)) => List.for_all(es, ~f=core_exp(~synth))
  | Cons(a, b, _)
  | ListConcat(a, b, _)
  | BinOp(_, a, b) => core_exp(~synth, a) && core_exp(~synth, b)
  | UnOp(_, a) => core_exp(~synth, a)
  | If(c, a, b) =>
    core_exp(~synth=true, c) && core_exp(~synth, a) && core_exp(~synth, b)
  | TyAlias(tp, t, body) =>
    Option.is_some(TPat.tyvar_of_utpat(tp))
    && core_typ(t)
    && core_exp(~synth, body)
  | Match(scrut, [_, ..._] as rules) =>
    core_exp(~synth=true, scrut)
    && List.for_all(rules, ~f=((p, b)) => arm(p) && core_exp(~synth, b))
  | _ => false
  };

let in_core = (e: Exp.t): bool => core_exp(~synth=true, e);

let bottomed = (t: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        switch (Typ.term_of(t)) {
        | Unknown(_) => {
            ...t,
            term: Unknown(Internal),
          }
        | _ => continue(t)
        },
    t,
  );
let read = (m, mode, id): Typ.t =>
  switch (Statics.Map.lookup_exp(id, m)) {
  | Some(i) => bottomed(mode == Syn ? i.elab_syn_ty : i.ana)
  | None => unknown
  };

let leq = (ctx, lower: Typ.t, upper: Typ.t): bool =>
  switch (Typ.is_more_precise(ctx, bottomed(upper), bottomed(lower))) {
  | b => b
  | exception _ => false
  };

let positions = (m: Statics.Map.t): list((Id.t, Info.exp)) =>
  Id.Map.to_alist(m)
  |> List.filter_map(~f=((k, info)) =>
       switch (info) {
       | Info.InfoExp(i) when Id.equal(k, Info.id_of(info)) => Some((k, i))
       | _ => None
       }
     );

let src = (e: Exp.t): string =>
  e
  |> Haz3lcore.ExpToSegment.exp_to_segment(
       ~settings=Haz3lcore.ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Haz3lcore.Printer.of_segment(~holes="?", _);

let rec lower_typ = (typ: Typ.t => bool, continue, t: Typ.t): Typ.t =>
  switch (Typ.term_of(t)) {
  | Unknown(_) => t
  | _ when typ(t) => {
      ...t,
      term: Unknown(Hole(EmptyHole)),
    }
  | Sum(m) => {
      ...t,
      term:
        Sum(
          ConstructorMap.map_preserving(
            Typ.map_term(~f_typ=lower_typ(typ)),
            m,
          ),
        ),
    }
  | _ => continue(t)
  };

let written_binders = (e: Exp.t): list(TyVar.t) => {
  let acc = ref([]);
  let _ =
    Exp.map_term(
      ~f_tpat=
        (continue, tp) => {
          acc :=
            List.filter_map(TPat.binders_of(tp), ~f=TPat.tyvar_of_utpat)
            @ acc^;
          continue(tp);
        },
      e,
    );
  acc^;
};

let exp_has = (e: Exp.t, id: Id.t): bool => {
  let found = ref(false);
  let see = found' => found := found^ || found';
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, x) => {
          see(Id.equal(Exp.rep_id(x), id));
          continue(x);
        },
      ~f_typ=
        (continue, t) => {
          see(Id.equal(Typ.rep_id(t), id));
          continue(t);
        },
      e,
    );
  found^;
};

type quantifying_let = {
  whole: Id.t,
  def: Exp.t,
  quantified: list((TyVar.t, Id.t)),
};

let quantified_by_let = (~bound, ~ctx, p, def): list((TyVar.t, Id.t)) =>
  (
    switch (ImplicitQuantification.bound_here(~ctx, ~def=Some(def), p)) {
    | Nothing => []
    | Annotation(xs)
    | Definition(xs) => xs
    }
  )
  |> List.filter_map(~f=((x, place)) =>
       List.mem(bound, x, ~equal=TyVar.equal)
         ? None : Option.map(place, ~f=place => (x, place))
     );

let quantifying_lets = (e: Exp.t): list(quantifying_let) => {
  let bound = written_binders(e);
  let ctx = Test_Slicing_Prelude.base_ctx();
  let acc = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, x) => {
          switch (Exp.term_of(x)) {
          | Let(p, def, _) =>
            acc :=
              [
                {
                  whole: Exp.rep_id(x),
                  def,
                  quantified: quantified_by_let(~bound, ~ctx, p, def),
                },
                ...acc^,
              ]
          | _ => ()
          };
          continue(x);
        },
      e,
    );
  let inside = (inner, outer) =>
    !Id.equal(inner.whole, outer.whole) && exp_has(outer.def, inner.whole);
  List.map(acc^, ~f=inner =>
    {
      ...inner,
      quantified:
        List.filter(inner.quantified, ~f=((x, _)) =>
          !
            List.exists(acc^, ~f=outer =>
              inside(inner, outer)
              && List.Assoc.mem(outer.quantified, x, ~equal=TyVar.equal)
            )
        ),
    }
  )
  |> List.filter(~f=({ quantified, _ }) => !List.is_empty(quantified));
};

let rec typ_has = (t: Typ.t, id: Id.t): bool =>
  Id.equal(Typ.rep_id(t), id)
  || List.exists(TypWalk.parts(t), ~f=typ_has(_, id));

let lower = (~exp: Exp.t => bool, ~typ: Typ.t => bool, e: Exp.t): Exp.t => {
  let lets = quantifying_lets(e);
  let names_a_quantifier = (x: Exp.t) =>
    List.exists(lets, ~f=({ whole, def, quantified }) =>
      !Id.equal(Exp.rep_id(x), Exp.rep_id(def))
      && List.exists(quantified, ~f=((_, place)) => exp_has(x, place))
      && !exp_has(x, whole)
    );
  let names_in_type = (t: Typ.t) =>
    List.exists(lets, ~f=({ quantified, _ }) =>
      List.exists(quantified, ~f=((_, place)) => typ_has(t, place))
    );
  Exp.map_term(
    ~f_exp=
      (continue, x) =>
        switch (Exp.term_of(x)) {
        | EmptyHole => x
        | _ when exp(x) && !names_a_quantifier(x) => {
            ...x,
            term: EmptyHole,
          }
        | _ => continue(x)
        },
    ~f_typ=lower_typ(t => typ(t) && !names_in_type(t)),
    e,
  );
};

let exp_ids = (e: Exp.t): list(Id.t) => {
  let acc = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, x) => {
          acc := [Exp.rep_id(x), ...acc^];
          continue(x);
        },
      e,
    );
  List.rev(acc^);
};

let typ_ids = (e: Exp.t): list(Id.t) => {
  let acc = ref([]);
  let _ =
    Exp.map_term(
      ~f_typ=
        (continue, t) => {
          acc := [Typ.rep_id(t), ...acc^];
          continue(t);
        },
      e,
    );
  List.rev(acc^);
};

let at_exp = id =>
  lower(~exp=x => Id.equal(Exp.rep_id(x), id), ~typ=_ => false);
let at_typ = id =>
  lower(~exp=_ => false, ~typ=t => Id.equal(Typ.rep_id(t), id));

let random_lowering = (rand: Stdlib.Random.State.t, e: Exp.t): Exp.t => {
  let coin = p => Stdlib.Random.State.float(rand, 1.0) < p;
  switch (Stdlib.Random.State.int(rand, 3)) {
  | 0 => lower(~exp=_ => coin(0.15), ~typ=_ => coin(0.15), e)
  | 1 => lower(~exp=_ => false, ~typ=_ => coin(0.5), e)
  | _ =>
    let ids = exp_ids(e);
    let pick =
      List.nth_exn(ids, Stdlib.Random.State.int(rand, List.length(ids)));
    at_exp(pick, e);
  };
};

type outcome = {
  mutable counted: int,
  mutable compared: int,
  mutable core_compared: int,
  mutable failures: list(string),
  mutable logged: int,
};

let fresh = () => {
  counted: 0,
  compared: 0,
  core_compared: 0,
  failures: [],
  logged: 0,
};

let report = (o: outcome, ~core, msg) =>
  if (core) {
    o.failures = [msg, ...o.failures];
  } else {
    o.logged = o.logged + 1;
    if (Option.is_some(Sys.getenv("DSGG_DEBUG"))) {
      Printf.printf("LOG %s\n", msg);
    };
  };

let compared = (o: outcome, ~core) => {
  o.compared = o.compared + 1;
  if (core) {
    o.core_compared = o.core_compared + 1;
  };
};

let regular = (o: outcome, ~core, e: Exp.t, m: Statics.Map.t, e': Exp.t) =>
  switch (statics(e')) {
  | None => report(o, ~core, "statics raised on " ++ src(e'))
  | Some(m') =>
    compared(o, ~core);
    if (!error_free(m')) {
      report(o, ~core, "lowering introduced errors: " ++ src(e'));
    };
    let root = Exp.rep_id(e);
    let t = read(m, Syn, root);
    let t' = read(m', Syn, root);
    if (!leq(ctx0(), t', t)) {
      report(
        o,
        ~core,
        Printf.sprintf(
          "root %s not below %s in %s",
          Typ.pretty_print(t'),
          Typ.pretty_print(t),
          src(e'),
        ),
      );
    };
  };

let typed_by_context = (m: Statics.Map.t, mode, id: Id.t): bool =>
  switch (mode, Statics.Map.lookup_exp(id, m)) {
  | (Syn, Some({ ctx, ana, user_term, _ })) =>
    let is_hole =
      switch (Exp.term_of(Exp.strip_wrappers(user_term))) {
      | EmptyHole => true
      | _ => false
      };
    let gives_type =
      LabeledTupleStaticsHelpers.asks_for_labels(ctx, ana)
      || (
        switch (MatchedTyp.head(ctx, ana).term) {
        | Poly(_) => true
        | _ => false
        }
      );
    is_hole && gives_type;
  | _ => false
  };

let pointwise = (o: outcome, ~core, m: Statics.Map.t, e': Exp.t) =>
  switch (statics(e')) {
  | None => report(o, ~core, "statics raised on " ++ src(e'))
  | Some(m') when !error_free(m') =>
    report(o, ~core, "lowering introduced errors: " ++ src(e'))
  | Some(m') =>
    List.iter(positions(m), ~f=((id, i)) =>
      List.iter(
        [Syn, Ana],
        ~f=mode => {
          compared(o, ~core);
          let t = read(m, mode, id);
          let t' = read(m', mode, id);
          if (!typed_by_context(m', mode, id) && !leq(i.ctx, t', t)) {
            report(
              o,
              ~core,
              Printf.sprintf(
                "%s at %s: %s not below %s in %s",
                mode == Syn ? "syn" : "ana",
                Id.to_string(id),
                Typ.pretty_print(t'),
                Typ.pretty_print(t),
                src(e'),
              ),
            );
          };
        },
      )
    )
  };

let exhaustive = (e: Exp.t): list(Exp.t) =>
  List.map(exp_ids(e), ~f=id => at_exp(id, e))
  @ List.map(typ_ids(e), ~f=id => at_typ(id, e))
  @ [lower(~exp=_ => false, ~typ=_ => true, e)];

let run = (check, programs: list(Exp.t), ~exhaust) => {
  let o = fresh();
  List.iteri(
    programs,
    ~f=(n, e) => {
      TypedGen.report_progress(
        Printf.sprintf("graduality: %d of %d", n + 1, List.length(programs)),
      );
      switch (statics(e)) {
      | Some(m) when error_free(m) =>
        o.counted = o.counted + 1;
        let core = in_core(e);
        let rand = Stdlib.Random.State.make([|n|]);
        let lowered =
          (exhaust ? exhaustive(e) : [])
          @ List.init(lowerings, ~f=_ => random_lowering(rand, e));
        List.iter(lowered, ~f=e' => check(o, ~core, e, m, e'));
      | _ => ()
      };
    },
  );
  o;
};

let units = [
  "let k : ((Int -> Int) -> Bool) = ? in (fun (f : (Int -> Int) -> Bool) -> f(fun y -> y))(k)",
  "(fun (x : Int) -> x + 1)(2)",
  "(fun f -> f(1))(fun (x : Int) -> x)",
  "let f = fun (x : Int) -> (x, true) in snd(f(1))",
  "let g = fun (p : (Int, Bool)) -> fst(p) in g((1, true))",
  "let x : Int = 1 in (x, ())",
  "let id : poly a -> a -> a = typfun a -> fun (x : a) -> x in id@<Int>(1)",
  "let twice = typfun a -> fun (f : a -> a) -> fun (x : a) -> f(f(x)) in twice@<Int>(fun z -> z + 1)(0)",
  "fun (s : +L(Int) + R(Bool)) -> case s | L(a) => a | R(b) => 1 end",
  "(fun (s : +L(Int) + R(?)) -> s)(L(1))",
  "if true then (1, false) else (2, true)",
  "let xs = 1 :: [] in xs",
];

let parse = s =>
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("unparsable: " ++ s)
  };

let parts = 5;

let random_corpus = (part: int): list(Exp.t) =>
  TypedGen.corpus(
    ~cfg=TypedGen.small,
    ~seed=TypedGen.seed,
    random_programs / 2,
  )
  @ TypedGen.corpus(
      ~cfg=TypedGen.large,
      ~seed=TypedGen.seed + 1,
      random_programs / 2,
    )
  |> List.filteri(~f=(n, _) => n mod parts == part)
  |> List.filter_map(~f=(g: TypedGen.program) => TypedGen.parse(g.src));

let core_parts = (e: Exp.t): list(Exp.t) => {
  let parts = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, sub) => {
          switch (Exp.term_of(sub)) {
          | Parens(_)
          | Atom(_)
          | Var(_)
          | EmptyHole
          | Tuple([]) => ()
          | _
              when
                in_core(sub) && statics(sub) |> Option.exists(~f=error_free) =>
            parts := [sub, ...parts^]
          | _ => ()
          };
          continue(sub);
        },
      e,
    );
  parts^;
};

let random_core = (corpus: list(Exp.t)): list(Exp.t) =>
  corpus
  |> List.concat_mapi(~f=(n, e) => {
       TypedGen.report_progress(
         Printf.sprintf("graduality: core parts of program %d", n + 1),
       );
       core_parts(e);
     })
  |> List.dedup_and_sort(~compare=(a, b) =>
       String.compare(src(a), src(b))
     )
  |> List.sort(~compare=(a, b) =>
       Int.compare(String.length(src(b)), String.length(src(a)))
     )
  |> List.take(_, random_programs / 4 / parts);

let verdict = (name, o: outcome) => {
  Printf.printf(
    "==== %s\n  programs %d, comparisons %d, core %d, core failures %d, logged %d\n",
    name,
    o.counted,
    o.compared,
    o.core_compared,
    List.length(o.failures),
    o.logged,
  );
  Alcotest.(
    check(bool, name ++ " compares core programs", true, o.core_compared > 0)
  );
  Alcotest.(check(list(string), name, [], List.rev(o.failures)));
};

let random_mixed = (part: int): list(Exp.t) => {
  let corpus = random_corpus(part);
  corpus @ random_core(corpus);
};

let on_random_programs = (name, verdict_name, ~check) =>
  List.init(parts, ~f=part =>
    Alcotest.test_case(
      Printf.sprintf("%s on random programs (%d/%d)", name, part + 1, parts),
      `Slow,
      () =>
      verdict(
        Printf.sprintf("%s %d", verdict_name, part + 1),
        run(check, random_mixed(part), ~exhaust=false),
      )
    )
  );

let pointwise_all = (o, ~core, _e, m, e') => pointwise(o, ~core, m, e');

let unit_programs = () => {
  let ps = List.map(units, ~f=parse);
  List.iter2_exn(units, ps, ~f=(s, e) =>
    switch (statics(e)) {
    | Some(m) when error_free(m) => ()
    | _ => Alcotest.fail("unit test program is not well typed: " ++ s)
    }
  );
  ps;
};

module P = Slicing_Harness;
module M = Test_Slicing_Prelude;

let core_infos = (sm: SliceMap.t) =>
  InfoQuery.rep_infos(sm.map)
  |> List.concat_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp(_) =>
         [Slicer.Syn, Slicer.Ana]
         |> List.filter_map(~f=side =>
              SliceMap.view(sm, (id, side))
              |> Option.map(~f=ty => ((id, side), ty))
            )
       | InfoPat({ user_term: { term: Var(_), _ }, _ }) =>
         SliceMap.view(sm, (id, Syn))
         |> Option.map(~f=ty => ((id, Slicer.Syn), ty))
         |> Option.to_list
       | _ => []
       }
     );

let is_inserted_typfun = (map: Statics.Map.t, id: Id.t): bool =>
  Id.is_implicit(id)
  && (
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term: { term: TypFun(_), _ }, _ })) => true
    | _ => false
    }
  );

let every_ancestor = (map: Statics.Map.t, id: Id.t): list(Id.t) =>
  Id.Map.find(map, id)
  |> Option.value_map(~default=[], ~f=Info.all_ancestors_of);

let inserted_typfuns_around = (map, id): int =>
  every_ancestor(map, id) |> List.count(~f=is_inserted_typfun(map));

let inserted_typfuns_under = (map: Statics.Map.t, id): int =>
  Id.Map.to_alist(map)
  |> List.count(~f=((i, _)) =>
       is_inserted_typfun(map, i)
       && List.mem(every_ancestor(map, i), id, ~equal=Id.equal)
     );

let rec below_but_for_typfuns = (ctx, ~lost, ty: Typ.t, ty': Typ.t): bool =>
  M.precision_geq(ctx, ty, ty')
  || (
    switch (Typ.term_of(ty), Typ.term_of(ty')) {
    | (Poly(_), _) => lost
    | (Parens(ty), _) => below_but_for_typfuns(ctx, ~lost, ty, ty')
    | (_, Parens(ty')) => below_but_for_typfuns(ctx, ~lost, ty, ty')
    | (Prod(tys), Prod(tys')) =>
      List.length(tys) == List.length(tys')
      && List.for_all2_exn(tys, tys', ~f=(ty, ty') =>
           below_but_for_typfuns(
             ctx,
             ~lost,
             TupleEntry.value(ty),
             TupleEntry.value(ty'),
           )
         )
    | _ => false
    }
  );

let loses_inserted_typfun = (ctx, map, map', id, ty: Typ.t, ty'): bool =>
  inserted_typfuns_around(map, id) != inserted_typfuns_around(map', id)
  || below_but_for_typfuns(
       ctx,
       ~lost=
         inserted_typfuns_under(map, id) != inserted_typfuns_under(map', id),
       ty,
       ty',
     );

let core_check = (o: outcome, p: P.prog, ctx: Ctx.t, e': Exp.t) =>
  switch (SliceMap.trace(ctx, e')) {
  | exception ex =>
    o.failures = [
      "core statics raised " ++ Exn.to_string(ex) ++ " on " ++ src(e'),
      ...o.failures,
    ]
  | r' =>
    compared(o, ~core=true);
    if (!List.is_empty(M.marks(r'.map))) {
      o.failures = ["lowering added marks: " ++ src(e'), ...o.failures];
    };
    let old = core_infos(p.sm);
    List.iter(core_infos(r'), ~f=((node, ty')) => {
      switch (List.Assoc.find(old, node, ~equal=Poly.equal)) {
      | Some(ty)
          when
            !M.precision_geq(ctx, ty, ty')
            && !
                 loses_inserted_typfun(
                   ctx,
                   p.sm.map,
                   r'.map,
                   fst(node),
                   ty,
                   ty',
                 ) =>
        o.failures = [
          Printf.sprintf(
            "%s at %s: %s not below %s in %s",
            snd(node) == Syn ? "syn" : "ana",
            Id.to_string(fst(node)),
            Typ.pretty_print(ty'),
            Typ.pretty_print(ty),
            src(e'),
          ),
          ...o.failures,
        ]
      | _ => ()
      }
    });
  };

let core_programs = 600;

let core_run = () => {
  let o = fresh();
  let ctx = Test_Slicing_Prelude.base_ctx();
  let run = (p: P.prog) =>
    if (List.is_empty(M.marks(p.sm.map)) && in_core(p.e)) {
      o.counted = o.counted + 1;
      let rand = Stdlib.Random.State.make([|TypedGen.seed, o.counted|]);
      List.iter(
        exhaustive(p.e)
        @ List.init(lowerings, ~f=_ => random_lowering(rand, p.e)),
        ~f=core_check(o, p, ctx),
      );
    };
  let _ = P.each(~random=core_programs, "graduality of the core", run);
  o;
};

let tests = (
  "Statics.Graduality",
  [
    Alcotest.test_case("DSGG on unit test programs", `Quick, () =>
      verdict("DSGG unit", run(regular, unit_programs(), ~exhaust=true))
    ),
    Alcotest.test_case("Pointwise DSGG on unit test programs", `Quick, () =>
      verdict(
        "Pointwise unit",
        run(pointwise_all, unit_programs(), ~exhaust=true),
      )
    ),
    Alcotest.test_case("Pointwise DSGG on core statics", `Slow, () =>
      verdict("Pointwise core", core_run())
    ),
  ]
  @ on_random_programs("DSGG", "DSGG random", ~check=regular)
  @ on_random_programs(
      "Pointwise DSGG",
      "Pointwise random",
      ~check=pointwise_all,
    ),
);
