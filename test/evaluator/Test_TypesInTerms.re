/* Every cast and list of an elaborated term holds a whole type, one object at
   many of them. What goes through a term passes over a type that holds no
   expression (TermBase's map_term), or takes each type object once
   (TypWalk.once): its cost must not grow with the size of a type times the
   number of its uses. */
open Alcotest;
open Language;

let uses = 20;

/* A type of `ctrs` constructors at casts and lists, some in the function that
   is part of the value. */
let parse = (ctrs): Exp.t => {
  let many = f => List.init(uses, ~f) |> String.concat;
  AtOnce.exp(
    "type T = "
    ++ (
      List.init(ctrs, ~f=i => "+ C" ++ Int.to_string(i) ++ "(Int) ")
      |> String.concat
    )
    ++ "in let f : ? -> ? = fun x -> x in "
    ++ many(i =>
         Printf.sprintf("let x%d : [T] = [C0(%d), f(C1(%d))] in ", i, i, i)
       )
    ++ "let g = fun (y : Int) -> ("
    ++ many(_ => "(f(C0(y)) : T), ")
    ++ "x0) in let k = 9999 in (g, k)",
  );
};

let small = lazy(parse(5));
let large = lazy(parse(60));

let nodes_built = (walk: unit => unit): int => {
  let before = IdTagged.built^;
  walk();
  IdTagged.built^ - before;
};

let elab = exp => snd(StandaloneProgram.statics_and_elab(exp));

/* What a walk builds more for a type of 60 constructors than for one of 5. */
let extra = (walk: (Exp.t, unit) => unit): int => {
  let built = program => nodes_built(walk(Lazy.force(program)));
  built(large) - built(small);
};

/* A constructor with its argument is 3 nodes. */
let per_object = 55 * 3;

let passes_over = (name, walk) =>
  test_case(
    name ++ " passes over types",
    `Quick,
    () => {
      let walk = exp => {
        let elab = elab(exp);
        () => walk(elab);
      };
      check(int, "nodes built for a larger type", 0, extra(walk));
    },
  );

let takes_each_once = (name, ~objects, walk) =>
  test_case(
    name ++ " takes each type once",
    `Quick,
    () => {
      let extra = extra(walk);
      check(
        bool,
        Printf.sprintf("%d nodes built for a larger type", extra),
        true,
        extra <= objects * per_object,
      );
    },
  );

let sums = Test_Elaboration.EmbeddedTypes.sums_with("C1");
let keeps_objects = (name, f: Exp.t => Exp.t) =>
  test_case(
    name ++ " keeps one type object one",
    `Quick,
    () => {
      let objects = exp => Test_Elaboration.EmbeddedTypes.objects(sums(exp));
      let elab = elab(Lazy.force(small));
      check(
        bool,
        "held many times",
        true,
        List.length(sums(elab)) > 2 * uses,
      );
      check(int, "objects", objects(elab), objects(f(elab)));
    },
  );

/* The evaluation of a program, elaborated already. */
let evaluation = (~prev=IncrEval.empty, exp: Exp.t) => {
  let (elab, eval_info) = StandaloneProgram.prepare(exp);
  () => Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, elab);
};
let cache_of = (exp): EvaluatorState.incr_eval =>
  snd(evaluation(exp, ())).incr_eval;

/* Lists carry their type and do not print it. */
let prints_lists = (name, with_: Exp.t => Exp.t) =>
  test_case(
    name,
    `Quick,
    () => {
      let built = ctrs => {
        let value =
          AtOnce.exp(
            "type T = "
            ++ (
              List.init(ctrs, ~f=i => "+ C" ++ Int.to_string(i) ++ "(Int) ")
              |> String.concat
            )
            ++ "in ("
            ++ (List.init(uses, ~f=_ => "([] : [T]), ") |> String.concat)
            ++ "0)",
          )
          |> Test_Evaluator_Prelude.elaborate
          |> Test_Evaluator_Prelude.evaluate
          |> with_;
        nodes_built(() =>
          ignore(
            Haz3lcore.(
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings=
                  ExpToSegment.Settings.of_core(
                    ~inline=true,
                    CoreSettings.on,
                  ),
                value,
              )
            ): Haz3lcore.Segment.t,
          )
        );
      };
      let extra = built(60) - built(5);
      check(
        bool,
        Printf.sprintf("%d nodes built for a larger type", extra),
        true,
        extra <= 3 * per_object,
      );
    },
  );

let tests = (
  "Types in terms",
  [
    prints_lists("Printing lists takes each type once", Fn.id),
    /* Two type variables of one name are printed apart, by where they are. */
    prints_lists("Printing apart passes over types with no variable", e => {
      let a = TyVar.of_written("a");
      let hole = ty => Exp.fresh(Asc(Exp.fresh(EmptyHole), ty));
      let apart = TyVar.fresh(~taken=TyVar.equal(a), a);
      Exp.fresh(
        Tuple([
          Unlabeled(e),
          Unlabeled(hole(Typ.fresh(Var(a)))),
          Unlabeled(hole(Typ.fresh(Var(apart)))),
        ]),
      );
    }),
    passes_over("A map of expressions", e =>
      ignore(Exp.map_term(~f_exp=(continue, e) => continue(e), e): Exp.t)
    ),
    passes_over("Substitution", e =>
      ignore(Substitution.in_exp(Builtins.env_init, e): Exp.t)
    ),
    passes_over("Exp.free_vars", e =>
      ignore(Exp.free_vars(e): list(string))
    ),
    /* Temporary ids and those of the program make two objects of a type, and
       the definition of its name is a third. */
    takes_each_once(
      "Exp.replace_all_ids",
      ~objects=3,
      exp => {
        let elab = elab(exp);
        () => ignore(Exp.replace_all_ids(elab): Exp.t);
      },
    ),
    takes_each_once(
      "Exp.fast_equal_with_annotations",
      ~objects=3,
      exp => {
        let elab = elab(exp);
        let other = Exp.replace_all_ids(elab);
        () => ignore(Exp.fast_equal_with_annotations(elab, other): bool);
      },
    ),
    /* The value is the only thing that has its types built again, and what a
       closure in it held once more, as each expansion of a closure has its own
       ids (Substitution.in_exp). */
    takes_each_once(
      "Evaluation",
      ~objects=4,
      exp => {
        let evaluation = evaluation(exp);
        () => ignore(evaluation());
      },
    ),
    /* What is reused holds the types of the program before the edit. */
    takes_each_once(
      "Evaluation after an edit",
      ~objects=4,
      exp => {
        let prev = cache_of(exp);
        let edited =
          Test_Evaluator_Incremental.replace_int_lit(
            ~from=9999,
            ~to_=9998,
            exp,
          );
        let evaluation = evaluation(~prev, edited);
        () => ignore(evaluation());
      },
    ),
    takes_each_once(
      "IncrEval.visible_ids",
      ~objects=0,
      exp => {
        let incr = cache_of(exp);
        () =>
          ignore(
            IncrEval.visible_ids(~finished=IncrEval.empty, incr): list(Id.t),
          );
      },
    ),
    keeps_objects("Exp.replace_all_ids", Exp.replace_all_ids),
    keeps_objects("DHExp.ty_subst", exp =>
      DHExp.ty_subst(
        ~into_closures=true,
        Typ.fresh(Atom(Int)),
        TPat.fresh(Var(TyVar.of_written("a"))),
        exp,
      )
    ),
    test_case(
      "A map of type patterns goes into types",
      `Quick,
      () => {
        let a = TyVar.of_written("a");
        let poly =
          Typ.fresh(Poly(TPat.fresh(Var(a)), Typ.fresh(Var(a))));
        let found = ref(0);
        let _: Exp.t =
          Exp.map_term(
            ~f_tpat=
              (continue, tp) => {
                found := found^ + 1;
                continue(tp);
              },
            Exp.fresh(Asc(Exp.fresh(EmptyHole), poly)),
          );
        check(int, "type patterns", 1, found^);
      },
    ),
  ],
);
