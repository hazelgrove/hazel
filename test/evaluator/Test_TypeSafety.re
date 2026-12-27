/* Progress and preservation for all programs, including every edit.
   Read the cast calculus itself at elaboration, at each step taken and
   at the result. A cast can fail, including a demand made by an operator
   on a value of type `?`. Final checks the reason wherever evaluation
   stops, also at probes in terms later discarded. Progress and preservation
   for complete programs is the special case without marks, holes or `?`. */
open Language;
module Types = Test_Statics_ElabTypes;

/* The type that a term has by what is in it, and what is wrong with its parts,
   with nothing from statics */
type said = {
  typ: option(Typ.t),
  /* the first part that its own types do not allow */
  misfit: option(string),
};
let label_hole =
  Typ.somewhere(t =>
    switch (Typ.term_of(t)) {
    | Prod(es) => List.exists(es, ~f=TupleEntry.label_unknown)
    | _ => false
    }
  );
let variables = (a, b) =>
  List.fold(
    Typ.free_vars(a) @ Typ.free_vars(b), ~init=Ctx.empty, ~f=(ctx, x) =>
    Typ.bind_apart(ctx, Var(x) |> TPat.temp)
  );
let read = (~source=?, e: Exp.t): said => {
  let unmarked =
    Option.exists(source, ~f=info =>
      List.is_empty(Statics.Map.error_ids(info))
    );
  let misfit = ref(None);
  let note = why =>
    if (Option.is_none(misfit^)) {
      misfit := Some(why());
    };
  let at = (e: Exp.t, said: Types.said) =>
    switch (said) {
    | Type(_) => ()
    | Types(ts) =>
      note(() =>
        Printf.sprintf(
          "in %s there are the types %s",
          Types.text(e),
          String.concat(~sep=" and ", List.map(ts, ~f=Typ.pretty_print)),
        )
      )
    | Cast(from, to_) =>
      /* Retain the stronger check of the elaboration of a complete
         program. A mark can introduce a failing cast. A label hole
         can still change the placement of the tuple's other entries. */
      if (unmarked
          && !Typ.is_consistent(variables(from, to_), from, to_)
          && !label_hole(from)
          && !label_hole(to_)) {
        note(() =>
          Printf.sprintf(
            "unmarked cast from %s to %s in %s",
            Typ.pretty_print(from),
            Typ.pretty_print(to_),
            Types.text(e),
          )
        );
      }
    };
  let typ =
    Types.type_of(
      ~gradual=true,
      ~residual=Option.is_none(source),
      ~at,
      Lazy.force(Types.builtins),
      e,
    );
  {
    typ,
    misfit: misfit^,
  };
};

/* Why `e` is not of type `typ`, if it is not */
let not_of_type = (~source=?, e: Exp.t, typ: Typ.t): option(string) =>
  switch (read(~source?, e)) {
  | { misfit: Some(why), _ } => Some(why)
  | { typ: None, _ } => Some("it does not say its type")
  | { typ: Some(t), _ } =>
    Types.at_least(t, typ)
      ? None
      : Some(
          "it is of type "
          ++ Typ.pretty_print(t)
          ++ ", not "
          ++ Typ.pretty_print(typ),
        )
  };

type judged =
  | Known_fault
  | Too_long
  | Safe(int, bool)
  | Breaks(string);

let errors = (info_map: Statics.Map.t): int =>
  List.length(Statics.Map.error_ids(info_map));

/* What Known fault tests pin, here or in Test_Evaluator_Properties, and the new
   modules repair */
let has_known_fault = (info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t): bool => {
  let found = ref(false);
  let info = e => Statics.Map.lookup_exp(Exp.rep_id(e), info_map);
  /* The end of the program, whose type nothing takes anything for */
  let rec is_end = (e: Exp.t, of_: Exp.t) =>
    phys_equal(e, of_)
    || (
      switch (of_.term) {
      | Let(_, _, body)
      | ModuleExp(_, _, body)
      | TyAlias(_, _, body)
      | Use(_, body)
      | Seq(_, body)
      | Parens(body) => is_end(e, body)
      /* No other form ends in an expression that is all of its value. */
      | _ => false
      }
    );
  /* A type of a module, `M.T`, says nothing where the module's scope ends, but
     is still the definition's. */
  let leaves_scope = (continue, e: Exp.t) => {
    switch (e.term) {
    | Let(_, _, body)
    | ModuleExp(_, _, body) when !is_end(e, exp) =>
      switch (info(e), info(body)) {
      | (Some({ elab_syn_ty: ty, ctx: outer, _ }), Some({ ctx: inner, _ })) =>
        if (!
              Typ.fast_equal(
                Typ.normalize(outer, ty),
                Typ.normalize(inner, ty),
              )) {
          found := true;
        }
      | (None, _)
      | (_, None) => ()
      }
    /* No other form defines a module. */
    | _ => ()
    };
    continue(e);
  };
  /* ModuleHelpers.module_elab removes casts on the binders. Compare
     the tuple of exports (which keeps the module id) with the type
     its clients see, including what the signature promised. */
  let at = (e: Exp.t, said: Types.said) =>
    switch (said, e.term) {
    | (Type(actual), Tuple(_)) =>
      switch (info(e)) {
      | Some({ user_term: { term: Module(_), _ }, ana, elab_syn_ty, ctx, _ }) =>
        let expected =
          Typ.match_synswitch(ana, elab_syn_ty) |> Typ.normalize(ctx);
        if (!Types.at_least(actual, expected)) {
          found := true;
        };
      | _ => ()
      }
    | _ => ()
    };
  ignore(Exp.map_term(~f_exp=leaves_scope, exp));
  ignore(
    Types.type_of(~gradual=true, ~at, Lazy.force(Types.builtins), elab),
  );
  found^;
};

let evaluator_limit = 100_000;

/* The evaluator already records each return at a probe, including separate
   calls at the same site. As for the final result, close over the environment
   before asking whether a sample is a value. */
/* A test itself steps to (). Check every Indet against a non-Bool
   return from its body. Each return is also checked as a probe below. */
let bad_test = state =>
  EvaluatorState.get_tests(state)
  |> TestMap.to_list
  |> List.find_map(~f=((_, instances)) => {
       let indets =
         List.filter(instances, ~f=(r: TestMap.instance_report) =>
           Poly.equal(r.status, Indet)
         );
       switch (indets) {
       | [] => None
       | [{ exp: { term: Test(body) | HintedTest(body, _), _ }, _ }, ..._] =>
         let rec probes = (e: Exp.t) =>
           switch (
             Id.Map.find(EvaluatorState.get_probes(state), Exp.rep_id(e)),
             e.term,
           ) {
           | (Some(samples), _) => samples
           | (None, Asc(v, _) | Parens(v) | Projector(_, v)) => probes(v)
           | (None, _) => []
           };
         let samples = probes(body);
         let non_bool =
           List.count(samples, ~f=(s: Sample.t) =>
             switch (s.value.term) {
             | Atom(Bool(_)) => false
             | _ => true
             }
           );
         non_bool == List.length(indets) ? None : Some(body);
       | [r, ..._] => Some(r.exp)
       };
     });

let stuck_sample = (info, state) =>
  EvaluatorState.get_probes(state)
  |> Id.Map.data
  |> List.find_map(
       ~f=
         List.find_map(~f=(sample: Sample.t) => {
           let value = Substitution.in_exp(Builtins.env_init, sample.value);
           /* The argument tuple and vacant slots have probes of their own. */
           Exp.is_deferral(value) ? None : Final.unexplained(info, value);
         }),
     );

let run =
    (~prev, ~max_steps: int, info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t) => {
  let breaks = (what, e, why) =>
    has_known_fault(info_map, exp, elab)
      ? Known_fault
      : Breaks(Printf.sprintf("%s: %s\n%s", what, why, Types.text(e)));
  let typ = Test_Evaluator_Prelude.elaborated_type(info_map, exp);
  let final = (what, v, ok) =>
    switch (Final.unexplained(info_map, v)) {
    | Some(stuck) => breaks(what, stuck, "no reason to stop")
    | None => ok()
    };
  let rec steps = (n, e) =>
    if (n >= max_steps || Test_Evaluator_Prelude.is_larger_than(3000, e)) {
      Safe(n, false);
    } else {
      switch (Test_Evaluator_Prelude.single_step(e)) {
      | None => final("where the stepper ends", e, () => Safe(n, true))
      | Some(next) =>
        switch (not_of_type(next, typ)) {
        | Some(why) => breaks("after a step", next, why)
        | None => steps(n + 1, next)
        }
      };
    };
  switch (not_of_type(~source=info_map, elab, typ)) {
  | Some(why) => (breaks("elaborated", elab, why), IncrEval.empty)
  | None =>
    let eval_info =
      Test_Evaluator_Prelude.eval_info_with_probes(
        {
          all: true,
          own: [],
        },
        exp,
        info_map,
      );
    switch (
      Evaluator.evaluate_and_limit(
        ~prev,
        ~eval_info,
        ~env=Builtins.env_init,
        ~step_limit=evaluator_limit,
        elab,
      )
    ) {
    | StepLimitExceeded => (Too_long, IncrEval.empty)
    | LimitedCompleted((v, state)) =>
      let result =
        final("the result", v, () =>
          switch (
            Option.first_some(
              stuck_sample(info_map, state),
              bad_test(state),
            )
          ) {
          | Some(stuck) => breaks("at a probe", stuck, "no reason to stop")
          | None =>
            switch (not_of_type(v, typ)) {
            | Some(why) => breaks("the result", v, why)
            /* StepperView starts with the library substituted. */
            | None when max_steps == 0 => Safe(0, false)
            | None => steps(0, Substitution.in_exp(Builtins.env_init, elab))
            }
          }
        );
      (result, EvaluatorState.get_incr_eval(state));
    };
  };
};

let judge = (~prev=IncrEval.empty, ~max_steps, exp) => {
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  run(~prev, ~max_steps, info_map, exp, elab);
};

/* What a program applies type functions to */
type applied = {
  at_two_types: bool,
  at_labels: bool,
};
let applied = (elab: Exp.t): applied => {
  let all = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | TypAp(f, t) => all := [(Types.text(f), t), ...all^]
    /* No other form applies one. */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, elab));
  let has_label = (t: Typ.t) =>
    switch (Typ.term_of(t)) {
    | Prod(entries) =>
      List.exists(entries, ~f=entry =>
        Option.is_some(TupleEntry.known_label_name(entry))
      )
    /* No other form has labels of its own. */
    | _ => false
    };
  {
    at_two_types:
      List.exists(all^, ~f=((f, t)) =>
        List.exists(all^, ~f=((f', t')) =>
          String.equal(f, f') && !Typ.fast_equal(t, t')
        )
      ),
    at_labels:
      List.exists(all^, ~f=((_, t)) => Typ.somewhere(has_label, t)),
  };
};

/* A program and edits of it, each of the program as it is drawn */
type case = {
  exp: Exp.t,
  edits: list(ProgramEdits.edit),
};

/* Draw both complete programs and programs with indeterminate parts. */
let gen = (~size=Programs.running.size, ~edits: int, st): case => {
  let options = {
    ...Programs.running,
    shadows: true,
    stuck: Programs.percent(70, st),
    unknowns: Programs.percent(70, st),
    quotations: Programs.percent(50, st),
    size,
  };
  {
    exp: Programs.parse(Programs.gen(options, st)),
    edits:
      List.init(edits, ~f=_ =>
        Programs.percent(75, st)
          ? ProgramEdits.Misplace(QCheck.Gen.int_range(0, 5999, st))
          : ProgramEdits.gen(st)
      ),
  };
};

/* What the law says of a program, which is stepped too, and of its edits. */
let judge_case = (~max_steps, { exp, edits }: case): (judged, list(judged)) => {
  let (original, prev) = judge(~max_steps, exp);
  (
    original,
    List.map(
      edits,
      ~f=edit => {
        let edited = ProgramEdits.apply(edit, exp);
        switch (fst(judge(~prev, ~max_steps=0, edited))) {
        /* The program that is printed is the one before the edit. */
        | Breaks(why) =>
          Breaks(
            Printf.sprintf(
              "with %s, %s\nThe edited program:\n%s",
              ProgramEdits.show(edit),
              why,
              Programs.show(edited),
            ),
          )
        | (Known_fault | Too_long | Safe(_)) as judged => judged
        };
      },
    ),
  );
};

let law = {
  /* Small programs, few steps and few edits, to be quick */
  let (size, edits, max_steps) =
    QuickAndSlow.is_quick_run ? (1, 1, 2) : (4, 2, 40);
  let aim = QuickAndSlow.aim;
  let compared = aim(~minimum=20, "compared");
  let stepped = aim("of them stepped to the end");
  let left_out = aim(~minimum=2, "with a quantifier left out");
  let at_two_types = aim("with a type function at two types");
  let at_labels = aim("with one at a type with labels");
  let no_rules = aim("with a case without rules");
  let tested = aim(~minimum=1, "with a test");
  let with_error = aim("with an error");

  let known_fault = aim("broken by a known fault");
  let too_long = aim("too long");
  let edited = aim(~minimum=50, "edits compared");

  let edited_known_fault = aim("edits broken by a known fault");
  let edited_too_long = aim("edits too long");
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    ~aims=[
      compared,
      stepped,
      left_out,
      at_two_types,
      at_labels,
      no_rules,
      tested,
      with_error,
      known_fault,
      too_long,
      edited,
      edited_known_fault,
      edited_too_long,
    ],
    "Progress and preservation for all programs",
    QCheck.make(
      ~print=({ exp, _ }) => Programs.show(exp),
      ~shrink=
        ({ exp, edits }, yield) =>
          Programs.shrink(exp, exp =>
            yield({
              exp,
              edits,
            })
          ),
      gen(~size, ~edits),
    ),
    ({ exp, _ } as case) => {
      let (judged, judged_edits) = judge_case(~max_steps, case);
      let reach = QuickAndSlow.reach;
      switch (judged) {
      | Breaks(why) => Alcotest.fail(why)
      | Known_fault => reach(known_fault)
      | Too_long =>
        Alcotest.fail("a generated program exceeded the evaluation limit")
      | Safe(_, is_all) =>
        let (info, elab) = StandaloneProgram.statics_and_elab(exp);
        if (errors(info) > 0) {
          reach(with_error);
        };
        let applied = applied(elab);
        List.iter(
          [
            (compared, true),
            (stepped, is_all),
            (left_out, Test_ImplicitQuantificationLaws.inserts(elab)),
            (at_two_types, applied.at_two_types),
            (at_labels, applied.at_labels),
            (no_rules, Programs.has_empty_case(exp)),
            (tested, Programs.has_test(exp)),
          ],
          ~f=((aim, is_reached)) =>
          is_reached ? reach(aim) : ()
        );
      };
      List.iter(judged_edits, ~f=judged =>
        switch (judged) {
        | Breaks(why) => Alcotest.fail(why)

        | Safe(_) => reach(edited)
        | Known_fault => reach(edited_known_fault)
        | Too_long => reach(edited_too_long)
        }
      );
      true;
    },
  );
};

let law_of = src =>
  judge(~max_steps=100, Test_Evaluator_Prelude.parse_exp(src)) |> fst;
let holds_of = src =>
  Alcotest.test_case(src, `Quick, () =>
    switch (law_of(src)) {
    | Safe(_) => ()
    | Breaks(why) => Alcotest.fail(why)
    | Known_fault
    | Too_long => Alcotest.fail("the law says nothing of it")
    }
  );

/* The result of option_bind has an unknown payload type. Its caller can
   use the string as a number, a Bool or a function without a static error. */
let bound_string = {|case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some("s") : Option(String))) | None => |};
let tests = (
  "TypeSafety",
  [
    /* In an ordinary let the matching label binds the field. Unlike the
       module member in Test_Evaluator_Properties, the dot itself is marked. */
    Alcotest.test_case(
      "the mark on a projection after a punning let",
      `Quick,
      () => {
        let exp = Test_Evaluator_Prelude.parse_exp("let a = (a=3) in a.a");
        let (info, elab) = StandaloneProgram.statics_and_elab(exp);
        let body =
          switch (exp.term) {
          | Let(_, _, body) => body
          | _ => Alcotest.fail("expected a let")
          };
        Alcotest.check(
          Alcotest.bool,
          "the dot",
          true,
          List.mem(
            Statics.Map.error_ids(info),
            Exp.rep_id(body),
            ~equal=Id.equal,
          ),
        );
        Alcotest.check(
          Test_Evaluator_Prelude.testable_core_exp,
          "the result",
          Test_Evaluator_Prelude.parse_exp("3 .a"),
          Test_Evaluator_Prelude.evaluate(elab),
        );
      },
    ),
    /* 2955 */
    holds_of(
      "module N = { module M : { let x : Int } = { let x = 1 } } in N.M.x + 1",
    ),
    holds_of("(fun (x : Int, y : Int) -> x + y)(_, 2)(1)"),
    /* A function in a result is done, though its parameter has no value. */
    holds_of("(fun (x : Int) -> x, 1)"),
    /* A `case` without rules is of type `?`, whatever is expected of it. */
    holds_of("fun x : Void -> case x end"),
    holds_of(
      "let g : (Void -> String) -> (Void -> String) = fun f -> fun y -> f(y) in g(fun x : Void -> case x end)",
    ),
    holds_of(
      "(fun f : (Void -> Int) -> fun y : Void -> f(y) + 1)(fun x -> case x end)",
    ),
    /* A punning let is not the known fault with module members. */
    holds_of(
      "let a = (a=1) in " ++ bound_string ++ "0 | Some(y) => y + 1 end",
    ),
    holds_of(bound_string ++ "() | Some(y) => test y end end"),
    holds_of(
      "let _ = "
      ++ bound_string
      ++ "(fun x : Int -> x) | Some(f) => (f : Int -> Int) end in 0",
    ),
    holds_of(
      bound_string
      ++ "(fun (x : Int, y : Int) -> x + y)(_, 1) | Some(f) => f(_, 1) end",
    ),
    holds_of(
      "type T = + A + B(Int) in case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some(A) : Option(T))) | None => (fun (x : Int, y : Int) -> x)(_, 1) | Some(f) => f(_, 1) end",
    ),
    holds_of("option_bind((Some(0) : Option(Int)), Some@<Bool>)"),
    holds_of(
      "let x : Option(Float) = option_bind((Some(2) : Option(Int)), fun f : Int -> (None : Option(Int))) in x",
    ),
    Test_Evaluator_Prelude.known_fault(
      "a signature narrows an annotation of unknown type", () =>
      switch (
        law_of("module M : { let x : Int } = { let x : ? = true } in M.x")
      ) {
      | Known_fault => false
      | Breaks(why) => Alcotest.fail(why)
      | Safe(_)
      | Too_long => true
      }
    ),
    /* It takes any argument then. Repaired by the new modules. */
    Test_Evaluator_Prelude.known_fault(
      "a parameter's type is unknown outside of the module that has it",
      () => {
        let (info_map, _) =
          Test_Evaluator_Prelude.parse_exp(
            "(module M = { type T = Int } in fun x : M.T -> x + 1)(true)",
          )
          |> StandaloneProgram.statics_and_elab;
        errors(info_map) > 0;
      },
    ),
    /* The annotation is left out when the program runs, so nothing stops a value
       that is not of its type. Repaired by the new modules. */
    Test_Evaluator_Prelude.known_fault(
      "a member's annotation beside a value of unknown type", () =>
      String.equal(
        {|"s":Int + 1|},
        Types.text(
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|module M = { let x : Int = ("s" : ?) } in M.x + 1|},
          ),
        ),
      )
    ),
    holds_of("let f = string_length in (f, 1)"),
    holds_of("let f = range in (f, 1)"),
    holds_of("range(1, _)"),
    holds_of("(map : ([Int], (Int -> Int)) -> [Int])"),
    holds_of("let f : poly ? -> Int = typfun (a, b) -> 1 in f@<Int>"),
    holds_of("module M : { ?; let x : Int } = { let x = 1 } in M"),
    holds_of("of_alfa_exp ? + 1 end"),
    holds_of("let a = (a=3) in a.a"),
    holds_of("(?, 1 / 0, 2 ** (-1), true + 1, nope)"),
    holds_of({|int_of_string("a")|}),
    holds_of("let 1 = 2 in 3"),
    holds_of("case true | false => 1 end"),
    holds_of("if ? then 1 + 1 else 2 + 2"),
    holds_of("(true : ?) + 1"),
    holds_of("[1,true]"),
    holds_of("(a=1,a=true).a"),
    holds_of("((fun x : Int -> x) : ?) : Bool -> String"),
    holds_of({|string_sub("abc", 5, 9)|}),
    holds_of("let x : (a=Int) = true in x"),
    holds_of("forall x -> true"),
    holds_of("test ? end"),
    holds_of("test 1 end"),
    holds_of("let x = 1 in option_bind(None, fun x : Int -> Some(x))"),
    holds_of("((fun (x : Int, y : String) -> y) : ?)(_,42)(0)"),
    holds_of("(?, true + 1, 2 + 3, (3 : Int))"),
    holds_of("let _ = (?, true + 1, 2 + 3, (3 : Int)) in ()"),
    holds_of("let (x,y) = (true : ?) in x"),
    holds_of("((fun x -> x) : ?) : Int -> Int"),
    holds_of("option_bind(?, fun x : Int -> Some(x))"),
    holds_of("?(_,1)"),
    holds_of("(_=false):(?=Bool)"),
    holds_of("case true | None => 1 | Some(x) => 0 end"),
    holds_of(
      "fun (x : Int) -> option_bind((Some(x) : Option(Int)), Some@<Int>)",
    ),
    holds_of(
      {|let $e = of_alfa_exp 1 end in fun (y : Int) -> (string_length("a"), of_alfa_exp $e + 2 end)|},
    ),
    ...law,
  ],
);
