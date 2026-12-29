open Alcotest;
open Language;
open Util;
open Test_StepperBase;

/* Use the saved exercise, including the instructor's actual definitions. */
let reverse_reverse = () => {
  let term = z => Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  List.find_map(
    Web.ExerciseSettings_base.exercises,
    ~f=
      fun
      | Web.Exercise.Theorem(s)
          when String.equal(s.module_name, "Ex_ReverseReverse") =>
        Some((term(s.prelude), term(s.theorem)))
      | _ => None,
  )
  |> Option.value_exn(~message="Reverse! Reverse! is missing");
};

/* Enter a theorem just as Theorems.Update does, including the variables
   bound by forall. */
let enter_goal = (whole, source, ~is_goal) => {
  let (info, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), whole);
  check(int, source, 0, Id.Map.count(info, ~f=Info.is_error));
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  let (id, _, env, goal) =
    List.find_exn(EvaluatorState.get_theorems(state), ~f=((id, name, _, _)) =>
      is_goal(id, name)
    );
  let rule =
    ProofRule.exp_to_rule(Substitution.in_exp(Environment.empty, goal));
  let ctx = Statics.Map.ctx_of(id, info) |> Option.value_exn;
  let ctx =
    List.fold_left(~f=Ctx.extend, ~init=ctx, List.rev(rule.bindings));
  (
    info,
    SemanticCtx.of_ctx_and_env(ctx, env),
    ProofRule.conclusion_exp(rule),
  );
};

/* A learner can also write a rev_rev. */
let enter = ((prelude, theorem), source) => {
  let (_, whole) =
    Web.TheoremExerciseMode.stitch(
      ~prelude,
      ~lemmas=AtOnce.exp(source),
      ~theorem,
    );
  enter_goal(whole, source, ~is_goal=(id, _) =>
    Id.equal(id, Exp.rep_id(theorem))
  );
};

let step = ((_, sem, goal), kind) =>
  StepperBase.Stepper.calculate(
    ~settings=NewValue(CoreSettings.on),
    ~exp=NewValue(goal),
    ~ctx=NewValue(sem),
    ~ana=NewValue(Typ.fresh_atom(Bool)),
    mk_test_step(~step_kind=kind, ()),
  );

let offers = ((info, sem, _), name, at) => {
  let box =
    Web.AxiomsBox.Update.calculate(
      ~info_map=NewValue(info),
      ~ctx=NewValue(sem),
      ~selected_exp=NewValue(Some(at)),
      Web.AxiomsBox.Model.init,
    );
  Calc.get_saved([], box.filtered_rewrites)
  |> List.exists(~f=(a: Web.AssumptionBox.Model.t) =>
       String.equal(a.ctx_entry.name, name) && !a.ctx_entry.is_captured
     );
};

let rewrite = (proof, name, at) => {
  check(bool, "offered " ++ name, true, offers(proof, name, at));
  let (_, result, _) =
    step(proof, StepKindHelpers.mk_axiom_step(~name, ~equality=name, at));
  Calc.get_value(result);
};

let lhs = e => fst(Test_ProofCtx.sides(e));
let argument = e =>
  switch (DHExp.strip_ascriptions(e).term) {
  | Ap(_, _, a) => a
  | _ => fail("expected an application of rev")
  };

let lemmas = {|
theorem unfold_rev = forall xs : [Int] -> rev(xs) == (case xs | [] => [] | h :: t => snoc(rev(t), h) end) in
theorem rev_nil = rev([]) == [] in ?
|};

let unfold = ((_, _, goal) as proof) => {
  let unfolded = rewrite(proof, "unfold_rev", lhs(goal));
  switch (DHExp.strip_ascriptions(lhs(unfolded)).term) {
  | Match(scrut, _) =>
    check(
      bool,
      "case on rev(xs)",
      true,
      Equality.semantic.exp(scrut, argument(lhs(goal))),
    )
  | _ => fail("unfold_rev did not expose the case")
  };
};

let base_case = ((info, _, _) as proof) => {
  open InductionCaseHelpers;
  let (model, _, _) =
    step(
      proof,
      mk_induction_with_cases(
        ~scrut_str="xs",
        ~cases=[
          mk_case(~pattern_str="[]", ()),
          mk_case(~pattern_str="hd::tl", ()),
        ],
      ),
    );
  switch (model.step_kind) {
  | InductionStep({ cases: [nil, cons], is_exhaustive, _ }) =>
    check(bool, "exhaustive", true, Calc.get_saved(false, is_exhaustive));
    check(
      int,
      "case equation and induction hypothesis",
      2,
      List.length(Calc.get_saved([], cons.hypotheses)),
    );
    let exp = Calc.get_saved_exc(~print="base case", nil.inner_exp);
    let ctx = Calc.get_saved_exc(~print="context", nil.inner_ctx);
    let result = rewrite((info, ctx, exp), "rev_nil", argument(lhs(exp)));
    switch (DHExp.strip_ascriptions(argument(lhs(result))).term) {
    | ListLit(([], _)) => ()
    | _ => fail("rev_nil did not turn rev(rev([])) into rev([])")
    };
  | _ => fail("expected two induction cases")
  };
};

let same_goal = (exercise, sources) => {
  let (_, _, expected) = enter(exercise, "?");
  List.iter(
    sources,
    ~f=source => {
      let (_, _, goal) = enter(exercise, source);
      check(
        bool,
        "instructor's goal after " ++ source,
        true,
        Equality.semantic.exp(expected, goal),
      );
    },
  );
};

/* Whatever the learner defines, the goal reads what the instructor wrote.
   Names repeat in both cells, and definitions read earlier ones. A module can
   have the name of a constructor or of a type, and types read its members. */
let goal_reads_the_prelude = {
  let define = (name, def, body) =>
    Printf.sprintf("%s = %s in %s", name, def, body);
  let gen = {
    open QCheck.Gen;
    let name = oneof_list(["a", "b", "c"]);
    let def =
      oneof([
        map(Int.to_string, int_range(1, 9)),
        map2(Printf.sprintf("%s + %d"), name, int_range(1, 9)),
        map2(Printf.sprintf("(fun z -> z + %s)(%s)"), name, name),
        map2(
          (x, y) => define("let " ++ x, "5", x ++ " + " ++ y),
          name,
          name,
        ),
      ]);
    let types =
      oneof_list([
        "+ A",
        "+ A(Int) + B",
        "T",
        "U",
        "Int",
        "String",
        "m.T",
        "M.T",
        "M.S",
      ]);
    let of_types =
      map2(
        Printf.sprintf("{ type T = %s; type S = + A(%s) + C }"),
        types,
        types,
      );
    let definition =
      oneof_weighted([
        (3, pair(map(x => "let " ++ x, name), def)),
        (
          1,
          pair(
            oneof_list(["module A", "module B"]),
            map(Printf.sprintf("{ let n = %s }"), def),
          ),
        ),
        (1, pair(oneof_list(["let m", "module m", "module M"]), of_types)),
        (
          1,
          pair(
            oneof_list(["let f", "let g"]),
            map(Printf.sprintf("fun (x : %s) -> x"), types),
          ),
        ),
        (
          1,
          pair(oneof_list(["type T", "type U", "type m", "type M"]), types),
        ),
      ]);
    let cell = sizes => list_size(sizes, definition);
    pair(cell(int_range(1, 6)), cell(int_range(1, 3)));
  };
  let text = definitions =>
    List.fold_right(definitions, ~init="()", ~f=((x, def), body) =>
      define(x, def, body)
    );
  let prelude = definitions =>
    text([
      ("let a", "1"),
      ("let b", "2"),
      ("let c", "3"),
      ("type U", "Bool"),
      ("type T", "+ A + B"),
      ("let m", "{ type T = Int; type S = + A + C }"),
      ("module M", "{ type T = Bool; type S = + B + C }"),
      ("let f", "fun (x : m.T) -> x"),
      ("let g", "fun (x : M.T) -> x"),
      ...definitions,
    ]);
  let goal =
    AtOnce.exp(
      "(a, b, c, A, B, (C : m.S), (C : M.S), f(?), g(?), (? : T), (? : U), (? : m.T), (? : M.T))",
    );
  let changed = QuickAndSlow.aim("learners who change what a name means");
  QuickAndSlow.law(
    ~quick=40,
    ~count=1000,
    ~aims=[changed],
    "the goal reads the instructor's definitions",
    QCheck.make(
      ~print=
        ((ours, theirs)) => prelude(ours) ++ "\nlearner: " ++ text(theirs),
      gen,
    ),
    ((ours, theirs)) => {
      let result = whole => {
        let (info, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), whole);
        let (value, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
        QCheck_Util.show_core_exp(value)
        ++ " : "
        ++ Typ.pretty_print(
             Test_Evaluator_Prelude.elaborated_type(info, whole),
           );
      };
      let after = lemmas =>
        Web.TheoremExerciseMode.stitch(
          ~prelude=AtOnce.exp(prelude(ours)),
          ~lemmas=AtOnce.exp(lemmas),
          ~theorem=goal,
        );
      let expected = result(snd(after("()")));
      let (scratch, whole) = after(text(theirs));
      let unprotected = Web.EditorUtil.append_exp(scratch, goal);
      if (!String.equal(result(unprotected), expected)) {
        QuickAndSlow.reach(changed);
      };
      String.equal(result(whole), expected)
      || QCheck.Test.fail_reportf("%s, not %s", result(whole), expected);
    },
  );
};

let tests = (
  "TheoremExercise",
  goal_reads_the_prelude
  @ [
    test_case(
      "Reverse! Reverse! uses unfold_rev and rev_nil",
      `Quick,
      () => {
        let proof = enter(reverse_reverse(), lemmas);
        unfold(proof);
        base_case(proof);
      },
    ),
    test_case(
      "a fact is cited with the types it was applied to",
      `Quick,
      () => {
        let at_goal = source =>
          enter_goal(AtOnce.exp(source), source, ~is_goal=(_, name) =>
            String.equal(name, "g")
          );
        List.iter(
          [
            {|(typfun a ->
  theorem t = (None@<a> == None@<a>) == true in
  theorem g = (None@<Int> == None@<Int>) == true in
  ())@<Int>|},
            /* Two calls, each with its own t. */
            {|let f = typfun a ->
  theorem t = (None@<a> == None@<a>) == true in
  fun (u : Bool) ->
    if u then (theorem g = (None@<Int> == None@<Int>) == true in ()) else () in
let h = f@<Int> in
let k = f@<Bool> in
k(false); h(true)|},
          ],
          ~f=source => {
            let (_, _, goal) as proof = at_goal(source);
            check(
              string,
              source,
              "true == true",
              rewrite(proof, "t", lhs(goal)) |> QCheck_Util.show_core_exp,
            );
          },
        );
        let (_, _, goal) as proof =
          at_goal(
            {|(typfun a ->
  theorem t = forall (x : a) -> x == (fun (z : a) -> z)(x) in
  theorem g = true == false in
  ())@<Int>|},
          );
        check(
          bool,
          "a rule for Int is not offered for a Bool",
          false,
          offers(proof, "t", lhs(goal)),
        );
      },
    ),
    test_case("only the instructor can set the goal", `Quick, () =>
      same_goal(
        reverse_reverse(),
        [
          "let rev = 0 in ?",
          "let rev = fun xs -> [] in ?",
          "let rev(xs) = [] in ?",
          "let (rev : Bool) = false in ?",
          "let (n, rev) = (1, false) in ?",
          "module rev = { let n = 1 } in ?",
          "module rev = { type T = Int } in let rev = 1 in ?",
          "type rev = Bool in ?",
          "theorem rev_rev = false in ?",
          "let snoc = 0 in let rev = 1 in ?",
        ],
      )
    ),
    test_case(
      "the learner can still use an untouched definition",
      `Quick,
      () => {
        let exercise = reverse_reverse();
        List.iter(
          [
            "let snoc = 0 in ?",
            "type rev = Bool in ?",
            "theorem rev = true in ?",
            "let f = fun rev -> rev in ?",
            "let f(rev) = rev in ?",
            "let n = (let rev = 2 in rev) in ?",
          ],
          ~f=source =>
          base_case(
            enter(exercise, "theorem rev_nil = rev([]) == [] in " ++ source),
          )
        );
      },
    ),
    test_case(
      "restoring rev leaves a lemma about snoc available",
      `Quick,
      () => {
        let (prelude, _) = reverse_reverse();
        let goal = AtOnce.exp("theorem g = snoc([],1) == [1] in ()");
        let (_, _, exp) as proof =
          enter(
            (prelude, goal),
            "theorem snoc_nil = snoc([],1) == [1] in let rev = 0 in ?",
          );
        let result = rewrite(proof, "snoc_nil", lhs(exp));
        let (l, r) = Test_ProofCtx.sides(result);
        check(
          bool,
          "snoc_nil rewrites the goal",
          true,
          Equality.semantic.exp(l, r),
        );
      },
    ),
    test_case(
      "restoring one name leaves a lemma about another available",
      `Quick,
      () => {
        let prelude =
          AtOnce.exp(
            "let x = 1 in let x = 2 in let f = fun (n : Int) -> n in let y = 0 in ?",
          );
        let goal =
          AtOnce.exp("theorem g = forall n : Int -> f(n) == n in ()");
        let (_, _, exp) as proof =
          enter(
            (prelude, goal),
            "theorem h = forall n : Int -> f(n) == n in let y = 1 in ?",
          );
        ignore(rewrite(proof, "h", lhs(exp)));
      },
    ),
    test_case("a type declared by the instructor is protected too", `Quick, () =>
      same_goal(
        (
          AtOnce.exp("type T = Int in ?"),
          AtOnce.exp("theorem g = (1 : T) == 1 in ()"),
        ),
        ["type T = Bool in ?", "module T = {type X = Int} in ?"],
      )
    ),
    test_case("the instructor's constructors are protected too", `Quick, () =>
      List.iter(
        [
          (
            "type T = + A(Int) in ?",
            "theorem g = A(1) == A(1) in ()",
            [
              "type U = + A(Bool) in ?",
              "type U = + B + A(Bool) in ?",
              "type U(a) = + A(a) in ?",
              "type S = + A(Bool) in type U = S in ?",
              "type T = Int in ?",
            ],
          ),
          (
            "type S = + A(Int) in type T = S in type U = + A(Bool) in ?",
            "theorem g = A(true) == A(true) in ()",
            ["type T = Int in ?", "type V = T in ?", "type V = + A in ?"],
          ),
          (
            "type S = + A(Int) in type T = S in ?",
            "theorem g = A(1) == A(1) in ()",
            ["module A = { let n = 0 } in ?"],
          ),
          (
            "module A = { let n = 1 } in ?",
            "theorem g = A.n == 1 in ()",
            ["type U = + A in ?", "type S = + A in type U = S in ?"],
          ),
        ],
        ~f=((prelude, goal, sources)) =>
        same_goal((AtOnce.exp(prelude), AtOnce.exp(goal)), sources)
      )
    ),
    test_case(
      "a definition is put back with the names it was written under",
      `Quick,
      () =>
      List.iter(
        [
          (
            "let a = 1 in let f = fun x -> x + a in let a = true in ?",
            "theorem g = f(1) == 2 in ()",
            ["let f = 0 in ?", "let a = 0 in ?", "let (f, a) = (0, 0) in ?"],
          ),
          (
            "type T = Int in let f = fun x : T -> x in type T = Bool in ?",
            "theorem g = (f(1), true : T) == (1, true) in ()",
            ["let f = 0 in ?", "type T = String in ?"],
          ),
          (
            "let m = {type T = Int} in let f = fun (x : m.T) -> x in let m = {type T = Bool} in ?",
            "theorem g = (f(1), true : m.T) == (1, true) in ()",
            [
              "let f = 0 in ?",
              "let m = 0 in ?",
              "type m = String in ?",
              "module m = {type T = Int} in ?",
            ],
          ),
          (
            "module M = {type T = Int} in let f = fun (x : M.T) -> x in module M = {type T = Bool} in ?",
            "theorem g = (f(1), true : M.T) == (1, true) in ()",
            [
              "let f = 0 in ?",
              "type M = String in ?",
              "module M = {type T = Int} in ?",
            ],
          ),
          (
            "type m = Int in let f = fun (x : m) -> x in type m = Bool in ?",
            "theorem g = (f(1), true : m) == (1, true) in ()",
            ["let f = 0 in ?", "let m = {type T = Int} in ?"],
          ),
        ],
        ~f=((prelude, goal, sources)) =>
        same_goal((AtOnce.exp(prelude), AtOnce.exp(goal)), sources)
      )
    ),
  ],
);
