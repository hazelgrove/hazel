open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Step to a value as the stepper panel does: every step on offer is saved as
   its term and that term's index among the program's equal terms, and has to
   be found again from those, before the first one is taken. */
let step_to_value = (~step_limit=1000, src: string): Exp.t => {
  let settings = CoreSettings.on;
  let env = Builtins.env_init;
  let reload = (exp, step: EvaluatorStep.step): EvaluatorStep.step => {
    let id = EvaluatorStep.get_step_id(step);
    switch (EvaluatorStep.(refresh_step(~settings, exp, env, persist(step)))) {
    | Some((_, step')) when Id.equal(EvaluatorStep.get_step_id(step'), id) => step'
    | Some(_) => failf("a saved step came back as another one: %s", src)
    | None => failf("a saved step was not found again: %s", src)
    };
  };
  let rec go = (n, exp) => {
    let steps =
      switch (EvaluatorStep.get_status(~settings, exp, env)) {
      | AutoStep(step) => [step]
      | AvailableSteps(steps) => steps
      };
    switch (List.map(~f=reload(exp), steps)) {
    | [] => exp
    | _ when n == 0 => failf("no value within the step limit: %s", src)
    | [step, ..._] =>
      switch (EvaluatorStep.take_step(step)) {
      | Some(exp) => go(n - 1, exp)
      | None => failf("a step on offer could not be taken: %s", src)
      }
    };
  };
  go(step_limit, elaborate(parse_exp(src)));
};

let steps_to_value = (name, src) =>
  test_case(name, `Quick, () =>
    check(
      testable(
        Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
        Equality.ignoring_ascriptions.exp,
      ),
      "the stepper and the evaluator reach the same value",
      parse_and_evaluate(src),
      step_to_value(src),
    )
  );

/* Every form of parameterized type, and a recursive polymorphic map. */
let demo = {|# Parameterized types: one of each new form #

# A type with one parameter, and one that is recursive #
type Box(a) = (a, a) in
type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in

# Two parameters; _ leaves one to be supplied later #
type Result(err, ok) = + Error(err) + Ok(ok) in
type Checked = Result(String, _) in

# abs is a type function; type T(a) = ... is short for it #
type Pred = abs a -> a -> Bool in

# poly is the type of a typfun: insert works for every type a #
let insert : poly a -> ((a, a) -> Bool, a, Tree(a)) -> Tree(a) =
  typfun a -> fun (less, x, t) ->
    case t
    | Leaf => Node(Leaf, x, Leaf)
    | Node(l, y, r) =>
      if less(x, y) then Node(insert@<a>(less, x, l), y, r)
      else Node(l, y, insert@<a>(less, x, r))
    end in

# Two type variables, supplied together: map_tree@<a, b> #
let map_tree : poly a, b -> (a -> b, Tree(a)) -> Tree(b) =
  typfun a, b -> fun (f, t) ->
    case t
    | Leaf => Leaf
    | Node(l, x, r) => Node(map_tree@<a, b>(f, l), f(x), map_tree@<a, b>(f, r))
    end in

# A module can export a parameterized type #
module Stack = {
  type T(a) = + Empty + Push(a, T(a));
  let top : poly a -> T(a) -> Option(a) = typfun a -> fun s ->
    case s | Empty => None | Push(x, _) => Some(x) end
} in

let less = fun (x : Int, y : Int) -> x < y in
let t = insert@<Int>(less, 1, insert@<Int>(less, 3, insert@<Int>(less, 2, Leaf))) in
let positive : Pred(Int) = fun n -> n > 0 in
let checked : Checked(Box(Int)) = if positive(4) then Ok((4, 5)) else Error("no") in
let s : Stack.T(String) = Push("top", Push("bottom", Empty)) in

test Stack.top@<String>(s) == Some@<String>("top") end;
test checked == Ok((4, 5)) end;
map_tree@<Int, String>(string_of_int, t)|};

let tests = (
  "Evaluator.Stepper",
  [
    test_case(
      "Simple arithmetic",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let result =
          full_small_step_reduction(
            bin_op(Float(Plus), float(1.), float(2.)),
          );

        Alcotest.check(
          step_limited,
          "1. +. 2. = 3.",
          LimitedCompleted((float(3.), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case(
      "Simple arithmetic with unboxing",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let result =
          full_small_step_reduction(
            ap(
              Forward,
              fn(
                Pat.var("x"),
                bin_op(Int(Plus), var("x"), int(1)),
                None,
                None,
              ),
              int(5),
            ),
          );

        Alcotest.check(
          step_limited,
          "(fun x -> x + 1)(5)",
          LimitedCompleted((int(6), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x",
        Some(
          parse_exp({|let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x|}),
        ),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
    /* Regression: `{ let y = 1; let y = y }` lowers to
       `let y = 1 in let y = y in …`; small-step substitution must not
       capture the inner definition's `y` (found by the confluence
       property test). */
    test_case(
      "Stepper: module item rebinds same name",
      `Quick,
      () => {
        let prog = {|{ let y = 1; let y = y }|};
        let elaborated = elaborate(parse_exp(prog));
        let bigstep =
          Evaluator.evaluate_and_limit(
            ~env=Builtins.env_init,
            ~step_limit=1000,
            elaborated,
          );
        let smallstep =
          full_small_step_reduction(~step_limit=1000, elaborated);
        switch (bigstep, smallstep) {
        | (
            LimitedCompleted((bigstep_exp, _)),
            LimitedCompleted((smallstep_exp, _)),
          ) =>
          check(
            dhexp_typ,
            "small-step result matches big-step result",
            bigstep_exp,
            smallstep_exp,
          )
        /* A step limit on either side leaves no pair of results to compare. */
        | (StepLimitExceeded, _)
        | (_, StepLimitExceeded) =>
          Alcotest.fail("evaluation hit step limit")
        };
      },
    ),
    /* The same program without the module wrapper. */
    test_case(
      "Stepper: nested let rebinds same name (no module)",
      `Quick,
      () => {
        let prog = {|let y = 1 in let y = y in y|};
        let elaborated = elaborate(parse_exp(prog));
        let bigstep =
          Evaluator.evaluate_and_limit(
            ~env=Builtins.env_init,
            ~step_limit=1000,
            elaborated,
          );
        let smallstep =
          full_small_step_reduction(~step_limit=1000, elaborated);
        switch (bigstep, smallstep) {
        | (
            LimitedCompleted((bigstep_exp, _)),
            LimitedCompleted((smallstep_exp, _)),
          ) =>
          check(
            dhexp_typ,
            "small-step result matches big-step result",
            bigstep_exp,
            smallstep_exp,
          )
        /* A step limit on either side leaves no pair of results to compare. */
        | (StepLimitExceeded, _)
        | (_, StepLimitExceeded) =>
          Alcotest.fail("evaluation hit step limit")
        };
      },
    ),
    steps_to_value(
      "Stepper: a polymorphic constructor from its expected type",
      "let e : poly a -> Option(a) = typfun a -> None in e@<Int>",
    ),
    steps_to_value(
      "Stepper: map on Option",
      {|let map : poly a, b -> (a -> b, Option(a)) -> Option(b) =
  typfun a, b -> fun (f, o) ->
    case o
    | None => None
    | Some(x) => Some(f(x))
    end in
map@<Int, String>(string_of_int, Some(3))|},
    ),
    steps_to_value(
      "Stepper: a polymorphic function inside another",
      {|let id : poly a -> a -> a = typfun a -> fun x -> x in
let twice : poly b -> b -> b = typfun b -> fun y -> id@<b>(id@<b>(y)) in
twice@<Int>(3)|},
    ),
    steps_to_value("Stepper: a program with each parameterized form", demo),
    steps_to_value(
      "Stepper: an implicit typfun around a module's constructors",
      {|module M = { type Opt(b) = + Non + Som(b); type IntOpt = Opt(Int) } in
type T = M.IntOpt in
let f : (a, T) -> M.Opt(a) = fun (x, t) -> case t | Non => Non | Som(_) => Som(x) end in
(f@<Bool>(true, Som(3)), f@<String>("s", Non))|},
    ),
    steps_to_value(
      "Stepper: a recursive family at an implicit element type",
      {|type Tree(b) = + Leaf + Node(Tree(b), b, Tree(b)) in
let mirror : Tree(a) -> Tree(a) = fun t ->
  case t
  | Leaf => Leaf
  | Node(l, x, r) => Node(mirror@<a>(r), x, mirror@<a>(l))
  end in
mirror@<Int>(Node(Leaf, 1, Node(Leaf, 2, Leaf)))|},
    ),
    steps_to_value(
      "Stepper: a signature's recursive member under an implicit typfun",
      {|let m : { type L(b) = + Nil + Cons(b, L(b)); let two : a -> L(a) } =
  { let two = fun x -> Cons(x, Cons(x, Nil)) } in
(m@<Int>).two(4)|},
    ),
  ],
);
