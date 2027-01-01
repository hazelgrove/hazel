open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Poly;

/**
 * Tests for probe sample call_stack behavior.
 *
 * The call_stack of a probe sample represents the active function calls
 * at the time the probed expression was evaluated. This affects how samples
 * are filtered and displayed in the UI's "single" mode.
 *
 * Key behaviors:
 * - Top-level expressions should have empty call_stacks
 * - Expressions inside a function body should have the function's app_id in call_stack
 * - A probed function application should have the same call_stack as before entering the function
 */

/* Show call stack for debugging */
let show_call_stack = (cs: CallStack.t): string =>
  "["
  ++ String.concat(
       ~sep=", ",
       List.map(~f=(f: CallStack.frame) => Id.str3(f.id), cs),
     )
  ++ "]";

let call_stack_testable =
  testable(Fmt.using(show_call_stack, Fmt.string), CallStack.equal);

/* Test that multiple top-level probed applications have the same (empty) call_stack.
 * This is the bug: if they have different call_stacks (containing their own app_ids),
 * then clicking on one hides the other in "single" mode. */
let top_level_apps_tests = [
  test_case(
    "Top-level probed applications should have same call_stack",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let f = fun x -> x + 1
in ^^probe(f(1)); ^^probe(f(2))|},
        );
      switch (samples) {
      | [s1, s2] =>
        check(
          call_stack_testable,
          "Both applications should have same call_stack",
          s1.call_stack,
          s2.call_stack,
        )
      | _ =>
        fail(
          "Expected exactly 2 samples, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
  test_case(
    "Top-level probed application should have empty call_stack",
    `Quick,
    () => {
      let samples = get_all_samples({|let f = fun x -> x in ^^probe(f(42))|});
      switch (samples) {
      | [s] =>
        check(
          call_stack_testable,
          "Top-level app should have empty call_stack",
          [],
          s.call_stack,
        )
      | _ =>
        fail(
          "Expected exactly 1 sample, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
  test_case(
    "Multiple top-level apps should all have empty call_stacks",
    `Quick,
    () => {
      /* This is the temperature conversion example from the bug report */
      let samples =
        get_all_samples(
          {|let celsius = fun farenheit ->
  (farenheit -. 32.) *. 5. /. 9.
in ^^probe(celsius(72.)); ^^probe(celsius(100.))|},
        );
      switch (samples) {
      | [s1, s2] =>
        check(
          call_stack_testable,
          "First app should have empty call_stack",
          [],
          s1.call_stack,
        );
        check(
          call_stack_testable,
          "Second app should have empty call_stack",
          [],
          s2.call_stack,
        );
      | _ =>
        fail(
          "Expected exactly 2 samples, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
];

/* Test that probes inside function bodies correctly have the app_id in call_stack */
let inside_function_tests = [
  test_case(
    "Probe inside function body has app_id in call_stack",
    `Quick,
    () => {
      let samples =
        get_all_samples({|let f = fun x -> ^^probe(x + 1)
in f(5)|});
      switch (samples) {
      | [s] =>
        check(
          bool,
          "Inner probe should have non-empty call_stack",
          true,
          !List.is_empty(s.call_stack),
        )
      | _ =>
        fail(
          "Expected exactly 1 sample, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
  test_case(
    "The call_stack names the functions called on the way to a probe",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let f = fun x -> ^^probe(x) in
let g = fun n -> if n == 0 then f(n) else g(n - 1) in
g(1)|},
        );
      check(
        list(list(option(string))),
        "innermost first, a recursive function with a +",
        [[Some("f"), Some("g+"), Some("g+")]],
        List.map(samples, ~f=s =>
          List.map(s.call_stack, ~f=(frame: CallStack.frame) => frame.name)
        ),
      );
    },
  ),
  test_case(
    "Different calls to same function have different call_stacks",
    `Quick,
    () => {
      let samples =
        get_all_samples({|let f = fun x -> ^^probe(x)
in f(1); f(2)|});
      switch (samples) {
      | [s1, s2] =>
        check(
          bool,
          "Both probes should have non-empty call_stacks",
          true,
          !List.is_empty(s1.call_stack) && !List.is_empty(s2.call_stack),
        );
        /* They should have DIFFERENT call_stacks (different app_ids) */
        check(
          bool,
          "Different calls should have different call_stacks",
          true,
          s1.call_stack != s2.call_stack,
        );
      | _ =>
        fail(
          "Expected exactly 2 samples, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
];

/* Test the relationship between probed app and probe inside function body */
let app_vs_body_tests = [
  test_case(
    "Probed app and probe inside function have correct relationship",
    `Quick,
    () => {
      /* The probe on the app should have empty call_stack (top-level).
       * The probe inside the function should have the app_id in call_stack.
       * The inner probe's call_stack should be the app's call_stack + app_id. */
      let samples =
        get_all_samples({|let f = fun x -> ^^probe(x)
in ^^probe(f(5))|});
      switch (samples) {
      | [s1, s2] =>
        /* One sample should be from the app probe (empty call_stack),
         * one from inside the function (non-empty call_stack) */
        let (app_sample, inner_sample) =
          if (List.is_empty(s1.call_stack)) {
            (s1, s2);
          } else {
            (s2, s1);
          };
        check(
          call_stack_testable,
          "App probe should have empty call_stack",
          [],
          app_sample.call_stack,
        );
        check(
          int,
          "Inner probe should have one app_id in call_stack",
          1,
          List.length(inner_sample.call_stack),
        );
      | _ =>
        fail(
          "Expected exactly 2 samples, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
];

/* Test that functions defined in modules have correct call_stack behavior */
let module_function_tests = [
  test_case(
    "Function from module has app_id in call_stack",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let m = { let f = fun x -> ^^probe(x + 1) }
in m.f(5)|},
        );
      switch (samples) {
      | [s] =>
        check(
          bool,
          "Probe inside module function should have non-empty call_stack",
          true,
          !List.is_empty(s.call_stack),
        )
      | _ =>
        fail(
          "Expected exactly 1 sample, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
  test_case(
    "Module keyword function has app_id in call_stack",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|module m = { let f = fun x -> ^^probe(x * 2) }
in m.f(3)|},
        );
      switch (samples) {
      | [s] =>
        check(
          bool,
          "Probe inside module keyword function should have non-empty call_stack",
          true,
          !List.is_empty(s.call_stack),
        )
      | _ =>
        fail(
          "Expected exactly 1 sample, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
  test_case(
    "Multiple calls to module function have different call_stacks",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let m = { let f = fun x -> ^^probe(x) }
in m.f(1); m.f(2)|},
        );
      switch (samples) {
      | [s1, s2] =>
        check(
          bool,
          "Both should have non-empty call_stacks",
          true,
          !List.is_empty(s1.call_stack) && !List.is_empty(s2.call_stack),
        );
        check(
          bool,
          "Different calls should have different call_stacks",
          true,
          s1.call_stack != s2.call_stack,
        );
      | _ =>
        fail(
          "Expected exactly 2 samples, got "
          ++ Int.to_string(List.length(samples)),
        )
      };
    },
  ),
];

/* The dynamic fn_def_id carried on a call sample's frame is what drives
 * step-into for higher-order and partial-application calls (where the static
 * binding site is only a parameter). These tests pin down which calls record
 * a navigable fn_def_id. */
let frame_fn_def_id = (s: Sample.t): option(Id.t) =>
  Option.bind(s.frame, ~f=(f: CallStack.frame) => f.fn_def_id);

let single_sample = (label, code): Sample.t => {
  let samples = get_all_samples(code);
  switch (samples) {
  | [s] => s
  | _ =>
    fail(
      label
      ++ ": expected exactly 1 sample, got "
      ++ string_of_int(List.length(samples)),
    )
  };
};

let step_into_frame_tests = [
  test_case(
    "Deferred call (incl. through a type-annotated HOF / cast) resolves fn_def_id to a Fun",
    `Quick,
    () => {
      let term_kind = (info_map, id): string =>
        switch (Statics.Map.lookup(id, info_map)) {
        | None => "NOT_IN_MAP"
        | Some(Info.InfoExp({ user_term: { term, _ }, _ })) =>
          switch (term) {
          | Fun(_) => "Fun"
          | TypFun(_) => "TypFun"
          | Parens(_) => "Parens"
          | Var(_) => "Var"
          | Ap(_) => "Ap"
          | DeferredAp(_) => "DeferredAp"
          | _ => "OtherExp"
          }
        | Some(_) => "NonExpInfo"
        };
      let check_resolves = (label, code) => {
        let (_term, elaborated, info_map, targets) = parse_with_probes(code);
        let (_, state) =
          Evaluator.evaluate(
            ~eval_info=EvalInfo.of_targets(targets),
            ~env=Builtins.env_init,
            elaborated,
          );
        let samples =
          EvaluatorState.get_probes(state)
          |> Id.Map.to_alist
          |> List.concat_map(~f=snd);
        let dump =
          List.map(
            ~f=
              (s: Sample.t) =>
                switch (frame_fn_def_id(s)) {
                | None => "noFnDef"
                | Some(id) => term_kind(info_map, id)
                },
            samples,
          )
          |> String.concat(~sep=",");
        let resolves = (s: Sample.t) =>
          switch (frame_fn_def_id(s)) {
          | None => false
          | Some(id) =>
            switch (Statics.Map.lookup(id, info_map)) {
            | Some(Info.InfoExp({ user_term: { term: Fun(_), _ }, _ })) =>
              true
            | _ => false
            }
          };
        let total = List.length(samples);
        let ok = List.count(samples, ~f=resolves);
        check(int, label ++ ": resolved [" ++ dump ++ "]", total, ok);
      };
      /* annotated let-bound fn (like crop-plotter's setCell) via deferred */
      check_resolves(
        "annotated-deferred",
        {|let setCell: (Int, Int) -> Int = fun (g, x) -> g + x in
let updateGrove = fun (m, f) -> ^^probe(f(m)) in
updateGrove(10, setCell(_, 5))|},
      );
      /* cast from a RETURN-type annotation (a function factory) rather than a
         parameter annotation: mk(1) is a deferred cast to Int -> Int, then
         applied through a HOF. Exercises the same cast path from another site. */
      check_resolves(
        "returned-cast-deferred",
        {|let add = fun (a, b) -> a + b in
let mk: Int -> (Int -> Int) = fun a -> add(a, _) in
let apply = fun (f, x) -> ^^probe(f(x)) in
apply(mk(1), 5)|},
      );
      /* the user's shape: a deferred branch in a case, alongside a lambda
         branch, both reaching the same updateGrove probe */
      check_resolves(
        "case-mixed-deferred",
        {|type Action = +Lit + Def in
let setCell: (Int, Int) -> Int = fun (g, x) -> g + x in
let setAll: Int -> Int = fun g -> g * 2 in
let updateGrove: (Int, Int -> Int) -> Int =
  fun (m, f) -> ^^probe(f(m)) in
let update: (Int, Action) -> Int =
  fun (m, action) ->
    case action
    | Lit => updateGrove(m, fun g -> setAll(g))
    | Def => updateGrove(m, setCell(_, 5))
    end in
(update(10, Lit), update(10, Def))|},
      );
    },
  ),
  test_case(
    "HOF call with a function literal records a navigable fn_def_id",
    `Quick,
    () => {
      let s =
        single_sample(
          "hof-literal",
          {|let apply = fun (f, x) -> ^^probe(f(x))
in apply(fun n -> n + 1, 5)|},
        );
      check(
        bool,
        "call frame carries Some fn_def_id (the passed lambda)",
        true,
        Option.is_some(frame_fn_def_id(s)),
      );
    },
  ),
  test_case(
    "HOF call with a named function records a navigable fn_def_id",
    `Quick,
    () => {
      let s =
        single_sample(
          "hof-named",
          {|let inc = fun n -> n + 1 in
let apply = fun (f, x) -> ^^probe(f(x))
in apply(inc, 5)|},
        );
      check(
        bool,
        "call frame carries Some fn_def_id (inc)",
        true,
        Option.is_some(frame_fn_def_id(s)),
      );
    },
  ),
  test_case(
    "Partial-application call resolves fn_def_id to the underlying function",
    `Quick,
    () => {
      let s =
        single_sample(
          "partial-app",
          {|let add = fun (a, b) -> a + b in
let apply = fun (f, x) -> ^^probe(f(x))
in apply(add(_, 10), 5)|},
        );
      check(
        bool,
        "deferred call frame carries Some fn_def_id (add)",
        true,
        Option.is_some(frame_fn_def_id(s)),
      );
    },
  ),
  test_case(
    "A call at the top level names its function and argument, through a type",
    `Quick,
    () => {
      let call =
        get_all_samples(
          {|let add = fun (a, b) -> a + b in
let mk: Int -> (Int -> Int) = fun a -> add(a, _) in
let p = mk(1) in
^^probe(p(5))|},
        )
        |> List.hd_exn;
      check(
        pair(option(string), bool),
        "add, with its argument",
        (Some("add"), true),
        (Option.bind(call.frame, ~f=f => f.name), Option.is_some(call.args)),
      );
    },
  ),
  test_case(
    "A partial application's call is one frame, with the argument given there",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let add = fun (a, b) -> ^^probe(a + b) in
let p = add(10, _) in
^^probe(p(5))|},
        );
      let in_call =
        List.filter(samples, ~f=(s: Sample.t) =>
          !List.is_empty(s.call_stack)
        );
      let call =
        List.find_exn(samples, ~f=(s: Sample.t) =>
          List.is_empty(s.call_stack)
        );
      check(
        list(int),
        "one frame around a + b",
        [1],
        List.map(in_call, ~f=(s: Sample.t) => List.length(s.call_stack)),
      );
      check(
        list(bool),
        "of the call p(5)",
        [true],
        List.map(in_call, ~f=(s: Sample.t) =>
          Option.equal(
            CallStack.equal,
            Some(s.call_stack),
            Sample.call_of(call),
          )
        ),
      );
      check(
        option(string),
        "its argument",
        Some("5"),
        switch (call.args) {
        | Some(Val(arg)) =>
          Some(Test_Evaluator_Probes.format_sample_value(arg))
        | Some(Opaque)
        | None => None
        },
      );
    },
  ),
  test_case(
    "So is that of a type function at a type, also through a type", `Quick, () =>
    List.iter(
      [
        "let p = f@<Int>(10, _) in ^^probe(p(5))",
        "let p : Int -> Int = f@<Int>(10, _) in ^^probe(p(5))",
        "let g : poly b -> (b, Int) -> b = f in let p : Int -> Int = g@<Int>(10, _) in ^^probe(p(5))",
        "let g : ? = f@<Int> in let p : Int -> Int = g(10, _) in ^^probe(p(5))",
      ],
      ~f=code => {
        let samples =
          get_all_samples(
            "let f = typfun a -> fun (x : a, y : Int) -> ^^probe(x) in "
            ++ code,
          );
        let (calls, in_call) =
          List.partition_tf(samples, ~f=(s: Sample.t) =>
            List.is_empty(s.call_stack)
          );
        switch (calls, in_call) {
        | ([call], [inner]) =>
          check(
            bool,
            code ++ ": x is in the call",
            true,
            Option.equal(
              CallStack.equal,
              Some(inner.call_stack),
              Sample.call_of(call),
            ),
          );
          check(
            option(string),
            code ++ ": its argument",
            Some("5"),
            switch (call.args) {
            | Some(Val(arg)) =>
              Some(Test_Evaluator_Probes.format_sample_value(arg))
            | Some(Opaque)
            | None => None
            },
          );
        | _ =>
          failf(
            "%s: %d samples of the call, %d in it",
            code,
            List.length(calls),
            List.length(in_call),
          )
        };
      },
    )
  ),
  test_case(
    "Applying a partial application is no call if no function is entered",
    `Quick,
    () =>
    List.iter(
      [
        (
          "a constructor",
          "type T = + Pair(Int, Int) in let mk = Pair(1, _) in ^^probe(mk(2))",
        ),
        ("no match", "let f = fun 1 -> 2 in let p = f(_) in ^^probe(p(3))"),
      ],
      ~f=((name, code)) => {
        let sample = List.hd_exn(get_all_samples(code));
        check(
          pair(bool, bool),
          name,
          (false, false),
          (Option.is_some(sample.frame), Option.is_some(sample.args)),
        );
      },
    )
  ),
  test_case(
    "Library call (map) DOES carry an fn_def_id (predicate must exclude by call site)",
    `Quick,
    () => {
      /* map/fold_left/... are Hazel Funs in env_init, so their frame carries
         a (non-navigable) fn_def_id pointing at library code. This is why the
         step-into predicate can't rely on fn_def_id alone and must suppress
         builtin call sites separately. */
      let samples =
        get_all_samples({|^^probe(map([1, 2, 3], fun n -> n + 1))|});
      switch (samples) {
      | [s, ..._] =>
        check(
          bool,
          "library call frame carries an fn_def_id",
          true,
          Option.is_some(frame_fn_def_id(s)),
        )
      | [] => fail("Expected at least 1 sample")
      };
    },
  ),
];

/* Delegation law: an administrative same-id re-evaluation (cast
 * distribution rebuilding the probed Ap via rewrap) continues the open
 * observation span rather than opening a second one, so one source-level
 * call mints exactly one sample — with args and a navigable frame. */
let span_suppression_tests = [
  test_case(
    "Cast-distributed call mints a single fully-resolved sample",
    `Quick,
    () => {
      let s =
        single_sample(
          "returned-cast-deferred",
          {|let add = fun (a, b) -> a + b in
let mk: Int -> (Int -> Int) = fun a -> add(a, _) in
let apply = fun (f, x) -> ^^probe(f(x)) in
apply(mk(1), 5)|},
        );
      check(bool, "sample has args", true, Option.is_some(s.args));
      check(
        bool,
        "sample frame resolves fn_def_id",
        true,
        Option.is_some(frame_fn_def_id(s)),
      );
    },
  ),
  test_case(
    "Recursive same-id calls still mint one sample per depth",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let go = fun n -> if n < 1 then 0 else ^^probe(go(n - 1)) in
go(3)|},
        );
      check(int, "three recursive probe hits", 3, List.length(samples));
    },
  ),
  test_case(
    "An argument evaluated once has one sample, however it is applied",
    `Quick,
    () =>
    List.iter(
      [
        "let p = f(_) in p(^^probe(5))",
        "let p: Int -> Int = f(_) in p(^^probe(5))",
        "let p = f(_) in p((^^probe(5), 6))",
        "let p = add(_, _) in p(^^probe(1), 2)",
        /* applied twice, but evaluated where it is written */
        "let p = add(^^probe(10), _) in p(1); p(2)",
        /* a type function and a constructor, at a type and cast to one */
        "let q = typfun a -> fun (x : a, y : Int) -> x in let p : Int -> Int = q@<Int>(^^probe(5), _) in p(1); p(2)",
        "let q : poly b -> b -> b = typfun a -> ^^probe(fun (x : a) -> x) in q@<Int>(5)",
        "let c : poly a -> a -> Option(a) = Some in c@<Int>(^^probe(5))",
        "type T(a) = + C(a, Int) in let p : Int -> T(Int) = C@<Int>(_, 1) in p(^^probe(5))",
        /* in the function that is an argument: when that is called */
        "let p = f(_) in p(fun x -> ^^probe(x))(1)",
      ],
      ~f=code =>
      check(
        int,
        code,
        1,
        List.length(
          get_all_samples(
            "let f = fun x -> x in let add = fun (a, b) -> a + b in " ++ code,
          ),
        ),
      )
    )
  ),
  test_case(
    "Nor has it another where a stuck call casts it to show labels", `Quick, () =>
    List.iter(
      [
        "g((^^probe(1), 2))",
        "g(^^probe(1), 2)",
        "g(^^probe((1, 2)))",
        "g(^^probe(h(1)), 2)",
        "^^probe(g(1, 2))",
        "^^probe(g)(1, 2)",
        /* the body of a call in the argument runs once */
        "let k = fun z -> ^^probe(z) in g(k(1), 2)",
        /* a tuple of the wrong size, or with the wrong labels */
        "g(^^probe(1), 2, 3)",
        "g(a=^^probe(1), c=2)",
        /* the call goes on, with an argument that needs no cast */
        "g(a=^^probe(1), b=2)",
      ],
      ~f=code =>
      check(
        int,
        code,
        1,
        List.length(
          get_all_samples(
            "let h = fun z -> z in let f = fun (a=x : Int, b=y : Int) -> x in let g : ? = f in "
            ++ code,
          ),
        ),
      )
    )
  ),
];

/* Every id in a term, in traversal order. */
let ids_of_term = (e: Exp.t): list(Id.t) => {
  let acc = ref([]);
  Exp.each_tag(tag => acc := List.rev_append(tag.ids, acc^), e);
  List.rev(acc^);
};

let library_term = (name: string): Exp.t =>
  switch (Environment.lookup(Builtins.env_init, name)) {
  | Some(e) => e
  | None => fail("no builtin " ++ name)
  };

/* The call stacks of every sample, evaluating with the given library. */
let stacks_with =
    (env: Environment.t(Exp.t), (elaborated, targets)): list(list(Id.t)) => {
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env,
      elaborated,
    );
  EvaluatorState.get_probes(state)
  |> Id.Map.to_alist
  |> List.concat_map(~f=snd)
  |> List.map(~f=(s: Sample.t) => CallStack.ids_of_stack(s.call_stack));
};

/* Calls made inside a library function (map calling its callback, or
 * itself on the rest of the list) are frames with ids from the library's
 * own terms. Iterations differ by depth, not by fresh ids. */
let library_frames_test = (name: string, code: string) =>
  test_case(
    "Frames inside " ++ name ++ " are the same in every run, and its own ids",
    `Quick,
    () => {
      let (_term, elaborated, info_map, targets) = parse_with_probes(code);
      let first = stacks_with(Builtins.env_init, (elaborated, targets));
      check(int, "three iterations", 3, List.length(first));
      check(
        bool,
        "a second run gives the same frame ids",
        true,
        first == stacks_with(Builtins.env_init, (elaborated, targets)),
      );
      let library_frames =
        List.concat(first)
        |> List.dedup_and_sort(~compare=Id.compare)
        |> List.filter(~f=id => Statics.Map.lookup(id, info_map) == None);
      let lib_ids = ids_of_term(library_term(name));
      check(
        bool,
        "some frames are calls inside " ++ name,
        true,
        library_frames != [],
      );
      check(
        bool,
        "every such frame is an id of " ++ name ++ "'s term",
        true,
        List.for_all(
          ~f=id => List.mem(lib_ids, id, ~equal=Id.equal),
          library_frames,
        ),
      );
    },
  );

let library_frame_tests = [
  library_frames_test("map", {|map([1, 2, 3], fun x -> ^^probe(x + 1))|}),
  library_frames_test(
    "fold_left",
    {|fold_left([10, 20, 30], fun (acc, x) -> ^^probe(acc + x), 0)|},
  ),
  test_case(
    "Library ids do not depend on the process that built the library",
    `Quick,
    () => {
    /* Rebuild each bare definition from independent input IDs, before
       attaching dependencies with names of their own. */
    List.iter(
      Builtins.builtins,
      ~f=builtin => {
        let (name, own) = BuiltinsUtil.imp_of_builtin(builtin);
        let elsewhere = QCheck_Util.with_fresh_ids(own);
        let ids = ids_of_term(own);
        check(
          bool,
          name ++ " fresh input",
          false,
          ids_of_term(elsewhere) == ids,
        );
        check(
          bool,
          name ++ " rebuilt independently",
          true,
          ids == ids_of_term(BuiltinsUtil.with_stable_ids(name, elsewhere)),
        );
      },
    )
  }),
  test_case(
    "The two equals tiles receive stable ids",
    `Quick,
    () => {
      let record = parse_exp("(a=1, b=2).a");
      let stable = e => {
        let numbered = BuiltinsUtil.with_stable_ids("record", e);
        let equals = ref([]);
        ignore(
          Exp.map_term(
            ~f_eq=
              tag => {
                equals := tag.ids @ equals^;
                tag;
              },
            numbered,
          ),
        );
        check(int, "both equals tiles", 2, List.length(equals^));
        check(
          bool,
          "both numbered",
          true,
          List.for_all(equals^, ~f=id =>
            Char.equal(Id.to_string(id).[14], '5')
          ),
        );
        (ids_of_term(numbered), equals^);
      };
      check(
        bool,
        "nor do those of labels and their `=`",
        true,
        stable(QCheck_Util.with_fresh_ids(record)) == stable(record),
      );
    },
  ),
  test_case(
    "Builtins have distinct stable ids and keep those of their dependencies",
    `Quick,
    () => {
      let captures = ref(0);
      let seen = Hash_set.create((module Id));
      List.iter(
        Environment.to_list(Builtins.env_init),
        ~f=((name, e)) => {
          let own =
            switch (e.term) {
            | FixF(p, body, Some(env)) =>
              List.iter(
                Environment.to_list(env),
                ~f=((x, value)) => {
                  incr(captures);
                  check(
                    bool,
                    name ++ " captures " ++ x,
                    true,
                    ids_of_term(value) == ids_of_term(library_term(x)),
                  );
                },
              );
              {
                ...e,
                term: Grammar.FixF(p, body, None),
              };
            /* Only a closed library function carries dependencies. */
            | _ => e
            };
          let ids = ids_of_term(own);
          List.iter(
            ids,
            ~f=id => {
              if (Hash_set.mem(seen, id)) {
                failf("%s reused builtin id %s", name, Id.to_string(id));
              };
              Hash_set.add(seen, id);
            },
          );
          check(
            bool,
            name,
            true,
            ids != []
            && List.for_all(ids, ~f=id =>
                 Char.equal(Id.to_string(id).[14], '5')
               ),
          );
        },
      );
      check(bool, "some dependencies", true, captures^ > 0);
    },
  ),
  test_case(
    "Frames inside library calls match across evaluator processes",
    `Quick,
    () => {
      /* A restarted evaluator worker builds the whole library again. */
      let program = {
        let (_term, elaborated, _info_map, targets) =
          parse_with_probes(
            {|map([[1, 2], [3]], fun row -> map(row, fun n -> ^^probe(n)))|},
          );
        (elaborated, targets);
      };
      let library = (~stable: bool) =>
        Builtins.builtins
        |> List.map(~f=b => {
             let (name, imp) = BuiltinsUtil.imp_of_builtin(b);
             let imp = QCheck_Util.with_fresh_ids(imp);
             (name, stable ? BuiltinsUtil.with_stable_ids(name, imp) : imp);
           })
        |> List.fold(~init=Environment.empty, ~f=Environment.extend);
      let here = stacks_with(Builtins.env_init, program);
      check(
        bool,
        "same frames in the new process",
        true,
        here == stacks_with(library(~stable=true), program),
      );
      check(
        bool,
        "(with per-process ids they would all differ)",
        false,
        here == stacks_with(library(~stable=false), program),
      );
    },
  ),
];

let tests = (
  "Evaluator.ProbeCallStack",
  List.concat([
    top_level_apps_tests,
    inside_function_tests,
    app_vs_body_tests,
    module_function_tests,
    step_into_frame_tests,
    span_suppression_tests,
    library_frame_tests,
  ]),
);
