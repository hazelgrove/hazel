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

/* One source-level call mints exactly one sample, with args and a
 * navigable frame, including a call through an arrow cast (which used to
 * be rebuilt under the call's id and evaluated a second time). */
let one_sample_per_call_tests = [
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
  /* A recursive function is a fixpoint carrying the function's id. It
     closes over its environment as it unwraps, rather than in a step of
     its own that rebuilt it under that id and minted a second sample. */
  test_case(
    "A probed recursive function mints a single sample",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let f = ^^probe(fun n -> if n == 0 then 0 else f(n - 1)) in f(2)|},
        );
      check(int, "unannotated", 1, List.length(samples));
      let samples =
        get_all_samples(
          {|let f : Int -> Int = ^^probe(fun n -> if n == 0 then 0 else f(n - 1)) in f(2)|},
        );
      check(int, "annotated", 1, List.length(samples));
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
  /* Pins the one place that still evaluates a node more than once under
     the same call stack: a recursive let with a tuple pattern binds each
     name to a let that re-evaluates the whole fixpoint, under its own id,
     at every lookup. Each run mints a sample: f(3) looks up f, g, f, g,
     f, g, f, so 7 samples for one call. The runs are in sequence, not
     nested, so spans still pair up. */
  test_case(
    "A tuple-bound recursive function mints a sample per lookup",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let (f, g) = (^^probe(fun n -> if n == 0 then 0 else g(n - 1)), fun n -> f(n)) in f(3)|},
        );
      check(int, "samples", 7, List.length(samples));
    },
  ),
];

/* Every id in a term, in traversal order. */
let ids_of_term = (e: Exp.t): list(Id.t) => {
  let acc = ref([]);
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, t) => {
    acc := List.rev_append(t.annotation.ids, acc^);
    continue(t);
  };
  let f_eq = (ann: IdTagged.IdTag.t) => {
    acc := List.rev_append(ann.ids, acc^);
    ann;
  };
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=f,
      ~f_pat=f,
      ~f_typ=f,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_label=f,
      ~f_eq,
      e,
    );
  List.rev(acc^);
};

/* The term with every id replaced by a fresh Id.mk one, as another process
 * building it would mint. */
let with_fresh_ids = (e: Exp.t): Exp.t => {
  let f_eq = (ann: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    ...ann,
    ids: List.map(~f=_ => Id.mk(), ann.ids),
  };
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, t) =>
    {
      ...t,
      annotation: f_eq(t.annotation),
    }
    |> continue;
  Exp.map_term(
    ~f_exp=f,
    ~f_pat=f,
    ~f_typ=f,
    ~f_tpat=f,
    ~f_rul=f,
    ~f_label=f,
    ~f_eq,
    e,
  );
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
      /* Each process builds the library once with its own random ids;
         rebuilding map's term with fresh ids stands in for another one. */
      let map = library_term("map");
      let elsewhere = with_fresh_ids(map);
      check(
        bool,
        "the stand-in has other ids",
        false,
        ids_of_term(elsewhere) == ids_of_term(map),
      );
      check(
        bool,
        "its stable ids are the same",
        true,
        ids_of_term(BuiltinsUtil.with_stable_ids("map", elsewhere))
        == ids_of_term(map),
      );
      let record = parse_exp("(a=1, b=2).a");
      let stable = e =>
        ids_of_term(BuiltinsUtil.with_stable_ids("record", e));
      check(
        bool,
        "nor do those of labels and their `=`",
        true,
        stable(with_fresh_ids(record)) == stable(record),
      );
      /* Id.mk mints version 4 UUIDs; stable ids are version 5 */
      check(
        bool,
        "no session ids",
        true,
        List.for_all(
          ~f=id => Char.equal(Id.to_string(id).[14], '5'),
          ids_of_term(map),
        ),
      );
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
             let imp = with_fresh_ids(imp);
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
    one_sample_per_call_tests,
    library_frame_tests,
  ]),
);
