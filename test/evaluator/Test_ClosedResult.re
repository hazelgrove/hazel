/* Results keep closures (ClosedResult, ResultDisplay). The acceptance tests
   from PR 2684 (callees are not copied into every call site), the closed
   printer, the lazily unfolding display, and the invariant that a printed
   result is a closed, well-typed program. */

open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let raw_result = (s: string): Exp.t => {
  let (result, _) =
    Evaluator.evaluate(~env=Builtins.env_init, elaborate(parse_exp(s)));
  result;
};

let count_exps = (p: Exp.t => bool, e: Exp.t): int => {
  let n = ref(0);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (cont, e) => {
          if (p(e)) {
            incr(n);
          };
          cont(e);
        },
      e,
    );
  n^;
};

let size = count_exps(_ => true);

let binds = (x: string, e: Exp.t): bool =>
  switch (e.term) {
  | Let(p, _, _) => Option.equal(String.equal, Pat.is_var(p), Some(x))
  | _ => false
  };

/* Each f(i) calls f(i-1) twice: substituted into the result, `go` held
   2^10 copies of f0. `render` is unbound, so the result is stuck holding
   `go`. */
let stuck_over_module = {|module M = {
  let f0 = fun x -> x + 1;
  let f1 = fun x -> f0(f0(x));
  let f2 = fun x -> f1(f1(x));
  let f3 = fun x -> f2(f2(x));
  let f4 = fun x -> f3(f3(x));
  let f5 = fun x -> f4(f4(x));
  let f6 = fun x -> f5(f5(x));
  let f7 = fun x -> f6(f6(x));
  let f8 = fun x -> f7(f7(x));
  let f9 = fun x -> f8(f8(x));
  let f10 = fun x -> f9(f9(x));
  let go = fun n -> if n == 0 then 0 else f10(go(n - 1))
} in
|};

/* The closed result binds each callee once: it is linear in the number of
   levels, and names `callee` exactly once. */
let check_closed_small = (~callee="f9", ~bound=200, msg, result: Exp.t) => {
  let closed = ClosedResult.close(result);
  let n = size(closed);
  if (n > bound) {
    fail(Printf.sprintf("%s: %d terms", msg, n));
  };
  check(
    int,
    msg ++ " binds the callee once",
    1,
    count_exps(binds(callee), closed),
  );
};

/* A chain of 10 levels where each level calls the previous one twice,
   with the functions wrapped as `wrap` says, then `render`ed (stuck). */
let stuck_chain = (~prelude="", ~wrap, ~call, ()) => {
  let level = i =>
    Printf.sprintf(
      "let f%d = %s in\n",
      i,
      wrap(
        Printf.sprintf(
          "fun x -> %s(%s(x))",
          call(Printf.sprintf("f%d", i - 1)),
          call(Printf.sprintf("f%d", i - 1)),
        ),
      ),
    );
  prelude
  ++ "let f0 = "
  ++ wrap("fun x -> x + 1")
  ++ " in\n"
  ++ String.concat(List.init(10, ~f=i => level(i + 1)))
  ++ "render(f10)";
};

/* A result printed as text and read back */
let text = (s: string): string =>
  Haz3lcore.ResultDisplay.to_text(raw_result(s));

/* Whitespace-insensitive: the printer's line breaks aren't the point */
let squash = (s: string): string =>
  String.split_on_chars(s, ~on=[' ', '\n', '\t'])
  |> List.filter(~f=w => !String.is_empty(w))
  |> String.concat(~sep=" ");

let printed = (expected: string, program: string) =>
  check(string, program, squash(expected), squash(text(program)));

/* Reparse the text so a printed builtin is looked up just like any other
   name. Bound the evaluation since an accidental recursive let can loop. */
let apply_printed = (program, arg) =>
  Evaluator.evaluate_and_limit(
    ~step_limit=1000,
    ~env=Builtins.env_init,
    elaborate(parse_exp("(" ++ text(program) ++ ")(" ++ arg ++ ")")),
  );

let check_printed_application = (program, arg, expected) =>
  switch (apply_printed(program, arg)) {
  | StepLimitExceeded => fail("application diverged: " ++ text(program))
  | LimitedCompleted((v, _)) =>
    check(dhexp_typ, program, parse_exp(expected), ClosedResult.close(v))
  };

/* The display: every fold in a shown term, as (label, path) */
let folds = (shown: Exp.t): list((string, list(string))) => {
  let acc = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (cont, e) => {
          switch (e.term) {
          | Projector({kind: Fold, model}, _) =>
            let m =
              Haz3lcore.FoldProj.t_of_sexp(Sexplib.Sexp.of_string(model));
            switch (m.unfold) {
            | Some(p) => acc := [(m.text, p), ...acc^]
            | None => ()
            };
          | _ => ()
          };
          cont(e);
        },
      shown,
    );
  List.rev(acc^);
};

/* ---- The invariant, over the corpus ---- */

let corpus_programs = (): list(string) =>
  List.concat_map(
    Test_MenhirCorpus.corpus_roots,
    ~f=Test_MenhirCorpus.find_hz,
  )
  |> List.dedup_and_sort(~compare=String.compare);

type checked =
  | Skipped
  | Closed
  | Not_closed(string);

/* Whether a finished result's text is a closed, well-typed program, and
   why not if it isn't. Programs with static errors, and ones that don't
   finish in the step budget, are skipped. */
let closed_and_well_typed = (path: string): checked => {
  let src = Test_MenhirCorpus.read_file(path);
  switch (Haz3lcore.Parser.to_term(src, ~root=Exp)) {
  | None => Skipped
  | Some(term) =>
    let (info, elab) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
    if (!List.is_empty(Statics.Map.error_ids(info))) {
      Skipped;
    } else {
      switch (
        Evaluator.evaluate_and_limit(
          ~step_limit=200000,
          ~env=Builtins.env_init,
          elab,
        )
      ) {
      | StepLimitExceeded => Skipped
      | LimitedCompleted((result, _)) =>
        let txt = Haz3lcore.ResultDisplay.to_text(result);
        switch (Haz3lcore.Parser.to_term(txt, ~root=Exp)) {
        | None => Not_closed("does not parse: " ++ txt)
        | Some(back) =>
          let (info, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), back);
          switch (Statics.Map.error_ids(info)) {
          | [] => Closed
          | errs =>
            Not_closed(
              Printf.sprintf(
                "%d static errors in: %s",
                List.length(errs),
                txt,
              ),
            )
          };
        };
      };
    };
  };
};

let tests = (
  "Evaluator.ClosedResult",
  [
    /* ---- PR 2684's acceptance tests ---- */
    test_case("stuck result binds each callee once", `Quick, () =>
      check_closed_small(
        "result",
        raw_result(stuck_over_module ++ "render(M.go)"),
      )
    ),
    test_case(
      "the f0..f10 result prints in full, each binding once", `Quick, () =>
      printed(
        {|let f0 = fun x:(?) -> x + 1 in
          let f1 = fun x:(?) -> f0(f0(x)) in
          let f2 = fun x:(?) -> f1(f1(x)) in
          let f3 = fun x:(?) -> f2(f2(x)) in
          let f4 = fun x:(?) -> f3(f3(x)) in
          let f5 = fun x:(?) -> f4(f4(x)) in
          let f6 = fun x:(?) -> f5(f5(x)) in
          let f7 = fun x:(?) -> f6(f6(x)) in
          let f8 = fun x:(?) -> f7(f7(x)) in
          let f9 = fun x:(?) -> f8(f8(x)) in
          let f10 = fun x:(?) -> f9(f9(x)) in
          let go = fun n:(?) -> if n == 0 then 0 else f10(go(n - 1)) in
          render(fun n:(?) -> if n == 0 then 0 else f10(go(n - 1)))|},
        stuck_over_module ++ "render(M.go)",
      )
    ),
    test_case("stuck result binds ascribed callees once", `Quick, () =>
      check_closed_small(
        ~callee="f8",
        "result",
        raw_result(
          stuck_chain(
            ~wrap=f => "(" ++ f ++ " : Int -> Int)",
            ~call=f => f,
            (),
          ),
        ),
      )
    ),
    test_case(
      "stuck result binds constructor-wrapped callees once", `Quick, () =>
      check_closed_small(
        ~callee="f8",
        ~bound=400,
        "result",
        raw_result(
          stuck_chain(
            ~prelude=
              "type W = + W(Int -> Int) in\n"
              ++ "let ap = fun w -> case w | W(f) => f end in\n",
            ~wrap=f => "W(" ++ f ++ ")",
            ~call=f => "ap(" ++ f ++ ")",
            (),
          ),
        ),
      )
    ),
    test_case("stuck result binds list-wrapped callees once", `Quick, () =>
      check_closed_small(
        ~callee="f8",
        ~bound=400,
        "result",
        raw_result(
          stuck_chain(
            ~prelude=
              "let hd = fun l -> case l | f :: _ => f | [] => fun x -> x end in\n",
            ~wrap=f => "[" ++ f ++ "]",
            ~call=f => "hd(" ++ f ++ ")",
            (),
          ),
        ),
      )
    ),
    /* `cond` is unbound, so each level is a stuck `if` holding functions. */
    test_case("stuck result binds stuck callees once", `Quick, () =>
      check_closed_small(
        ~callee="f8",
        ~bound=400,
        "result",
        raw_result(
          stuck_chain(
            ~wrap=f => "if cond then " ++ f ++ " else fun x -> x",
            ~call=f => f,
            (),
          ),
        ),
      )
    ),
    test_case(
      "mutually recursive callees print as their recursive let", `Quick, () =>
      printed(
        {|let g = let (f', g') =
              (fun x:(?) -> if x == 0 then 0 else g'(g'(x - 1)),
               fun x:(?) -> if x == 0 then 0 else f'(f'(x - 1))) in g' in
          let f = fun x:(?) -> if x == 0 then 0 else g(g(x - 1)) in
          render(fun x:(?) -> f(x))|},
        {|let (f, g) = (
            fun x -> if x == 0 then 0 else g(g(x - 1)),
            fun x -> if x == 0 then 0 else f(f(x - 1))
          ) in
          let h = fun x -> f(x) in
          render(h)|},
      )
    ),
    /* First-order data is inlined where a function names it; a stuck
       computation, even of data, is bound once like a function. */
    test_case("data is still inlined in callees", `Quick, () =>
      printed(
        {|let y = cond + 1 in
          let g = fun i:(?) -> ([1, 2], C(3), y) in
          render(fun i:(?) -> g(i))|},
        {|type T = + C(Int) in
          let xs = [1, 2] in
          let c = C(3) in
          let y = cond + 1 in
          let g = fun i -> (xs, c, y) in
          let f = fun i -> g(i) in
          render(f)|},
      )
    ),
    test_case("callees are bound once, not inlined", `Quick, () =>
      printed(
        {|let f0 = fun x:(?) -> x + 1 in
          let f1 = fun x:(?) -> f0(f0(x)) in
          render(fun x:(?) -> f1(f1(x)))|},
        {|let f0 = fun x -> x + 1 in
          let f1 = fun x -> f0(f0(x)) in
          let f2 = fun x -> f1(f1(x)) in
          render(f2)|},
      )
    ),
    /* A binder that would capture a bound callee's name is renamed. Kept
       as a name, `f` in `h` (fun x -> x + 1) read as the parameter `f`. */
    test_case("a binder never captures a bound callee", `Quick, () =>
      printed(
        {|let f = fun x:(?) -> x + 1 in
          let h = fun y:(?) -> f(y) in
          fun f':(?) -> h(f')|},
        {|let h = (let f = fun x -> x + 1 in fun y -> f(y)) in
          let k = fun f -> h(f) in
          k|},
      )
    ),
    test_case("a hoisted binding cannot shadow a builtin", `Quick, () =>
      check_printed_application(
        {|let len = string_length in
          let string_length = fun x -> len(x) in fun s -> string_length(s)|},
        {|"abc"|},
        "3",
      )
    ),
    test_case("a hoisted binding cannot capture a free name", `Quick, () =>
      printed(
        {|let f' = fun x:(?) -> x in (f, fun y:(?) -> f'(y))|},
        {|(f, (let f = fun x -> x in fun y -> f(y)))|},
      )
    ),
    test_case("parameter cannot capture a builtin in inlined data", `Quick, () =>
      check_printed_application(
        {|let ops = (string_length, 0) in
          fun string_length -> let (len, _) = ops in len(string_length)|},
        {|"abc"|},
        "3",
      )
    ),
    test_case("explicit self-reference still diverges", `Quick, () =>
      switch (apply_printed("fun x -> let x = fix x -> x in x", "42")) {
      | StepLimitExceeded => ()
      | LimitedCompleted(_) => fail("fix x -> x returned")
      }
    ),
    test_case(
      "a non-function fixpoint binds its own name",
      `Quick,
      () => {
        let program = "fun u -> let f = fix f -> true || f in f";
        let back = parse_exp(text(program));
        let (info, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), back);
        check(
          int,
          "no free f",
          0,
          List.length(Statics.Map.error_ids(info)),
        );
        check_printed_application(program, "()", "true");
      },
    ),
    test_case(
      "ascriptions around a fixpoint survive closing",
      `Quick,
      () => {
        let term = parse_exp("let f = ((fix f -> fun y -> y) : Bool) in f");
        check(dhexp_typ, "outer cast", term, ClosedResult.close(term));
      },
    ),
    test_case(
      "a hoisted fix with a non-function body stays explicit",
      `Quick,
      () => {
        let src = {|fix f -> if true then fun x -> f(x) else fun x -> x|};
        let closed = ClosedResult.close(raw_result(src));
        check(
          int,
          "hoisted fix",
          1,
          count_exps(
            e =>
              switch (e.term) {
              | FixF(_) => true
              | _ => false
              },
            closed,
          ),
        );
      },
    ),
    test_case(
      "hiding implicit recursion preserves a non-function fix",
      `Quick,
      () => {
        let fix = parse_exp("fix f -> true || f");
        check(
          dhexp_typ,
          "still a fix",
          fix,
          Exp.unfix(fix, Pat.fresh(Var("f"))),
        );
      },
    ),
    test_case(
      "distinct stuck ascriptions of one closure",
      `Quick,
      () => {
        let src = {|let id = fun x -> x in
                   let a = (id : Int) in let b = (id : Bool) in
                   fun u -> (a, b)|};
        let closed = ClosedResult.close(raw_result(src));
        check(int, "bind a", 1, count_exps(binds("a"), closed));
        check(int, "bind b", 1, count_exps(binds("b"), closed));
      },
    ),
    /* A let whose definition names itself is recursive, so the inner `f`
       is this let's own; printed back, it means the same. */
    test_case("a recursive callee prints as its recursive let", `Quick, () =>
      printed(
        {|let f = fun y:(?) -> f(y) in fun y:(?) -> f(y)|},
        {|let f = fun x -> x in let f = fun y -> f(y) in f|},
      )
    ),
    test_case(
      "a probed stuck value keeps its closures, shared",
      `Quick,
      () => {
        let (_, elaborated, _, targets) =
          parse_with_probes(
            stuck_over_module ++ "let stuck = render(M.go) in ^^probe(stuck)",
          );
        let (_, state) =
          Evaluator.evaluate(
            ~eval_info=EvalInfo.of_targets(targets),
            ~env=Builtins.env_init,
            elaborated,
          );
        let values =
          Sample.Map.fold(
            (_, samples, acc) =>
              List.concat_map(samples, ~f=(s: Sample.t) =>
                List.filter_map(s.env, ~f=(en: Sample.Env.entry) =>
                  switch (en.value) {
                  | Val(v) => Some(v)
                  | Opaque => None
                  }
                )
              )
              @ acc,
            EvaluatorState.get_probes(state),
            [],
          );
        check(int, "one captured value", 1, List.length(values));
        List.iter(values, ~f=check_closed_small("sample env value"));
      },
    ),
    /* ---- The display ---- */
    test_case(
      "the display folds the result's function",
      `Quick,
      () => {
        let shown =
          Haz3lcore.ResultDisplay.render(
            ~unfolded=[],
            raw_result(stuck_over_module ++ "render(M.go)"),
          );
        check(
          list(pair(string, list(string))),
          "folds",
          [("<go>", ["0:go"])],
          folds(shown),
        );
        if (size(shown) > 10) {
          fail(Printf.sprintf("folded result: %d terms", size(shown)));
        };
      },
    ),
    test_case(
      "unfolding shows the body, its callees folded",
      `Quick,
      () => {
        let result = raw_result(stuck_over_module ++ "render(M.go)");
        let shown =
          Haz3lcore.ResultDisplay.render(~unfolded=[["0:go"]], result);
        check(
          list(pair(string, list(string))),
          "folds",
          [("<go>", ["0:go", "0:go"]), ("<f10>", ["0:go", "1:f10"])],
          folds(shown),
        );
        let shown =
          Haz3lcore.ResultDisplay.render(
            ~unfolded=[["0:go"], ["0:go", "1:f10"]],
            result,
          );
        check(
          list(pair(string, list(string))),
          "folds",
          [
            ("<go>", ["0:go", "0:go"]),
            ("<f9>", ["0:go", "1:f10", "0:f9"]),
            ("<f9>", ["0:go", "1:f10", "1:f9"]),
          ],
          folds(shown),
        );
      },
    ),
    test_case(
      "mutual calls unfold one function at a time",
      `Quick,
      () => {
        let result =
          raw_result({|let (f, g) = (fun x -> g(x), fun y -> f(y)) in f|});
        let show = unfolded =>
          folds(Haz3lcore.ResultDisplay.render(~unfolded, result));
        let (_, root) = List.hd_exn(show([]));
        let g = root @ ["0:g"];
        let f = g @ ["0:f"];
        let check_folds = check(list(pair(string, list(string))));
        check_folds("f calls g", [("<g>", g)], show([root]));
        check_folds("g calls f", [("<f>", f)], show([root, g]));
        check_folds(
          "back to g",
          [("<g>", f @ ["0:g"])],
          show([root, g, f]),
        );
      },
    ),
    test_case(
      "classifying shared data behind a fold",
      `Quick,
      () => {
        /* Only 40 distinct pairs, but a tree walk would visit 2^40 leaves
           before finding the function. All these nodes share a temp id. */
        let rec pairs = (n, v) =>
          n == 0 ? v : pairs(n - 1, Exp.temp(Tuple([v, v])));
        let data = pairs(40, Exp.temp(Atom(Bool(true))));
        let value = Exp.temp(Tuple([data, raw_result("fun x -> x")]));
        let env = Environment.of_bindings([("v", value)]);
        let result = Exp.fresh(Closure(env, parse_exp("fun u -> v")));
        let shown =
          Haz3lcore.ResultDisplay.render(~unfolded=[["0:fun"]], result);
        check(
          list(pair(string, list(string))),
          "only the outer fold is opened",
          [("<v>", ["0:fun", "0:v"])],
          folds(shown),
        );
      },
    ),
    test_case("the display inlines data", `Quick, () =>
      check(
        list(pair(string, list(string))),
        "no folds",
        [],
        folds(
          Haz3lcore.ResultDisplay.render(
            ~unfolded=[],
            raw_result("let xs = [1, 2] in (xs, xs)"),
          ),
        ),
      )
    ),
    /* ---- The invariant ---- */
    test_case(
      "finished corpus results print as closed, well-typed programs",
      `Slow,
      () => {
        let programs = corpus_programs();
        check(bool, "found the corpus", true, List.length(programs) > 20);
        let checked = List.map(programs, ~f=closed_and_well_typed);
        let failures =
          List.filter_map(List.zip_exn(programs, checked), ~f=((path, c)) =>
            switch (c) {
            | Not_closed(why) => Some(path ++ ": " ++ why)
            | Closed
            | Skipped => None
            }
          );
        check(list(string), "not closed and well-typed", [], failures);
        let closed =
          List.count(checked, ~f=c =>
            switch (c) {
            | Closed => true
            | Skipped
            | Not_closed(_) => false
            }
          );
        /* Most of the corpus has no static errors and finishes (56 of 73
           programs as of this writing) */
        check(
          bool,
          Printf.sprintf("checked %d results", closed),
          true,
          closed > 40,
        );
      },
    ),
  ],
);
