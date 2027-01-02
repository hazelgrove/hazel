/* The result bar under a cell, for each kind of evaluation result. */

open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Renders the bar with a [code_view] that records whether it was called and
   returns a marker node, so tests can check that the result editor is built
   (and placed inside [.result]) only when there is a result. */
let bar = (result): (H.t, bool) => {
  let called = ref(false);
  let code_view = () => {
    called := true;
    Some(
      Virtual_dom.Vdom.(
        Node.div(~attrs=[Attr.classes(["code-view-marker"])], [])
      ),
    );
  };
  let node =
    Virtual_dom.Vdom.Node.div(
      Web.EvalResult.View.result_bar(~code_view, result),
    )
    |> H.unsafe_convert_exn;
  (node, called^);
};

let has_status = node =>
  String.is_substring(H.inner_text(node), ~substring="≡");

let has_result_editor = node =>
  !List.is_empty(H.select(node, ~selector=".result .code-view-marker"));

/* A failure shows its message alone, whatever the error, and never builds
   the result editor. */
let check_message_alone = (error: Language.ProgramResult.error, message) => {
  let (node, called) = bar(ResultFail(error));
  check(string, "message", message, String.strip(H.inner_text(node)));
  check(bool, "no ≡ status block", false, has_status(node));
  check(
    bool,
    "no result container",
    true,
    List.is_empty(H.select(node, ~selector=".result")),
  );
  check(bool, "result editor not built", false, called);
};

/* A result, pending or not, shows the status block and the result editor,
   with the expected styling classes on [.status] and [.result]. */
let classes_of = (node: H.t): list(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.concat_map(attributes, ~f=((k, data)) =>
      String.equal(k, "class")
        ? String.split(~on=' ', data)
          |> List.filter(~f=s => !String.is_empty(s))
        : []
    )
    |> List.sort(~compare=String.compare)
  | Text(_)
  | Widget => []
  };

let check_status_and_editor =
    (
      ~status: string,
      ~status_classes: list(string),
      result: Language.ProgramResult.t('a),
    ) => {
  let (node, called) = bar(result);
  check(bool, "≡ status block", true, has_status(node));
  check(bool, "result editor built", true, called);
  check(bool, "result editor in .result", true, has_result_editor(node));
  check(
    list(string),
    ".status classes",
    List.sort(~compare=String.compare, ["status", ...status_classes]),
    H.select_first_exn(node, ~selector=".status") |> classes_of,
  );
  check(
    list(string),
    ".result classes",
    List.sort(~compare=String.compare, ["result", status]),
    H.select_first_exn(node, ~selector=".result") |> classes_of,
  );
};

/* A cell with a result, so that its editor is cached. */
let cached_result_cell = (): Web.CellEditor.Model.t => {
  let settings = Web.Settings.Model.init;
  let z = Haz3lcore.Parser.to_zipper(~root=Exp, "1 + 1") |> Option.value_exn;
  let editor = Haz3lcore.Editor.Model.mk(z, ~root=Exp);
  Web.CellEditor.Model.mk(editor)
  |> Web.CellEditor.Update.calculate(
       ~settings=settings.core, ~is_edited=true, ~queue_worker=None, ~stitch=x =>
       x
     );
};

let with_result =
    (
      result: Language.ProgramResult.t(Language.ProgramResult.inner),
      cell: Web.CellEditor.Model.t,
    )
    : Web.CellEditor.Model.t => {
  let settings = Web.Settings.Model.init;
  Web.CellEditor.Update.update(
    ~settings,
    ResultAction(UpdateResult(result)),
    cell,
  ).
    model
  |> Web.CellEditor.Update.calculate(
       ~settings=settings.core, ~is_edited=false, ~queue_worker=None, ~stitch=x =>
       x
     );
};

let check_hidden_result = () => {
  let cell_ok = cached_result_cell();
  let cell_pending = with_result(ResultPending(Evaluating), cell_ok);
  let cell_fail = with_result(ResultFail(Timeout), cell_pending);
  let cursor_of = (cell: Web.CellEditor.Model.t) =>
    Web.EvalResult.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=Evaluation(),
      cell.result,
    );
  check(
    bool,
    "ok result exposes cursor editor",
    true,
    Option.is_some(cursor_of(cell_ok).editor),
  );
  check(
    bool,
    "pending result keeps cached cursor editor",
    true,
    Option.is_some(cursor_of(cell_pending).editor),
  );
  let fail_cursor = cursor_of(cell_fail);
  check(
    bool,
    "failed result hides cursor editor",
    false,
    Option.is_some(fail_cursor.editor),
  );
  check(
    int,
    "failed result exposes no contextual actions",
    0,
    List.length(fail_cursor.contextual_actions),
  );
};

let check_result_hidden_by_settings = () => {
  let settings = {
    ...Web.Settings.Model.init.core,
    dynamics: false,
  };
  let cell =
    cached_result_cell()
    |> Web.CellEditor.Update.calculate(
         ~settings, ~is_edited=false, ~queue_worker=None, ~stitch=x =>
         x
       );
  let cursor =
    Web.EvalResult.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=Evaluation(),
      cell.result,
    );
  check(
    bool,
    "evaluation off hides cursor editor",
    false,
    Option.is_some(cursor.editor),
  );
};

let calculate = (~queue_worker=None, ~incremental_eval=true, model, term) => {
  open Language;
  let settings = {
    ...CoreSettings.off,
    statics: true,
    elaborate: true,
    dynamics: true,
    incremental_eval,
  };
  Web.EvalResult.Update.calculate(
    ~settings,
    ~queue_worker,
    ~is_edited=true,
    Haz3lcore.CachedStatics.init_from_term(
      ~settings,
      ~is_dynamic_term=false,
      term,
    ),
    model,
  );
};

/* Read the editor itself. A result is shown below the last binding
   of the program. A sibling expression has its own scope. */
let constructor_result = (program, expected) => {
  open Haz3lcore;
  let term = Test_Evaluator_Prelude.parse_exp(program);
  let model = calculate(Web.EvalResult.Model.init, term);
  switch (model.display) {
  | Evaluation(Calculated(Some((_, editor)))) =>
    let text =
      Zipper.unselect_and_zip(~erase_buffer=true, editor.editor.state.zipper)
      |> Printer.of_segment(~holes="?");
    /* Layout may break a parenthesized type definition across lines. */
    let spelling = text =>
      String.filter(text, ~f=Fn.non(Char.is_whitespace));
    check(string, program, spelling(expected), spelling(text));
  | _ => fail("no result editor")
  };
};

let constructor_names = () => {
  let m = "module M={type T=+ C(Int)} in ";
  let n = "module M={type T=+ C(Bool)} in ";
  let local = "(" ++ m ++ "M.C(1))";
  constructor_result(m ++ "M.C(1)", "M.C(1)");
  constructor_result(
    "module Shape={type T=+ Circle(Int)+Square(Int)} in [Shape.Circle(1),Shape.Square(2)]",
    "[Shape.Circle(1), Shape.Square(2)]",
  );
  constructor_result("module M={type T=+ C(Int); let x=C(1)} in M.x", "C(1)");
  constructor_result("type T=+ C(Int) in C(1)", "C(1)");
  constructor_result("type A=Int in type T=+ C(A) in C(1)", "C(1)");
  constructor_result("type R=(a=R -> Int) in type T=+ C(R) in C", "C");
  constructor_result("let x=" ++ local ++ " in x", "C(1)");
  constructor_result(n ++ "let x=" ++ local ++ " in x", "C(1)");
  constructor_result(
    "let f=fun (m:{type T=+ C(Int)}) -> m.C(1) in " ++ m ++ "f(M)",
    "C(1)",
  );
  constructor_result(
    m ++ "let v=M.C(1) in " ++ n ++ "(v,M.C(true))",
    "(C(1), M.C(true))",
  );
  /* Issue #4212: specialized constructors of parameterized sums with
     compound payloads, multiple parameters, aliases, parens, currying,
     and local module declarations. */
  constructor_result(
    "type Opt(a) = + No + So(a, Int) in let x : Opt(Int) = No in x",
    "No",
  );
  constructor_result(
    "type Opt(a) = + No + So(a, Int) in let x : Opt(Int) = So(3, 4) in x",
    "So(3, 4)",
  );
  constructor_result(
    "type P(a, b) = + Two(a, b) in (Two(1, true) : P(Int, Bool))",
    "Two(1, true)",
  );
  constructor_result(
    "type P(a, b) = + Two(a, b) in let f : Int -> P(Int, Int) = fun x -> Two(x, x) in f(2)",
    "Two(2, 2)",
  );
  constructor_result(
    "type Opt(a) = + No + So([a]) in let x : Opt(Int) = So([3]) in x",
    "So([3])",
  );
  constructor_result(
    "type Opt(a) = (+ No + So(a, Int)) in let x : Opt(Int) = So(3, 4) in x",
    "So(3, 4)",
  );
  constructor_result(
    "type P = abs a -> abs b -> + Two(a, b) in let x : P(Int)(Bool) = Two(1, true) in x",
    "Two(1, true)",
  );
  constructor_result(
    "type P = abs a -> abs b -> + Two(a, b) in let f : poly a, b -> (a, b) -> P(a)(b) = Two in f",
    "Two",
  );
  constructor_result(
    "{ type P = abs a -> abs b -> + Two(a, b); let f : poly a, b -> (a, b) -> P(a)(b) = Two }",
    "{ type P = abs a -> abs b -> (+ Two(a, b)); let f = Two }",
  );
  constructor_result(
    "type P = abs a -> abs b -> + Two(a, b) in let f : poly b -> (Int, b) -> P(Int)(b) = Two in f",
    "Two",
  );
  constructor_result(
    "type Box(a) = (a, Int) in type Opt(a) = + No + So(Box(a)) in let x : Opt(Int) = No in x",
    "No",
  );
  constructor_result(
    "{ type Opt(a) = + No + So(a, Int); let x : Opt(Int) = No }",
    "{ type Opt = abs a -> (No + So(a, Int)); let x = No }",
  );
  constructor_result(
    "{ type P(a, b) = + Two(a, b); let f = Two }",
    "{ type P = abs a, b -> (+ Two(a, b)); let f = Two }",
  );
};

let constructor_collisions = () => {
  let m = "module M={type T=+ C(Int)} in ";
  constructor_result(
    "let f=fun (x:Int) -> " ++ m ++ "M.C(x) in f(1)",
    "C(1)",
  );
  constructor_result(
    "module A : {let v : + C(Int)} = {module M={type T=+ C(Int)};let v=M.C(1)} in A.v",
    "C(1)",
  );
  constructor_result(m ++ "module N=M in N.C(1)", "N.C(1)");
  constructor_result(
    m ++ "module N={type T=+ C(Bool)} in (M.C(1),N.C(true))",
    "(M.C(1), N.C(true))",
  );
  constructor_result(
    "type U=+ C(Bool) in (" ++ m ++ "M.C(1))",
    "(type t = + C(Int) in C)(1)",
  );
  let both = "((type t = + C(Int) in C)(1), (type t' = + C(Bool) in C)(true))";
  constructor_result(
    "((" ++ m ++ "M.C(1)),(module M={type T=+ C(Bool)} in M.C(true)))",
    both,
  );
  constructor_result(
    "((type T=+ C(Int) in C(1)),(type T=+ C(Bool) in C(true)))",
    both,
  );
  constructor_result(
    "type B(a, b) = + No + Two(a, b) in let x : B(Int, Bool) = No in type A(a) = + No + Two(a, a) in x",
    "type t = No + Two(Int, Bool) in No",
  );
  constructor_result(
    "type A = + No + C(poly b -> (b, b)) in let x : A = No in type F(a) = + No + C(poly b -> (a, b)) in x",
    "type t = No + C(poly b -> (b, b)) in No",
  );
  constructor_result(
    "type P = abs a -> abs b -> + Two(a, b) in let f : poly a, b -> (a, b) -> P(a)(b) = Two in type Q = abs a -> abs b -> + Two(b, a) in f",
    "type t = abs a, b -> (+ Two(a, b)) in Two",
  );
};

let result_statics = program =>
  switch (calculate(Web.EvalResult.Model.init, program).display) {
  | Evaluation(Calculated(Some((_, editor)))) => editor.statics
  | _ => fail("no result editor")
  };

/* The evaluator applies closures, but a result has none: they are substituted
   away at its end. So the function of a stuck call is found and marked. Here
   its type shows the missing case already, in test_unmatched only the value. */
let test_unmatched_literal = () => {
  open Language;
  let shown = src => {
    let statics = result_statics(Test_Evaluator_Prelude.parse_exp(src));
    switch (statics.term.term) {
    | Ap(_, { term: Fun(_), _ } as fn, _) =>
      check(
        bool,
        "marked: " ++ src,
        true,
        List.exists(
          Info.marks_of(Id.Map.find_exn(statics.info_map, Exp.rep_id(fn))),
          ~f=
            fun
            | InexhaustiveMatch(_) => true
            | _ => false,
        ),
      )
    | _ => fail("not a call of a bare function: " ++ src)
    };
  };
  List.iter(
    ~f=shown,
    [
      "(fun 3 -> 0)(2)",
      "((fun 3 -> 0))(2)",
      "((fun 3 -> 0) : Int -> Int)(2)",
      "let y = 5 in let f = fun 3 -> y in f(2)",
    ],
  );
};

/* A result still knows which value was missed when the coverage
   check on types alone could not give an example. */
let test_unmatched = () => {
  open Language;
  let shown = (src, expected) => {
    let program = Test_Evaluator_Prelude.parse_exp(src);
    let (info, _) = StandaloneProgram.statics_and_elab(program);
    check(
      int,
      "no source error in " ++ src,
      0,
      List.length(Statics.Map.error_ids(info)),
    );
    let statics = result_statics(program);
    let ctx = Haz3lcore.ExpToSegment.result_context(program, info);
    let witnesses =
      List.concat_map(statics.error_ids, ~f=id =>
        List.filter_map(
          Info.marks_of(Id.Map.find_exn(statics.info_map, id)),
          ~f=
            fun
            | InexhaustiveMatch(_, Exp(v)) =>
              Some(
                ReadBack.text_in(
                  ctx,
                  Test_ShownReadsBack.shown_with(~casts=true, ()),
                  v,
                ),
              )
            | _ => None,
        )
      );
    check(
      list(string),
      src,
      List.sort(expected, ~compare=String.compare),
      List.sort(witnesses, ~compare=String.compare),
    );
  };
  /* K is all there is of its sum, so that no case is missing at what it says. */
  let types = "type T = + C(?) in type U = + K in type V = + L(Int) in ";
  let shown = (src, expected) => shown(types ++ src, expected);
  shown("(fun K : ? -> 3)(L(2))", ["L(2)"]);
  shown("let f = fun K : ? -> 3 in (f(L(2)), f(L(4)))", ["L(2)", "L(4)"]);
  shown("let y = 5 in let f = fun K : ? -> y in f(L(2))", ["L(2)"]);
  shown("((fun K : ? -> 3) : ? -> Int)(L(2))", ["L(2)"]);
  shown("case C(L(2)) | C(K) => 0 end", ["C(L(2))"]);
  shown("let C(K) = C(L(2)) in 0", ["C(L(2))"]);
  /* Visit earlier values and the first pending binding, never its suffix. */
  shown("{ let C(K) = C(L(2)); let C(K) = C(L(4)) }", ["C(L(2))"]);
  shown(
    "let f = fun x : T -> case x | C(K) => 3 end in { module N = { let x = f(C(L(2))) }; let C(K) = C(L(4)) }",
    ["C(L(2))", "C(L(4))"],
  );
  shown("case C(2) | C(1) => 0 | _ => 1 end", []);
  shown("case C(?) | C(1) => 0 | _ => 1 end", []);
  shown("fun x -> (fun K : ? -> 3)(L(2))", []);
  shown("if ? then (fun K : ? -> 3)(L(2)) else 3", []);
};

let test_after_empty_case = () => {
  open Language;
  let before =
    Test_Evaluator_Prelude.parse_exp(
      "let absurd : Void -> Int = fun v -> case v end in test 1 + 1 == 2 end",
    );
  let after =
    Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=3, before);
  let statuses = model =>
    Web.EvalResult.Model.test_results(model)
    |> Option.value_exn
    |> (tests => List.map(tests.statuses, ~f=TestStatus.to_string));
  let first = calculate(Web.EvalResult.Model.init, before);
  check(list(string), "before", ["Pass"], statuses(first));
  check(
    list(string),
    "after",
    ["Fail"],
    statuses(calculate(first, after)),
  );
};

/* An edit is evaluated in the worker, and before that has finished another
   comes. Meanwhile the marks of what was reused are of the evaluation that runs.
   The next one gets the cache of the last that finished: entries hold for each
   other only if one evaluation made or reused them all, and the unfinished one
   has made only a part. */
let test_superseded_evaluation = () => {
  open Language;
  let requests = ref([]);
  let calculate =
    calculate(
      ~queue_worker=
        Some(
          request => {
            requests := [request, ...requests^];
            Web.WorkerClient.new_request_id();
          },
        ),
    );
  let update = (model, term, action) =>
    calculate(
      Web.EvalResult.Update.update(
        ~settings=Web.Settings.Model.init,
        action,
        model,
      ).
        model,
      term,
    );
  let last_request = (): WorkerServer.Request.value => List.hd_exn(requests^);
  let start = () => {
    let { expr, eval_info_map, prev }: WorkerServer.Request.value =
      last_request();
    Evaluator.start_yielding_evaluation(
      ~prev,
      ~eval_info=eval_info_map,
      ~env=Builtins.env_init,
      expr,
    );
  };
  let finish = evaluation =>
    switch (
      Evaluator.run_yielding_slice(~step_budget=Int.max_value, evaluation)
    ) {
    | EvaluationCompleted((result, state)) =>
      Web.EvalResult.Update.UpdateResult(
        ResultOk({
          result,
          state,
        }),
      )
    | EvaluationYielded(_) => fail("evaluation yielded")
    };
  let reused = model =>
    Web.EvalResult.Model.latest_incr_eval(model).reused |> Id.Map.length;
  let exp =
    Test_Evaluator_Prelude.parse_exp(
      "let x = 1 + 2 in let y = 5 + 6 in let z = 100 in (x, y, z)",
    );
  let edited = n =>
    Test_Evaluator_Incremental.replace_int_lit(~from=100, ~to_=n, exp);

  let model = calculate(Web.EvalResult.Model.init, exp);
  let model = update(model, exp, StartStreamingEval);
  let model = update(model, exp, finish(start()));
  let finished = last_request().prev;
  check(bool, "the first has no cache", true, IncrEval.is_empty(finished));
  check(int, "and reuses nothing", 0, reused(model));

  let model = calculate(model, edited(101));
  let cache = last_request().prev;
  check(bool, "the second has one", false, IncrEval.is_empty(cache));
  let model = update(model, edited(101), StartStreamingEval);
  check(int, "no marks when it starts", 0, reused(model));
  let evaluation = start();
  let rec until_reuse = evaluation =>
    switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
    | EvaluationCompleted(_) => fail("finished without reuse")
    | EvaluationYielded(evaluation) =>
      let stream = Evaluator.drain_streaming_outbox(evaluation);
      Id.Map.is_empty(stream.completed.reused)
        ? until_reuse(evaluation) : (evaluation, stream);
    };
  let (evaluation, stream) = until_reuse(evaluation);
  let model = update(model, edited(101), MergeStreamingEval(stream));
  check(int, "a mark once the first part is reused", 1, reused(model));

  let superseding = calculate(model, edited(102));
  check(
    bool,
    "a third has the cache that the second had",
    true,
    phys_equal(last_request().prev, cache),
  );
  check(int, "and no marks yet", 0, reused(superseding));

  let model = update(model, edited(101), finish(evaluation));
  check(bool, "all marks at the end", true, reused(model) >= 2);
};

module IncrementalSetting = {
  open Language;
  module Model = Web.EvalResult.Model;
  module Programs = Test_Evaluator_Incremental.Waiting;

  /* Give the worker the cost of an expensive run, as in the cost gate test. */
  let worker = (~incremental_eval, model: Model.t, term) => {
    let prev = Model.latest_incr_eval(model);
    let model = {
      ...model,
      incr_eval:
        Calculated({
          ...prev,
          steps: WorkerServer.incremental_min_prev_steps,
        }),
    };
    let request = ref(None);
    ignore(
      calculate(
        ~queue_worker=
          Some(
            r => {
              request := Some(r);
              Web.WorkerClient.new_request_id();
            },
          ),
        ~incremental_eval,
        model,
        term,
      ),
    );
    Test_WorkerServer.run_request(Option.value_exn(request^));
  };

  let sync = (~incremental_eval, model, term) =>
    Model.latest_incr_eval(calculate(~incremental_eval, model, term));

  /* With reuse off the cache records the edited literal and no reuse marks. */
  let from_scratch = (term, cache: EvaluatorState.incr_eval) => {
    let edited = Test_Evaluator_Incremental.nth_top_level_rhs(1, term);
    Id.Map.is_empty(cache.reused)
    && Option.exists(
         Id.Map.find(cache.entries, Exp.rep_id(edited)), ~f=entry =>
         Exp.fast_equal(entry.value, edited)
       );
  };

  /* The unchanged first binding makes this edit reusable on both paths. */
  let respects_setting = (run, model, term) => {
    let on: EvaluatorState.incr_eval =
      run(~incremental_eval=true, model, term);
    !Id.Map.is_empty(on.reused)
    && from_scratch(term, run(~incremental_eval=false, model, term));
  };

  let program = defs => "let keep = 10 + 1 in " ++ Programs.source_of(defs);
  let law =
    QuickAndSlow.law(
      ~quick=2,
      ~count=40,
      "Turning off incremental evaluation prevents reuse in the worker and on the main thread",
      QCheck.make(~print=program, Programs.program),
      defs => {
        let before = Test_Evaluator_Prelude.parse_exp(program(defs));
        let model = calculate(Model.init, before);
        let after =
          Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=7, before);
        respects_setting(worker, model, after)
        && respects_setting(sync, model, after);
      },
    );
};

/* Constructor printing at a program's result.

   THE PROPERTIES

   no_added_type_declaration: when every constructor name is declared once,
   printing a result introduces no type declaration.

   same_value_when_put_back: putting the printed result in place of the
   program's last expression type-checks and evaluates to the same value.

   keeps_type_declaration: when a bare constructor name would read back as
   another sum or value, its printed result keeps a type declaration.

   same_sum_when_put_back: putting a shadowed constructor's print back in
   place of the last expression preserves both its value and its sum type.

   Programs come from Programs.gen (without quotations, implicit quantifiers,
   or shadowing, size 2); we skip programs whose evaluation exceeds 20,000
   steps. */
module ConstructorPrinting = {
  open Haz3lcore;
  open Language;

  let print_settings: ExpToSegment.Settings.t = {
    ...ExpToSegment.Settings.of_core(~inline=false, CoreSettings.on),
    fold_fn_bodies: `NoFold,
    fold_case_clauses: false,
    project_tables: false,
    show_ascriptions: true,
    hide_fixpoints: false,
    show_implicit_quantifiers: false,
  };

  let count_ty_aliases = (e: Exp.t): int => {
    let n = ref(0);
    let _ =
      Exp.map_term(
        ~f_exp=
          (go, e) => {
            switch (e.term) {
            | TyAlias(_) => incr(n)
            /* Only TyAlias introduces an inline type declaration. */
            | _ => ()
            };
            go(e);
          },
        e,
      );
    n^;
  };

  let rec replace_last_exp = (program: Exp.t, replacement: Exp.t): Exp.t => {
    let (term, wrap) = Exp.unwrap(program);
    switch (term) {
    | Let(p, d, body) =>
      Let(p, d, replace_last_exp(body, replacement)) |> wrap
    | ModuleExp(mp, d, body) =>
      ModuleExp(mp, d, replace_last_exp(body, replacement)) |> wrap
    | TyAlias(tp, d, body) =>
      TyAlias(tp, d, replace_last_exp(body, replacement)) |> wrap
    | Theorem(h, d, body) =>
      Theorem(h, d, replace_last_exp(body, replacement)) |> wrap
    | Use(t, body) => Use(t, replace_last_exp(body, replacement)) |> wrap
    | Seq(e1, body) => Seq(e1, replace_last_exp(body, replacement)) |> wrap
    /* Any other form is the program's final expression (mirrors result_context). */
    | _ => replacement
    };
  };

  let eval_term = (exp: Exp.t) => {
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=20_000,
        ~env=Builtins.env_init,
        ~eval_info=StandaloneProgram.eval_info(info),
        elab,
      )
    ) {
    | LimitedCompleted((result, _)) => Some((info, result))
    | StepLimitExceeded => None
    };
  };

  let print_in = (ctx: Ctx.t, result: Exp.t): (string, Exp.t) => {
    let text =
      ExpToSegment.exp_to_segment(~ctx, ~settings=print_settings, result)
      |> CutTypes.to_copy
      |> Printer.of_segment(~holes="?");
    (text, Programs.parse(text));
  };

  /* When every constructor name is declared once, printing a result
     introduces no type declaration. */
  let no_added_type_declaration =
      (~program, ~text, evaluated: Exp.t, printed: Exp.t): unit =>
    if (count_ty_aliases(printed) > count_ty_aliases(evaluated)) {
      QCheck.Test.fail_reportf(
        "no_added_type_declaration failed\nProgram:\n%s\nPrinted:\n%s",
        program,
        text,
      );
    };

  /* Putting the printed result in place of the program's last expression
     type-checks and evaluates to the same value. */
  let same_value_when_put_back =
      (~ctx, ~src, ~text, program: Exp.t, evaluated: Exp.t, printed: Exp.t)
      : unit => {
    let replaced = replace_last_exp(program, printed);
    switch (eval_term(replaced)) {
    | None =>
      QCheck.Test.fail_reportf(
        "same_value_when_put_back: re-evaluation timed out\nProgram:\n%s\nPrinted:\n%s",
        src,
        text,
      )
    | Some((info', result')) =>
      switch (ErrorPrint.all(info')) {
      | [_, ..._] as errors =>
        QCheck.Test.fail_reportf(
          "same_value_when_put_back: static errors after putting print back\nProgram:\n%s\nPrinted:\n%s\nErrors:\n%s",
          src,
          text,
          String.concat(~sep="\n", errors),
        )
      | [] =>
        let dyn_equal =
          switch (DHExp.poly_equal(evaluated, result')) {
          | Some(eq) => eq
          | None => true
          };
        let (text', printed') = print_in(ctx, result');
        if (!dyn_equal
            || !Equality.ignoring_ascriptions.exp(printed, printed')) {
          QCheck.Test.fail_reportf(
            "same_value_when_put_back failed\nProgram:\n%s\nPrinted:\n%s\nRe-evaluated:\n%s",
            src,
            text,
            text',
          );
        };
      }
    };
  };

  /* When a bare constructor name would read back as another sum or value,
     its printed result keeps a type declaration. */
  let keeps_type_declaration = (~src, ~text, printed: Exp.t): unit =>
    if (count_ty_aliases(printed) == 0) {
      QCheck.Test.fail_reportf(
        "keeps_type_declaration failed\nProgram:\n%s\nPrinted:\n%s",
        src,
        text,
      );
    };

  /* Putting a shadowed constructor's print back in place of the last
     expression preserves both its value and its sum type. */
  let same_sum_when_put_back =
      (~src, ~text, program: Exp.t, evaluated: Exp.t, printed: Exp.t): unit => {
    let replaced = replace_last_exp(program, printed);
    switch (eval_term(replaced)) {
    | None =>
      QCheck.Test.fail_reportf(
        "same_sum_when_put_back: re-evaluation timed out\nProgram:\n%s\nPrinted:\n%s",
        src,
        text,
      )
    | Some((info', result')) =>
      switch (ErrorPrint.all(info')) {
      | [_, ..._] as errors =>
        QCheck.Test.fail_reportf(
          "same_sum_when_put_back: static errors\nProgram:\n%s\nPrinted:\n%s\nErrors:\n%s",
          src,
          text,
          String.concat(~sep="\n", errors),
        )
      | [] =>
        if (!
              Equality.semantic.exp(
                Substitution.in_exp(Environment.empty, evaluated),
                Substitution.in_exp(Environment.empty, result'),
              )) {
          QCheck.Test.fail_reportf(
            "same_sum_when_put_back failed\nProgram:\n%s\nPrinted:\n%s",
            src,
            text,
          );
        }
      }
    };
  };

  let gen_unique = st => {
    let unknowns = Programs.percent(25, st);
    Programs.gen(
      {
        ...Programs.running,
        quotations: false,
        quantifiers: false,
        unknowns,
        size: 2,
      },
      st,
    );
  };

  /* Pairs of sums sharing a constructor name where bare C cannot denote the
     first sum in the second's scope. */
  let gen_shadowed = {
    open QCheck.Gen;
    let base =
      oneof_list([("Int", "1"), ("Bool", "true"), ("String", "\"s\"")]);
    let* (t1, v1) = base;
    let* (t2, v2) =
      oneof_list(
        List.filter(
          [("Int", "1"), ("Bool", "true"), ("String", "\"s\"")],
          ~f=((t, _)) =>
          !String.equal(t, t1)
        ),
      );
    oneof_list([
      Printf.sprintf(
        "type S1 = + C(%s) in let x : S1 = C(%s) in type S2 = + C(%s) in x",
        t1,
        v1,
        t2,
      ),
      Printf.sprintf(
        "type S1(a) = + No + So(a, %s) in let x : S1(%s) = No in type S2(a) = + No + So(a, %s) in x",
        t1,
        t1,
        t2,
      ),
      Printf.sprintf(
        "type S1(a) = + No + So(a) in let x : S1(%s) = So(%s) in type S2(a) = + No + So([a]) in x",
        t1,
        v1,
      ),
      Printf.sprintf(
        "type S1(a, b) = + No + Two(a, b) in let x : S1(%s, %s) = No in type S2(a) = + No + Two(a, a) in x",
        t1,
        t2,
      ),
      Printf.sprintf(
        "type S1 = abs a -> abs b -> + Two(a, b) in let x : S1(%s)(%s) = Two(%s, %s) in type S2 = abs a -> + Two(a, a) in x",
        t1,
        t2,
        v1,
        v2,
      ),
      Printf.sprintf(
        "type S1(a) = + No + So(a, %s) in let x : S1(%s) = No in type S2(a) = + No + So(a, ?) in x",
        t1,
        t2,
      ),
      "type S1 = + C(poly b -> (b, b)) in let x : S1 = C(typfun b -> (?, ?)) in type S2(a) = + C(poly b -> (a, b)) in x",
      "type S1(a) = + No + So(a) in let f = So in type S2(a) = + No + So([a]) in f",
      Printf.sprintf(
        "type S1(a) = + No + So(a, %s) in let x : S1(%s) = No in module No = { let v = 1 } in x",
        t1,
        t1,
      ),
      Printf.sprintf(
        "type R1(a) = + E + F(a, R1(a)) in let x : R1(%s) = E in type R2(a) = + E + F([a], R2(a)) in x",
        t1,
      ),
    ]);
  };

  let has_ctor = (names: list(string), e: Exp.t): bool =>
    Programs.has(
      fun
      | Constructor(c, _) => List.mem(names, c, ~equal=String.equal)
      /* Only Constructor carries a constructor name. */
      | _ => false,
      e,
    );

  let has_poly_ctor = (names: list(string), e: Exp.t): bool =>
    Programs.has(
      fun
      | Constructor(c, Some(Some({ term: Poly(_), _ }))) =>
        List.mem(names, c, ~equal=String.equal)
      /* Only Constructor carries a constructor name and schema. */
      | _ => false,
      e,
    );

  let unique_law = {
    let one_param =
      QuickAndSlow.aim(
        ~minimum=1,
        "one-parameter non-recursive constructor in result",
      );
    let two_param =
      QuickAndSlow.aim(
        ~minimum=1,
        "two-parameter non-recursive constructor in result",
      );
    let curried_param =
      QuickAndSlow.aim(
        ~minimum=1,
        "curried parameterized constructor in result",
      );
    let poly_curried =
      QuickAndSlow.aim(
        ~minimum=1,
        "unspecialized polymorphic constructor of curried family in result",
      );
    let rec_param =
      QuickAndSlow.aim(
        ~minimum=1,
        "recursive parameterized constructor in result",
      );
    let has_case = QuickAndSlow.aim(~minimum=1, "case expression");
    QuickAndSlow.law(
      ~quick=2,
      ~count=200,
      ~aims=[
        one_param,
        two_param,
        curried_param,
        poly_curried,
        rec_param,
        has_case,
      ],
      "Unique constructors print without type declarations and evaluate the same when put back",
      QCheck.make(~print=Fn.id, gen_unique),
      src => {
        if (String.is_substring(src, ~substring="case ")) {
          QuickAndSlow.reach(has_case);
        };
        let program = Programs.parse(src);
        switch (eval_term(program)) {
        | None => true
        | Some((info, evaluated)) =>
          if (has_ctor(["D0", "D1", "D2"], evaluated)) {
            QuickAndSlow.reach(one_param);
          };
          if (has_ctor(["G0", "G1"], evaluated)) {
            QuickAndSlow.reach(two_param);
          };
          if (has_ctor(["K0", "K1"], evaluated)) {
            QuickAndSlow.reach(curried_param);
          };
          if (has_poly_ctor(["K1"], evaluated)) {
            QuickAndSlow.reach(poly_curried);
          };
          if (has_ctor(["E", "F"], evaluated)) {
            QuickAndSlow.reach(rec_param);
          };
          let ctx = ExpToSegment.result_context(program, info);
          let (text, printed) = print_in(ctx, evaluated);
          no_added_type_declaration(~program=src, ~text, evaluated, printed);
          same_value_when_put_back(
            ~ctx,
            ~src,
            ~text,
            program,
            evaluated,
            printed,
          );
          true;
        };
      },
    );
  };

  let shadowed_law =
    QuickAndSlow.law(
      ~quick=6,
      ~count=80,
      "Shadowed constructors keep a type declaration and read back as the same sum",
      QCheck.make(~print=Fn.id, gen_shadowed),
      src => {
        let program = Programs.parse(src);
        switch (eval_term(program)) {
        | None => true
        | Some((info, evaluated)) =>
          let ctx = ExpToSegment.result_context(program, info);
          let (text, printed) = print_in(ctx, evaluated);
          keeps_type_declaration(~src, ~text, printed);
          same_sum_when_put_back(~src, ~text, program, evaluated, printed);
          true;
        };
      },
    );
};

let tests = (
  "EvalResult",
  [
    test_case(
      "a timeout shows only its message, with the time limit", `Quick, () =>
      check_message_alone(
        Timeout,
        Printf.sprintf(
          "Evaluation timed out after %d s",
          Web.WorkerClient.eval_timeout_ms / 1000,
        ),
      )
    ),
    test_case("an unknown exception shows only its message", `Quick, () =>
      check_message_alone(UnknownException("boom"), "boom")
    ),
    test_case(
      "an evaluator error shows only its message",
      `Quick,
      () => {
        let err = Language.EvaluatorError.InvalidBuiltin("nope");
        check_message_alone(
          EvaulatorError(err),
          Language.EvaluatorError.show(err),
        );
      },
    ),
    test_case(
      "a successful result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="ok",
        ~status_classes=["ok"],
        ResultOk({
          result: Language.Exp.fresh(EmptyHole),
          state: Language.EvaluatorState.empty,
        }),
      )
    ),
    test_case(
      "an awaiting-worker result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="pending",
        ~status_classes=["pending", "pending-ack"],
        ResultPending(AwaitingWorkerAck),
      )
    ),
    test_case(
      "an evaluating result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="pending",
        ~status_classes=["pending", "pending-evaluating"],
        ResultPending(Evaluating),
      )
    ),
    test_case(
      "a failed run says nothing of the last result's editor",
      `Quick,
      check_hidden_result,
    ),
    test_case(
      "with evaluation off, nothing is said of the last result's editor",
      `Quick,
      check_result_hidden_by_settings,
    ),
    test_case(
      "Constructor names below the last binding",
      `Quick,
      constructor_names,
    ),
    test_case(
      "Keep different sums apart in a result",
      `Slow,
      constructor_collisions,
    ),
    test_case(
      "unmatched values are identified at the result, including inside a tuple",
      `Quick,
      test_unmatched,
    ),
    test_case(
      "a function in the result is marked where its pattern misses",
      `Quick,
      test_unmatched_literal,
    ),
    test_case(
      "an edit after an empty case updates the cell's tests",
      `Quick,
      test_after_empty_case,
    ),
    test_case(
      "an edit during an evaluation: marks and cache",
      `Quick,
      test_superseded_evaluation,
    ),
  ]
  @ IncrementalSetting.law
  @ ConstructorPrinting.unique_law
  @ ConstructorPrinting.shadowed_law,
);
