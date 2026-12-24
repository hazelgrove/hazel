open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* A chain of `let`s nests each body in the one before, and a program can have
   thousands. What goes through a program between its text and its result goes
   down such a chain in a loop. A loop that forgets a `let`, or does things in
   the wrong order, gives another result than the recursion it stands for, so
   that is the first thing tested; the second is how deep each part goes
   (bench/depth measures that in a browser). */

/* --- The loop is the recursion --- */

/* Each body that is a `let` in parentheses: these end the loop, so that every
   `let` is gone through on its own. */
let apart = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e: Exp.t) => {
        let e = continue(e);
        switch (e.term) {
        | Let(p, def, { term: Let(_), _ } as body) => {
            ...e,
            term: Let(p, def, Exp.fresh(Parens(body))),
          }
        /* only `let`s make a chain */
        | _ => e
        };
      },
    e,
  );

let arb_chain: QCheck.arbitrary(Exp.t) = {
  let part = QCheck_Util.arb_exp(~minimal_idents=true, 12);
  QCheck.(
    map(
      ((defs, body)) =>
        List.fold_right(
          defs,
          ~init=body,
          ~f=((name, def: Exp.t), body) => {
            let p: Pat.t =
              switch (def.term) {
              /* Now and then a pattern that is more than a variable */
              | Fun(p, _, _, _) => p
              /* any other definition has a variable */
              | _ => Pat.fresh(Var(name))
              };
            Exp.fresh(Let(p, def, body));
          },
        ),
      pair(
        list_size(
          Gen.int_range(1, 6),
          pair(oneof_list(["x", "y", "f"]), part),
        ),
        part,
      ),
    )
    |> set_print(QCheck_Util.show_core_exp)
  );
};

let law = (name, holds) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(~name, ~count=200, arb_chain, holds),
  );

let expression_ids = (e: Exp.t): list(Id.t) => {
  let ids = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    ids := [Exp.rep_id(e), ...ids^];
    continue(e);
  };
  let _: Exp.t = Exp.map_term(~f_exp, e);
  ids^;
};

let iter_visits_what_map_term_does = e => {
  let ids = ref([]);
  Exp.iter(e => ids := [Exp.rep_id(e), ...ids^], e);
  List.sort(ids^, ~compare=Id.compare)
  == List.sort(expression_ids(e), ~compare=Id.compare);
};

/* The names free in each expression of `e`, in the order they are given */
let free_vars = (~of_: list(Id.t), e: Exp.t) => {
  let found = ref([]);
  Exp.iter_with_free_vars(e, ~f=(e, vars) =>
    if (List.mem(of_, Exp.rep_id(e), ~equal=Id.equal)) {
      found := [(Exp.rep_id(e), Set.to_list(vars)), ...found^];
    }
  );
  found^;
};

let same_free_vars = e => {
  let of_ = expression_ids(e);
  free_vars(~of_, e) == free_vars(~of_, apart(e));
};

let same_trace = e => {
  let lexemes = e =>
    List.map(Exp.annotation_trace(e), ~f=(x: Exp.annotation_entry) =>
      x.lexeme
    );
  /* Each expression spelled in its own way, so that the order shows. */
  let n = ref(0);
  let spelled =
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) => {
          incr(n);
          continue({
            ...e,
            annotation: {
              ...e.annotation,
              lexeme: Some(string_of_int(n^)),
            },
          });
        },
      e,
    );
  List.filter_opt(lexemes(spelled))
  == List.filter_opt(lexemes(apart(spelled)));
};

let same_written_apart = e =>
  Exp.fast_equal(Exp.written_apart(e), Exp.written_apart(apart(e)));

/* The types, the errors and the elaboration. The ancestors differ by the
   parentheses. */
let same_statics = e => {
  let mk = Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)));
  switch (mk(e), mk(apart(e))) {
  | ((map, elab), (map', elab')) =>
    Exp.fast_equal(elab, elab')
    && List.for_all(expression_ids(e), ~f=id =>
         switch (
           Statics.Map.lookup_exp(id, map),
           Statics.Map.lookup_exp(id, map'),
         ) {
         | (Some(a), Some(b)) =>
           Typ.fast_equal(a.ana, b.ana)
           && Typ.fast_equal(a.syn_ty, b.syn_ty)
           && Typ.fast_equal(a.elab_syn_ty, b.elab_syn_ty)
           && List.equal(Test_Statics_Prelude.equal_mark, a.marks, b.marks)
           && List.length(a.warnings) == List.length(b.warnings)
           && List.length(a.ctx.entries) == List.length(b.ctx.entries)
         | (None, None) => true
         | (Some(_), None)
         | (None, Some(_)) => false
         }
       )
  /* Statics does not take every random program (qcheck_statics_does_not_crash) */
  | exception (Failure(msg))
      when Test_Statics_Properties.is_known_statics_failure(msg) =>
    true
  };
};

/* --- How deep --- */

let lets = 5000;

let goes_through = () => {
  let deep = (part, f) =>
    switch (f()) {
    | x => x
    | exception Stack_overflow =>
      failf("%s: the stack overflows on %d lets", part, lets)
    };
  let settings = CoreSettings.on;
  let z =
    deep("parsing", () => EditorWork.zipper_of(EditorWork.let_chain(lets)));
  let term =
    deep("making a term", () =>
      fst(MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp)).term
    );
  let (info_map, elab) =
    deep("statics", () =>
      Statics.mk(settings, Builtins.ctx_init(Some(Int)), term)
    );
  let _: CachedSyntax.t =
    deep("the syntax cache", () => CachedSyntax.init(z));
  let eval_info =
    deep("the evaluator's information", () =>
      EvalInfo.of_info_map(~targets=Id.Map.empty, ~program=elab, info_map)
    );
  let copy = Exp.map_term(~f_exp=(_, e) => e, elab);
  let _: bool = deep("comparing", () => Exp.fast_equal(elab, copy));
  let _: list(Exp.annotation_entry) =
    deep("the annotations", () => Exp.annotation_trace(elab));
  let (value, state) =
    deep("evaluation", () =>
      Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab)
    );
  let _: IncrEval.t(EvaluatorState.t) =
    deep("the reuse pass", () =>
      ReusePass.reuse_pass(
        ~prev=state.incr_eval,
        ~eval_info,
        ~env=Builtins.env_init,
        Grammar.map_exp_annotation(Fun.id, elab),
      )
    );
  let _: EvaluatorState.t =
    deep("collecting the stream", () =>
      StreamCollector.collect_stream_state(
        IncrEval.outbox_of_completed(state.incr_eval),
        elab,
      )
    );
  check(
    string,
    "the result",
    string_of_int(lets - 1),
    QCheck_Util.show_core_exp(value),
  );
};

/* The tests run with 8 MB of stack (run_node.sh), and a browser's page has what
   node has if it is not told otherwise, about 1 MB. So this runs the test it is
   in again, in a node that is not told. That one stops when the test is done, as
   Alcotest's own report on all the tests it did not run takes more stack. */
module Js = Js_of_ocaml.Js;
let marker = "HAZEL_TEST_PAGE_STACK";
let on_the_stack_of_a_page = (f: unit => unit): unit =>
  if (Option.is_some(Sys.getenv(marker))) {
    switch (f()) {
    | () => Stdlib.exit(0)
    | exception exn =>
      Stdlib.prerr_endline(Exn.to_string(exn));
      Stdlib.exit(1);
    };
  } else {
    let run: Js.t(Js.js_string) =
      Js.Unsafe.fun_call(
        Js.Unsafe.js_expr(
          {|(function (marker) {
            const env = { ...process.env, [marker]: "1" };
            delete env.HAZEL_TEST_SHARD;
            delete env.HAZEL_JUNIT_PATH;
            const options = process.execArgv.filter(
              (option) => !option.startsWith("--stack-size"));
            const { status, signal, stdout, stderr } =
              require("child_process").spawnSync(
                process.execPath,
                [...options, process.argv[1], "test", "Deep programs", "5"],
                { env, encoding: "utf8", maxBuffer: 1 << 28 });
            return status === 0
              ? "" : `status ${status} ${signal}\n${stdout.slice(-3000)}${stderr.slice(-3000)}`;
          })|},
        ),
        [|Js.Unsafe.inject(Js.string(marker))|],
      );
    check(string, "the run with a page's stack", "", Js.to_string(run));
  };

let tests = (
  "Deep programs",
  [
    law("Exp.iter visits what map_term does", iter_visits_what_map_term_does),
    law("Free variables do not depend on a chain", same_free_vars),
    law("Annotations do not depend on a chain", same_trace),
    law("Names written apart do not depend on a chain", same_written_apart),
    law("Statics do not depend on a chain", same_statics),
    test_case(
      "Thousands of lets go through every part on a page's stack", `Quick, () =>
      on_the_stack_of_a_page(goes_through)
    ),
  ],
);
