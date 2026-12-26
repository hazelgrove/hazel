open Alcotest;
open Language;
open Js_of_ocaml;

/* The page's JS and the Wasm worker give the same answers. The other suites
   can run on either engine (README.md), but each run there only agrees with
   itself. Here the page's side elaborates a program for the worker's range,
   evaluates it, and sends it over the real wire to the real worker.

   Only where HAZEL_WASM_WORKER names the built worker.bc.wasm.js, as that
   needs wasm_of_ocaml. */
let worker_path = Stdlib.Sys.getenv_opt("HAZEL_WASM_WORKER");

/* A worker on a thread of its own, asked synchronously: Alcotest and QCheck
   wait for no promise. */
let start_worker =
  Js.Unsafe.pure_js_expr(
    {|(function (path) {
        const { Worker, MessageChannel, receiveMessageOnPort } =
          require("node:worker_threads");
        const posted = new Int32Array(new SharedArrayBuffer(4));
        const { port1, port2 } = new MessageChannel();
        const code = `
          const { path, posted, port } = require("node:worker_threads").workerData;
          const post = m => {
            port.postMessage(m); Atomics.add(posted, 0, 1); Atomics.notify(posted, 0);
          };
          process.on("uncaughtException", e => post({ died: String(e && e.stack || e) }));
          globalThis.postMessage = post;
          Object.defineProperty(globalThis, "onmessage", {
            get: () => null,
            set(handler) { port.on("message", data => handler({ data })); },
          });
          require(path);`;
        new Worker(code, {
          // about the stack of a browser's worker
          resourceLimits: { stackSizeMb: 1 },
          eval: true, stdout: true, workerData: { path, posted, port: port2 }, transferList: [port2],
        }).unref();
        port1.unref();
        return {
          send(m) { port1.postMessage(m); },
          receive() {
            for (;;) {
              const seen = Atomics.load(posted, 0);
              const m = receiveMessageOnPort(port1);
              if (m && m.message.died) throw Error("The worker died: " + m.message.died);
              if (m) return m.message;
              if (Atomics.wait(posted, 0, seen, 60000) === "timed-out")
                throw Error("No answer from the worker");
            }
          },
        };
      })|},
  );

let receive = (worker): WorkerServer.ServerMessage.t =>
  WorkerServer.Active.decode_response(
    Js.Unsafe.meth_call(worker, "receive", [||]),
  );

/* The worker and the range that it has announced */
let worker =
  lazy({
    let path = Option.value_exn(worker_path);
    let worker =
      Js.Unsafe.fun_call(
        start_worker,
        [|Js.Unsafe.inject(Js.string(path))|],
      );
    switch (receive(worker)) {
    | Ready(max) => (worker, max)
    /* A worker sends nothing before that. */
    | _ => fail("expected the worker to say that it is ready")
    };
  });

let last_id = ref(0);
let ask = (value: WorkerServer.Request.value): WorkerServer.Response.value => {
  let (worker, _) = Lazy.force(worker);
  incr(last_id);
  let request_id = last_id^;
  let message =
    WorkerServer.Active.encode_request(
      Evaluate({
        request_id,
        batch: [("cell", value)],
      }),
    );
  ignore(
    Js.Unsafe.meth_call(worker, "send", [|Js.Unsafe.inject(message)|]),
  );
  let rec wait = () =>
    switch (receive(worker)) {
    | Result({ request_id: id, response: [(_, response)], _ })
        when id == request_id => response
    | Result(_) => fail("a result of another request")
    | Ready(_) => fail("a second Ready")
    | Ack(_)
    | Stream(_)
    | Coverage(_) => wait()
    };
  wait();
};

/* A worker uses a cache only after a run of some length
   (WorkerServer.wants_incremental). */
let usable = (cache: EvaluatorState.incr_eval): EvaluatorState.incr_eval => {
  ...cache,
  steps: Int.max(cache.steps, WorkerServer.incremental_min_prev_steps),
};

let check_same = (~name, term, page: WorkerServer.Response.value, wasm): unit =>
  switch (page, wasm) {
  | (Error(e1), Error(e2)) =>
    check(
      string,
      name ++ ": error",
      ProgramResult.show_error(e1),
      ProgramResult.show_error(e2),
    )
  | (Ok((v, _)), Error(e)) =>
    failf(
      "%s: %s on the page, on Wasm the error %s",
      name,
      QCheck_Util.show_core_exp(v),
      ProgramResult.show_error(e),
    )
  | (Error(e), Ok((v, _))) =>
    failf(
      "%s: the error %s on the page, on Wasm %s",
      name,
      ProgramResult.show_error(e),
      QCheck_Util.show_core_exp(v),
    )
  | (Ok((v1, s1)), Ok((v2, s2))) =>
    check(Test_Evaluator_IncrTypes.testable_as_shown, name, v1, v2);
    check(
      int,
      name ++ ": steps",
      EvaluatorState.get_step_count(s1),
      EvaluatorState.get_step_count(s2),
    );
    let tests = (s: EvaluatorState.t) =>
      List.map(TestMap.to_list(s.tests), ~f=((id, reports)) =>
        (
          Id.to_string(id),
          List.map(reports, ~f=(r: TestMap.instance_report) =>
            TestStatus.show(r.status)
          ),
        )
      );
    check(
      list(pair(string, list(string))),
      name ++ ": tests",
      tests(s1),
      tests(s2),
    );
    Test_Evaluator_Prelude.check_same_samples(
      name,
      term,
      EvaluatorState.get_probes(s1),
      EvaluatorState.get_probes(s2),
    );
    let steps = (s: EvaluatorState.t) =>
      Id.Map.to_alist(s.probes)
      |> List.map(~f=((id, samples)) =>
           (
             Id.to_string(id),
             List.map(samples, ~f=(s: Sample.t) =>
               (s.step_start, s.step_end)
             ),
           )
         );
    check(
      list(pair(string, list(pair(int, int)))),
      name ++ ": steps of the samples",
      steps(s1),
      steps(s2),
    );
  };

/* Runs programs one after the other, each with the cache of the one before,
   which has been over the wire for the worker. Whether all gave a value. */
let check_runs =
    (~name, runs: list((Test_Evaluator_Prelude.probes, Exp.t))): bool => {
  let (_, max) = Lazy.force(worker);
  let all_ok = ref(true);
  Test_Operators.with_max(max, () =>
    ignore(
      List.fold(
        runs,
        ~init=(IncrEval.empty, IncrEval.empty),
        ~f=((page_cache, wasm_cache), (probes, exp)) => {
          let (info_map, elab) =
            Test_Evaluator_Prelude.statics_with_probes(probes, exp);
          let eval_info =
            Test_Evaluator_Prelude.eval_info_with_probes(
              probes,
              exp,
              info_map,
            );
          let terminates =
            switch (
              Evaluator.evaluate_and_limit(
                ~step_limit=100_000,
                ~eval_info,
                ~env=Builtins.env_for_evaluator(),
                elab,
              )
            ) {
            | StepLimitExceeded => false
            | LimitedCompleted(_) => true
            | exception _ => true
            };
          if (!terminates) {
            (page_cache, wasm_cache);
          } else {
            let value = (prev): WorkerServer.Request.value => {
              expr: elab,
              eval_info_map: eval_info,
              prev,
            };
            let page = WorkerServer.evaluate_sync(value(page_cache));
            let wasm = ask(value(wasm_cache));
            check_same(~name, exp, page, wasm);
            let cache = (response: WorkerServer.Response.value) =>
              switch (response) {
              | Ok((_, s)) => usable(EvaluatorState.get_incr_eval(s))
              | Error(_) =>
                all_ok := false;
                IncrEval.empty;
              };
            (cache(page), cache(wasm));
          };
        },
      ),
    )
  );
  all_ok^;
};

/* Not key by key, as most tests read a program: that took most of the time */
let parse = (src: string): Exp.t =>
  switch (
    Haz3lcore.PersistentZipper.parse_text(~source="test", ~root=Exp, src)
  ) {
  | Some(z) => Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term
  | None => failf("cannot parse %s", src)
  };

/* Each parsed by itself, which takes much less than the text of all */
let check_programs = (srcs: list(string)): bool => {
  let terms = List.map(srcs, ~f=parse);
  check_runs(
    ~name=String.concat(~sep="\n", srcs),
    [
      (
        Test_Evaluator_Prelude.no_probes,
        IdTagged.FreshGrammar.Exp.tuple(terms),
      ),
    ],
  );
};

/* Arguments at the ends of what an int of each engine, a float, a byte and a
   literal can hold. Many for a builtin that takes one, a few for more: none of
   these is an exponent just below Operators.int_power's bound, which takes
   half a minute or more on both. */
let ints = [
  "0",
  "1",
  "-1",
  "2",
  "255",
  "1073741822",
  "1073741823",
  "1073741824",
  "-1073741824",
  "-1073741825",
  "2147483647",
  "2147483648",
  "-2147483648",
  "-2147483649",
  "4294967296",
  "9007199254740993",
  "123456789012345678901234567890",
];
let sints = ["max_sint", "min_sint", "0", "1", "-1", "2", "31", "46341"];
let floats = [
  "0.0",
  "-0.0",
  "1.0",
  "-1.5",
  "0.1",
  "0.0000001",
  "2.5",
  "1073741823.5",
  "1073741824.0",
  "-1073741824.9",
  "2147483648.0",
  "9007199254740992.0",
  "1000000000000000000000.0",
  "infinity",
  "neg_infinity",
  "nan",
];
let strings = [
  "",
  " ",
  "0",
  "7",
  "-7",
  "+7",
  " 7",
  "7 ",
  "007",
  "1_000",
  "_1",
  "1_",
  "0x1F",
  "0X1f",
  "-0x10",
  "0x",
  "0b101",
  "0o17",
  "0u12",
  "1e3",
  "1.5",
  ".5",
  "5.",
  "inf",
  "nan",
  "0x1p3",
  "1073741824",
  "-1073741825",
  "99999999999999999999",
  "true",
  "a,b",
  "aBé👍🏽b",
  "[",
  "İ",
];
let arguments_of = (~several, kind: Atom.cls): list(string) => {
  switch (kind) {
  | Int =>
    several
      ? ["0", "1", "-1", "3", "1073741824", "-2147483649", "2147483648"]
      : ints
  | Nat =>
    (
      several
        ? ["0", "1", "3", "1073741824", "2147483648"]
        : List.filter(ints, ~f=i => !String.is_prefix(i, ~prefix="-"))
    )
    |> List.map(~f=i => "nat_of_int(" ++ i ++ ")")
  | SInt =>
    List.map(sints, ~f=i =>
      String.is_suffix(i, ~suffix="_sint") ? i : "sint_of_int(" ++ i ++ ")"
    )
  | Float =>
    several
      ? [
        "0.0",
        "-0.0",
        "-1.5",
        "0.1",
        "2.5",
        "1073741824.0",
        "infinity",
        "nan",
      ]
      : floats
  | Bool => ["true", "false"]
  | String =>
    (several ? ["", "b", ",", "aBé👍🏽b", "a,b"] : strings)
    |> List.map(~f=s => "\"" ++ s ++ "\"")
  };
};

/* Each builtin that takes atoms, whichever there are */
let calls_of_builtins = () => {
  let kind_of = (t: Typ.t): option(Atom.cls) =>
    switch (t.term) {
    | Atom(kind) => Some(kind)
    /* Only an atom can be written down by its kind. */
    | _ => None
    };
  let rec products =
    fun
    | [] => [[]]
    | [choices, ...rest] => {
        let rest = products(rest);
        List.concat_map(choices, ~f=x => List.map(rest, ~f=xs => [x, ...xs]));
      };
  Ctx.get_var_entries(Builtins.ctx_init(Some(Int)))
  |> List.concat_map(~f=({ name, typ, _ }: Ctx.var_entry) => {
       let kinds =
         switch (typ.term) {
         | Arrow({ term: Prod([_, ..._] as entries), _ }, _) =>
           List.map(entries, ~f=entry =>
             switch (entry) {
             | Unlabeled(t) => kind_of(t)
             | _ => None
             }
           )
           |> Option.all
         | Arrow(t, _) => Option.map(kind_of(t), ~f=k => [k])
         /* A constant takes nothing. */
         | _ => None
         };
       switch (kinds) {
       | None => []
       | Some(kinds) =>
         let several = List.length(kinds) > 1;
         products(List.map(kinds, ~f=arguments_of(~several)))
         |> List.map(~f=args =>
              TyVar.written(name)
              ++ "("
              ++ String.concat(~sep=", ", args)
              ++ ")"
            );
       };
     });
};

let uses_of_operators = () => {
  let few = kind => arguments_of(~several=true, kind);
  let all = (ops, args, use) =>
    List.concat_map(ops, ~f=op =>
      List.concat_map(args, ~f=a =>
        List.map(args, ~f=b =>
          use ++ "(" ++ a ++ ") " ++ op ++ " (" ++ b ++ ")"
        )
      )
    );
  List.concat([
    all(["+", "-", "*", "/", "**", "<", "=="], sints, "use SInt in "),
    all(["+", "-", "*", "/", "<", "=="], few(Int), ""),
    all(["+.", "-.", "*.", "/.", "**.", "<.", "==."], few(Float), ""),
    List.concat_map(["0", "1", "-1"], ~f=a =>
      List.map(ints, ~f=b => "(" ++ a ++ ") ** (" ++ b ++ ")")
    ),
    /* The type has no literal for all of these, so with a mode of its own */
    List.concat_map(["0", "1", "2"], ~f=a =>
      List.map(["1073741824", "2147483647", "2147483648"], ~f=b =>
        "use Nat in " ++ a ++ " ** " ++ b
      )
    ),
    List.map(["1073741824", "2147483647", "2147483648"], ~f=b =>
      "10 ** " ++ b
    ),
  ]);
};

let on_wasm = (name, speed, f) =>
  test_case(name, speed, () =>
    switch (worker_path) {
    | None => skip()
    | Some(_) => f()
    }
  );

/* Many in one tuple, for a program each takes much longer, and one by one only
   where something is amiss: a group with a difference, or that stops at an
   error, which would hide the rest. */
let check_all = (srcs: list(string)) => {
  let failures =
    List.chunks_of(srcs, ~length=25)
    |> List.concat_map(~f=group =>
         switch (check_programs(group)) {
         | true => []
         | false
         | exception _ =>
           List.filter_map(group, ~f=src =>
             switch (check_programs([src, "0"])) {
             | _ => None
             | exception e => Some(src ++ "\n" ++ Exn.to_string(e))
             }
           )
         }
       );
  if (!List.is_empty(failures)) {
    failf(
      "%d of %d programs differ:\n%s",
      List.length(failures),
      List.length(srcs),
      String.concat(~sep="\n", failures),
    );
  };
};

/* Not a law that is assumed to hold where there is no worker: skipped there */
let law = (name, ~count, cases, holds) => {
  let (_, speed, run) =
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      QCheck.Test.make(~name, ~count, cases, holds),
    );
  on_wasm(name, speed, run);
};

let edits =
  law(
    "Programs with modules and probes, and their edits, run alike",
    ~count=60,
    QCheck.make(
      ~print=Test_Evaluator_IncrTypes.show_case,
      Test_Evaluator_IncrTypes.gen_case,
    ),
    case => {
      ignore(
        check_runs(~name="run", Test_Evaluator_IncrTypes.runs_of(case)),
      );
      true;
    },
  );

let any_program =
  law(
    "Any program runs alike with every probe on",
    ~count=300,
    QCheck_Util.arb_exp(~minimal_idents=true, 12),
    exp => {
      let probes = {
        ...Test_Evaluator_Prelude.no_probes,
        all: true,
      };
      ignore(check_runs(~name="run", [(probes, exp), (probes, exp)]));
      true;
    },
  );

/* The page has more stack here than the worker, so only the worker is asked.
   An error that it does not catch would end it, and the test with it. */
let test_overflow = () => {
  let (_, max) = Lazy.force(worker);
  let answer = src =>
    Test_Operators.with_max(
      max,
      () => {
        let (expr, eval_info_map) = StandaloneProgram.prepare(parse(src));
        ask({
          expr,
          eval_info_map,
          prev: IncrEval.empty,
        });
      },
    );
  let nested = "type T = + E + N(T) in
     let f : (Int, T) -> T =
       fun n, t -> if n == 0 then t else f(n - 1, N(t)) in
     f(10000, E)";
  switch (answer(nested)) {
  | Error(UnknownException(message)) =>
    check(string, "as on JS", Exn.to_string(Stdlib.Stack_overflow), message)
  | Error(e) => fail(ProgramResult.show_error(e))
  | Ok(_) => fail("expected a value too deep for the stack")
  };
  switch (answer("6 * 7")) {
  | Ok(({ term: Atom(Int(n)), _ }, _)) =>
    check(string, "the worker goes on", "42", Bigint.to_string(n))
  /* Any other answer is wrong. */
  | _ => fail("expected 42")
  };
};

let tests = (
  "WasmWorker",
  [
    on_wasm("Builtins at the ends of their arguments", `Quick, () =>
      check_all(calls_of_builtins())
    ),
    on_wasm("Operators at the ends of their arguments", `Quick, () =>
      check_all(uses_of_operators())
    ),
    edits,
    any_program,
    on_wasm("A value too deep for the worker's stack", `Quick, test_overflow),
  ],
);
