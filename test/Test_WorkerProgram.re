open Language;
open Haz3lcore;

let settings = CoreSettings.on;

let parse_zipper = (s: string): Zipper.t =>
  Option.value_exn(Parser.to_zipper(~root=Exp, s));

let statics_of = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings,
    ~is_dynamic_term=false,
    ~stitch=Fun.id,
    ~root=Exp,
    z,
  );

let eval_prepared = (p: WorkerProgram.prepared) =>
  Evaluator.evaluate(
    ~prev=p.prev,
    ~env=Builtins.env_init,
    ~eval_info=p.eval_info_map,
    p.expr,
  );

/* Deterministic completion grout and elaboration IDs: two independent
   parses + checks of the same source produce identical elaborated terms
   and info_map IDs, including lifted singletons, inferred tuple labels,
   unfinished expressions, and modules. */
let deterministic_ids = () => {
  let samples = [
    "let x = 1 + in x",
    "let p : (a=Int, b=Int) = (1, 2) in p.a",
    "let s : (a=Int) = 42 in s.a",
    "let (a=x) : (a=Int) = 7 in x",
    "let f : (x=Int, y=Int) -> Int = fun (x, y) -> x + y in f(1, 2)",
    "module M = { let a = 1; let b : (k=Int) = 2 } in M.a + M.b.k",
    "module M : { let x : (a=Int) } = { let x = 3 } in M.x.a",
  ];
  List.iter(
    samples,
    ~f=code => {
      let seg = MakeTerm.semantic_source(parse_zipper(code));
      let mk_once = () => {
        let parsed = fst(MakeTerm.from_source(seg));
        CachedStatics.init_from_term(
          ~settings,
          ~is_dynamic_term=false,
          parsed.term,
        );
      };
      let a = mk_once();
      let b = mk_once();
      Alcotest.(check(bool))(
        "elaborated term identical (including derived IDs): " ++ code,
        true,
        Poly.equal(a.elaborated, b.elaborated),
      );
      Alcotest.(check(bool))(
        "info_map keys identical: " ++ code,
        true,
        List.equal(
          Id.equal,
          Id.Map.keys(a.info_map),
          Id.Map.keys(b.info_map),
        ),
      );
    },
  );
};

/* Sending a load followed by incremental wire edits through
   WorkerProgram.post / receive / prepare evaluates identically to
   a fresh full check + evaluation on the page. */
let wire_edit_matches_full = () => {
  let z0 = parse_zipper("module M = { let x = 1; let y = 2 } in M.x + M.y");
  let act = (z, a) => {
    let e = Editor.Model.mk(~root=Exp, z);
    switch (
      Perform.go(
        ~settings,
        ~statics=CachedStatics.empty,
        ~syntax=e.syntax,
        ~root=Exp,
        a,
        e.state,
      )
    ) {
    | Ok(z') => z'
    | Error(_) => z
    };
  };
  let z1 = act(z0, Insert(" + 10"));
  let z2 = act(z1, Destruct(Local(Left, ByChar)));
  let z3 = act(z2, Insert("5"));
  let page = ref(WorkerProgram.empty);
  let worker = ref(WorkerProgram.empty);
  let prev = ref(IncrEval.empty);
  List.iteri(
    [z0, z1, z2, z3],
    ~f=(i, z) => {
      let request_id = i + 1;
      let st = statics_of(z);
      let inp = WorkerProgram.input(~settings, ~ana=None, st);
      let req: WorkerProgram.t = {
        request_id,
        batch: [
          (
            "cell",
            {
              input: inp,
              prev: prev^,
            },
          ),
        ],
      };
      let (page', posted) = WorkerProgram.post(page^, req);
      page := page';
      let (worker', received) =
        Option.value_exn(WorkerProgram.receive(worker^, posted));
      worker := worker';
      let (_, value) = List.hd_exn(received.batch);
      let worker_prepared = WorkerProgram.prepare(value);
      let full_prepared =
        WorkerProgram.of_statics(
          ~prev=IncrEval.empty,
          ~targets=st.targets,
          st,
        );
      Alcotest.(check(bool))(
        Printf.sprintf("step %d: prepared expr matches full", i),
        true,
        Poly.equal(worker_prepared.expr, full_prepared.expr),
      );
      let (w_res, w_state) = eval_prepared(worker_prepared);
      let (f_res, _) = eval_prepared(full_prepared);
      Alcotest.(check(bool))(
        Printf.sprintf("step %d: evaluated result matches full", i),
        true,
        Exp.fast_equal(w_res, f_res),
      );
      let response = [("cell", Ok((w_res, w_state)))];
      page := WorkerProgram.finished(page^, request_id, response);
      worker := WorkerProgram.finished(worker^, request_id, response);
      prev := w_state.incr_eval;
    },
  );
};

/* A worker that lost its copy (restart) refuses an incremental Change
   and returns None so the page retries with a full Load. */
let lost_base_returns_none = () => {
  let z0 = parse_zipper("let x = 1 in x");
  let z1 = parse_zipper("let x = 2 in x");
  let st0 = statics_of(z0);
  let st1 = statics_of(z1);
  let req0: WorkerProgram.t = {
    request_id: 1,
    batch: [
      (
        "cell",
        {
          input: WorkerProgram.input(~settings, ~ana=None, st0),
          prev: IncrEval.empty,
        },
      ),
    ],
  };
  let (page1, _posted0) = WorkerProgram.post(WorkerProgram.empty, req0);
  let req1: WorkerProgram.t = {
    request_id: 2,
    batch: [
      (
        "cell",
        {
          input: WorkerProgram.input(~settings, ~ana=None, st1),
          prev: IncrEval.empty,
        },
      ),
    ],
  };
  let (_page2, posted1) = WorkerProgram.post(page1, req1);
  Alcotest.(check(bool))(
    "fresh worker rejects Change without base",
    true,
    Option.is_none(WorkerProgram.receive(WorkerProgram.empty, posted1)),
  );
};

/* Stitched cells send Stitched(term) and drop any prior source copy. */
let stitched_roundtrip = () => {
  let z = parse_zipper("1 + 2");
  let st = statics_of(z);
  let req: WorkerProgram.t = {
    request_id: 1,
    batch: [
      (
        "cell",
        {
          input:
            WorkerProgram.input(~settings, ~ana=None, ~stitched=true, st),
          prev: IncrEval.empty,
        },
      ),
    ],
  };
  let (_, posted) = WorkerProgram.post(WorkerProgram.empty, req);
  let (_, received) =
    Option.value_exn(WorkerProgram.receive(WorkerProgram.empty, posted));
  let (_, value) = List.hd_exn(received.batch);
  let prepared = WorkerProgram.prepare(value);
  Alcotest.(check(bool))(
    "stitched prepared expr matches full",
    true,
    Poly.equal(prepared.expr, st.elaborated),
  );
};

let tests = (
  "WorkerProgram",
  [
    Alcotest.test_case(
      "deterministic completion and elaboration IDs",
      `Quick,
      deterministic_ids,
    ),
    Alcotest.test_case(
      "wire edits match full check and evaluation",
      `Quick,
      wire_edit_matches_full,
    ),
    Alcotest.test_case(
      "lost worker base returns None for NeedFull retry",
      `Quick,
      lost_base_returns_none,
    ),
    Alcotest.test_case(
      "stitched fallback prepares identically",
      `Quick,
      stitched_roundtrip,
    ),
  ],
);
