open Alcotest;
open Haz3lcore;
open Language;
open WorkerProgram;
module Loop = Test_WorkerServer.Loop;

let stage = (~root=Sort.Exp, z) => {
  let settings = CoreSettings.on;
  let page =
    CachedStatics.init(
      ~settings,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root,
      z,
    );
  let input = WorkerProgram.input(~settings, ~ana=None, ~pinned=None, page);
  (
    page,
    {
      previous: None,
      input,
      prev: IncrEval.empty,
    }: value,
  );
};
let wire = (w: posted) => {
  let decoded =
    WorkerServer.Active.decode_request(
      WorkerServer.Active.encode_request(Evaluate(w)),
    );
  switch (decoded) {
  | Evaluate(w) => w
  | Cancel(_) => fail("lost evaluation")
  };
};

/* Constructor schemas can mint fresh ids inside type annotations.
   Compare the elaborated syntax including those types, and all ids
   that locate samples, module members and inferred labels on the page. */
let sites = expr => {
  let ids = ref([]);
  let note = (next, node) => {
    ids := [IdTagged.ids(node), ...ids^];
    next(node);
  };
  let eq = (tag: IdTagged.IdTag.t) => {
    ids := [tag.ids, ...ids^];
    tag;
  };
  ignore(
    Exp.map_term(
      ~f_exp=note,
      ~f_pat=note,
      ~f_mod=note,
      ~f_mpat=note,
      ~f_label=note,
      ~f_eq=eq,
      ~f_typ=(_, t) => t,
      expr,
    ),
  );
  ids^;
};

let replay = (~root, programs, (start, left, actions)) => {
  open Test_RoundtripFuzz;
  let sent = ref(empty);
  let received = ref(empty);
  let n = ref(0);
  let history = ref([]);
  let visit = z => {
    incr(n);
    let (page, value) = stage(~root, z);
    let (next, w) =
      post(
        sent^,
        {
          request_id: n^,
          batch: [("doc", value)],
        },
      );
    sent := next;
    let (next, req) = Option.value_exn(receive(received^, wire(w)));
    received := next;
    let v = snd(List.hd_exn(req.batch));
    let source =
      switch (v.input.program) {
      | Pieces(source, _) => source
      | Stitched(_) => fail("standalone editor sent a term")
      };
    let same = (what, yes) =>
      if (!yes) {
        QCheck.Test.fail_reportf(
          "%s at revision %d on %S, now %S",
          what,
          n^,
          programs[start],
          Printer.of_segment(source),
        );
      };
    same("source ids", Poly.equal(source, MakeTerm.semantic_source(z)));
    /* A single process shares the page's memo tables. Run completion
       and parsing cold too, and miss the statics memo with a probe on
       a nonexistent site. No expression can see that probe. */
    CanonicalCompletion.clear_items();
    let cold = CanonicalCompletion.complete_items(~sort=root, source);
    same(
      "completed ids",
      Poly.equal(
        cold.completed_seg,
        Option.value_exn(page.completion).completed,
      ),
    );
    let (parsed, _) =
      MakeTerm.Incr.go_incr(
        ~root,
        ~masks=CanonicalCompletion.masks_of_records(cold.shard_records),
        cold.completed_seg,
      );
    same("term ids", Poly.equal(parsed.term, page.term));
    let prepared =
      prepare({
        ...v,
        input: {
          ...v.input,
          probe_ids: Id.Map.set(v.input.probe_ids, ~key=Id.mk(), ~data=()),
        },
      });
    same(
      "elaboration",
      Equality.syntactic_with_annotations.exp(prepared.expr, page.elaborated),
    );
    same(
      "expression, pattern, module and label ids",
      Poly.equal(sites(prepared.expr), sites(page.elaborated)),
    );
  };
  ignore(
    edited(
      ~root,
      ~observe=
        (_, z) => {
          history := [z, ...history^];
          visit(z);
        },
      programs,
      ~edit=wide_edit,
      (start, left, actions),
    ),
  );
  List.iter(List.drop(history^, 1), ~f=visit);
  List.iter(List.drop(List.rev(history^), 1), ~f=visit);
};

let edit_law = {
  Test_RoundtripFuzz.(
    QuickAndSlow.law(
      ~quick=1,
      ~count=150,
      "wire replay preserves source, completion, term and elaboration through undo and redo",
      edits(
        ~steps=10,
        QCheck.(
          pair(bool, int_bound(Array.length(item_programs(~root=Exp)) - 1))
        ),
      ),
      (((mod_root, start), left, actions)) => {
        let root: Sort.t = mod_root ? Mod : Exp;
        let programs = item_programs(~root);
        replay(
          ~root,
          programs,
          (start mod Array.length(programs), left, actions),
        );
        true;
      },
    )
  );
};

let raw = (segment): value => {
  input: {
    program: Pieces(segment, Exp),
    settings: CoreSettings.on,
    ana: None,
    focus: Unfocused,
    probe_ids: Id.Map.empty,
  },
  previous: None,
  prev: IncrEval.empty,
};
let program = text => raw(CorpusUtil.seg_of(text));
let change = (sent, id, value) =>
  post(
    sent,
    {
      request_id: id,
      batch: [("x", value)],
    },
  );

let delivery = () => {
  let (s1, w1) = change(empty, 1, program("1"));
  let (s2, w2) = change(s1, 2, program("2"));
  let (_, w3) = change(s2, 3, program("3"));
  let (_, full) = change(empty, 3, program("3"));
  let shown = Test_WorkerServer.show_message;
  Loop.with_wire((~send, ~take_posted) => {
    let drain = () => {
      ignore(Loop.drain());
      List.filter_map(take_posted(), ~f=shown);
    };
    let parsed = MakeTerm.Incr.full_analyzed^;
    send(w1);
    send(w3);
    check(
      list(string),
      "lost change",
      ["ack 1", "resync"],
      List.filter_map(take_posted(), ~f=shown),
    );
    send(w2);
    check(
      list(string),
      "a missing edit also overtakes the old run",
      ["resync"],
      drain(),
    );
    send(full);
    send(w2);
    check(
      int,
      "apply all queued edits before parsing",
      parsed,
      MakeTerm.Incr.full_analyzed^,
    );
    check(
      list(string),
      "late change cannot roll back",
      ["ack 3", "resync", "result 3: 3"],
      drain(),
    );
  });
  Loop.with_wire((~send, ~take_posted) => {
    send(w1);
    send(w2);
    send(w2);
    send(w3);
    ignore(Loop.drain());
    check(
      list(string),
      "duplicate and overtaken",
      ["ack 1", "ack 2", "resync", "ack 3", "result 3: 3"],
      List.filter_map(take_posted(), ~f=shown),
    );
  });
  Loop.with_messages((~post, ~take_posted) => {
    let send = req => post(Evaluate(req));
    send(w1);
    post(
      Cancel({
        request_id: 2,
        keep: false,
      }),
    );
    send(
      w2
      |> (
        x => {
          ...x,
          request_id: 3,
        }
      ),
    );
    ignore(Loop.drain());
    check(
      list(string),
      "closed cell has no base",
      ["ack 1", "resync"],
      List.filter_map(take_posted(), ~f=shown),
    );
  });
};

/* Drop a message and duplicate the next one on the actual client boundary.
   A restart after an ack must also resend without relying on a delta. */
let repair = () => {
  module Client = Web.WorkerClient;
  let posts = ref([]);
  let transmit = (send, request: posted) =>
    switch (request.batch) {
    | [] => send(request)
    | [(_, ({ program: Pieces(update, _), _ }, _))] =>
      posts :=
        [
          switch (update) {
          | Load(_) => "load"
          | Change(_, _) => "edit"
          },
          ...posts^,
        ];
      switch (List.length(posts^)) {
      | 2 => ()
      | 3 =>
        send(request);
        send(request);
      /* All remaining posts are delivered once. */
      | _ => send(request)
      };
    /* This fixture always has one independent cell. */
    | _ => fail("unexpected batch")
    };
  Loop.with_client(
    ~transmit,
    (~receive) => {
      let results = ref([]);
      let ask = text =>
        Client.request(
          ~request_id=Client.new_request_id(),
          [("x", program(text))],
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
          ~on_timeout=_ => fail("timeout"),
          ~on_result=
            resp =>
              List.iter(
                resp,
                ~f=
                  fun
                  | (_, Ok(({ term: Atom(Int(n)), _ }, _))) =>
                    results := [Bigint.to_string(n), ...results^]
                  /* Only integer results belong to these requests. */
                  | _ => fail("expected integer"),
              ),
        );
      ask("1");
      ask("2");
      ask("3");
      receive();
      receive();
      ignore(Loop.drain());
      receive();
      check(
        list(string),
        "two refusals, one repair",
        ["load", "edit", "edit", "load"],
        List.rev(posts^),
      );
      ask("4");
      receive();
      /* The fault arrives after the ack, before the first slice. The
         replacement has a fresh message loop and no source or cache. */
      Loop.restart();
      ignore(Loop.drain());
      receive();
      check(
        list(string),
        "restart retransmits in full",
        ["load", "edit", "edit", "load", "edit", "load"],
        List.rev(posts^),
      );
      check(
        list(string),
        "only current results",
        ["3", "4"],
        List.rev(results^),
      );
    },
  );
};

let checking = () => {
  module Client = Web.WorkerClient;
  Loop.with_timers(advance => {
    let during = ref(None);
    let before = (msg: WorkerServer.ServerMessage.t) =>
      switch (msg) {
      | Checked(_) =>
        let action = during^;
        during := None;
        Option.iter(action, ~f=f => f());
      /* Only hold the message that ends the check. */
      | _ => ()
      };
    Loop.with_client(
      ~before,
      (~receive) => {
        let original = Client.get_worker();
        let results = ref([]);
        let expired = ref([]);
        let ask = n =>
          Client.request(
            ~request_id=Client.new_request_id(),
            [("x", program(Int.to_string(n)))],
            ~on_ack=_ => (),
            ~on_stream=(_, _) => (),
            ~on_timeout=_ => expired := [n, ...expired^],
            ~on_result=_ => results := [n, ...results^],
          );
        let check_for = (n, f) => {
          ask(n);
          receive();
          during := Some(f);
          Loop.run_slice();
          receive();
          check(
            bool,
            "saw the end of preparation",
            true,
            Option.is_none(during^),
          );
        };
        check_for(
          1,
          () => {
            ask(2);
            advance(26000.);
            check(
              bool,
              "a new key waited for checking",
              true,
              phys_equal(original, Client.get_worker()),
            );
          },
        );
        receive();
        ignore(Loop.drain());
        receive();
        check(list(int), "only the new run finished", [2], results^);
        check_for(
          3,
          () => {
            advance(26000.);
            check(list(int), "checking has its own budget", [], expired^);
          },
        );
        advance(20001.);
        check(list(int), "a stuck evaluation still expires", [3], expired^);
        Loop.queued := 0;
        WorkerServer.install_message_handler();
        check_for(4, () => advance(61000.));
        check(list(int), "a stuck check still expires", [4, 3], expired^);
      },
    );
  });
};

let same_evaluation = () => {
  let z =
    CorpusUtil.typed_zipper(
      Test_WorkerServer.fib ++ "test 1 == 1 end; fib(^^probe(19)) + 1",
    );
  let z2 = Test_RoundtripFuzz.apply(z, Insert("2"));
  let sent = ref(empty);
  let prev = ref(IncrEval.empty);
  Loop.with_messages((~post, ~take_posted) => {
    let send = request => post(Evaluate(request));
    let run = (n, z) => {
      let (page, v) = stage(z);
      let expected =
        WorkerServer.evaluate_sync(
          of_statics(~targets=page.targets, ~pinned=None, ~prev=prev^, page),
        );
      let (copies, w) =
        change(
          sent^,
          n,
          {
            ...v,
            prev: prev^,
          },
        );
      send(w);
      ignore(Loop.drain());
      let response =
        List.find_map_exn(
          take_posted(),
          ~f=
            fun
            | WorkerServer.ServerMessage.Result(r) => Some(r.response)
            | Ack(_)
            | Stream(_)
            | Coverage(_)
            | Checking(_)
            | Checked(_)
            | NeedFull(_) => None,
        );
      sent := finished(copies, n, response);
      switch (expected, response) {
      | (Ok((e, s)), [("x", Ok((actual, state)))]) =>
        check(bool, "same result", true, Exp.fast_equal(e, actual));
        check(bool, "same tests", true, Poly.equal(s.tests, state.tests));
        Test_Evaluator_Prelude.check_same_samples(
          "same probes",
          Test_Evaluator_Prelude.ids_in(page.term),
          s.probes,
          state.probes,
        );
        check(
          bool,
          "same reuse",
          true,
          Id.Map.equal(
            Unit.equal,
            s.incr_eval.reused,
            state.incr_eval.reused,
          ),
        );
        check(bool, "probe sampled", false, Id.Map.is_empty(state.probes));
        check(
          bool,
          "test ran",
          false,
          Poly.equal(EvaluatorState.empty.tests, state.tests),
        );
        check(
          bool,
          "reused on edit",
          n > 1,
          !Id.Map.is_empty(state.incr_eval.reused),
        );
        prev := state.incr_eval;
      /* Neither this program nor the reference evaluation should fail. */
      | _ => fail("expected one completed evaluation")
      };
    };
    run(1, z);
    /* Finish in the worker, then undo before that answer reaches the
       page. Redo must still reuse the first run after cancellation. */
    let (posted, w) =
      change(
        sent^,
        2,
        {
          ...snd(stage(z2)),
          prev: prev^,
        },
      );
    send(w);
    ignore(Loop.drain());
    ignore(take_posted());
    sent := posted;
    post(
      Cancel({
        request_id: 3,
        keep: true,
      }),
    );
    run(4, z2);
  });
};

/* Start at source, unlike the small-stack evaluator unit test whose
   synthetic statics have already been built. */
let long_requests = () => {
  /* Cut the meta runner and its tests, leaving the module definitions. */
  let lines = String.split_lines(CorpusUtil.mega_src("mega-4k.hz"));
  let prefix =
    List.take_while(lines, ~f=line =>
      !String.is_prefix(line, ~prefix="module MetaRunner")
    );
  let rest =
    List.init(3999 - List.length(prefix), ~f=i =>
      "let x" ++ Int.to_string(i) ++ " = 1 in"
    );
  let segment =
    CorpusUtil.seg_of(String.concat(~sep="\n", prefix @ rest @ ["1"]));
  let v = raw(segment);
  let (page, w) = change(empty, 1, v);
  let z = Zipper.unzip(segment);
  let after =
    MakeTerm.semantic_source(
      Test_Editing.act_exn(
        ~root=Exp,
        ~statics=CachedStatics.empty,
        z,
        Insert("1"),
      ),
    );
  let (_, edit) =
    change(
      page,
      2,
      {
        ...v,
        input: {
          ...v.input,
          program: Pieces(after, Exp),
        },
      },
    );
  let bytes =
    WorkerServer.Active.encode_request(Evaluate(edit))
    |> WorkerServer.Active.size_request
    |> Byte_units.bytes_int_exn;
  check(bool, "one key stays small", true, bytes < 1024);
  [w, edit];
};

let check_long_result = replies => {
  let messages =
    List.filter_map(
      replies,
      ~f=
        fun
        /* The built worker has a real clock and may stream the last run. */
        | WorkerServer.ServerMessage.Stream({ request_id: 2, _ }) => None
        | message => Test_WorkerServer.show_message(message),
    );
  check(
    list(string),
    "last expression",
    ["ack 1", "ack 2", "result 2: 11"],
    messages,
  );
};

let long_program = () => {
  let requests = long_requests();
  Loop.with_wire((~send, ~take_posted) => {
    List.iter(requests, ~f=send);
    ignore(Loop.drain());
    check_long_result(take_posted());
  });
};

let tests = (
  "WorkerProgram",
  edit_law
  @ [
    test_case("a parameterized constructor and its pattern", `Quick, () =>
      replay(
        ~root=Exp,
        [|Test_RoundtripFuzz.option_program(~root=Exp)|],
        (0, 0, []),
      )
    ),
    test_case("implicit labels on expressions and patterns", `Quick, () =>
      List.iter(
        [
          "let x : (a=b=Int) = 1 in x",
          "module M : { module N : { let x : (a=Int) } } = { module N = { let x : (a=Int) = 1; let y = } } in M.N.x",
          "let 1 : (a=Int) = 1 in 1",
          "let (x,y) : (a=Int,b=Int) = (1,2) in x",
          "let f = fun (a=x, b=y) -> x + y in f(1, _)",
        ],
        ~f=text =>
        replay(~root=Exp, [|text|], (0, 0, []))
      )
    ),
    test_case("a hole inside a module after an edit", `Quick, () =>
      replay(
        ~root=Exp,
        [|"module M = {\n  let a = 1;\n  let b = \n} in\nM.a"|],
        (0, 9, [69690, 855680, 799342]),
      )
    ),
    test_case("fold just after an unfinished module member", `Quick, ()
      /* Wide edit 1 folds the indicated x. */
      => replay(~root=Mod, [|"let b = (1\nx"|], (0, 0, [1]))),
    test_case("deadlines while a check is in progress", `Quick, checking),
    test_case("one repair and cold restart", `Quick, repair),
    test_case(
      "same results, tests, probes and reuse",
      `Slow,
      same_evaluation,
    ),
    test_case(
      "dropped, repeated, late and retired revisions",
      `Quick,
      delivery,
    ),
    test_case(
      "4000 lines from pieces through evaluation",
      `Slow,
      long_program,
    ),
  ],
);
