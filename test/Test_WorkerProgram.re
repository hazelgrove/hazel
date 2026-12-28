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
   Keep every written type id in its position. Also compare every rule,
   signature, expression, pattern, module and label, including inferred ones. */
let sites = (~written, expr) => {
  let ids = ref([]);
  let note = (next, node) => {
    ids := [List.map(IdTagged.ids(node), ~f=Option.some), ...ids^];
    next(node);
  };
  let written_type = (next, node) => {
    let positions =
      List.map(IdTagged.ids(node), ~f=id =>
        Id.Set.mem(written, id) ? Some(id) : None
      );
    ids := [positions, ...ids^];
    next(node);
  };
  let eq = (tag: IdTagged.IdTag.t) => {
    ids := [List.map(tag.ids, ~f=Option.some), ...ids^];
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
      ~f_typ=written_type,
      ~f_tpat=written_type,
      ~f_sig=note,
      ~f_rul=note,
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
    let written = Id.Set.of_list(Segment.IDs.all(source));
    same(
      "written type ids and all expression, pattern, rule, signature, module and label ids",
      Poly.equal(
        sites(~written, prepared.expr),
        sites(~written, page.elaborated),
      ),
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
    question: None,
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
      "ack the duplicate without discarding the accepted base",
      ["ack 1", "ack 2", "ack 2", "ack 3", "result 3: 3"],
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
            (~value_answer as _, resp) =>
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

let checking = (~overtake=false, ()) => {
  module Client = Web.WorkerClient;
  Loop.with_timers(advance => {
    let before_start = ref(None);
    let during = ref(None);
    let before = (msg: WorkerServer.ServerMessage.t) =>
      switch (msg) {
      | Checking(_) =>
        let action = before_start^;
        before_start := None;
        Option.iter(action, ~f=f => f());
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
            ~on_result=
              (~value_answer as _, _) => results := [n, ...results^],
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
        if (overtake) {
          before_start := Some(() => ask(2));
        };
        check_for(
          1,
          () => {
            if (!overtake) {
              ask(2);
            };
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

/* A completed evaluation has one terminal answer for this request.
   A missing, extra or stale answer is not a successful comparison. */
let terminal = (~copies, ~revision, messages) =>
  switch (
    List.filter_map(messages, ~f=(m: WorkerServer.ServerMessage.t) =>
      switch (m) {
      | Result(r) => Some((r.request_id, r.reuse, r.response))
      | NeedFull(_) => fail("unexpected resynchronization")
      | Ack(_)
      | Stream(_)
      | Coverage(_)
      | Checking(_)
      | Checked(_) => None
      }
    )
  ) {
  | [(id, reuse, response)] when id == revision =>
    expand(copies, reuse, response)
  | _ => fail("expected exactly one result for this revision")
  };

/* Sample comparison ignores generated ids. A call bar also displays
   the name and links to the definition at the written site. */
let call_bars = (probes: Sample.Map.t) =>
  Id.Map.map(probes, ~f=rows =>
    List.map(rows, ~f=(row: Sample.t) =>
      List.map(row.call_stack, ~f=(f: CallStack.frame) =>
        (f.name, f.fn_def_id)
      )
    )
  );

/* The worker agrees with a local run on values, tests and samples.
   Demand actual observations so disabling tests or probes cannot pass. */
let same_observations = (~page: CachedStatics.t, ~expected, response) =>
  switch (expected, response: WorkerProgram.response) {
  | (Ok((e, s: EvaluatorState.t)), [("x", Ok((actual, state)))]) =>
    check(bool, "same result", true, Exp.fast_equal(e, actual));
    check(bool, "same tests", true, Poly.equal(s.tests, state.tests));
    check(
      bool,
      "test ran",
      false,
      Poly.equal(EvaluatorState.empty.tests, state.tests),
    );
    Test_Evaluator_Prelude.check_same_samples(
      "same probes",
      Test_Evaluator_Prelude.ids_in(page.term),
      s.probes,
      state.probes,
    );
    check(
      bool,
      "call names and definitions",
      true,
      Id.Map.equal(
        Poly.equal,
        call_bars(s.probes),
        call_bars(state.probes),
      ),
    );
    check(
      bool,
      "probe sampled",
      true,
      List.exists(Id.Map.data(state.probes), ~f=rows =>
        !List.is_empty(rows)
      ),
    );
    (actual, s.incr_eval, state);
  | _ => fail("expected one completed evaluation")
  };

/* In the generated closed programs a single digit changes a captured
   variable in two calls. Its declaration can be a module member. */
let captured_calls =
  QCheck.make(
    ~print=Fn.id,
    QCheck.Gen.(
      map(
        ((calls, member, digit)) => {
          let def = "let n = " ++ Int.to_string(digit) ++ "¦";
          let fn = "let g = fun a -> ^^probe(a + n)";
          let (scope, call) =
            member
              ? ("module M = { " ++ def ++ "; " ++ fn ++ " }", "M.g")
              : (def ++ " in " ++ fn, "g");
          scope
          ++ " in\nlet v = ("
          ++ calls
          ++ ") in\ntest "
          ++ (member ? "M.n" : "n")
          ++ " == "
          ++ Int.to_string(digit)
          ++ " end; "
          ++ call
          ++ "(v) + "
          ++ call
          ++ "(v+1)";
        },
        triple(Test_RoundtripFuzz.drawer_calls, bool, int_range(1, 9)),
      )
    ),
  );

let local_evaluation = (page: CachedStatics.t, prev) =>
  WorkerServer.evaluate_sync(
    of_statics(~targets=page.targets, ~pinned=None, ~prev, page),
  );

/* These edits are below both of the worker's cost thresholds. The
   cache must be available on the wire even when the evaluator starts
   cold. The fib example below checks actual reuse above the threshold. */
let small_edit =
    (~revision, ~page: CachedStatics.t, w: posted, state: EvaluatorState.t) => {
  switch (w.batch) {
  | [("x", ({ program: Pieces(Load(_), _), _ }, None))] when revision == 1 =>
    ()
  | [
      (
        "x",
        (
          { program: Pieces(Change(base, _), _), _ },
          Some(Resume(cache)),
        ),
      ),
    ]
      when revision > 1 && base == revision - 1 && cache == base =>
    ()
  | _ => fail("edit lost its source or evaluation base")
  };
  check(
    bool,
    "small run really is below the cost threshold",
    true,
    state.incr_eval.steps < WorkerServer.incremental_min_prev_steps
    && Id.Map.length(page.info_map) < WorkerServer.incremental_min_statics,
  );
  check(
    bool,
    "small run starts cold",
    true,
    Id.Map.is_empty(state.incr_eval.reused),
  );
};

/* Each input has two calls and one test which changes with the edit. */
let expected_effects = (~edited, state: EvaluatorState.t) => {
  let reports = TestResults.mk_results(state.tests);
  check(int, "one test", 1, reports.total);
  check(
    int,
    "passes exactly before the edit and again after undo",
    edited ? 0 : 1,
    reports.passing,
  );
  check(int, "fails after the edit", edited ? 1 : 0, reports.failing);
  check(
    bool,
    "two samples of the edited call",
    true,
    List.exists(Id.Map.data(state.probes), ~f=samples =>
      List.length(samples) == 2
    ),
  );
};

/* Load the whole zipper. Loading just its segment discards the manual probe. */
let captured_edit = text => {
  let col = String.substr_index_exn(text, ~pattern=Test_Editing.caret_char);
  let (program, _) = Test_Editing.split_one_caret(text);
  let act = Test_Editing.act_exn(~root=Exp, ~statics=CachedStatics.empty);
  let initial =
    act(
      Test_RoundtripFuzz.load(~root=Exp, program),
      Test_Editing.move_point(~col, ()),
    );
  (initial, act(initial, Insert("1")));
};

/* Each step runs through the actual message loop and the page's base
   selection and expansion. Retain the same prior run as the worker. */
let next_value = (~send, ~take_posted, ~sent, ~prev, ~reference, revision, z) => {
  let (page, v) = stage(z);
  let expected = local_evaluation(page, reference);
  let value = {
    ...v,
    prev: prev^,
  };
  let (next, w) = change(sent^, revision, value);
  send(w);
  ignore(Loop.drain());
  let response = terminal(~copies=next, ~revision, take_posted());
  let (value, warm, state) = same_observations(~page, ~expected, response);
  sent := finished(next, revision, response);
  prev := state.incr_eval;
  (page, w, value, warm, state);
};

/* An edit and its undo on one wire must agree at each revision with
   an evaluation that shares no results with either of them. */
let fresh_evaluation = text => {
  let (initial, edited) = captured_edit(text);
  Loop.with_wire((~send, ~take_posted) => {
    let next =
      next_value(
        ~send,
        ~take_posted,
        ~sent=ref(empty),
        ~prev=ref(IncrEval.empty),
        ~reference=IncrEval.empty,
      );
    let run = (revision, z) => {
      let (page, w, value, _, state) = next(revision, z);
      expected_effects(~edited=revision == 2, state);
      small_edit(~revision, ~page, w, state);
      value;
    };
    let at_start = run(1, initial);
    let after = run(2, edited);
    check(
      bool,
      "edit changes the observed value",
      false,
      Exp.fast_equal(at_start, after),
    );
    check(
      bool,
      "undo restores it",
      true,
      Exp.fast_equal(at_start, run(3, initial)),
    );
    true;
  });
};

let same_evaluation = () => {
  let z =
    CorpusUtil.typed_zipper(
      Test_WorkerServer.fib
      ++ "test 1 == 1 end; let x = 19 in fib(^^probe(x)) + 1",
    );
  let z2 = Test_RoundtripFuzz.apply(z, Insert("2"));
  let sent = ref(empty);
  let prev = ref(IncrEval.empty);
  Loop.with_messages((~post, ~take_posted) => {
    let send = request => post(Evaluate(request));
    let run = (n, z) => {
      let (_, _, _, warm, state) =
        next_value(~send, ~take_posted, ~sent, ~prev, ~reference=prev^, n, z);
      let cache = state.incr_eval;
      check(
        bool,
        "same reuse",
        true,
        Id.Map.equal(Unit.equal, warm.reused, cache.reused),
      );
      check(bool, "reused on edit", n > 1, !Id.Map.is_empty(cache.reused));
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
    /* Restore a program whose evaluator cache is no longer live.
       A sample base is not permission to reuse a different run. */
    prev := IncrEval.empty;
    let (_, w, _, _, state) =
      next_value(
        ~send,
        ~take_posted,
        ~sent,
        ~prev,
        ~reference=IncrEval.empty,
        5,
        z,
      );
    switch (w.batch) {
    | [("x", (_, Some(Samples(4))))] => ()
    | _ => fail("last shared samples after a cold restore")
    };
    check(
      bool,
      "restored without evaluation reuse",
      true,
      Id.Map.is_empty(state.incr_eval.reused),
    );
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

/* The modular fixture above has shallow scopes. With no warnings,
   the first requested context can contain every preceding definition.
   Exercise both ends after crossing the actual wire on a small stack. */
let check_deep_context = run => {
  List.iteri(
    [3999, 1000],
    ~f=(i, n) => {
      let request_id = i + 1;
      let last = "x" ++ Int.to_string(n - 1);
      let lines =
        List.init(n, ~f=i =>
          "let x"
          ++ Int.to_string(i)
          ++ " = "
          ++ (i == 0 ? "1" : "x" ++ Int.to_string(i - 1))
          ++ " in"
        );
      let segment =
        CorpusUtil.seg_of(
          String.concat(
            ~sep="\n",
            lines @ List.init(3999 - n, ~f=_ => "1;") @ [last ++ " + 423"],
          ),
        );
      let id = Piece.id(List.last_exn(segment));
      let question = {
        ...PageReply.display,
        indicated: Some(id),
        nearby: [id],
      };
      let value = raw(segment);
      let (_, asked) =
        change(
          empty,
          request_id,
          {
            ...value,
            input: {
              ...value.input,
              question: Some(question),
            },
          },
        );
      let replies = run(asked);
      let reply =
        List.find_map(
          replies,
          ~f=
            fun
            | WorkerServer.ServerMessage.Checked({ request_id: id, reply, _ })
                when id == request_id => reply
            | _ => None,
        );
      switch (reply) {
      | None => fail("worker could not check the last line")
      | Some(answer) =>
        let page =
          PageReply.receive(
            ~request_id,
            answer,
            {
              ...CachedStatics.empty,
              requested: request_id,
            },
          );
        let ctx = Info.ctx_of(Id.Map.find_exn(page.info_map, id));
        List.iter(["x0", last], ~f=name =>
          check(bool, name, true, Option.is_some(Ctx.lookup_var(ctx, name)))
        );
      };
    },
  );
};
let long_program = () => {
  let requests = long_requests();
  Loop.with_wire((~send, ~take_posted) => {
    List.iter(requests, ~f=send);
    ignore(Loop.drain());
    check_long_result(take_posted());
  });
  Loop.with_wire((~send, ~take_posted) =>
    check_deep_context(request => {
      send(request);
      ignore(Loop.drain());
      take_posted();
    })
  );
};

/* A check can overtake evaluation, even for an edit that leaves the
   expensive part of the expression intact. Don't drain the old run. */
let interrupt_range = () =>
  Loop.with_worker((~send, ~take_posted) => {
    let ask = (request_id, z) => {
      let value = raw(MakeTerm.semantic_source(z));
      let question = {
        ...PageReply.display,
        check_only: request_id == 2,
      };
      send({
        request_id,
        batch: [
          (
            "",
            {
              ...value,
              input: {
                ...value.input,
                question: Some(question),
              },
            },
          ),
        ],
      });
    };
    let checked = id =>
      List.exists(
        take_posted(),
        ~f=
          fun
          | WorkerServer.ServerMessage.Checked({
              request_id,
              reply: Some(_),
              _,
            }) =>
            request_id == id
          | Checked({ reply: None, _ })
          | NeedFull(_)
          | Ack(_)
          | Checking(_)
          | Stream(_)
          | Result(_)
          | Coverage(_) => false,
      );
    let text = "length(range(1, 5000000))";
    let z = Test_Editing.parse_zipper(text ++ "¦");
    ask(1, z);
    Loop.run_slice();
    check(bool, "first check", true, checked(1));
    check(int, "evaluation is running", 1, Loop.queued^);
    Loop.run_slice();
    ask(
      2,
      Test_Editing.act_exn(
        ~root=Exp,
        ~statics=CachedStatics.empty,
        z,
        Insert("+"),
      ),
    );
    Loop.run_slice();
    check(bool, "next slice checks the edit", true, checked(2));
    check(int, "old evaluation stopped", 0, Loop.queued^);
  });

/* Renaming the first unused binder changes every following context.
   None of the following warnings needs another copy of that context. */
let many_problems = (n, rhs) => {
  let lines = List.init(n, ~f=i => "let x" ++ Int.to_string(i) ++ rhs);
  let source = CorpusUtil.seg_of(String.concat(~sep="\n", lines @ ["0"]));
  let z = Zipper.unzip(~direction=Left, source);
  let step = (z, a) =>
    Test_Editing.act_exn(~root=Exp, ~statics=CachedStatics.empty, z, a);
  let z =
    List.fold(
      List.init(6, ~f=_ => Action.Move(Local(Right, ByChar))),
      ~init=z,
      ~f=step,
    );
  let run = (~last, z) => {
    let check = check_program(~last, raw(MakeTerm.semantic_source(z)));
    let q = PageReply.question(Editor.Model.mk(~root=Exp, z));
    (check, PageReply.answer(q, check));
  };
  let (first, opened) =
    run(~last=CachedStatics.empty, Zipper.unzip(~direction=Left, source));
  /* The slide opens before the user moves to the first binder. This
     check-only answer is the actual base for the first edit. */
  let moved =
    PageReply.answer(
      ~base=opened,
      {
        ...PageReply.question(Editor.Model.mk(~root=Exp, z)),
        previous: Some(0),
        check_only: true,
      },
      first,
    );
  let base =
    Option.value_exn(
      PageReply.expand(
        Some((0, opened)),
        PageReply.difference((0, opened), moved),
      ),
    );
  let (last, after) = run(~last=first, step(z, Insert("a")));
  let message =
    WorkerServer.Active.encode_response(
      Checked({
        request_id: 2,
        key: "",
        reply: Some(PageReply.difference((1, base), after)),
      }),
    );
  let bytes =
    WorkerServer.Active.size_response(message) |> Byte_units.bytes_int_exn;
  let reply =
    switch (WorkerServer.Active.decode_response(message)) {
    | Checked({ reply: Some(r), _ }) =>
      Option.value_exn(PageReply.expand(Some((1, base)), r))
    | _ => fail("no reply")
    };
  let page =
    PageReply.receive(
      ~request_id=2,
      reply,
      {
        ...CachedStatics.empty,
        requested: 2,
        revision: 0,
      },
    );
  check(int, "all warnings", n, List.length(page.warning_ids));
  List.iter(last.error_ids @ last.warning_ids, ~f=id =>
    check(
      bool,
      "expanded lexical context",
      true,
      Poly.compare(
        Option.map(Id.Map.find(last.info_map, id), ~f=Info.ctx_of),
        Option.map(Id.Map.find(page.info_map, id), ~f=Info.ctx_of),
      )
      == 0,
    )
  );
  let names = s =>
    List.map(page.warning_ids, ~f=id =>
      PageStatics.display_info(Decoration, id, PageStatics.of_cache(s))
      |> Option.map(~f=Info.warnings_of)
    );
  check(
    bool,
    "same warning names",
    true,
    Poly.equal(names(last), names(page)),
  );
  check(
    bool,
    "the same warnings",
    true,
    List.equal(Id.equal, last.warning_ids, page.warning_ids),
  );
  check(
    bool,
    Printf.sprintf("one changed binder sent %d bytes", bytes),
    true,
    bytes < 8192,
  );
};

let questioned = () => {
  let z =
    Test_Editing.parse_zipper(
      "let a = 1 + 2 in let b = a * 3 in let c = b in c¦",
    );
  let (page, v) = stage(z);
  let question = PageReply.question(Editor.Model.mk(~root=Exp, z));
  let value = {
    ...v,
    input: {
      ...v.input,
      question: Some(question),
    },
  };
  let rejected =
    try(
      {
        ignore(
          post(
            empty,
            {
              request_id: 1,
              batch: [("a", value), ("b", value)],
            },
          ),
        );
        false;
      }
    ) {
    | Invalid_argument(_) => true
    };
  check(bool, "one slide only", true, rejected);
  let ids = EvalWorklist.pending_ids(page.info_map);
  check(int, "waiting lines", 4, Id.Map.length(ids));
  Loop.with_worker((~send, ~take_posted) => {
    let base = ref(None);
    List.iter(
      [1, 2],
      ~f=request_id => {
        let question = {
          ...question,
          previous: Option.map(base^, ~f=fst),
          check_only: request_id == 2,
        };
        send({
          request_id,
          batch: [
            (
              "",
              {
                ...value,
                input: {
                  ...value.input,
                  question: Some(question),
                },
              },
            ),
          ],
        });
        ignore(Loop.drain());
        let posted = take_posted();
        let reply =
          List.find_map_exn(posted, ~f=(m: WorkerServer.ServerMessage.t) =>
            switch (m) {
            | Checked({ reply, _ }) => reply
            | _ => None
            }
          );
        let full = Option.value_exn(PageReply.expand(base^, reply));
        base := Some((request_id, full));
        let st =
          PageReply.receive(
            ~request_id,
            full,
            {
              ...CachedStatics.empty,
              requested: request_id,
              revision: 0,
            },
          );
        check(
          bool,
          "ids only when a value follows",
          true,
          Id.Map.equal(
            Unit.equal,
            request_id == 1 ? ids : Id.Map.empty,
            PageStatics.pending_eval_ids(PageStatics.of_cache(st)),
          ),
        );
        check(
          bool,
          "summary and checked value",
          true,
          List.exists(posted, ~f=(m: WorkerServer.ServerMessage.t) =>
            switch (m) {
            | Result({
                response: [(_, Ok((_, state)))],
                value_answer: Some(_),
                _,
              }) =>
              request_id == 1 && Id.Map.is_empty(state.incr_eval.entries)
            | Result({ response: [], value_answer: None, _ }) =>
              request_id == 2
            | _ => false
            }
          ),
        );
      },
    );
  });
};
/* Deliver even the failed Checked twice, after Result has retired the
   evaluation callback. There must still be exactly one terminal answer. */
let failed_question = () => {
  let v = program("1");
  let value = {
    ...v,
    input: {
      ...v.input,
      question: Some(PageReply.display),
    },
  };
  let failures = ref(0);
  let order = messages =>
    List.rev(messages)
    |> List.concat_map(~f=(msg: WorkerServer.ServerMessage.t) =>
         switch (msg) {
         | Checked({ key, request_id, _ }) =>
           let failed =
             WorkerServer.ServerMessage.Checked({
               key,
               request_id,
               reply: None,
             });
           [failed, failed];
         | _ => [msg]
         }
       );
  Loop.with_client(
    ~order,
    (~receive) => {
      Web.WorkerClient.request(
        ~request_id=Web.WorkerClient.new_request_id(),
        ~on_checked=
          (_, r) =>
            if (Option.is_none(r)) {
              incr(failures);
            },
        ~on_ack=_ => (),
        ~on_result=(~value_answer as _, _) => (),
        ~on_stream=(_, _) => (),
        ~on_timeout=_ => fail("timed out"),
        [("", value)],
      );
      receive();
      ignore(Loop.drain());
      receive();
      check(int, "failed check delivered once", 1, failures^);
    },
  );
};
/* A repeated check message cannot buy another evaluation budget. */
let repeated_phase = replay_start =>
  Loop.with_timers(advance => {
    module Client = Web.WorkerClient;
    let held = ref(None);
    let again = ref(false);
    let order = messages => {
      List.iter(messages, ~f=(m: WorkerServer.ServerMessage.t) =>
        switch (m) {
        | Checking(_) when replay_start => held := Some(m)
        | Checked(_) when !replay_start => held := Some(m)
        | _ => ()
        }
      );
      again^ ? [Option.value_exn(held^), ...messages] : messages;
    };
    Loop.with_client(
      ~order,
      (~receive) => {
        let expired = ref(0);
        Client.request(
          ~request_id=Client.new_request_id(),
          [("x", program("1"))],
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
          ~on_timeout=_ => incr(expired),
          ~on_result=
            (~value_answer as _, _) => fail("evaluation has not run"),
        );
        receive();
        Loop.run_slice();
        receive();
        advance(15000.);
        check(int, "the evaluation is within budget", 0, expired^);
        again := true;
        receive();
        advance(5001.);
        check(
          int,
          "the original evaluation deadline still applies",
          1,
          expired^,
        );
      },
    );
  });

let same_deadline = () => {
  module Client = Web.WorkerClient;
  let v = program("length(range(1, 3000))");
  let expired = ref(false);
  Loop.with_timers(advance =>
    Loop.with_client((~receive) => {
      let ask = nearby => {
        let q = {
          ...PageReply.display,
          check_only: false,
          nearby,
        };
        Client.request(
          ~request_id=Client.new_request_id(),
          ~on_result=(~value_answer as _, _) => fail("early result"),
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
          ~on_timeout=_ => expired := true,
          [
            (
              "",
              {
                ...v,
                input: {
                  ...v.input,
                  question: Some(q),
                },
              },
            ),
          ],
        );
        receive();
        Loop.run_slice();
        receive();
      };
      ask([]);
      advance(15000.);
      ask([Id.mk()]);
      advance(5001.);
      check(bool, "same evaluation budget", true, expired^);
    })
  );
};
/* A worker crash after Checked is delivered causes WorkerClient to retry the
   request on a fresh worker (which has no previous answers) while discarding
   the fresh worker's Checked. Both workers must still agree on the full
   answer recorded under that request_id, or the next diff expands against
   the wrong base. */
let restart_after_checked_in_list = () => {
  module Client = Web.WorkerClient;
  let key = Test_Editing.act_exn(~root=Exp, ~statics=CachedStatics.empty);
  let z1 = Test_Editing.parse_zipper("let a = 1 in [\n1,\n2¦\n]");
  let z2 = key(z1, Insert(" "));
  let z3 = key(z2, Test_Editing.move_point(~col=0, ()));
  Loop.with_client((~receive) => {
    let base = ref(None);
    let last_statics = ref(CachedStatics.empty);
    let ask = (~restart_mid=false, z) => {
      let ed = Editor.Model.mk(~root=Exp, z);
      let request_id = Client.new_request_id();
      let q = {
        ...PageReply.question(ed),
        previous: Option.map(base^, ~f=fst),
      };
      let v = {
        ...raw(MakeTerm.semantic_source(z)),
        input: {
          ...raw(MakeTerm.semantic_source(z)).input,
          question: Some(q),
        },
      };
      Client.request(
        ~request_id,
        ~on_checked=
          (_, reply) => {
            let reply = Option.value_exn(reply);
            let full = Option.value_exn(PageReply.expand(base^, reply));
            base := Some((request_id, full));
            last_statics :=
              PageReply.receive(
                ~request_id,
                full,
                {
                  ...CachedStatics.empty,
                  requested: request_id,
                },
              );
          },
        ~on_result=(~value_answer as _, _) => (),
        ~on_ack=_ => (),
        ~on_stream=(_, _) => (),
        ~on_timeout=_ => fail("timeout"),
        [("", v)],
      );
      receive();
      Loop.run_slice();
      receive();
      if (restart_mid) {
        Loop.restart();
      };
      ignore(Loop.drain());
      receive();
    };
    ask(z1);
    ask(~restart_mid=true, z2);
    ask(z3);
    let expected =
      CachedStatics.init(
        ~settings=CoreSettings.on,
        ~root=Exp,
        ~stitch=Fn.id,
        ~is_dynamic_term=false,
        z3,
      );
    let id = Option.value_exn(Indicated.site(z3));
    check(
      bool,
      "indicated info matches local check after restart",
      true,
      Option.equal(
        (a, b) => Poly.compare(Info.cls_of(a), Info.cls_of(b)) == 0,
        PageStatics.optional(
          PageStatics.lookup(id, PageStatics.of_cache(expected)),
        ),
        PageStatics.optional(
          PageStatics.lookup(id, PageStatics.of_cache(last_statics^)),
        ),
      ),
    );
  });
};
/* In an overtaken multi-cell batch, finishing cell 1's check must not
   advance checked_through past request 1 so that cell 2's Checking(1) is
   ignored and the 5 s Ack timeout kills the worker while cell 2 checks. */
let overtaken_batch_second_cell_check = () => {
  module Client = Web.WorkerClient;
  Loop.with_timers(advance => {
    let original = ref(None);
    let step = ref(0);
    let ask_next = ref(None);
    let before = (msg: WorkerServer.ServerMessage.t) =>
      switch (msg) {
      | Checking(_) when step^ == 0 =>
        incr(step);
        /* Request 2 arrives while Request 1 is checking cell "a". */
        Option.iter(ask_next^, ~f=f => f());
      | Checked({ key: "b", _ }) =>
        /* Cell "b" of Request 1 is still checking: 10 s is within the 60 s
           check budget, so the 5 s Ack timeout for Request 2 must not fire. */
        advance(10000.);
        check(
          bool,
          "worker survived second cell's check in overtaken batch",
          true,
          phys_equal(Option.value_exn(original^), Client.get_worker()),
        );
      | Ack(_)
      | Checking(_)
      | Checked(_)
      | Stream(_)
      | Result(_)
      | NeedFull(_)
      | Coverage(_) => ()
      };
    Loop.with_client(
      ~before,
      (~receive) => {
        original := Some(Client.get_worker());
        let results = ref([]);
        ask_next :=
          Some(
            () =>
              Client.request(
                ~request_id=Client.new_request_id(),
                [("a", program("3"))],
                ~on_ack=_ => (),
                ~on_stream=(_, _) => (),
                ~on_timeout=_ => fail("timeout"),
                ~on_result=
                  (~value_answer as _, r) =>
                    results := List.map(r, ~f=fst) @ results^,
              ),
          );
        Client.request(
          ~request_id=Client.new_request_id(),
          [("a", program("1")), ("b", program("2"))],
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
          ~on_timeout=_ => fail("timeout"),
          ~on_result=(~value_answer as _, _) => (),
        );
        /* Slice 1 checks "a" and starts eval; slice 2 finishes "a" and
           checks "b" before Request 2 reaches the worker. */
        Loop.run_slice();
        Loop.run_slice();
        receive();
        ignore(Loop.drain());
        receive();
      },
    );
  });
};
let tests = (
  "WorkerProgram",
  edit_law
  @ [
    test_case(
      "overtaken multi-cell batch waits for second cell's check",
      `Quick,
      overtaken_batch_second_cell_check,
    ),
    test_case(
      "worker restart after Checked in a list keeps the diff base in sync",
      `Quick,
      restart_after_checked_in_list,
    ),
    test_case(
      "a caret question keeps the evaluation deadline",
      `Quick,
      same_deadline,
    ),
    test_case(
      "Checking during a five-million-element range",
      `Slow,
      interrupt_range,
    ),
    test_case("rename before 100 errors", `Slow, () =>
      many_problems(100, " : Int = true in")
    ),
    test_case("a failed check ends the wait", `Quick, failed_question),
    test_case("questions and waiting lines", `Quick, questioned),
    test_case("the first of 2000 warnings", `Slow, () =>
      many_problems(2000, " = 1 in")
    ),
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
        /* The last action deletes left by smart chunk. */
        (0, 9, [69690, 855680, 27]),
      )
    ),
    test_case("fold just after an unfinished module member", `Quick, ()
      /* Wide edit 1 folds the indicated x. */
      => replay(~root=Mod, [|"let b = (1\nx"|], (0, 0, [1]))),
    test_case("deadlines while a check is in progress", `Quick, () =>
      checking()
    ),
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
    test_case("Checking twice still leaves 20 s for evaluation", `Quick, () =>
      repeated_phase(true)
    ),
    test_case("Checked twice still leaves 20 s for evaluation", `Quick, () =>
      repeated_phase(false)
    ),
    test_case(
      "a new key can precede the notice of an ongoing check", `Quick, () =>
      checking(~overtake=true, ())
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=80,
      "values, tests and samples after an edit and its undo agree with fresh evaluation",
      captured_calls,
      fresh_evaluation,
    ),
);
