/* The MVU app runtime's lifecycle, driven through the production paths
   (AppStore.init / AppStore.dispatch / SubManager.reconcile / HTMLProj's
   live registry) with the DOM side replaced by recorders:

   - subscriptions are reconciled, not recreated, so a fast timer cannot
     starve a slower one, and are stopped when their app is reclaimed;
   - update results are split into (model, cmd) only when the second half
     really is a Cmd, so tuple-valued models survive;
   - every successful transition (whatever sent the msg) reports itself, so
     checkpoints are scheduled for ticking apps too;
   - msgs that arrive after their render (Delay) resolve the projector's
     expression when they act, and are dropped once it is gone. */

open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar;
module SubManager = Haz3lcore.SubManager;
module MvuShape = Haz3lcore.MvuShape;
module AppStore = Web.AppStore;
module Live = Haz3lcore.HTMLProj.Live;

// == Recorders ==

/* A subscription the fake starter "started". */
type started = {
  leaf: SubManager.leaf,
  live: SubManager.live,
  stopped: ref(bool),
};

let fake_starter = (): (SubManager.starter, ref(list(started))) => {
  let log = ref([]);
  let start: SubManager.starter =
    (leaf, live) => {
      let s = {
        leaf,
        live,
        stopped: ref(false),
      };
      log := log^ @ [s];
      () => s.stopped := true;
    };
  (start, log);
};

let running = (log: ref(list(started))) =>
  List.filter(log^, ~f=s => ! s.stopped^);

let leaf_t = testable(SubManager.pp_leaf, SubManager.equal_leaf);

let no_inject: SubManager.context = {inject: _ => Ui_effect.Ignore};

let app_of = (program: string) => {
  let value = parse_and_evaluate(program);
  switch (MvuShape.detect_app_kind(value)) {
  | Some(ElmApp(init_model, update_fn, view_fn, subs_fn)) => (
      value,
      init_model,
      update_fn,
      view_fn,
      subs_fn,
    )
  | None => failwith("test program is not an app")
  };
};

/* Init an app in a fresh store, then dispatch `msgs` through the production
   dispatcher. Msgs the runtime schedules (from subscriptions or cmds) are
   collected, not dispatched. */
type harness = {
  id: Id.t,
  store: ref(AppStore.t),
  started: ref(list(started)),
  cmds: ref(list(Exp.t)),
  scheduled: ref(list(Exp.t)),
  transitions: ref(int),
};

let start_app = (program: string): harness => {
  let (start_sub, started) = fake_starter();
  let id = Id.mk();
  let cmds = ref([]);
  let scheduled = ref([]);
  let (value, init_model, update_fn, view_fn, subs_fn) = app_of(program);
  let store =
    AppStore.init(
      ~start_sub,
      ~schedule_msg=(_, m) => scheduled := scheduled^ @ [m],
      id,
      ~source_result=value,
      ~init_model,
      ~update_fn,
      ~view_fn,
      ~subs_fn=Some(subs_fn),
      AppStore.empty,
    );
  {
    id,
    store: ref(store),
    started,
    cmds,
    scheduled,
    transitions: ref(0),
  };
};

let dispatch = (h: harness, msg: Exp.t) => {
  let start_sub: SubManager.starter =
    (leaf, live) => {
      let s = {
        leaf,
        live,
        stopped: ref(false),
      };
      h.started := h.started^ @ [s];
      () => s.stopped := true;
    };
  h.store :=
    AppStore.dispatch(
      ~start_sub,
      ~on_transition=_ => h.transitions := h.transitions^ + 1,
      ~schedule_msg=(_, m) => h.scheduled := h.scheduled^ @ [m],
      ~run_cmd=(_, cmd) => h.cmds := h.cmds^ @ [cmd],
      h.id,
      msg,
      h.store^,
    );
};

let model = (h: harness): Exp.t =>
  switch (AppStore.lookup(h.id, h.store^)) {
  | Some(entry) => MvuShape.strip_wrappers(entry.model)
  | None => fail("app entry missing")
  };

let ints = (d: Exp.t): list(int) =>
  switch (MvuShape.of_tuple(d)) {
  | Some(items) => List.filter_map(~f=MvuShape.of_int, items)
  | None => Option.to_list(MvuShape.of_int(d))
  };

let ctor_name = (d: Exp.t): option(string) =>
  Option.map(~f=fst, MvuShape.of_constructor(d));

// ============================================================
// == P1.2: subscriptions are reconciled, not recreated ==
// ============================================================

let two_timers = (fast_result, slow_result) =>
  parse_and_evaluate(
    Printf.sprintf(
      {|SubBatch([Every(100.0, fun t -> %d), Every(1000.0, fun t -> %d)])|},
      fast_result,
      slow_result,
    ),
  );

/* What a live subscription's CURRENT handler produces. */
let fires_to = (s: started): option(int) =>
  switch (
    MvuShape.safe_evaluate(Exp.ap(Forward, s.live.handler^, Exp.float(0.0)))
  ) {
  | Ok(v) => MvuShape.of_int(v)
  | Error(_) => None
  };

let reconcile_keeps_unchanged_timers =
  test_case(
    "Subs: reconciling keeps unchanged timers running with fresh handlers",
    `Quick,
    () => {
      let (start, log) = fake_starter();
      let handles =
        SubManager.reconcile(~start, no_inject, [], two_timers(1, 2));
      check(int, "two timers started", 2, List.length(log^));
      check(
        list(leaf_t),
        "the two periods",
        [Every(100.0), Every(1000.0)],
        List.map(~f=s => s.leaf, log^),
      );
      /* A model change re-derives subscriptions with new handler closures */
      let handles' =
        SubManager.reconcile(~start, no_inject, handles, two_timers(3, 4));
      check(int, "nothing restarted", 2, List.length(log^));
      check(int, "nothing stopped", 2, List.length(running(log)));
      check(
        list(option(int)),
        "kept timers run the NEW handlers",
        [Some(3), Some(4)],
        List.map(~f=fires_to, log^),
      );
      check(
        bool,
        "same handles",
        true,
        List.for_all2_exn(handles, handles', ~f=phys_equal),
      );
    },
  );

let reconcile_changes_only_what_changed =
  test_case(
    "Subs: a changed period restarts only that timer; removal stops",
    `Quick,
    () => {
      let (start, log) = fake_starter();
      let h = SubManager.reconcile(~start, no_inject, [], two_timers(1, 2));
      let h =
        SubManager.reconcile(
          ~start,
          no_inject,
          h,
          parse_and_evaluate(
            {|SubBatch([Every(100.0, fun t -> 1), Every(500.0, fun t -> 2)])|},
          ),
        );
      check(int, "one new start", 3, List.length(log^));
      check(
        list(leaf_t),
        "running: fast kept, 500 started",
        [Every(100.0), Every(500.0)],
        List.map(~f=s => s.leaf, running(log)),
      );
      let _ = SubManager.reconcile(~start, no_inject, h, MvuShape.sub_none);
      check(int, "SubNone stops everything", 0, List.length(running(log)));
    },
  );

let reconcile_never_reuses_stopped =
  test_case(
    "Subs: a stopped handle is never reused",
    `Quick,
    () => {
      let (start, log) = fake_starter();
      let h = SubManager.reconcile(~start, no_inject, [], two_timers(1, 2));
      SubManager.cleanup(h);
      check(int, "all stopped", 0, List.length(running(log)));
      let _ = SubManager.reconcile(~start, no_inject, h, two_timers(1, 2));
      check(int, "restarted fresh", 2, List.length(running(log)));
    },
  );

let ticking_app = {|
let update = fun (model, msg) -> model + msg in
let view = fun model -> Div([], [Int(model)]) in
let subs = fun model ->
  if model < 100
  then SubBatch([Every(100.0, fun t -> 1), Every(1000.0, fun t -> 10)])
  else SubNone in
(0, update, view, subs)
|};

let dispatch_does_not_reset_slow_timer =
  test_case(
    "Subs: a fast Every ticking the model does not reset a slower Every",
    `Quick,
    () => {
      let h = start_app(ticking_app);
      check(int, "two timers at init", 2, List.length(h.started^));
      let slow =
        List.find_exn(h.started^, ~f=s =>
          SubManager.equal_leaf(s.leaf, Every(1000.0))
        );
      /* the fast timer fires nine times */
      for (_ in 1 to 9) {
        dispatch(h, Exp.int(1));
      };
      check(list(int), "model ticked", [9], ints(model(h)));
      check(int, "no timer restarted", 2, List.length(h.started^));
      check(bool, "slow timer still running", false, slow.stopped^);
      /* when it fires, it reaches the store like any msg */
      SubManager.fire(slow.live, [Exp.float(1000.0)]);
      check(int, "slow tick scheduled", 1, List.length(h.scheduled^));
      dispatch(h, List.hd_exn(h.scheduled^));
      check(list(int), "slow tick applied", [19], ints(model(h)));
      /* subs turn off past 100 */
      dispatch(h, Exp.int(100));
      check(int, "all stopped", 0, List.length(running(h.started)));
    },
  );

// ============================================================
// == P1.5: tuple-valued models are not (model, cmd) ==
// ============================================================

let point_app = (update_body: string) =>
  Printf.sprintf(
    {|
let update = fun ((x, y), dx) -> %s in
let view = fun (x, y) -> Div([], [Int(x), Int(y)]) in
let subs = fun _ -> SubNone in
((180, 180), update, view, subs)
|},
    update_body,
  );

let tuple_model_survives_dispatch =
  test_case(
    "Update: a 2-tuple model (180, 180) is a model, not (model, cmd)",
    `Quick,
    () => {
      let h = start_app(point_app("(x + dx, y)"));
      dispatch(h, Exp.int(10));
      check(
        list(int),
        "model is the whole pair",
        [190, 180],
        ints(model(h)),
      );
      check(
        list(option(string)),
        "no cmd run but CmdNone",
        [Some("CmdNone")],
        List.map(~f=ctor_name, h.cmds^),
      );
      check(int, "transition reported", 1, h.transitions^);
      switch (AppStore.lookup(h.id, h.store^)) {
      | Some(entry) =>
        check(bool, "view still renders", true, MvuShape.is_html(entry.html))
      | None => fail("entry missing")
      };
    },
  );

let model_cmd_pair_still_splits =
  test_case(
    "Update: (model, cmd) with a tuple model splits off the cmd",
    `Quick,
    () => {
      let h = start_app(point_app({|((x + dx, y), Log("moved"))|}));
      dispatch(h, Exp.int(10));
      check(list(int), "model", [190, 180], ints(model(h)));
      check(
        list(option(string)),
        "cmd ran",
        [Some("Log")],
        List.map(~f=ctor_name, h.cmds^),
      );
      let h =
        start_app(
          point_app({|((x, y + dx), CmdBatch([Log("a"), Focus("b")]))|}),
        );
      dispatch(h, Exp.int(5));
      check(list(int), "model (batch)", [180, 185], ints(model(h)));
      check(
        list(option(string)),
        "batch ran",
        [Some("CmdBatch")],
        List.map(~f=ctor_name, h.cmds^),
      );
    },
  );

/* A user type may reuse a Cmd constructor name; its values are not Cmds. */
let lookalike_constructor_is_model =
  test_case(
    "Update: a user constructor named like a Cmd is part of the model",
    `Quick,
    () => {
      let h =
        start_app(
          {|
type Tag = + Log(String) + Plain in
let update = fun ((n, tag), msg) -> (n + msg, Log("seen")) in
let view = fun (n, tag) -> Div([], [Int(n)]) in
let subs = fun _ -> SubNone in
((0, Plain), update, view, subs)
|},
        );
      dispatch(h, Exp.int(1));
      switch (MvuShape.of_tuple(model(h))) {
      | Some([n, tag]) =>
        check(option(int), "count", Some(1), MvuShape.of_int(n));
        check(
          option(string),
          "tag kept in model",
          Some("Log"),
          ctor_name(tag),
        );
      | _ => fail("model should be the (n, tag) pair")
      };
      check(
        list(option(string)),
        "no Log cmd run",
        [Some("CmdNone")],
        List.map(~f=ctor_name, h.cmds^),
      );
    },
  );

let split_update_result_units =
  test_case(
    "Update: split_update_result recognizes Cmds by constructor",
    `Quick,
    () => {
      let split = s =>
        MvuShape.split_update_result(parse_and_evaluate(s))
        |> (((m, c)) => (ints(MvuShape.strip_wrappers(m)), ctor_name(c)));
      let pair = pair(list(int), option(string));
      check(pair, "int pair", ([1, 2], Some("CmdNone")), split("(1, 2)"));
      check(pair, "bare", ([7], Some("CmdNone")), split("7"));
      check(
        pair,
        "with CmdNone",
        ([7], Some("CmdNone")),
        split("(7, CmdNone)"),
      );
      check(
        pair,
        "with Delay",
        ([7], Some("Delay")),
        split("(7, Delay(10.0, 1))"),
      );
      check(
        pair,
        "with Random",
        ([7], Some("Random")),
        split("(7, Random(fun r -> 1))"),
      );
      check(
        pair,
        "pair model + cmd",
        ([1, 2], Some("Log")),
        split({|((1, 2), Log("x"))|}),
      );
    },
  );

// ============================================================
// == P1.4: every transition is reported (checkpoint scheduling) ==
// ============================================================

let transitions_reported_for_every_source =
  test_case(
    "Checkpoint: transitions from subscriptions and cmds are reported too",
    `Quick,
    () => {
      let h = start_app(ticking_app);
      /* a timer tick: the subscription schedules a msg ... */
      let fast =
        List.find_exn(h.started^, ~f=s =>
          SubManager.equal_leaf(s.leaf, Every(100.0))
        );
      SubManager.fire(fast.live, [Exp.float(100.0)]);
      check(int, "tick scheduled", 1, List.length(h.scheduled^));
      /* ... which the store dispatches like any other msg */
      dispatch(h, List.hd_exn(h.scheduled^));
      check(int, "tick reported", 1, h.transitions^);
      /* a msg delivered later by a cmd (Delay) takes the same path */
      dispatch(h, Exp.int(2));
      check(int, "cmd msg reported", 2, h.transitions^);
      /* nothing to report for an unknown app */
      let before = h.transitions^;
      h.store :=
        AppStore.dispatch(
          ~on_transition=_ => h.transitions := h.transitions^ + 1,
          ~schedule_msg=(_, _) => (),
          ~run_cmd=(_, _) => (),
          Id.mk(),
          Exp.int(1),
          h.store^,
        );
      check(int, "unknown app: no report", before, h.transitions^);
    },
  );

let checkpoint_delay_has_max_wait =
  test_case(
    "Checkpoint: debounce has a maximum wait for ticking apps",
    `Quick,
    () => {
      module C = Haz3lcore.HTMLProj.Checkpoint;
      let first = 1000.0;
      check(
        float(0.001),
        "fresh: idle delay",
        C.idle_ms,
        C.delay(~now=first, ~first),
      );
      check(
        float(0.001),
        "near the cap: shortened",
        1000.0,
        C.delay(~now=first +. C.max_wait_ms -. 1000.0, ~first),
      );
      check(
        float(0.001),
        "past the cap: immediate",
        0.0,
        C.delay(~now=first +. C.max_wait_ms +. 5000.0, ~first),
      );
    },
  );

// ============================================================
// == P1.3: late syntax msgs resolve the current expression ==
// ============================================================

let wrap_msg = parse_and_evaluate({|fun m -> Div([], [m])|});

let live_entry = (exp: string, set: ref(list(Exp.t))): Live.entry => {
  exp: Some(parse_and_evaluate(exp)),
  set_syntax: e => {
    set := set^ @ [e];
    Ui_effect.Ignore;
  },
  checkpoint: None,
  save_checkpoint: _ => Ui_effect.Ignore,
};

/* The (only) child of a Div, by constructor name. */
let child_name = (d: Exp.t): option(string) =>
  switch (MvuShape.of_constructor(d)) {
  | Some(("Div", body)) =>
    switch (MvuShape.of_tuple(body)) {
    | Some([_, kids]) =>
      switch (MvuShape.of_list(kids)) {
      | Some([kid]) => ctor_name(kid)
      | _ => None
      }
    | _ => None
    }
  | _ => None
  };

let delayed_msg_sees_intervening_edit =
  test_case(
    "Syntax: a delayed msg applies to the expression as edited since",
    `Quick,
    () => {
      let id = Id.mk();
      let set = ref([]);
      /* rendered with Text("old"); the Delay is scheduled from this render */
      Live.register(id, live_entry({|Text("old")|}, set));
      /* meanwhile the user edits: the projector re-renders with Span */
      Live.register(id, live_entry({|Span([], [Text("edited")])|}, set));
      /* the Delay fires */
      let _ = Haz3lcore.HTMLProj.deferred_msg(id, wrap_msg);
      check(int, "one write", 1, List.length(set^));
      check(
        option(string),
        "applied to the edited expression",
        Some("Span"),
        child_name(List.hd_exn(set^)),
      );
      Live.forget(id);
    },
  );

let consecutive_msgs_compose =
  test_case(
    "Syntax: msgs handled before the next render compose",
    `Quick,
    () => {
      let id = Id.mk();
      let set = ref([]);
      Live.register(id, live_entry({|Text("x")|}, set));
      let _ = Haz3lcore.HTMLProj.deferred_msg(id, wrap_msg);
      let _ = Haz3lcore.HTMLProj.deferred_msg(id, wrap_msg);
      check(int, "two writes", 2, List.length(set^));
      check(
        option(string),
        "second wraps the first",
        Some("Div"),
        child_name(List.nth_exn(set^, 1)),
      );
      Live.forget(id);
    },
  );

let delayed_msg_dropped_after_removal =
  test_case(
    "Syntax: a delayed msg for a removed projector is dropped",
    `Quick,
    () => {
      let id = Id.mk();
      let set = ref([]);
      Live.register(id, live_entry({|Text("x")|}, set));
      Live.forget(id);
      let _ = Haz3lcore.HTMLProj.deferred_msg(id, wrap_msg);
      check(int, "nothing written", 0, List.length(set^));
    },
  );

// ============================================================
// == P1.1: deleted projectors' apps are reclaimed ==
// ============================================================

let liveness_diff =
  test_case(
    "Liveness: deletion on the same page vs. leaving the page",
    `Quick,
    () => {
      let (a, b) = (Id.mk(), Id.mk());
      let view = (page, projectors): AppStore.Liveness.view => {
        page,
        projectors,
      };
      let ids =
        testable(Fmt.list(Fmt.of_to_string(Id.to_string)), (x, y) =>
          List.equal(Id.equal, x, y)
        );
      let d =
        AppStore.Liveness.diff(
          ~prev=Some(view("p", [a, b])),
          ~next=view("p", [b]),
        );
      check(ids, "deleted", [a], d.deleted);
      check(ids, "not hidden", [], d.hidden);
      let d =
        AppStore.Liveness.diff(
          ~prev=Some(view("p", [a, b])),
          ~next=view("q", []),
        );
      check(ids, "page change deletes nothing", [], d.deleted);
      check(ids, "page change hides", [a, b], d.hidden);
      let d = AppStore.Liveness.diff(~prev=None, ~next=view("p", [a]));
      check(ids, "first view: nothing", [], d.deleted @ d.hidden);
      let d =
        AppStore.Liveness.diff(
          ~prev=Some(view("p", [a])),
          ~next=view("p", [a, b]),
        );
      check(ids, "appearing is not deleting", [], d.deleted @ d.hidden);
    },
  );

let sweep_reclaims_and_stops_subs =
  test_case(
    "Liveness: sweeping a deleted app removes it and stops its subscriptions",
    `Quick,
    () => {
      let h = start_app(ticking_app);
      let other = start_app(ticking_app);
      /* both apps in one store */
      let store =
        Id.Map.set(
          h.store^,
          ~key=other.id,
          ~data=Option.value_exn(AppStore.lookup(other.id, other.store^)),
        );
      check(int, "running before", 2, List.length(running(h.started)));
      let store = AppStore.sweep(~deleted=[h.id], store);
      check(
        bool,
        "entry reclaimed",
        true,
        Option.is_none(AppStore.lookup(h.id, store)),
      );
      check(
        int,
        "its subscriptions stopped",
        0,
        List.length(running(h.started)),
      );
      check(
        bool,
        "other app kept",
        true,
        Option.is_some(AppStore.lookup(other.id, store)),
      );
      check(
        int,
        "other app's subs untouched",
        2,
        List.length(running(other.started)),
      );
    },
  );

let tests = (
  "MVURuntime",
  [
    reconcile_keeps_unchanged_timers,
    reconcile_changes_only_what_changed,
    reconcile_never_reuses_stopped,
    dispatch_does_not_reset_slow_timer,
    tuple_model_survives_dispatch,
    model_cmd_pair_still_splits,
    lookalike_constructor_is_model,
    split_update_result_units,
    transitions_reported_for_every_source,
    checkpoint_delay_has_max_wait,
    delayed_msg_sees_intervening_edit,
    consecutive_msgs_compose,
    delayed_msg_dropped_after_removal,
    liveness_diff,
    sweep_reclaims_and_stops_subs,
  ],
);
