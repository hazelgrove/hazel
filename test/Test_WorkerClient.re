open Alcotest;
open Web;

/* WorkerClient.check_deadline: a deadline timer that fires late is postponed
   so a reply already queued is handled first, but only a bounded number of
   times, so a hidden tab (whose timers are throttled and so always late)
   still times out a runaway evaluation. */
let check = (name, ~late_ms, ~postponed, expected) =>
  test_case(name, `Quick, () =>
    Alcotest.check(
      bool,
      name,
      true,
      Poly.equal(
        WorkerClient.check_deadline(~late_ms, ~postponed),
        expected,
      ),
    )
  );

let slack = WorkerClient.late_slack_ms;
let cap = WorkerClient.max_postponements;

/* A page whose address ends in ?wasm, with workers that do only what the test
   says. Timers run when the test lets them. */
module Page = {
  module Js = Js_of_ocaml.Js;

  type worker = {
    file: string,
    this: Js.Unsafe.any,
  };
  type t = {
    /* the newest first */
    workers: unit => list(worker),
    /* what the page posted to that worker, the oldest first */
    posted: worker => list(int),
    is_terminated: worker => bool,
    say: (worker, WorkerServer.ServerMessage.t) => unit,
    fail: worker => unit,
    run_timers: unit => unit,
    /* how often the page was told to calculate anew */
    recalculated: unit => int,
  };

  let narrow = Int.max_value lsr 1;

  let get = (o, k) => Js.Unsafe.get(o, Js.string(k));
  let fn = Js.wrap_callback;

  let open_ = (~search="?wasm", ~no_worker=_ => false, f: t => unit) => {
    let made = ref([]);
    let timers = ref([]);
    let next_timer = ref(0);
    let recalculated = ref(0);
    let make = file => {
      let file = Js.to_string(file);
      if (no_worker(file)) {
        failwith("no such worker");
      };
      let this =
        Js.Unsafe.obj([|
          ("posted", Js.Unsafe.inject(Js.array([||]))),
          ("terminated", Js.Unsafe.inject(Js._false)),
        |]);
      Js.Unsafe.set(
        this,
        "postMessage",
        fn(m =>
          ignore(Js.Unsafe.meth_call(get(this, "posted"), "push", [|m|]))
        ),
      );
      Js.Unsafe.set(
        this,
        "terminate",
        fn(() => Js.Unsafe.set(this, "terminated", Js._true)),
      );
      made :=
        [
          {
            file,
            this: Js.Unsafe.inject(this),
          },
          ...made^,
        ];
      this;
    };
    let props = [
      /* idb_stub.js's Worker asks it */
      ("make_worker", Js.Unsafe.inject(fn(make))),
      (
        "location",
        Js.Unsafe.obj([|
          (
            "href",
            Js.Unsafe.inject(Js.string("http://localhost/" ++ search)),
          ),
        |]),
      ),
      (
        "setTimeout",
        Js.Unsafe.inject(
          fn((f, _) => {
            incr(next_timer);
            timers := [(next_timer^, f), ...timers^];
            next_timer^;
          }),
        ),
      ),
      (
        "clearTimeout",
        Js.Unsafe.inject(
          fn(id => timers := List.filter(timers^, ~f=((i, _)) => i != id)),
        ),
      ),
    ];
    let page = {
      workers: () => made^,
      posted: w =>
        Js.to_array(get(w.this, "posted"))
        |> Array.to_list
        |> List.map(~f=m => {
             let WorkerServer.ClientMessage.Evaluate(r) =
               WorkerServer.Active.decode_request(m);
             r.request_id;
           }),
      is_terminated: w => Js.to_bool(get(w.this, "terminated")),
      say: (w, m) =>
        ignore(
          Js.Unsafe.meth_call(
            w.this,
            "onmessage",
            [|
              Js.Unsafe.obj([|
                (
                  "data",
                  Js.Unsafe.inject(WorkerServer.Active.encode_response(m)),
                ),
              |]),
            |],
          ),
        ),
      fail: w =>
        ignore(
          Js.Unsafe.meth_call(
            w.this,
            "onerror",
            [|
              Js.Unsafe.obj([|
                ("preventDefault", Js.Unsafe.inject(fn(() => ()))),
              |]),
            |],
          ),
        ),
      run_timers: () => {
        let due = timers^;
        timers := [];
        List.iter(due, ~f=((_, f)) => ignore(Js.Unsafe.fun_call(f, [||])));
      },
      recalculated: () => recalculated^,
    };
    let old = (
      WorkerClient.worker_ref^,
      WorkerClient.wasm_requested^,
      WorkerClient.fell_back^,
      WorkerClient.on_engine_change^,
      Language.SInt.max_value(),
    );
    WorkerClient.cancel();
    WorkerClient.worker_ref := None;
    WorkerClient.wasm_requested :=
      (lazy(Util.JsUtil.QueryParams.has_param("wasm")));
    WorkerClient.fell_back := false;
    WorkerClient.on_engine_change := (() => incr(recalculated));
    FakePage.with_props(FakePage.window, props, () =>
      Exn.protect(
        ~f=() => f(page),
        ~finally=
          () => {
            /* a start that is still awaited would hold the next page */
            List.iter(made^, ~f=w =>
              if (!page.is_terminated(w)) {
                page.say(w, Ready(Language.SInt.max_value()));
              }
            );
            WorkerClient.cancel();
            let (worker, requested, fell_back, on_change, max) = old;
            WorkerClient.worker_ref := worker;
            WorkerClient.wasm_requested := requested;
            WorkerClient.fell_back := fell_back;
            WorkerClient.on_engine_change := on_change;
            Language.SInt.set_max_value(max);
          },
      )
    );
  };

  let files = page => List.map(page.workers(), ~f=w => w.file);
  let newest = page => List.hd_exn(page.workers());

  /* A request for one cell. How often it was answered. */
  let request = (): (int, ref(int)) => {
    let answers = ref(0);
    let request_id = WorkerClient.new_request_id();
    WorkerClient.request(
      ~request_id,
      [
        (
          "cell",
          {
            expr: Language.IdTagged.FreshGrammar.Exp.int(1),
            eval_info_map:
              Language.StandaloneProgram.eval_info(
                Language.Statics.Map.empty,
              ),
            prev: Language.IncrEval.empty,
          },
        ),
      ],
      ~on_result=_ => incr(answers),
      ~on_timeout=_ => incr(answers),
      ~on_ack=_ => (),
      ~on_stream=(_, _) => (),
    );
    (request_id, answers);
  };
};

let wasm = "worker.bc.wasm.js";
let js = "worker.js";
let check_max = max =>
  Alcotest.check(int, "the range", max, Language.SInt.max_value());
let is_js_again = (page: Page.t) => {
  Alcotest.(check(list(string)))(
    "the workers",
    [js, wasm],
    Page.files(page),
  );
  check_max(Int.max_value);
  Alcotest.check(
    bool,
    "the Wasm worker has ended",
    true,
    page.is_terminated(List.last_exn(page.workers())),
  );
};

let engine = (
  "WorkerClient.engine",
  [
    test_case("Without ?wasm nothing waits", `Quick, () =>
      Page.open_(~search="?a=1", page => {
        ignore(WorkerClient.get_worker());
        let ran = ref(0);
        WorkerClient.when_ready(() => incr(ran));
        Alcotest.check(int, "ran at once", 1, ran^);
        let (id, _) = Page.request();
        Alcotest.(check(list(string)))(
          "one worker",
          [js],
          Page.files(page),
        );
        Alcotest.(check(list(int)))(
          "posted at once",
          [id],
          page.posted(Page.newest(page)),
        );
        page.say(Page.newest(page), Ready(Int.max_value));
        Alcotest.check(int, "nothing anew", 0, page.recalculated());
      })
    ),
    test_case("A slide named wasm asks for no other engine", `Quick, () =>
      List.iter(
        ["?name=wasm", "?name=%26wasm&share=wasm", "?wasmer", "#wasm"],
        ~f=search =>
        Page.open_(
          ~search,
          page => {
            ignore(WorkerClient.get_worker());
            Alcotest.(check(list(string)))(
              search,
              [js],
              Page.files(page),
            );
          },
        )
      )
    ),
    test_case("The page waits for the range of a Wasm worker", `Quick, () =>
      Page.open_(page => {
        ignore(WorkerClient.get_worker());
        Alcotest.(check(list(string)))(
          "asked for",
          [wasm],
          Page.files(page),
        );
        let ran = ref([]);
        WorkerClient.when_ready(() =>
          ran := [Language.SInt.max_value(), ...ran^]
        );
        Alcotest.(check(list(int)))("not yet", [], ran^);
        page.say(Page.newest(page), Ready(Page.narrow));
        Alcotest.(check(list(int)))("in its range", [Page.narrow], ran^);
        let (id, _) = Page.request();
        Alcotest.(check(list(int)))(
          "posted",
          [id],
          page.posted(Page.newest(page)),
        );
      })
    ),
    test_case("A Wasm worker that is too slow to start", `Quick, () =>
      Page.open_(page => {
        ignore(WorkerClient.get_worker());
        let slow = Page.newest(page);
        let ran = ref(0);
        WorkerClient.when_ready(() => incr(ran));
        page.run_timers();
        is_js_again(page);
        Alcotest.check(int, "the page starts", 1, ran^);
        page.say(slow, Ready(Page.narrow));
        check_max(Int.max_value);
        Alcotest.check(int, "once", 1, ran^);
      })
    ),
    test_case("A Wasm worker that cannot be made", `Quick, () =>
      Page.open_(
        ~no_worker=String.equal(wasm),
        page => {
          ignore(WorkerClient.get_worker());
          Alcotest.(check(list(string)))("JS", [js], Page.files(page));
          let ran = ref(0);
          WorkerClient.when_ready(() => incr(ran));
          Alcotest.check(int, "the page starts", 1, ran^);
        },
      )
    ),
    test_case("A Wasm worker that dies while a program runs", `Quick, () =>
      Page.open_(page => {
        ignore(WorkerClient.get_worker());
        page.say(Page.newest(page), Ready(Page.narrow));
        let (id, answers) = Page.request();
        let before = page.recalculated();
        page.fail(Page.newest(page));
        is_js_again(page);
        Alcotest.check(
          int,
          "the page calculates anew, in the other range",
          before + 1,
          page.recalculated(),
        );
        Alcotest.check(
          bool,
          "whoever waits asks again",
          true,
          WorkerClient.is_abandoned(id),
        );
        Alcotest.check(int, "no answer for the old range", 0, answers^);
        Alcotest.(check(list(int)))(
          "nor is its program sent on",
          [],
          page.posted(Page.newest(page)),
        );
        let (id, _) = Page.request();
        Alcotest.(check(list(int)))(
          "the new one is",
          [id],
          page.posted(Page.newest(page)),
        );
      })
    ),
    test_case("A program that is stopped, and a Wasm worker anew", `Quick, () =>
      Page.open_(page => {
        ignore(WorkerClient.get_worker());
        page.say(Page.newest(page), Ready(Page.narrow));
        let (id, answers) = Page.request();
        page.say(Page.newest(page), Ack({ request_id: id }));
        /* only the limit of the evaluation is left */
        page.run_timers();
        Alcotest.check(int, "timed out", 1, answers^);
        Alcotest.(check(list(string)))(
          "another one of the kind",
          [wasm, wasm],
          Page.files(page),
        );
        let (id, _) = Page.request();
        Alcotest.(check(list(int)))(
          "held until it is ready",
          [],
          page.posted(Page.newest(page)),
        );
        page.say(Page.newest(page), Ready(Page.narrow));
        Alcotest.(check(list(int)))(
          "then sent",
          [id],
          page.posted(Page.newest(page)),
        );
        /* this one does not start again */
        page.say(Page.newest(page), Ack({ request_id: id }));
        page.run_timers();
        let (id, _) = Page.request();
        page.run_timers();
        Alcotest.check(string, "JS", js, Page.newest(page).file);
        check_max(Int.max_value);
        Alcotest.check(
          bool,
          "asks again",
          true,
          WorkerClient.is_abandoned(id),
        );
      })
    ),
  ],
);

let tests = (
  "WorkerClient.check_deadline",
  [
    check("on time expires", ~late_ms=0., ~postponed=0, WorkerClient.Expire),
    check(
      "late within the slack expires",
      ~late_ms=slack,
      ~postponed=0,
      WorkerClient.Expire,
    ),
    check(
      "late past the slack postpones",
      ~late_ms=slack +. 1.,
      ~postponed=0,
      WorkerClient.Postpone,
    ),
    check(
      "a late grace timer postpones again below the cap",
      ~late_ms=20000.,
      ~postponed=cap - 1,
      WorkerClient.Postpone,
    ),
    check(
      "a late grace timer expires at the cap",
      ~late_ms=20000.,
      ~postponed=cap,
      WorkerClient.Expire,
    ),
    test_case(
      "throttled timers (always ~500 ms late) expire",
      `Quick,
      () => {
        /* A hidden tab: every timer, the grace timers included, fires about
           500 ms late. Count the postponements before the deadline decides. */
        let rec run = postponed =>
          switch (WorkerClient.check_deadline(~late_ms=500., ~postponed)) {
          | WorkerClient.Postpone =>
            postponed < 100 ? run(postponed + 1) : postponed
          | WorkerClient.Expire => postponed
          };
        Alcotest.check(int, "postponements", cap, run(0));
      },
    ),
  ],
);
