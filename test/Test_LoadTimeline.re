open Alcotest;
module Js = Js_of_ocaml.Js;

/* index.html records the load's phases and their times, and lists them under
   the loading nut when the load is slow, from an inline script that Main.re
   (through LoadTimeline.phase) and the browser check mark. Run both real
   scripts against Test_BrowserCheck's stubbed page, to which a loading screen
   and a clock are added, and play a load through: hazel.js runs, the browser
   warning (if any) is held and clicked, the editor replaces the loading
   screen, a frame is drawn. The developer sidebar's Loading section is then
   drawn from what the script left. */

/* [warning]: the browser lacks a feature, so the modal is shown and clicked.
   [late]: hazel.js has not downloaded or run by the click. [hidden]: the tab
   is hidden when the editor replaces the loading screen; [hide]: it is hidden
   while waiting for that frame. [stall]: ms of synchronous work before "first
   view" is marked, in which no timer runs. [wait]: ms that "first view" then
   runs before the timer does. [sizes]: each file's (transferSize,
   encodedBodySize), in the order of [hazelRuns]'s files; empty in a browser
   that reports neither. */
type load = {
  warning: bool,
  late: bool,
  hidden: bool,
  hide: bool,
  stall: int,
  wait: int,
  sizes: list((int, int)),
};

let plain = {
  warning: false,
  late: false,
  hidden: false,
  hide: false,
  stall: 0,
  wait: 1000,
  sizes: [],
};

/* The page, between the stub and the two scripts. */
let page = {|
  var now = 0;
  var downloads = [];
  var window = {
    performance: {
      now: function () { return now; },
      getEntriesByType: function () { return downloads; },
    },
  };
  var performance = window.performance;
  var ticks = [], timeouts = [], frames = [], observer = null;
  var setInterval = function (f) { ticks.push(f); return f; };
  var clearInterval = function (f) {
    ticks = ticks.filter(function (g) { return g !== f; });
  };
  var setTimeout = function (f) { timeouts.push(f); };
  var requestAnimationFrame = function (f) { frames.push(f); return f; };
  var cancelAnimationFrame = function (f) {
    frames = frames.filter(function (g) { return g !== f; });
  };
  var MutationObserver = function (f) {
    this.observe = function () { observer = f; };
    this.disconnect = function () { observer = null; };
  };
  var container = node("div"), loading = node("div"), list = node("div");
  list.id = "load-timeline";
  loading.appendChild(list);
  container.appendChild(loading);
  document.body.appendChild(container);
  document.hidden = false;
  document.getElementById = function (id) {
    return all(document.body).filter(function (d) { return d.id === id; })[0]
      || null;
  };
  document.querySelector = function (selector) {
    if (selector === "#container .loading") return loading;
    throw new Error("unstubbed selector: " + selector);
  };
  |};

/* The load itself, after the scripts have run. */
let scenario = {|
  /* The list as the DOM holds it: names and times alternate. */
  function rows() {
    return list.children.filter(function (c, i) { return i % 2 === 0; })
      .map(function (c) { return c.textContent; });
  }
  /* As Main.re's boot: its first mark is made at once. */
  function boot() { window.hazelLoadPhase("reading saved state"); }
  function hazelRuns() {
    /* late.js ends after hazel.js: not part of "downloading". */
    downloads = [["bundled.js", 150], ["hazel.js", 200], ["late.js", 250]]
      .map(function (f, i) {
        var e = { name: "http://localhost/" + f[0], responseEnd: f[1] };
        if (env.sizes[i]) {
          e.transferSize = env.sizes[i][0];
          e.encodedBodySize = env.sizes[i][1];
        }
        return e;
      });
    window.__hazelWhenReady(boot);
  }
  now = 300;
  if (!env.late) hazelRuns();
  fire(documentListeners, "DOMContentLoaded");
  var modal = document.body.children.filter(function (c) {
    return c.className === "hazel-bc";
  })[0];
  if (modal) {
    now = 5300;
    fire(all(modal).filter(function (d) { return d.tagName === "button"; })[0]
      .listeners, "click");
  }
  if (env.late) { now = 5400; hazelRuns(); }
  now += 100 + env.stall;
  window.hazelLoadPhase("first view");
  var atMark = rows();
  now += env.wait;
  ticks.forEach(function (f) { f(); });
  var during = rows();
  var running = list.children.filter(function (c) {
    return /\brunning\b/.test(c.className);
  }).map(function (c) { return c.textContent; });
  now += 500;
  document.hidden = env.hidden;
  container.removeChild(loading);
  if (observer) observer();
  if (env.hide) {
    now += 500;
    document.hidden = true;
    fire(documentListeners, "visibilitychange");
  }
  now += 2000;
  frames.splice(0).forEach(function (f) { f(); });
  var T = window.hazelLoadTimeline;
  return {
    phases: T.phases.map(function (p) {
      return p.name + " " + p.start + "+" + p.ms;
    }),
    total: T.done ? T.total : -1,
    atMark: atMark,
    during: during,
    running: running,
    atEnd: rows(),
    timeline: T,
    bytes: T.phases[0].bytes === undefined ? -1 : T.phases[0].bytes,
    ticking: ticks.length,
  };
|};

type outcome = {
  phases: list(string), /* "name start+ms", in the order recorded */
  total: int, /* -1 if the list never finished */
  at_mark: list(string), /* the names listed once "first view" is marked */
  during: list(string), /* the names listed once the timer has run */
  running: list(string), /* the texts of the running row */
  at_end: list(string), /* the names listed when the load is over */
  bytes: int, /* of the first phase in the data; -1 if it has none */
  timeline: Js.Unsafe.any, /* window.hazelLoadTimeline */
  ticking: int /* repaint timers still set */
};

let run = (load: load): outcome => {
  let code =
    Test_BrowserCheck.(
      page_stub
      ++ page
      ++ inline_script("browser-check")
      ++ inline_script("load-timeline-script")
      ++ scenario
    );
  let f =
    Js.Unsafe.new_obj(
      Js.Unsafe.eval_string("Function"),
      [|
        Js.Unsafe.inject(Js.string("env")),
        Js.Unsafe.inject(Js.string("key")),
        Js.Unsafe.inject(Js.string(code)),
      |],
    );
  let env =
    Js.Unsafe.obj([|
      ("has", Js.Unsafe.inject(Js._true)),
      ("colors", Js.Unsafe.inject(Js._true)),
      ("popover", Js.Unsafe.inject(Js.bool(!load.warning))),
      ("css", Js.Unsafe.inject(Js._true)),
      ("dismissed", Js.Unsafe.inject(Js.null)),
      ("broken", Js.Unsafe.inject(Js._false)),
      ("late", Js.Unsafe.inject(Js.bool(load.late))),
      ("hidden", Js.Unsafe.inject(Js.bool(load.hidden))),
      ("hide", Js.Unsafe.inject(Js.bool(load.hide))),
      ("stall", Js.Unsafe.inject(load.stall)),
      ("wait", Js.Unsafe.inject(load.wait)),
      (
        "sizes",
        Js.Unsafe.inject(
          load.sizes
          |> List.map(~f=((transfer, body)) =>
               Js.array([|transfer, body|])
             )
          |> Array.of_list
          |> Js.array,
        ),
      ),
      (
        "sizes",
        Js.Unsafe.inject(
          load.sizes
          |> List.map(~f=((transfer, body)) =>
               Js.array([|transfer, body|])
             )
          |> Array.of_list
          |> Js.array,
        ),
      ),
    |]);
  let out =
    Js.Unsafe.fun_call(
      f,
      [|
        Js.Unsafe.inject(env),
        Js.Unsafe.inject(Js.string(Test_BrowserCheck.key)),
      |],
    );
  let int = name => Js.Unsafe.get(out, name);
  let strings = name =>
    Js.Unsafe.get(out, name)
    |> Js.to_array
    |> Array.to_list
    |> List.map(~f=Js.to_string);
  {
    phases: strings("phases"),
    total: int("total"),
    at_mark: strings("atMark"),
    during: strings("during"),
    running: strings("running"),
    at_end: strings("atEnd"),
    bytes: int("bytes"),
    timeline: Js.Unsafe.get(out, "timeline"),
    ticking: int("ticking"),
  };
};

let check_phases = (out: outcome, ~total: int, phases: list(string)) => {
  check(list(string), "phases", phases, out.phases);
  check(int, "total, first frame", total, out.total);
  check(int, "no repaint timer left", 0, out.ticking);
};

/* The load without a warning: hazel.js has downloaded at 200 and runs at 300,
   the editor replaces the loading screen at 1900, its frame is at 3900. */
let loaded = [
  "downloading 0+200",
  "starting scripts 200+100",
  "reading saved state 300+100",
  "first view 400+1500",
  "drawing 1900+2000",
];

/* The Loading section's table, a line per row; its message if it has none. */
let section = (timeline: option(Js.Unsafe.any)): list(string) =>
  Test_BrowserCheck.with_global(
    "hazelLoadTimeline",
    timeline,
    () => {
      open Virtual_dom_test_helpers;
      let node =
        Virtual_dom.Vdom.Node.div(
          Web.LoadingSection.view(
            ~globals=
              Web.Globals.Model.init(~settings=Web.Settings.Model.init, ()),
          ),
        )
        |> Node_helpers.unsafe_convert_exn;
      let texts = (node, selector) =>
        Node_helpers.select(node, ~selector)
        |> List.map(~f=Node_helpers.inner_text);
      switch (Node_helpers.select(node, ~selector="tr")) {
      | [] => texts(node, ".perf-empty")
      | rows =>
        List.map(rows, ~f=row => String.concat(~sep=" | ", texts(row, "td")))
      };
    },
  );

let phases_and_section = () => {
  let out = run(plain);
  check_phases(out, ~total=3900, loaded);
  check(
    list(string),
    "the Loading section",
    [
      "phase | time",
      "downloading | 200ms",
      "starting scripts | 100ms",
      "reading saved state | 100ms",
      "first view | 1.5s",
      "drawing | 2s",
      "total, first frame | 3.9s",
    ],
    section(Some(out.timeline)),
  );
};

let section_without_data = () => {
  let empty = ["No load times recorded."];
  check(list(string), "outside the page", empty, section(None));
  check(
    list(string),
    "before the first frame",
    empty,
    section(Some(Js.Unsafe.eval_string("({ done: false })"))),
  );
};

let so_far = [
  "downloading",
  "starting scripts",
  "reading saved state",
  "first view",
];

/* The editor replaces the loading screen 1.9 s after navigation. */
let fast_load_lists_nothing = () => {
  let out = run(plain);
  check(list(string), "at a mark", [], out.at_mark);
  check(list(string), "when the timer runs", [], out.during);
  check(list(string), "at the end", [], out.at_end);
};

let slow_load_lists_the_phases = () => {
  let out =
    run({
      ...plain,
      wait: 2000,
    });
  check(list(string), "not yet at the mark", [], out.at_mark);
  check(list(string), "when the timer runs", so_far, out.during);
  check(
    list(string),
    "the running phase and its time",
    ["first view", "2.0 s"],
    out.running,
  );
};

/* No timer runs during synchronous work: the mark that ends it shows the
   list. */
let slow_work_lists_at_the_next_mark = () => {
  let out =
    run({
      ...plain,
      stall: 2000,
    });
  check(list(string), "at the mark", so_far, out.at_mark);
};

/* The click comes after hazel.js has queued its boot, which then marks the
   next phase at once. */
let warning_is_a_phase = () => {
  let out =
    run({
      ...plain,
      warning: true,
    });
  check_phases(
    out,
    ~total=8900,
    [
      "downloading 0+200",
      "starting scripts 200+100",
      "browser warning 300+5000",
      "reading saved state 5300+100",
      "first view 5400+1500",
      "drawing 6900+2000",
    ],
  );
};

/* Clicked before hazel.js has downloaded or run: the wait still ends at the
   click, and the first phase has no download to be split at. */
let warning_ends_at_the_click = () => {
  let out =
    run({
      ...plain,
      warning: true,
      late: true,
    });
  check_phases(
    out,
    ~total=9000,
    [
      "loading scripts 0+300",
      "browser warning 300+5000",
      "starting scripts 5300+100",
      "reading saved state 5400+100",
      "first view 5500+1500",
      "drawing 7000+2000",
    ],
  );
};

/* A hidden tab draws no frames, so the list does not wait for one. */
let hidden_tab = () => {
  let out =
    run({
      ...plain,
      hidden: true,
    });
  check_phases(
    out,
    ~total=1900,
    [
      "downloading 0+200",
      "starting scripts 200+100",
      "reading saved state 300+100",
      "first view 400+1500",
    ],
  );
};

let hidden_while_drawing = () => {
  let out =
    run({
      ...plain,
      hide: true,
    });
  check_phases(
    out,
    ~total=2400,
    List.drop_last_exn(loaded) @ ["drawing 1900+500"],
  );
};

/* A slow load whose first line must read [line], under the nut and in the
   sidebar; [bytes] is the data's. */
let check_size = (sizes, ~line: string, ~bytes: int, ()): unit => {
  let out =
    run({
      ...plain,
      stall: 2000,
      sizes,
    });
  check(string, "under the nut", line, List.hd_exn(out.at_mark));
  check(
    string,
    "in the Loading section",
    line ++ " | 200ms",
    List.nth_exn(section(Some(out.timeline)), 1),
  );
  check(int, "in window.hazelLoadTimeline", bytes, out.bytes);
};

/* What the two files before "downloading" ends report: fetched, only
   confirmed by the server, or taken from the cache without asking. */
let fetched = body => (body + 300, body);
let checked = body => (300, body);
let cached = body => (0, body);
let visit = (bundled, hazel) => [
  bundled(145841),
  hazel(1534989),
  fetched(5000000),
];

let first_visit =
  check_size(
    visit(fetched, fetched),
    ~line="downloading 1.7 MB",
    ~bytes=1681430,
  );

let reload_checked =
  check_size(
    visit(checked, checked),
    ~line="downloading from cache",
    ~bytes=600,
  );

/* A body smaller than the headers */
let reload_small =
  check_size(
    [checked(1534989), checked(200), fetched(5000000)],
    ~line="downloading from cache",
    ~bytes=600,
  );

let reload_unasked =
  check_size(
    visit(cached, cached),
    ~line="downloading from cache",
    ~bytes=0,
  );

let mixed =
  check_size(
    visit(fetched, checked),
    ~line="downloading 146 kB",
    ~bytes=146441,
  );

let no_transfer_size = check_size([], ~line="downloading", ~bytes=-1);

/* LoadTimeline.phase, which Main.re marks with, calls the page's function,
   and does nothing where there is none. */
let phase_calls_the_page = () => {
  let marked = ref([]);
  let mark =
    Js.Unsafe.inject(
      Js.wrap_callback(name => marked := [Js.to_string(name), ...marked^]),
    );
  Test_BrowserCheck.with_global("hazelLoadPhase", Some(mark), () =>
    Web.LoadTimeline.phase("applying theme")
  );
  Test_BrowserCheck.with_global("hazelLoadPhase", None, () =>
    Web.LoadTimeline.phase("first view")
  );
  check(list(string), "marks", ["applying theme"], marked^);
};

let tests = [
  (
    "LoadTimeline",
    [
      test_case("phases, and the section's rows", `Quick, phases_and_section),
      test_case("section without data", `Quick, section_without_data),
      test_case("fast load: no list", `Quick, fast_load_lists_nothing),
      test_case("slow load: the list", `Quick, slow_load_lists_the_phases),
      test_case(
        "slow synchronous work: at next mark",
        `Quick,
        slow_work_lists_at_the_next_mark,
      ),
      test_case("size: first visit", `Quick, first_visit),
      test_case("size: reload, files checked", `Quick, reload_checked),
      test_case("size: reload, a small file", `Quick, reload_small),
      test_case("size: reload, not asked", `Quick, reload_unasked),
      test_case("size: some files changed", `Quick, mixed),
      test_case("size: no transferSize", `Quick, no_transfer_size),
      test_case("browser warning: a phase", `Quick, warning_is_a_phase),
      test_case(
        "warning clicked before hazel.js",
        `Quick,
        warning_ends_at_the_click,
      ),
      test_case("hidden tab: no frame awaited", `Quick, hidden_tab),
      test_case("tab hidden while drawing", `Quick, hidden_while_drawing),
      test_case(
        "LoadTimeline.phase calls the page",
        `Quick,
        phase_calls_the_page,
      ),
    ],
  ),
];
