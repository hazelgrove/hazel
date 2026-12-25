open Alcotest;
module Js = Js_of_ocaml.Js;

/* index.html lists the load's phases and their times under the loading nut,
   from an inline script that Main.re (through LoadTimeline.phase) and the
   browser check mark. Run both real scripts against Test_BrowserCheck's
   stubbed page, to which a loading screen and a clock are added, and play a
   load through: hazel.js runs, the browser warning (if any) is held and
   clicked, the editor replaces the loading screen, a frame is drawn. */

/* [search] is the address's query. [warning]: the browser lacks a feature, so
   the modal is shown and clicked. [late]: hazel.js has not downloaded or run
   by the click. [hidden]: the tab is hidden when the editor replaces the
   loading screen; [hide]: it is hidden while waiting for that frame. */
type load = {
  search: string,
  warning: bool,
  late: bool,
  hidden: bool,
  hide: bool,
};

let plain = {
  search: "",
  warning: false,
  late: false,
  hidden: false,
  hide: false,
};

let with_hud = {
  ...plain,
  search: "?hud",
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
  var location = { search: env.search };
  var logged = [], tables = [];
  var console = {
    log: function (s) { logged.push(s); },
    table: function (rows) { tables.push(rows); },
  };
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
  var classes = [];
  list.classList = { add: function (c) { classes.push(c); } };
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
    downloads = [{ name: "http://localhost/hazel.js", responseEnd: 200 }];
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
  now += 100;
  window.hazelLoadPhase("first view");
  now += 1000;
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
    during: during,
    running: running,
    corner: list.parentNode === document.body && classes.join() === "done",
    card: list.parentNode === document.body ? rows() : [],
    tabled: tables.map(function (t) {
      return t.map(function (r) { return r.phase; }).join();
    }),
    logged: logged.length,
    ticking: ticks.length,
  };
|};

type outcome = {
  phases: list(string), /* "name start+ms", in the order recorded */
  total: int, /* -1 if the list never finished */
  during: list(string), /* the names listed while "first view" runs */
  running: list(string), /* the texts of the running row */
  corner: bool, /* the finished list is on document.body, styled as done */
  card: list(string), /* the names it lists there */
  tabled: list(string), /* each console table's phase names */
  logged: int,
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
      ("search", Js.Unsafe.inject(Js.string(load.search))),
      ("late", Js.Unsafe.inject(Js.bool(load.late))),
      ("hidden", Js.Unsafe.inject(Js.bool(load.hidden))),
      ("hide", Js.Unsafe.inject(Js.bool(load.hide))),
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
    during: strings("during"),
    running: strings("running"),
    corner: Test_BrowserCheck.bool_field(out, "corner"),
    card: strings("card"),
    tabled: strings("tabled"),
    logged: int("logged"),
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

let names = [
  "downloading",
  "starting scripts",
  "reading saved state",
  "first view",
  "drawing",
];

let check_quiet = (out: outcome) => {
  check(bool, "no corner list", false, out.corner);
  check(list(string), "no console table", [], out.tabled);
  check(int, "nothing logged", 0, out.logged);
};

let check_hud = (out: outcome, names: list(string)) => {
  check(bool, "the list moved to the page", true, out.corner);
  check(
    list(string),
    "the corner list",
    names @ ["total, first frame"],
    out.card,
  );
  check(
    list(string),
    "one console table",
    [String.concat(~sep=",", names)],
    out.tabled,
  );
  check(int, "one log line", 1, out.logged);
};

let without_hud = () => {
  let out = run(plain);
  check_phases(out, ~total=3900, loaded);
  check(
    list(string),
    "listed under the nut while loading",
    ["downloading", "starting scripts", "reading saved state", "first view"],
    out.during,
  );
  check(
    list(string),
    "the running phase and its time",
    ["first view", "1.0 s"],
    out.running,
  );
  check_quiet(out);
};

let with_hud_shows_the_list = () => {
  let out = run(with_hud);
  check_phases(out, ~total=3900, loaded);
  check_hud(out, names);
};

let hud_off = () =>
  List.iter(
    ~f=
      search =>
        check_quiet(
          run({
            ...plain,
            search,
          }),
        ),
    ["?hud=off", "?hud=0", "?other"],
  );

/* The click comes after hazel.js has queued its boot, which then marks the
   next phase at once. */
let warning_is_a_phase = () => {
  let out =
    run({
      ...with_hud,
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
      ...with_hud,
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
  check_hud(out, List.drop_last_exn(names));
};

let hidden_while_drawing = () => {
  let out =
    run({
      ...with_hud,
      hide: true,
    });
  check_phases(
    out,
    ~total=2400,
    List.drop_last_exn(loaded) @ ["drawing 1900+500"],
  );
  check_hud(out, names);
};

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
      test_case("phases in order, no ?hud", `Quick, without_hud),
      test_case(
        "?hud: corner list and table",
        `Quick,
        with_hud_shows_the_list,
      ),
      test_case("?hud=off: neither", `Quick, hud_off),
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
