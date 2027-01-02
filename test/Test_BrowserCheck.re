open Alcotest;
module Js = Js_of_ocaml.Js;

/* index.html carries an inline script that feature-detects the browser and
   covers the page with a crash-screen-style modal when :has(), color-mix()
   or showPopover is missing (issue 2773). It is plain JS in a page, so run
   the real script text against stubbed browser globals and look at what it
   would show. The same goes for prebundle.js, which keeps ninja-keys'
   shortcuts quiet while that modal is up, and for JsUtil.when_browser_ready,
   which hands Main.re's boot to the script. */

/* Finds a file by its path from the repository root. */
let repo_path = (rel: string): string =>
  switch (
    List.find(
      ~f=Stdlib.Sys.file_exists,
      List.map(
        ~f=p => p ++ rel,
        ["", "../", "../../", "../../../", "../../../../"],
      ),
    )
  ) {
  | Some(p) => p
  | None => failwith("cannot find " ++ rel)
  };

let read_file = (path: string): string => {
  let ic = Stdlib.open_in_bin(path);
  let n = Stdlib.in_channel_length(ic);
  let s = Stdlib.really_input_string(ic, n);
  Stdlib.close_in(ic);
  s;
};

/* The text of index.html's inline script with this id. */
let inline_script = (id: string): string => {
  let html = read_file(repo_path("src/web/www/index.html"));
  let open_tag = "<script id=\"" ++ id ++ "\">";
  let start = Str.search_forward(Str.regexp_string(open_tag), html, 0);
  let body_start = start + String.length(open_tag);
  let stop =
    Str.search_forward(Str.regexp_string("</script>"), html, body_start);
  String.sub(html, ~pos=body_start, ~len=stop - body_start);
};

/* A stubbed browser: which features it has, and what localStorage holds
   under the dismissal key. [css: false] leaves the CSS global undefined, so
   the checks that use it throw. [late] has hazel.js hand over its boot
   function only after "Try Hazel anyway" is clicked, not (as usual) before
   the page finishes loading. [broken] makes building the modal throw. */
type browser = {
  has: bool,
  colors: bool,
  popover: bool,
  css: bool,
  dismissed: option(string),
  late: bool,
  broken: bool,
};

let modern = {
  has: true,
  colors: true,
  popover: true,
  css: true,
  dismissed: None,
  late: false,
  broken: false,
};

/* What the script did: whether it defined the window.__hazelWhenReady gate,
   modals shown, all text in the first modal, whether it is a labelled
   alertdialog showing the crash-screen picture, whether its injected CSS
   avoids the gated features, whether its button had focus, whether outside
   focus was redirected before clicking "Try Hazel anyway" but not after,
   whether that click removed the modal and its style, and the dismissal key
   afterwards.

   Boots counts calls of the boot function Main.re hands the gate (two
   functions in the usual case, each counted): [booted_now] right after
   handing them over, [booted_before] once the page has loaded but before
   any click, [booted_after] after clicking, [booted_late] after a late
   hand-over. [in_order] is whether queued boots ran in hand-over order,
   [after_modal] whether every boot ran with no modal on the page.

   The blocked fields are window.__hazelBrowserBlocked, as a string (so an
   unset flag reads "undefined"), at the same three points: [blocked_now]
   once the script has run, [blocked_before] once the page has loaded, and
   [blocked_after] after any click. */
type outcome = {
  gate: bool,
  shown: int,
  text: option(string),
  dialog: bool,
  plain_css: bool,
  focused: bool,
  focus_trapped: bool,
  focus_freed: bool,
  removed: bool,
  stored: option(string),
  booted_now: int,
  booted_before: int,
  booted_after: int,
  booted_late: int,
  in_order: bool,
  after_modal: bool,
  blocked_now: string,
  blocked_before: string,
  blocked_after: string,
};

let key = "HAZEL_BROWSER_WARNING_DISMISSED";

/* Stub environment, as JS so the script sees ordinary objects. An unstubbed
   CSS.supports query throws, so a new check fails the supported-browser test
   until it is stubbed here. */
let marker = "/*SCRIPT*/";

/* [template] with [code] in place of the marker. */
let splice = (template: string, code: string): string =>
  switch (String.substr_index(template, ~pattern=marker)) {
  | Some(i) =>
    String.sub(template, ~pos=0, ~len=i)
    ++ code
    ++ String.drop_prefix(template, i + String.length(marker))
  | None => failwith("harness marker missing")
  };

/* The browser and page that index.html's scripts see, with the helpers that
   drive them. Test_LoadTimeline adds the loading screen and a clock. */
let page_stub = {|
  var store = {};
  if (env.dismissed !== null) store[key] = env.dismissed;
  var localStorage = {
    getItem: function (k) { return k in store ? store[k] : null; },
    setItem: function (k, v) { store[k] = v; },
  };
  var CSS = env.css ? {
    supports: function (a) {
      if (/^selector\(/.test(a)) return env.has;
      if (a === "color") return env.colors;
      throw new Error("unstubbed CSS.supports query: " + a);
    },
  } : undefined;
  var HTMLElement = {
    prototype: env.popover ? { showPopover: function () {} } : {},
  };
  /* As in the DOM, a listener is identified by its function and capture
     flag, so removal must pass the same flag as registration. */
  function on(table) {
    return function (type, f, capture) {
      (table[type] = table[type] || []).push({ f: f, capture: !!capture });
    };
  }
  function off(table) {
    return function (type, f, capture) {
      table[type] = (table[type] || []).filter(function (l) {
        return l.f !== f || l.capture !== !!capture;
      });
    };
  }
  var window = {};
  var documentListeners = {};
  function node(tag) {
    var listeners = {};
    var el = {
      tagName: tag, className: "", id: "",
      attrs: {}, children: [], listeners: listeners, parentNode: null,
      setAttribute: function (k, v) { el.attrs[k] = String(v); },
      addEventListener: on(listeners),
      appendChild: function (c) {
        if (c.parentNode) c.parentNode.removeChild(c);
        el.children.push(c);
        c.parentNode = el;
      },
      removeChild: function (c) {
        el.children = el.children.filter(function (d) { return d !== c; });
        c.parentNode = null;
      },
      contains: function (c) {
        if (c === el) return true;
        return el.children.some(function (d) { return d.contains(c); });
      },
      focus: function () { document.activeElement = el; },
    };
    /* As in the DOM, setting the text replaces the children. */
    var text = "";
    Object.defineProperty(el, "textContent", {
      get: function () { return text; },
      set: function (v) {
        el.children.forEach(function (c) { c.parentNode = null; });
        el.children = [];
        text = String(v);
      },
    });
    return el;
  }
  var document = {
    addEventListener: on(documentListeners),
    removeEventListener: off(documentListeners),
    createElement: function (tag) {
      if (env.broken) throw new Error("cannot create " + tag);
      return node(tag);
    },
    head: node("head"),
    body: node("body"),
    activeElement: null,
  };
  function all(el) {
    return [el].concat.apply([el], el.children.map(all));
  }
  function find(el, tag) {
    return all(el).filter(function (d) { return d.tagName === tag; })[0];
  }
  function fire(table, type, ev) {
    (table[type] || []).forEach(function (l) { l.f(ev); });
  }
|};

let harness =
  page_stub
  ++ marker
  ++ {|
  /* Moves focus to an element outside the modal, then reports where it
     ends up once the focusin listeners have run. */
  function focusOutside() {
    var outside = node("input");
    outside.focus();
    fire(documentListeners, "focusin", { target: outside });
    return { outside: outside, active: document.activeElement };
  }
  /* Main.re's boot functions: count each call, its order, and whether a
     modal was still on the page. */
  var boots = 0;
  var order = [];
  var afterModal = true;
  function booter(name) {
    return function () {
      boots++;
      order.push(name);
      if (document.body.children.length !== 0
          || document.head.children.length !== 0) afterModal = false;
    };
  }
  var gate = typeof window.__hazelWhenReady === "function";
  /* hazel.js is a classic script at the end of the page, so it runs before
     DOMContentLoaded. */
  if (gate && !env.late) {
    window.__hazelWhenReady(booter("first"));
    window.__hazelWhenReady(booter("second"));
  }
  function blocked() {
    return String(window.__hazelBrowserBlocked);
  }
  var out = {
    gate: gate, bootedNow: boots, blockedNow: blocked(),
    text: null, dialog: false, plainCss: false, focused: false,
    focusTrapped: false, focusFreed: false, removed: false,
  };
  fire(documentListeners, "DOMContentLoaded");
  out.bootedBefore = boots;
  out.blockedBefore = blocked();
  var overlay = document.body.children[0];
  var style = document.head.children[0];
  out.shown = document.body.children.length;
  if (overlay) {
    var title = find(overlay, "h1");
    var button = find(overlay, "button");
    var img = find(overlay, "img");
    out.text = all(overlay).map(function (d) { return d.textContent; })
      .join("\n");
    out.dialog = overlay.attrs.role === "alertdialog"
      && overlay.attrs["aria-modal"] === "true"
      && !!title && title.id !== ""
      && overlay.attrs["aria-labelledby"] === title.id
      && !!img && img.attrs.src === "img/dead-hazel.png";
    out.plainCss = !!style && style.tagName === "style"
      && !/oklch|color-mix|:has\(|var\(|gap\s*:/.test(style.textContent);
    out.focused = !!button && document.activeElement === button;
    out.focusTrapped = !!button && focusOutside().active === button;
    if (button) {
      fire(button.listeners, "click");
      out.removed = document.body.children.length === 0
        && document.head.children.length === 0;
    }
    var after = focusOutside();
    out.focusFreed = after.active === after.outside;
  }
  out.bootedAfter = boots;
  out.blockedAfter = blocked();
  if (gate && env.late) {
    window.__hazelWhenReady(booter("first"));
    window.__hazelWhenReady(booter("second"));
  }
  out.bootedLate = boots;
  out.inOrder = order.join() === "first,second";
  out.afterModal = afterModal;
  out.stored = key in store ? store[key] : null;
  return out;
|};

let opt_string = (v): option(string) =>
  Js.Opt.to_option(v) |> Option.map(~f=Js.to_string);

let bool_field = (o, name: string): bool =>
  Js.to_bool(Js.Unsafe.get(o, name));

/* Runs the real script in [browser], hands it Main.re's boot functions,
   then clicks "Try Hazel anyway" if a modal shows. */
let run = (browser: browser): outcome => {
  let full = splice(harness, inline_script("browser-check"));
  let f =
    Js.Unsafe.new_obj(
      Js.Unsafe.eval_string("Function"),
      [|
        Js.Unsafe.inject(Js.string("env")),
        Js.Unsafe.inject(Js.string("key")),
        Js.Unsafe.inject(Js.string(full)),
      |],
    );
  let env =
    Js.Unsafe.obj([|
      ("has", Js.Unsafe.inject(Js.bool(browser.has))),
      ("colors", Js.Unsafe.inject(Js.bool(browser.colors))),
      ("popover", Js.Unsafe.inject(Js.bool(browser.popover))),
      ("css", Js.Unsafe.inject(Js.bool(browser.css))),
      (
        "dismissed",
        Js.Unsafe.inject(
          Js.Opt.option(Option.map(~f=Js.string, browser.dismissed)),
        ),
      ),
      ("late", Js.Unsafe.inject(Js.bool(browser.late))),
      ("broken", Js.Unsafe.inject(Js.bool(browser.broken))),
    |]);
  let out =
    Js.Unsafe.fun_call(
      f,
      [|Js.Unsafe.inject(env), Js.Unsafe.inject(Js.string(key))|],
    );
  {
    gate: bool_field(out, "gate"),
    shown: Js.Unsafe.get(out, "shown"),
    text: opt_string(Js.Unsafe.get(out, "text")),
    dialog: bool_field(out, "dialog"),
    plain_css: bool_field(out, "plainCss"),
    focused: bool_field(out, "focused"),
    focus_trapped: bool_field(out, "focusTrapped"),
    focus_freed: bool_field(out, "focusFreed"),
    removed: bool_field(out, "removed"),
    stored: opt_string(Js.Unsafe.get(out, "stored")),
    booted_now: Js.Unsafe.get(out, "bootedNow"),
    booted_before: Js.Unsafe.get(out, "bootedBefore"),
    booted_after: Js.Unsafe.get(out, "bootedAfter"),
    booted_late: Js.Unsafe.get(out, "bootedLate"),
    in_order: bool_field(out, "inOrder"),
    after_modal: bool_field(out, "afterModal"),
    blocked_now: Js.to_string(Js.Unsafe.get(out, "blockedNow")),
    blocked_before: Js.to_string(Js.Unsafe.get(out, "blockedBefore")),
    blocked_after: Js.to_string(Js.Unsafe.get(out, "blockedAfter")),
  };
};

let mentions = (out: outcome, s: string): bool =>
  switch (out.text) {
  | Some(t) => String.is_substring(t, ~substring=s)
  | None => false
  };

/* The checks every shown modal must pass: one modal, an accessible dialog
   with the crash-screen picture, CSS that works without the missing
   features, focus on the button and kept in the modal, Hazel's boot held
   until the click and run exactly once after it, and the required browsers
   named. */
let check_modal = (what: string, out: outcome): unit => {
  check(int, what ++ ": one modal", 1, out.shown);
  check(bool, what ++ ": alertdialog labelled by heading", true, out.dialog);
  check(bool, what ++ ": CSS avoids gated features", true, out.plain_css);
  check(bool, what ++ ": button focused", true, out.focused);
  check(bool, what ++ ": focus kept in the modal", true, out.focus_trapped);
  check(bool, what ++ ": defines the boot gate", true, out.gate);
  check(int, what ++ ": boot held on load", 0, out.booted_now);
  check(int, what ++ ": boot held under the modal", 0, out.booted_before);
  check(int, what ++ ": each boot runs once on click", 2, out.booted_after);
  check(bool, what ++ ": boots run in order", true, out.in_order);
  check(
    bool,
    what ++ ": boots run once the modal is gone",
    true,
    out.after_modal,
  );
  check(
    string,
    what ++ ": shortcuts blocked on load",
    "true",
    out.blocked_now,
  );
  check(
    string,
    what ++ ": shortcuts blocked under the modal",
    "true",
    out.blocked_before,
  );
  check(
    string,
    what ++ ": shortcuts freed on click",
    "false",
    out.blocked_after,
  );
  List.iter(
    ~f=
      browser =>
        check(
          bool,
          what ++ ": names " ++ browser,
          true,
          mentions(out, browser),
        ),
    ["Chrome", "Edge 114+", "Safari 17+", "iOS 17+", "Firefox 125+"],
  );
  check(
    bool,
    what ++ ": offers Try Hazel anyway",
    true,
    mentions(out, "Try Hazel anyway"),
  );
};

/* Which feature names the modal lists as missing. */
let features = [
  ("has", "CSS :has()"),
  ("colors", "color-mix()"),
  ("popover", "showPopover"),
];

let check_missing = (what: string, out: outcome, missing: list(string)) =>
  List.iter(
    ~f=
      ((id, name)) =>
        check(
          bool,
          what ++ ": lists " ++ name ++ " iff missing",
          List.mem(missing, id, ~equal=String.equal),
          mentions(out, "Missing: ") && mentions(out, name),
        ),
    features,
  );

/* Hazel boots at once: on handing over its boot functions, each runs
   exactly once, and nothing more happens on load. */
let check_boots_now = (what: string, out: outcome): unit => {
  check(int, what ++ ": no modal", 0, out.shown);
  check(bool, what ++ ": defines the boot gate", true, out.gate);
  check(int, what ++ ": each boot runs at once", 2, out.booted_now);
  check(int, what ++ ": and only once", 2, out.booted_late);
  check(bool, what ++ ": boots run in order", true, out.in_order);
  check(
    string,
    what ++ ": shortcuts never blocked",
    "false",
    out.blocked_now,
  );
  check(string, what ++ ": nor on load", "false", out.blocked_before);
};

let supported_boots_now = () => check_boots_now("supported", run(modern));

let missing_has_shows_modal = () => {
  let out =
    run({
      ...modern,
      has: false,
    });
  check_modal("no :has()", out);
  check_missing("no :has()", out, ["has"]);
};

let missing_colors_shows_modal = () => {
  let out =
    run({
      ...modern,
      colors: false,
    });
  check_modal("no color-mix()", out);
  check_missing("no color-mix()", out, ["colors"]);
};

let missing_popover_shows_modal = () => {
  let out =
    run({
      ...modern,
      popover: false,
    });
  check_modal("no showPopover", out);
  check_missing("no showPopover", out, ["popover"]);
};

let several_missing_listed = () => {
  let out =
    run({
      ...modern,
      has: false,
      popover: false,
    });
  check_modal("no :has() or showPopover", out);
  check_missing("no :has() or showPopover", out, ["has", "popover"]);
};

/* Without a CSS global both CSS.supports checks throw. */
let throwing_check_shows_modal = () => {
  let out =
    run({
      ...modern,
      css: false,
    });
  check_modal("checks throw", out);
  check_missing("checks throw", out, ["has", "colors"]);
};

let try_anyway_removes_and_is_remembered = () => {
  let first =
    run({
      ...modern,
      popover: false,
    });
  check(bool, "Try Hazel anyway removes the modal", true, first.removed);
  check(bool, "Try Hazel anyway frees focus", true, first.focus_freed);
  check(
    bool,
    "Try Hazel anyway writes localStorage",
    true,
    Option.is_some(first.stored),
  );
  check(int, "no boot after the click's", 2, first.booted_late);
  check_boots_now(
    "dismissed",
    run({
      ...modern,
      popover: false,
      dismissed: first.stored,
    }),
  );
};

/* hazel.js runs after the click: the gate is open, so its boot runs at
   once, and only once. */
let late_boot_after_click = () => {
  let out =
    run({
      ...modern,
      popover: false,
      late: true,
    });
  check(int, "late: one modal", 1, out.shown);
  check(bool, "late: Try Hazel anyway removes the modal", true, out.removed);
  check(int, "late: nothing boots before hand-over", 0, out.booted_after);
  check(int, "late: each boot runs once on hand-over", 2, out.booted_late);
  check(bool, "late: boots run in order", true, out.in_order);
};

/* If the modal cannot be built, Hazel must still boot, not hang on the
   loading spinner. */
let broken_modal_still_boots = () => {
  let out =
    run({
      ...modern,
      popover: false,
      broken: true,
    });
  check(int, "broken: no modal", 0, out.shown);
  check(int, "broken: boot held until load", 0, out.booted_now);
  check(int, "broken: each boot runs once on load", 2, out.booted_before);
  check(int, "broken: and only once", 2, out.booted_late);
  check(
    string,
    "broken: shortcuts freed on load",
    "false",
    out.blocked_before,
  );
};

/* prebundle.js, run with its imports replaced by stubs, while the modal is
   up and once it is gone: does its hotkeys-js filter let Ctrl+K through,
   and does ninja-keys' palette open? */
let prebundle_harness =
  {|
  var hotkeys = function () {};
  hotkeys.unbind = function () {};
  var Algebrite = {};
  var opens = 0;
  function NinjaKeys() {}
  NinjaKeys.prototype = {
    open: function () { opens++; this.visible = true; },
    close: function () { this.visible = false; },
    update: function () {},
  };
  var window = { __hazelBrowserBlocked: true };
  var document = { activeElement: null };
  |}
  ++ marker;

let shortcut_scenario = {|
  var ctrlK = {
    key: "k", ctrlKey: true, target: { tagName: "BODY" },
    composedPath: function () { return []; },
  };
  var palette = new NinjaKeys();
  var out = {};
  out.blockedFilter = hotkeys.filter(ctrlK);
  palette.open();
  out.blockedOpens = opens;
  window.__hazelBrowserBlocked = false;
  out.freeFilter = hotkeys.filter(ctrlK);
  palette.open();
  out.freeOpens = opens;
  return out;
|};

let prebundle_source = (): string =>
  Str.global_replace(
    Str.regexp("^import .*$"),
    "",
    read_file(repo_path("src/web/www/prebundle.js")),
  );

let run_prebundle = scenario => {
  let full = splice(prebundle_harness, prebundle_source()) ++ scenario;
  let f =
    Js.Unsafe.new_obj(
      Js.Unsafe.eval_string("Function"),
      [|Js.Unsafe.inject(Js.string(full))|],
    );
  Js.Unsafe.fun_call(f, [||]);
};

let shortcuts_wait_for_the_modal = () => {
  let out = run_prebundle(shortcut_scenario);
  check(
    bool,
    "Ctrl+K filtered out under the modal",
    false,
    bool_field(out, "blockedFilter"),
  );
  check(
    int,
    "palette stays shut under the modal",
    0,
    Js.Unsafe.get(out, "blockedOpens"),
  );
  check(
    bool,
    "Ctrl+K let through once dismissed",
    true,
    bool_field(out, "freeFilter"),
  );
  check(
    int,
    "palette opens once dismissed",
    1,
    Js.Unsafe.get(out, "freeOpens"),
  );
};

let rule_palette = () =>
  run_prebundle(
    {|
    window.__hazelBrowserBlocked = false;
    Object.setPrototypeOf(NinjaKeys.prototype, {
      update() { this._selected = this.data.find(a => a.id === this.idToSelect); }
    });
    const palette = new NinjaKeys();
    palette.render = function(id) {
      this.idToSelect = id;
      this.update(new Map());
    };
    return palette;
  |},
  );

/* Only confirmation can edit the proof. Check the actual page update, even
   if the user has switched away from the derivation since opening it. */
let check_preview_redraw = (action: Web.Globals.Action.t) => {
  let page = Test_Undo.mk_model().current;
  let update =
    Web.Page.Update.update_global(
      ~globals=page.globals,
      ~import_log=_ => fail("unexpected import"),
      ~schedule_action=_ => fail("unexpected action"),
      action,
      page,
    );
  check(bool, "edit", false, update.is_edit);
  check(bool, "undo entry", false, update.historic);
  check(bool, "log entry", false, update.logged);
  check(bool, "recalculate", false, update.recalculate);
  check(string, "scroll", "Never", Web.Updated.show_scroll(update.scroll));
};

let with_rule_palette = (~on_redraw, f) => {
  let palette = rule_palette();
  let inject_global = (action: Web.Globals.Action.t) =>
    switch (action) {
    | Redraw => Ui_effect.of_sync_fun(on_redraw, action)
    /* Only Redraw is permitted here. Any other action, including a future
       one, would violate the preview’s redraw-only contract. */
    | _ => fail("preview should only request a page redraw")
    };
  let open_rules = rule_set =>
    Web.DerivationExerciseMode.NinjaKeys.open_command_palette(
      ~rule_set,
      ~pos=Trees(0, Value),
      ~inject=_ => fail("preview sent an editor action"),
      ~inject_global,
    );
  let render = (id): unit =>
    Js.Unsafe.meth_call(
      palette,
      "render",
      [|Js.Unsafe.inject(Js.string(id))|],
    );
  let close = (): unit => Js.Unsafe.meth_call(palette, "close", [||]);
  FakePage.with_props(
    FakePage.document(),
    [("getElementById", Js.Unsafe.inject(Js.wrap_callback(_ => palette)))],
    () =>
    f(open_rules, render, close)
  );
};

let all_rule_previews = () => {
  Language.(
    with_rule_palette(
      ~on_redraw=_ => (),
      (open_rules, render, _) =>
        List.iter(
          RuleImage.all_of_rule_set,
          ~f=rule_set => {
            open_rules(rule_set);
            List.iter(
              RuleImage.all,
              ~f=image => {
                let id = RuleImage.sexp_of_t(image) |> Sexplib.Sexp.to_string;
                render(id);
                check(
                  option(string),
                  RuleImage.show_rule_set(rule_set) ++ " " ++ id,
                  Option.map(
                    RuleImage.to_rule(rule_set, image),
                    ~f=Rule.show,
                  ),
                  Option.map(
                    Web.DerivationExerciseMode.NinjaKeys.active_rule(),
                    ~f=Rule.show,
                  ),
                );
              },
            );
          },
        ),
    )
  );
};

let quiet_preview = () => {
  let redraws = ref([]);
  with_rule_palette(
    ~on_redraw=action => redraws := [action, ...redraws^],
    (open_rules, render, _) => {
      open_rules(PropositionalLogic);
      render("Assumption");
      render("And_I");
    },
  );
  check(int, "two redraws", 2, List.length(redraws^));
  List.iter(redraws^, ~f=check_preview_redraw);
};

/* The label alone cannot distinguish the ALFA and RecursiveALFA versions
   of T_LetAnn. Only the latter has a type-validity premise. */
let preview_follows_selection = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let globals = Web.Globals.Model.init();
  let redraws = ref([]);
  let on_redraw = _ => {
    let view = Web.HoverRuleSpec.view(~globals) |> H.unsafe_convert_exn;
    let labels =
      H.select(view, ~selector=".deduction-label")
      |> List.map(~f=H.inner_text);
    let premises =
      H.select(view, ~selector=".deduction-prems > .drv-explainthis");
    redraws := [(labels, List.length(premises)), ...redraws^];
  };
  with_rule_palette(
    ~on_redraw,
    (open_rules, render, close) => {
      let expect = (name, id, labels, count) => {
        redraws := [];
        render(id);
        check(
          list(pair(list(string), int)),
          name,
          [(labels, count)],
          redraws^,
        );
      };
      open_rules(PropositionalLogic);
      expect("arrow to conjunction", "And_I", ["∧-I"], 2);
      expect("no matches", "", [], 0);
      expect("first result", "Assumption", ["Asm."], 0);
      open_rules(ALFA);
      expect("ALFA", "T_LetAnn", ["T-LetAnn"], 2);
      open_rules(RecursiveALFA);
      expect("RecursiveALFA", "T_LetAnn", ["T-LetAnn"], 3);
      open_rules(ALFA);
      expect("back to ALFA", "T_LetAnn", ["T-LetAnn"], 2);
      close();
      expect("closed with a selected action", "T_LetAnn", [], 0);
    },
  );
};

/* Runs [f] with the global [name] set to [value] (or absent), then restores
   it. */
let with_global =
    (name: string, value: option(Js.Unsafe.any), f: unit => 'a): 'a => {
  let global = Js.Unsafe.global;
  let had =
    Js.to_bool(
      Js.Unsafe.meth_call(
        global,
        "hasOwnProperty",
        [|Js.Unsafe.inject(Js.string(name))|],
      ),
    );
  let saved = Js.Unsafe.get(global, name);
  switch (value) {
  | Some(v) => Js.Unsafe.set(global, name, v)
  | None => Js.Unsafe.delete(global, name)
  };
  Exn.protect(~f, ~finally=() =>
    if (had) {
      Js.Unsafe.set(global, name, saved);
    } else {
      Js.Unsafe.delete(global, name);
    }
  );
};

/* JsUtil.when_browser_ready, the hand-over Main.re boots through, against
   each kind of window.__hazelWhenReady. */
let with_gate = with_global("__hazelWhenReady");

let ready_boots = (gate: option(Js.Unsafe.any)): int => {
  let boots = ref(0);
  with_gate(gate, () => Util.JsUtil.when_browser_ready(() => incr(boots)));
  boots^;
};

let gate_holds_boot_until_released = () => {
  let waiters: ref(list(Js.Unsafe.any)) = ref([]);
  let boots = ref(0);
  let gate =
    Js.Unsafe.inject(Js.wrap_callback(fn => waiters := [fn, ...waiters^]));
  with_gate(
    Some(gate),
    () => {
      Util.JsUtil.when_browser_ready(() => incr(boots));
      check(int, "waiting gate: boot held", 0, boots^);
      check(int, "waiting gate: boot queued", 1, List.length(waiters^));
      List.iter(~f=fn => ignore(Js.Unsafe.fun_call(fn, [||])), waiters^);
      check(int, "waiting gate: boot runs on release", 1, boots^);
    },
  );
};

let open_gate_boots_now = () =>
  check(
    int,
    "open gate: boots at once",
    1,
    ready_boots(
      Some(
        Js.Unsafe.inject(
          Js.wrap_callback(fn => ignore(Js.Unsafe.fun_call(fn, [||]))),
        ),
      ),
    ),
  );

let missing_gate_boots_now = () => {
  check(int, "no gate: boots at once", 1, ready_boots(None));
  check(
    int,
    "non-function gate: boots at once",
    1,
    ready_boots(Some(Js.Unsafe.inject(Js.string("not a function")))),
  );
};

/* A dismissal of different advice (an older minimum) must not hide the
   modal when the browser fails the current checks. */
let stale_dismissal_shows_modal = () =>
  check_modal(
    "outdated dismissal",
    run({
      ...modern,
      popover: false,
      dismissed: Some("1"),
    }),
  );

let tests = [
  (
    "BrowserCheck",
    [
      test_case("supported browser: boots now", `Quick, supported_boots_now),
      test_case("no :has(): modal", `Quick, missing_has_shows_modal),
      test_case("no color-mix(): modal", `Quick, missing_colors_shows_modal),
      test_case("no showPopover: modal", `Quick, missing_popover_shows_modal),
      test_case(
        "several missing: all listed",
        `Quick,
        several_missing_listed,
      ),
      test_case("check throws: modal", `Quick, throwing_check_shows_modal),
      test_case(
        "Try Hazel anyway removes and persists",
        `Quick,
        try_anyway_removes_and_is_remembered,
      ),
      test_case(
        "hazel.js after the click: boots now",
        `Quick,
        late_boot_after_click,
      ),
      test_case(
        "modal fails to build: boots anyway",
        `Quick,
        broken_modal_still_boots,
      ),
      test_case(
        "outdated dismissal: modal",
        `Quick,
        stale_dismissal_shows_modal,
      ),
      test_case(
        "prebundle.js: shortcuts wait for the modal",
        `Quick,
        shortcuts_wait_for_the_modal,
      ),
      test_case(
        "every preview agrees with rule resolution",
        `Quick,
        all_rule_previews,
      ),
      test_case(
        "rule preview follows the visible selection",
        `Quick,
        preview_follows_selection,
      ),
      test_case(
        "preview redraws leave the proof alone",
        `Quick,
        quiet_preview,
      ),
      test_case(
        "when_browser_ready: waiting gate",
        `Quick,
        gate_holds_boot_until_released,
      ),
      test_case("when_browser_ready: open gate", `Quick, open_gate_boots_now),
      test_case(
        "when_browser_ready: no gate",
        `Quick,
        missing_gate_boots_now,
      ),
    ],
  ),
];
