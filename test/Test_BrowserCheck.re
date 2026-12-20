open Alcotest;
module Js = Js_of_ocaml.Js;

/* index.html carries an inline script that feature-detects the browser and
   covers the page with a crash-screen-style modal when :has(), color-mix()
   or showPopover is missing (issue 2773). It is plain JS in a page, so run
   the real script text against stubbed browser globals and look at what it
   would show. */

let index_rel = "src/web/www/index.html";

let index_path = () =>
  switch (
    List.find(
      ~f=Stdlib.Sys.file_exists,
      List.map(
        ~f=p => p ++ index_rel,
        ["", "../", "../../", "../../../", "../../../../"],
      ),
    )
  ) {
  | Some(p) => p
  | None => failwith("cannot find " ++ index_rel)
  };

let read_file = (path: string): string => {
  let ic = Stdlib.open_in_bin(path);
  let n = Stdlib.in_channel_length(ic);
  let s = Stdlib.really_input_string(ic, n);
  Stdlib.close_in(ic);
  s;
};

let script_source = (): string => {
  let html = read_file(index_path());
  let open_tag = "<script id=\"browser-check\">";
  let start = Str.search_forward(Str.regexp_string(open_tag), html, 0);
  let body_start = start + String.length(open_tag);
  let stop =
    Str.search_forward(Str.regexp_string("</script>"), html, body_start);
  String.sub(html, ~pos=body_start, ~len=stop - body_start);
};

/* A stubbed browser: which features it has, and what localStorage holds
   under the dismissal key. [css: false] leaves the CSS global undefined, so
   the checks that use it throw. */
type browser = {
  has: bool,
  colors: bool,
  popover: bool,
  css: bool,
  dismissed: option(string),
};

let modern = {
  has: true,
  colors: true,
  popover: true,
  css: true,
  dismissed: None,
};

/* What the script did: modals shown, window key listeners installed (and
   whether all are capturing), all text in the first modal, whether it is a
   labelled alertdialog showing the crash-screen picture, whether its
   injected CSS avoids the gated features, whether its button had focus,
   whether key events were stopped and outside focus redirected before
   clicking "Try Hazel anyway" but not after, how many key listeners that
   click left behind, whether it removed the modal and its style, and the
   dismissal key afterwards. */
type outcome = {
  shown: int,
  listening: int,
  capturing: bool,
  text: option(string),
  dialog: bool,
  plain_css: bool,
  focused: bool,
  keys_blocked: bool,
  keys_freed: bool,
  focus_trapped: bool,
  focus_freed: bool,
  left_listening: int,
  removed: bool,
  stored: option(string),
};

let key = "HAZEL_BROWSER_WARNING_DISMISSED";

/* Stub environment, as JS so the script sees ordinary objects. An unstubbed
   CSS.supports query throws, so a new check fails the supported-browser test
   until it is stubbed here. */
let marker = "/*SCRIPT*/";

let harness =
  {|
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
  var windowListeners = {};
  var window = {
    addEventListener: on(windowListeners),
    removeEventListener: off(windowListeners),
  };
  var documentListeners = {};
  function node(tag) {
    var listeners = {};
    var el = {
      tagName: tag, className: "", id: "", textContent: "",
      attrs: {}, children: [], listeners: listeners, parentNode: null,
      setAttribute: function (k, v) { el.attrs[k] = String(v); },
      addEventListener: on(listeners),
      appendChild: function (c) { el.children.push(c); c.parentNode = el; },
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
    return el;
  }
  var document = {
    addEventListener: on(documentListeners),
    removeEventListener: off(documentListeners),
    createElement: node,
    head: node("head"),
    body: node("body"),
    activeElement: null,
  };
  |}
  ++ marker
  ++ {|
  function all(el) {
    return [el].concat.apply([el], el.children.map(all));
  }
  function find(el, tag) {
    return all(el).filter(function (d) { return d.tagName === tag; })[0];
  }
  function fire(table, type, ev) {
    (table[type] || []).forEach(function (l) { l.f(ev); });
  }
  var keyTypes = ["keydown", "keypress", "keyup"];
  function keyStopped(type) {
    var stopped = false;
    fire(windowListeners, type,
      { stopPropagation: function () { stopped = true; } });
    return stopped;
  }
  function keyListeners() {
    return [].concat.apply([], keyTypes.map(function (type) {
      return windowListeners[type] || [];
    }));
  }
  /* Moves focus to an element outside the modal, then reports where it
     ends up once the focusin listeners have run. */
  function focusOutside() {
    var outside = node("input");
    outside.focus();
    fire(documentListeners, "focusin", { target: outside });
    return { outside: outside, active: document.activeElement };
  }
  fire(documentListeners, "DOMContentLoaded");
  var overlay = document.body.children[0];
  var style = document.head.children[0];
  var out = {
    shown: document.body.children.length,
    listening: keyListeners().length,
    capturing: keyListeners().every(function (l) { return l.capture; }),
    text: null, dialog: false, plainCss: false, focused: false,
    keysBlocked: false, keysFreed: false, focusTrapped: false,
    focusFreed: false, leftListening: 0, removed: false,
  };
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
    out.keysBlocked = keyTypes.every(keyStopped);
    out.focusTrapped = !!button && focusOutside().active === button;
    if (button) {
      fire(button.listeners, "click");
      out.removed = document.body.children.length === 0
        && document.head.children.length === 0;
    }
    out.keysFreed = !keyTypes.some(keyStopped);
    var after = focusOutside();
    out.focusFreed = after.active === after.outside;
    out.leftListening = keyListeners().length;
  }
  out.stored = key in store ? store[key] : null;
  return out;
|};

let opt_string = (v): option(string) =>
  Js.Opt.to_option(v) |> Option.map(~f=Js.to_string);

let bool_field = (o, name: string): bool =>
  Js.to_bool(Js.Unsafe.get(o, name));

/* Runs the real script in [browser], then clicks "Try Hazel anyway" if a
   modal shows. */
let run = (browser: browser): outcome => {
  let full =
    switch (String.substr_index(harness, ~pattern=marker)) {
    | Some(i) =>
      String.sub(harness, ~pos=0, ~len=i)
      ++ script_source()
      ++ String.drop_prefix(harness, i + String.length(marker))
    | None => failwith("harness marker missing")
    };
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
    |]);
  let out =
    Js.Unsafe.fun_call(
      f,
      [|Js.Unsafe.inject(env), Js.Unsafe.inject(Js.string(key))|],
    );
  {
    shown: Js.Unsafe.get(out, "shown"),
    listening: Js.Unsafe.get(out, "listening"),
    capturing: bool_field(out, "capturing"),
    text: opt_string(Js.Unsafe.get(out, "text")),
    dialog: bool_field(out, "dialog"),
    plain_css: bool_field(out, "plainCss"),
    focused: bool_field(out, "focused"),
    keys_blocked: bool_field(out, "keysBlocked"),
    keys_freed: bool_field(out, "keysFreed"),
    focus_trapped: bool_field(out, "focusTrapped"),
    focus_freed: bool_field(out, "focusFreed"),
    left_listening: Js.Unsafe.get(out, "leftListening"),
    removed: bool_field(out, "removed"),
    stored: opt_string(Js.Unsafe.get(out, "stored")),
  };
};

let mentions = (out: outcome, s: string): bool =>
  switch (out.text) {
  | Some(t) => String.is_substring(t, ~substring=s)
  | None => false
  };

/* The checks every shown modal must pass: one modal, an accessible dialog
   with the crash-screen picture, CSS that works without the missing
   features, focus on the button and kept in the modal, keys held back from
   the app by capturing listeners, and the required browsers named. */
let check_modal = (what: string, out: outcome): unit => {
  check(int, what ++ ": one modal", 1, out.shown);
  check(bool, what ++ ": alertdialog labelled by heading", true, out.dialog);
  check(bool, what ++ ": CSS avoids gated features", true, out.plain_css);
  check(bool, what ++ ": button focused", true, out.focused);
  check(bool, what ++ ": keys held from the app", true, out.keys_blocked);
  check(int, what ++ ": one listener per key event", 3, out.listening);
  check(bool, what ++ ": key listeners capture", true, out.capturing);
  check(bool, what ++ ": focus kept in the modal", true, out.focus_trapped);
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

let supported_shows_nothing = () => {
  let out = run(modern);
  check(int, "no modal on a supported browser", 0, out.shown);
  check(int, "no key listeners on a supported browser", 0, out.listening);
};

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
  check(bool, "Try Hazel anyway frees the keys", true, first.keys_freed);
  check(
    int,
    "Try Hazel anyway removes the key listeners",
    0,
    first.left_listening,
  );
  check(bool, "Try Hazel anyway frees focus", true, first.focus_freed);
  check(
    bool,
    "Try Hazel anyway writes localStorage",
    true,
    Option.is_some(first.stored),
  );
  let again =
    run({
      ...modern,
      popover: false,
      dismissed: first.stored,
    });
  check(int, "no modal once dismissed", 0, again.shown);
  check(int, "no key listeners once dismissed", 0, again.listening);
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
      test_case("supported browser: silent", `Quick, supported_shows_nothing),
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
        "outdated dismissal: modal",
        `Quick,
        stale_dismissal_shows_modal,
      ),
    ],
  ),
];
