open Alcotest;
module Js = Js_of_ocaml.Js;

/* index.html carries an inline script that feature-detects the browser and
   shows a dismissible banner when :has(), color-mix() or showPopover is
   missing (issue 2773). It is plain JS in a page, so run the real script text against stubbed
   browser globals and look at what it would show. */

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

/* What the script did: banners shown, the first one's text, whether clicking
   its Dismiss button removed it, and the dismissal key afterwards. */
type outcome = {
  shown: int,
  text: option(string),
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
  var shown = [];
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
  var listeners = [];
  var document = {
    addEventListener: function (_, f) { listeners.push(f); },
    createElement: function (tag) {
      var el = {
        tag: tag, style: {}, children: [],
        setAttribute: function () {},
        addEventListener: function (_, f) { el.click = f; },
        appendChild: function (c) { el.children.push(c); },
        remove: function () { el.removed = true; },
      };
      return el;
    },
    body: { appendChild: function (b) { shown.push(b); } },
  };
  |}
  ++ marker
  ++ {|
  listeners.forEach(function (f) { f(); });
  var banner = shown[0];
  var out = { shown: shown.length, text: null, removed: false };
  if (banner) {
    out.text = banner.children[0].textContent;
    banner.children[1].click();
    out.removed = !!banner.removed;
  }
  out.stored = key in store ? store[key] : null;
  return out;
|};

let opt_string = (v): option(string) =>
  Js.Opt.to_option(v) |> Option.map(~f=Js.to_string);

/* Runs the real script in [browser], then clicks Dismiss if a banner shows. */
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
    text: opt_string(Js.Unsafe.get(out, "text")),
    removed: Js.to_bool(Js.Unsafe.get(out, "removed")),
    stored: opt_string(Js.Unsafe.get(out, "stored")),
  };
};

/* How many banners the script shows in [browser]. */
let banners = (browser: browser): int => run(browser).shown;

let supported_shows_nothing = () =>
  check(int, "no banner on a supported browser", 0, banners(modern));

let missing_has_shows_banner = () => {
  let out =
    run({
      ...modern,
      has: false,
    });
  check(int, "banner without :has()", 1, out.shown);
  check(
    bool,
    "banner names the required browsers",
    true,
    switch (out.text) {
    | Some(t) => Str.string_match(Str.regexp(".*Safari 17.*"), t, 0)
    | None => false
    },
  );
};

let missing_colors_shows_banner = () =>
  check(
    int,
    "banner without color-mix()",
    1,
    banners({
      ...modern,
      colors: false,
    }),
  );

let missing_popover_shows_banner = () =>
  check(
    int,
    "banner without showPopover",
    1,
    banners({
      ...modern,
      popover: false,
    }),
  );

let throwing_check_shows_banner = () =>
  check(
    int,
    "a check that throws (no CSS global) counts as missing",
    1,
    banners({
      ...modern,
      css: false,
    }),
  );

let dismiss_removes_and_is_remembered = () => {
  let first =
    run({
      ...modern,
      popover: false,
    });
  check(bool, "clicking dismiss removes the banner", true, first.removed);
  check(
    bool,
    "clicking dismiss writes localStorage",
    true,
    Option.is_some(first.stored),
  );
  let again =
    run({
      ...modern,
      popover: false,
      dismissed: first.stored,
    });
  check(int, "no banner once dismissed", 0, again.shown);
};

/* A dismissal of different advice (an older minimum) must not hide the
   banner when the browser fails the current checks. */
let stale_dismissal_shows_banner = () =>
  check(
    int,
    "banner despite an outdated dismissal",
    1,
    banners({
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
      test_case("no :has(): banner", `Quick, missing_has_shows_banner),
      test_case(
        "no color-mix(): banner",
        `Quick,
        missing_colors_shows_banner,
      ),
      test_case(
        "no showPopover: banner",
        `Quick,
        missing_popover_shows_banner,
      ),
      test_case("check throws: banner", `Quick, throwing_check_shows_banner),
      test_case(
        "dismiss removes and persists",
        `Quick,
        dismiss_removes_and_is_remembered,
      ),
      test_case(
        "outdated dismissal: banner",
        `Quick,
        stale_dismissal_shows_banner,
      ),
    ],
  ),
];
