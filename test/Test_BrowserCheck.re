open Alcotest;
module Js = Js_of_ocaml.Js;

/* index.html carries an inline script that feature-detects the browser and
   shows a dismissible banner when :has() or showPopover is missing (issue
   2773). It is plain JS in a page, so run the real script text against stubbed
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

/* Stub environment, as JS so the script sees ordinary objects. Returns the
   banner texts shown, and the localStorage contents afterwards. */
let marker = "/*SCRIPT*/";

let harness =
  {|
  var shown = [];
  var store = Object.assign({}, initial);
  var localStorage = {
    getItem: function (k) { return k in store ? store[k] : null; },
    setItem: function (k, v) { store[k] = v; },
  };
  var CSS = { supports: function () { return has; } };
  var HTMLElement = { prototype: popover ? { showPopover: function () {} } : {} };
  var listeners = [];
  var buttons = [];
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
  var out = { shown: shown.length };
  if (banner) {
    out.text = banner.children[0].textContent;
    banner.children[1].click();
    out.removed = !!banner.removed;
  }
  out.stored = store;
  return out;
|};

/* Runs the script; returns (banners shown, text, dismissal stored). */
let run = (~has: bool, ~popover: bool, ~dismissed: bool) => {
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
        Js.Unsafe.inject(Js.string("initial")),
        Js.Unsafe.inject(Js.string("has")),
        Js.Unsafe.inject(Js.string("popover")),
        Js.Unsafe.inject(Js.string(full)),
      |],
    );
  let initial =
    Js.Unsafe.eval_string(
      dismissed ? "({HAZEL_BROWSER_WARNING_DISMISSED: '1'})" : "({})",
    );
  let out =
    Js.Unsafe.fun_call(
      f,
      [|
        initial,
        Js.Unsafe.inject(Js.bool(has)),
        Js.Unsafe.inject(Js.bool(popover)),
      |],
    );
  let shown: int = Js.Unsafe.get(out, "shown");
  let stored = {
    let v =
      Js.Unsafe.get(
        Js.Unsafe.get(out, "stored"),
        "HAZEL_BROWSER_WARNING_DISMISSED",
      );
    Js.Optdef.test(v);
  };
  let text =
    shown > 0 ? Some(Js.to_string(Js.Unsafe.get(out, "text"))) : None;
  (shown, text, stored);
};

let supported_shows_nothing = () => {
  let (shown, _, _) = run(~has=true, ~popover=true, ~dismissed=false);
  check(int, "no banner on a supported browser", 0, shown);
};

let missing_has_shows_banner = () => {
  let (shown, text, _) = run(~has=false, ~popover=true, ~dismissed=false);
  check(int, "banner without :has()", 1, shown);
  check(
    bool,
    "banner names the required browsers",
    true,
    switch (text) {
    | Some(t) => Str.string_match(Str.regexp(".*Safari 17.*"), t, 0)
    | None => false
    },
  );
};

let missing_popover_shows_banner = () => {
  let (shown, _, _) = run(~has=true, ~popover=false, ~dismissed=false);
  check(int, "banner without showPopover", 1, shown);
};

let dismissal_is_remembered = () => {
  let (_, _, stored) = run(~has=false, ~popover=false, ~dismissed=false);
  check(bool, "clicking dismiss writes localStorage", true, stored);
  let (shown, _, _) = run(~has=false, ~popover=false, ~dismissed=true);
  check(int, "no banner once dismissed", 0, shown);
};

let tests = [
  (
    "BrowserCheck",
    [
      test_case("supported browser: silent", `Quick, supported_shows_nothing),
      test_case("no :has(): banner", `Quick, missing_has_shows_banner),
      test_case(
        "no showPopover: banner",
        `Quick,
        missing_popover_shows_banner,
      ),
      test_case("dismissal persists", `Quick, dismissal_is_remembered),
    ],
  ),
];
