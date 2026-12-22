open Alcotest;
module Js = Js_of_ocaml.Js;

/* The palette's hotkeys, as prebundle.js binds them. It runs here on a
   ninja-keys and a hotkeys-js cut down to what matters: a palette is refreshed
   by setting its data, and unbinding leaves an empty record behind. */
let harness =
  {|
  var records = [];
  var hotkeys = function (key, method) {
    if (key) records.push({ key: key, method: method });
  };
  hotkeys.unbind = function (key, method) {
    records = records.map(function (r) {
      return r.key === key && r.method === method ? {} : r;
    });
  };
  var Algebrite = {};
  var window = {};
  var document = { addEventListener: function () {} };
  function Lit() {}
  Lit.prototype.update = function () {};
  function NinjaKeys() {}
  NinjaKeys.prototype = Object.create(Lit.prototype);
  NinjaKeys.prototype.open = function () {};
  NinjaKeys.prototype.close = function () {};
  NinjaKeys.prototype._flattern = function (data) { return data; };
  |}
  ++ Test_BrowserCheck.marker
  ++ {|
  var palette = new NinjaKeys();
  return {
    refresh: function (data) {
      palette.data = data;
      palette.update(new Map([["data", undefined]]));
    },
    records: function () { return records.length; },
    press: function (key, target) {
      var kept = false;
      var event = {
        target: target,
        preventDefault: function () { kept = true; },
      };
      records.forEach(function (r) { if (r.key === key) r.method(event); });
      return kept;
    },
  };
|};

type event = Js.t(Js_of_ocaml.Dom_html.keyboardEvent);

/* An element with the focus, as JsUtil.from_probe sees it */
let target = (~in_probe: bool): Js.Unsafe.any => {
  let closest = selector =>
    in_probe
    && String.equal(Js.to_string(selector), ".live-offside[tabindex]")
      ? Js.some(Js.Unsafe.obj([||])) : Js.null;
  Js.Unsafe.obj([|
    ("closest", Js.Unsafe.inject(Js.wrap_callback(closest))),
  |]);
};

type palette = {
  /* Gives it actions, each a name and a key */
  refresh:
    (~accepts: (string, event) => bool=?, list((string, option(string)))) =>
    unit,
  /* How many records hotkeys-js holds */
  records: unit => int,
  /* The actions a key runs, and whether the browser was kept from it */
  press: (~in_probe: bool=?, string) => (list(string), bool),
};

let mk_palette = (): palette => {
  let js = Test_BrowserCheck.run_prebundle(harness);
  let ran = ref([]);
  let call = (name, args) => Js.Unsafe.meth_call(js, name, args);
  let item = (~refresh, ~accepts, (name, hotkey)) =>
    Js.Unsafe.obj([|
      (
        "hotkey",
        Js.Unsafe.inject(
          Js.Optdef.option(Option.map(~f=Js.string, hotkey)),
        ),
      ),
      (
        "accepts",
        Js.Unsafe.inject(
          Js.wrap_callback(evt => Js.bool(accepts(name, evt))),
        ),
      ),
      (
        "handler",
        Js.Unsafe.inject(
          Js.wrap_callback(_ =>
            ran := ran^ @ [name ++ " " ++ Int.to_string(refresh)]
          ),
        ),
      ),
    |]);
  let refreshes = ref(0);
  {
    refresh: (~accepts=(_, _) => true, actions) => {
      incr(refreshes);
      let items = List.map(~f=item(~refresh=refreshes^, ~accepts), actions);
      call(
        "refresh",
        [|Js.Unsafe.inject(Js.array(Array.of_list(items)))|],
      );
    },
    records: () => call("records", [||]),
    press: (~in_probe=false, key) => {
      ran := [];
      let kept =
        Js.to_bool(
          call(
            "press",
            [|Js.Unsafe.inject(Js.string(key)), target(~in_probe)|],
          ),
        );
      (ran^, kept);
    },
  };
};

let pressed = pair(list(string), bool);

let refreshes_bind_nothing_new = () => {
  let palette = mk_palette();
  let actions = [
    ("Tidy", Some("ctrl+s")),
    ("Reformat", Some("ctrl+shift+s")),
    ("Export", None),
  ];
  for (_ in 1 to 100) {
    palette.refresh(actions);
  };
  check(int, "one record for each key", 2, palette.records());
  check(
    pressed,
    "a key runs its action once, as it was given last",
    (["Tidy 100"], true),
    palette.press("ctrl+s"),
  );
};

let rebinding_moves_the_key = () => {
  let palette = mk_palette();
  let on = key => palette.refresh([("Tidy", key)]);
  /* Each key is bound once, however often the action goes back and forth */
  for (_ in 1 to 50) {
    on(Some("ctrl+s"));
    on(Some("ctrl+j"));
  };
  check(int, "one record for each key", 2, palette.records());
  check(pressed, "new key", (["Tidy 100"], true), palette.press("ctrl+j"));
  check(
    pressed,
    "the old key is the browser's",
    ([], false),
    palette.press("ctrl+s"),
  );
  on(None);
  check(pressed, "no key", ([], false), palette.press("ctrl+j"));
};

let tests = [
  (
    "PaletteHotkeys",
    [
      test_case(
        "refreshing the palette binds nothing new",
        `Quick,
        refreshes_bind_nothing_new,
      ),
      test_case(
        "rebinding an action moves its key",
        `Quick,
        rebinding_moves_the_key,
      ),
    ],
  ),
];
