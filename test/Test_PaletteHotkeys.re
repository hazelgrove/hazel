open Alcotest;
module A = Web.ShortcutAction;
module Js = Js_of_ocaml.Js;

/* The palette's hotkeys, as prebundle.js binds them for the items NinjaKeys
   makes. It runs here on a ninja-keys and a hotkeys-js cut down to what
   matters: a palette is refreshed by setting its data, and unbinding leaves an
   empty record behind. */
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

/* An element with the focus, as JsUtil.from_probe sees it */
let target_with_id = (~in_probe: bool, id): Js.Unsafe.any => {
  let get_attribute = name =>
    String.equal(Js.to_string(name), "data-probe-id")
      ? Js.Opt.option(
          Option.map(id, ~f=id => Js.string(Util.Id.to_string(id))),
        )
      : Js.null;
  let sample =
    Js.Unsafe.obj([|
      ("getAttribute", Js.Unsafe.inject(Js.wrap_callback(get_attribute))),
    |]);
  let closest = selector =>
    in_probe
    && String.equal(Js.to_string(selector), ".live-offside[tabindex]")
      ? Js.some(sample) : Js.null;
  Js.Unsafe.obj([|
    ("closest", Js.Unsafe.inject(Js.wrap_callback(closest))),
  |]);
};

let target = (~in_probe) => target_with_id(~in_probe, None);

let load = () => Test_BrowserCheck.run_prebundle(harness);
let set_data = (js, data): unit =>
  Js.Unsafe.meth_call(js, "refresh", [|data|]);
let send = (js, key, target) =>
  Js.to_bool(
    Js.Unsafe.meth_call(
      js,
      "press",
      [|Js.Unsafe.inject(Js.string(key)), target|],
    ),
  );

type palette = {
  /* Gives it these actions, each with its key */
  refresh: list((A.t, option(string))) => unit,
  /* How many records hotkeys-js holds */
  records: unit => int,
  /* The actions a key runs, each with the number of the refresh that gave it,
     and whether the browser was kept from the key */
  press: (~in_probe: bool=?, string) => (list(string), bool),
};

let mk_palette = (): palette => {
  let js = load();
  let ran = ref([]);
  let refreshes = ref(0);
  {
    refresh: actions => {
      incr(refreshes);
      let refresh = Int.to_string(refreshes^);
      let item = ((a, _)) =>
        Web.ContextualAction.of_shortcut(
          ~action=
            Ui_effect.of_sync_fun(
              () => ran := ran^ @ [A.label(a) ++ " " ++ refresh],
              (),
            ),
          a,
        );
      let overrides =
        List.map(~f=((a, key)) => (A.label(a), key), actions);
      set_data(
        js,
        Web.NinjaKeys.data(~overrides, List.map(~f=item, actions)),
      );
    },
    records: () => Js.Unsafe.meth_call(js, "records", [||]),
    press: (~in_probe=false, key) => {
      ran := [];
      let kept = send(js, key, target(~in_probe));
      (ran^, kept);
    },
  };
};

let pressed = pair(list(string), bool);

let refreshes_bind_nothing_new = () => {
  let palette = mk_palette();
  let actions = [
    (A.Probe, Some("ctrl+s")),
    (AutoProbe, Some("ctrl+shift+s")),
    (ExportForInit, None),
  ];
  for (_ in 1 to 100) {
    palette.refresh(actions);
  };
  check(int, "one record for each key", 2, palette.records());
  check(
    pressed,
    "a key runs its action once, as it was given last",
    (["Probe 100"], true),
    palette.press("ctrl+s"),
  );
};

let rebinding_moves_the_key = () => {
  let palette = mk_palette();
  let on = key => palette.refresh([(A.Probe, key)]);
  /* Each key is bound once, however often the action goes back and forth */
  for (_ in 1 to 50) {
    on(Some("ctrl+s"));
    on(Some("ctrl+j"));
  };
  check(int, "one record for each key", 2, palette.records());
  check(
    pressed,
    "new key",
    (["Probe 100"], true),
    palette.press("ctrl+j"),
  );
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
