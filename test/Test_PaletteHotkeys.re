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
  /* Gives it these actions, each with its key */
  refresh: list((A.t, option(string))) => unit,
  /* How many records hotkeys-js holds */
  records: unit => int,
  /* The actions a key runs, each with the number of the refresh that gave it,
     and whether the browser was kept from the key */
  press: (~in_probe: bool=?, string) => (list(string), bool),
};

let mk_palette = (): palette => {
  let js = Test_BrowserCheck.run_prebundle(harness);
  let ran = ref([]);
  let call = (name, args) => Js.Unsafe.meth_call(js, name, args);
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
      call(
        "refresh",
        [|Web.NinjaKeys.data(~overrides, List.map(~f=item, actions))|],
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

/* Equivalent physical chords (e.g. [Meta2, Ctrl] vs [Meta, Alt] on PC) must
   canonicalize to the same key so conflict detection and rebinding agree. */
let reassigning_equivalent_physical_chord = () => {
  let saved = Util.Os.is_mac^;
  Exn.protect(
    ~finally=() => Util.Os.is_mac := saved,
    ~f=
      () => {
        Util.Os.is_mac := false;
        let statics_key = A.S.string_of_binding(Bound([Meta2, Ctrl], "x"));
        let fold_key = A.S.string_of_binding(Bound([Meta, Alt], "x"));
        check(
          option(string),
          "equivalent PC chords canonicalize identically",
          Some("ctrl+alt+x"),
          statics_key,
        );
        check(option(string), "same canonical chord", statics_key, fold_key);
        let overrides = [
          (A.label(A.Fold), fold_key),
          (A.label(A.Statics), statics_key),
        ];
        check(
          bool,
          "conflict reported for equivalent physical chord",
          true,
          !List.is_empty(A.conflicts(~overrides)),
        );
        let palette = mk_palette();
        palette.refresh([(A.Statics, statics_key)]);
        palette.refresh([(A.Fold, fold_key), (A.Statics, statics_key)]);
        check(
          pressed,
          "first explicit action wins on equivalent chord",
          (["Fold 2"], true),
          palette.press("ctrl+alt+x"),
        );
      },
  );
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
      test_case(
        "reassigning an equivalent physical chord hands ownership to the first row",
        `Quick,
        reassigning_equivalent_physical_chord,
      ),
    ],
  ),
];
