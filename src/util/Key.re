open Ppx_yojson_conv_lib.Yojson_conv;
open Js_of_ocaml;

[@deriving (show({ with_path: false }), yojson)]
type dir =
  | KeyUp
  | KeyDown;

[@deriving (show({ with_path: false }), yojson)]
type key =
  | D(string)
  | U(string);

[@deriving (show({ with_path: false }), yojson)]
type sys =
  | Mac
  | PC;

[@deriving (show({ with_path: false }), yojson)]
type held =
  | Down
  | Up;

[@deriving (show({ with_path: false }), yojson)]
type t = {
  key,
  code: string,
  sys,
  shift: held,
  meta: held,
  ctrl: held,
  alt: held,
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type modifier =
  | Meta
  | Ctrl
  | Shift
  | Alt;

let uncased = (name: string): string =>
  String.length(name) == 1 ? String.lowercase(name) : name;

let mods = (key: t): list(modifier) => {
  let held = (h: held, m: modifier) =>
    switch (h) {
    | Down => [m]
    | Up => []
    };
  let platform =
    switch (key.sys, key.ctrl) {
    | (Mac, ctrl) => held(key.meta, Meta) @ held(ctrl, Ctrl)
    | (PC, Down) => [Meta]
    | (PC, Up) => held(key.meta, Meta)
    };
  platform @ held(key.alt, Alt) @ held(key.shift, Shift);
};

let chord = (key: t): option((list(modifier), string)) =>
  switch (key) {
  | { key: U(_), _ }
  | { sys: PC, meta: Down, _ } => None
  | { key: D(name), _ } => Some((mods(key), uncased(name)))
  };

/* A browser that fills in a form can send a keydown that has no key. */
let get_key = evt =>
  Js.to_string(Js.Optdef.get(evt##.key, () => Js.string("Unidentified")));

let ctrl_held = evt => Js.to_bool(evt##.ctrlKey);
let shift_held = evt => Js.to_bool(evt##.shiftKey);
let alt_held = evt => Js.to_bool(evt##.altKey);
let meta_held = evt => Js.to_bool(evt##.metaKey);

let key_of = (dir: dir, evt): key => {
  let key = get_key(evt);
  switch (dir) {
  | KeyUp => U(key)
  | KeyDown => D(key)
  };
};

let to_held: bool => held = b => b ? Down : Up;

let get_code = evt =>
  Js.to_string(Js.Optdef.get(evt##.code, () => Js.string("")));

let mk = (dir, evt): t => {
  key: key_of(dir, evt),
  code: get_code(evt),
  sys: Os.is_mac^ ? Mac : PC,
  shift: to_held(shift_held(evt)),
  meta: to_held(meta_held(evt)),
  ctrl: to_held(ctrl_held(evt)),
  alt: to_held(alt_held(evt)),
};

/* Keyboard event handler for focusable components.
 * Adds tabindex(0) so the element can receive focus and key events. */
let handler = (~f: t => Virtual_dom.Vdom.Effect.t(unit)) =>
  Virtual_dom.Vdom.(
    Attr.many([
      Attr.on_keydown_js_of_ocaml(evt => f(mk(KeyDown, evt))),
      Attr.on_keyup_js_of_ocaml(evt => f(mk(KeyUp, evt))),
      Attr.tabindex(0),
    ])
  );

/* Keyboard event listener without tabindex.
 * For elements that catch bubbled key events (e.g. a page-level
 * container) but shouldn't themselves become focusable. */
let listener = (~f: t => Virtual_dom.Vdom.Effect.t(unit)) =>
  Virtual_dom.Vdom.(
    Attr.many([
      Attr.on_keydown_js_of_ocaml(evt => f(mk(KeyDown, evt))),
      Attr.on_keyup_js_of_ocaml(evt => f(mk(KeyUp, evt))),
    ])
  );
