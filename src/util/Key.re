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
  base_name: option(string),
  sys,
  shift: held,
  meta: held,
  ctrl: held,
  alt: held,
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type modifier =
  | Meta
  | Meta2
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
    | (Mac, ctrl) => held(key.meta, Meta) @ held(ctrl, Meta2)
    | (PC, Down) => [Meta]
    | (PC, Up) => held(key.meta, Meta)
    };
  platform
  @ held(
      key.alt,
      switch (key.sys) {
      | Mac => Alt
      | PC => Meta2
      },
    )
  @ held(key.shift, Shift);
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

/* hotkeys-js matches keyCode. A physical position (code) can have a
   different name on another layout, e.g. Comma sends 190 on French
   Windows. Firefox has its own numbers for minus, equal and semicolon. */
let symbols = [
  ("Minus", [189, 173], "-"),
  ("Equal", [187, 61], "="),
  ("BracketLeft", [219], "["),
  ("BracketRight", [221], "]"),
  ("Backslash", [220], "\\"),
  ("Semicolon", [186, 59], ";"),
  ("Quote", [222], "'"),
  ("Backquote", [192], "`"),
  ("Comma", [188], ","),
  ("Period", [190], "."),
  ("Slash", [191], "/"),
  ("Space", [32], "space"),
];

let name_of_code = (~key_code, code: string): option(string) => {
  let symbol = matches =>
    List.find_map(symbols, ~f=((position, numbers, name)) =>
      matches(position, numbers) ? Some(name) : None
    );
  if (key_code >= 48 && key_code <= 57 || key_code >= 65 && key_code <= 90) {
    Some(String.of_char(Char.lowercase(Char.of_int_exn(key_code))));
  } else if (key_code != 0) {
    symbol((_, numbers) => List.mem(numbers, key_code, ~equal=Int.equal));
  } else if (String.length(code) == 4
             && String.is_prefix(code, ~prefix="Key")) {
    Some(String.lowercase(String.suffix(code, 1)));
  } else if (String.length(code) == 6
             && String.is_prefix(code, ~prefix="Digit")) {
    Some(String.suffix(code, 1));
  } else {
    symbol((position, _) => String.equal(code, position));
  };
};

/* Whether Ctrl and Alt are only how Windows reports AltGr. Like Shift, AltGr
 * chooses which character a key gives, and that is already in `key`. */
let is_alt_gr = evt =>
  ctrl_held(evt)
  && alt_held(evt)
  && Js.to_bool(evt##getModifierState(Js.string("AltGraph")));

let mk = (dir, evt): t => {
  let alt_gr = is_alt_gr(evt);
  {
    key: key_of(dir, evt),
    base_name: name_of_code(~key_code=evt##.keyCode, get_code(evt)),
    sys: Os.is_mac^ ? Mac : PC,
    shift: to_held(shift_held(evt)),
    meta: to_held(meta_held(evt)),
    ctrl: to_held(ctrl_held(evt) && !alt_gr),
    alt: to_held(alt_held(evt) && !alt_gr),
  };
};

let types_character = (key: t): bool =>
  switch (key) {
  | { key: D(char), ctrl: Up, meta: Up, alt, sys, _ } =>
    Unicode.length(char) == 1
    && (
      switch (alt, sys) {
      | (Up, Mac | PC)
      | (Down, Mac) => true
      | (Down, PC) => false
      }
    )
  | { key: D(_) | U(_), _ } => false
  };

/* Keyboard event listener without tabindex.
 * For elements that catch bubbled key events (e.g. a page-level
 * container) but shouldn't themselves become focusable. */
let listener_except =
    (
      ~ignore: Js.t(Dom_html.keyboardEvent) => bool,
      ~f: t => Virtual_dom.Vdom.Effect.t(unit),
    ) => {
  open Virtual_dom.Vdom;
  let on = (dir, evt) => ignore(evt) ? Effect.Ignore : f(mk(dir, evt));
  Attr.many([
    Attr.on_keydown_js_of_ocaml(on(KeyDown)),
    Attr.on_keyup_js_of_ocaml(on(KeyUp)),
  ]);
};

let listener = listener_except(~ignore=_ => false);
