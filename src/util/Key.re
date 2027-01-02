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

/* Leave these keys to the active shortcuts even inside a probe. The page
   also consumes the browser action when there is nowhere to go. */
let browser_history = (key: t) =>
  switch (key.sys, key.alt) {
  | (PC, Down) =>
    switch (chord(key)) {
    | Some(([Alt], "ArrowLeft" | "ArrowRight")) => true
    | Some(_)
    | None => false
    }
  | (PC, Up)
  | (Mac, Up | Down) => false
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

/* Physical key name from KeyboardEvent.code when Option on macOS transforms
 * KeyboardEvent.key into a composed character or "Dead" (e.g. Option+F reports
 * key="ƒ" and code="KeyF"). Shared by KeybindingProj (recording) and
 * Keyboard (matching configured Option shortcuts) so they agree. */
let name_of_code = (code: string): option(string) =>
  if (String.length(code) == 4 && String.is_prefix(code, ~prefix="Key")) {
    Some(String.lowercase(String.suffix(code, 1)));
  } else if (String.length(code) == 6
             && String.is_prefix(code, ~prefix="Digit")) {
    Some(String.suffix(code, 1));
  } else {
    switch (code) {
    | "Minus" => Some("-")
    | "Equal" => Some("=")
    | "BracketLeft" => Some("[")
    | "BracketRight" => Some("]")
    | "Backslash" => Some("\\")
    | "Semicolon" => Some(";")
    | "Quote" => Some("'")
    | "Backquote" => Some("`")
    | "Comma" => Some(",")
    | "Period" => Some(".")
    | "Slash" => Some("/")
    | "Space" => Some("space")
    | _ => None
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
    code: get_code(evt),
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
