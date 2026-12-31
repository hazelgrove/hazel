/* Keyboard events, decoded from the DOM: which key, its direction, and the
   modifiers held. */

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
/* A modifier as shortcuts name it. `Meta` is the platform's: Cmd on a Mac,
   Ctrl elsewhere. `Ctrl` is the Control key of a Mac. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type modifier =
  | Meta
  | Ctrl
  | Shift
  | Alt;
/* The modifiers held, in the order Meta, Ctrl, Alt, Shift. The Windows key
   counts as Meta. */
let mods: t => list(modifier);
/* The key that goes down and exactly the modifiers held, to match on:

     | Some(([], "Escape")) => ...
     | Some(([Meta, Shift], "z")) => ...

   The modifiers are in the order of `mods`: a pattern in another order matches
   nothing. A letter is in lower case, whatever Shift and Caps Lock make of it.
   A character that some keyboards have on Shift ("/" on a German one) needs a
   pattern for either. None if the key goes up, or if the Windows key is held,
   which no shortcut names.

   The name of a key is the browser's string, not a variant, so a match on a
   chord cannot list them all: it ends in `| _`, for the keys that the handler
   does not take. */
let chord: t => option((list(modifier), string));
let browser_history: t => bool;
/* The name of a key, with a letter in lower case. */
let uncased: string => string;
let ctrl_held:
  Js_of_ocaml.Js.t({
    ..
    ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
  }) =>
  bool;
let shift_held:
  Js_of_ocaml.Js.t({
    ..
    shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
  }) =>
  bool;
let alt_held:
  Js_of_ocaml.Js.t({
    ..
    altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
  }) =>
  bool;
let meta_held:
  Js_of_ocaml.Js.t({
    ..
    metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
  }) =>
  bool;
/* AltGr is not a modifier here: it chooses a character, as Shift does, so a
   key pressed with it has `ctrl` and `alt` up even where the browser reports
   AltGr as Ctrl+Alt (Windows). */
let mk:
  (
    dir,
    Js_of_ocaml.Js.t({
      ..
      altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      code:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      key:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      getModifierState:
        Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string) =>
        Js_of_ocaml.Js.meth(Js_of_ocaml.Js.t(bool)),
    })
  ) =>
  t;
/* Physical key name from KeyboardEvent.code (e.g. "KeyF" -> Some("f"),
   "Space" -> Some("space")), used when Option on macOS replaces
   KeyboardEvent.key with a composed character or "Dead". */
let name_of_code: string => option(string);
/* Whether a key press types a character: Option may be held on a Mac, where it
   is for typing, but not Alt elsewhere. */
let types_character: t => bool;
/* A key listener without tabindex, for an element that catches bubbled
   key events but should not itself take focus. */
let listener:
  (~f: t => Virtual_dom.Vdom.Effect.t(unit)) => Virtual_dom.Vdom.Attr.t;
/* The same, but events that `ignore` holds of pass it by. */
let listener_except:
  (
    ~ignore: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.keyboardEvent) => bool,
    ~f: t => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Attr.t;
