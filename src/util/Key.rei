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
    })
  ) =>
  t;
/* A key handler for a focusable element; adds tabindex(0). */
let handler:
  (~f: t => Virtual_dom.Vdom.Effect.t(unit)) => Virtual_dom.Vdom.Attr.t;
/* A key listener without tabindex, for an element that catches bubbled
   key events but should not itself take focus. */
let listener:
  (~f: t => Virtual_dom.Vdom.Effect.t(unit)) => Virtual_dom.Vdom.Attr.t;
