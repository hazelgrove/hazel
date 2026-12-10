[@deriving (show({with_path: false}), yojson)]
type dir =
  | KeyUp
  | KeyDown;
[@deriving (show({with_path: false}), yojson)]
type key =
  | D(string)
  | U(string);
[@deriving (show({with_path: false}), yojson)]
type sys =
  | Mac
  | PC;
[@deriving (show({with_path: false}), yojson)]
type held =
  | Down
  | Up;
[@deriving (show({with_path: false}), yojson)]
type t = {
  key,
  code: string,
  sys,
  shift: held,
  meta: held,
  ctrl: held,
  alt: held,
};
let get_key:
  Js_of_ocaml.Js.t({
    ..
    key:
      Js_of_ocaml.Js.gen_prop({
        ..
        get:
          Js_of_ocaml.Js.Optdef.t(
            Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
          ),
      }),
  }) =>
  string;
let ctrl_held:
  Js_of_ocaml.Js.t({
    ..
    ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
  }) =>
  bool;
let shift_held:
  Js_of_ocaml.Js.t({
    ..
    shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
  }) =>
  bool;
let alt_held:
  Js_of_ocaml.Js.t({
    ..
    altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
  }) =>
  bool;
let meta_held:
  Js_of_ocaml.Js.t({
    ..
    metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
  }) =>
  bool;
let key_of:
  (
    dir,
    Js_of_ocaml.Js.t({
      ..
      key:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
    })
  ) =>
  key;
let to_held: bool => held;
let get_code:
  Js_of_ocaml.Js.t({
    ..
    code:
      Js_of_ocaml.Js.gen_prop({
        ..
        get:
          Js_of_ocaml.Js.Optdef.t(
            Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
          ),
      }),
  }) =>
  string;
let mk:
  (
    dir,
    Js_of_ocaml.Js.t({
      ..
      altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      code:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      key:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
    })
  ) =>
  t;
let handler:
  (~f: t => Virtual_dom.Vdom.Effect.t(unit)) => Virtual_dom.Vdom.Attr.t;
let listener:
  (~f: t => Virtual_dom.Vdom.Effect.t(unit)) => Virtual_dom.Vdom.Attr.t;
