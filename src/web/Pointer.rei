module Event: {
  type sys =
    | Mac
    | PC;
  type held =
    | Down
    | Up;
  type button =
    | Left
    | MiddleWheel
    | Right
    | Back
    | Forward
    | Unknown(int);
  type t = {
    sys,
    loc: Util.Point.t,
    current_target:
      Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)),
    button,
    buttons: int,
    shift: held,
    meta: held,
    ctrl: held,
    alt: held,
  };
  let button: Js_of_ocaml.Js.t('a) => button;
  let id_of: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.pointerEvent) => int;
  let mk:
    Js_of_ocaml.Js.t({
      ..
      altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      clientX: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.number_t }),
      clientY: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.number_t }),
      ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      currentTarget:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.opt(
              Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
            ),
        }),
      metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
      shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool) }),
    }) =>
    t;
};
module MkState:
  () =>
   {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type count = int;
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type button =
      | Up
      | Down;
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type state = {
      mutable button,
      mutable count: int,
      mutable loc: Util.Point.t,
      mutable has_left_down_loc: bool,
      mutable skip_count: bool,
    };
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type timer = option((state, state));
    let state: state;
    let delay_ms: float;
    let toggle: button => button;
    let count: unit => int;
    let is_button_down: unit => bool;
    let get_down_loc: unit => Util.Point.t;
    let has_left_down_loc: unit => bool;
    let note_move: Util.Point.t => unit;
    let is_init: unit => bool;
    let reset_gesture_locals: unit => unit;
    let reset: unit => unit;
    let count_reset_timer: int => unit;
    let pointerdown:
      (
        ~cell:
          Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)),
        ~active: bool,
        Util.Point.t
      ) =>
      unit;
    let pointerdown_no_count: Util.Point.t => unit;
    let pointerup: Util.Point.t => unit;
  };
