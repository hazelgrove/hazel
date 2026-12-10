module Js: {
  type keyframe = (string, string);
  type options = {
    duration: int,
    easing: string,
  };
  type animation = {
    options,
    keyframes: list(keyframe),
  };
  type box = {
    top: float,
    left: float,
    height: float,
    width: float,
  };
  let box_of: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => box;
  let client_height: unit => float;
  let inner_height: unit => float;
  let check_visible: (Core.Float.t, Core.Float.t, box) => bool;
  let keyframes_unsafe:
    list(keyframe) => Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_array('a));
  let options_unsafe:
    options => Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_array('a));
  let animate_unsafe:
    (
      list(keyframe),
      options,
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)
    ) =>
    'a;
  let animate:
    (animation, Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => unit;
};
type change =
  | New(Js.box)
  | Existing(Js.box, Js.box);
type transition = {
  id: string,
  animate: change => Js.animation,
};
type transition_internal = {
  id: string,
  animate: change => Js.animation,
  box: option(Js.box),
};
let tracked_elems: ref(list(transition_internal));
let animate_elem:
  (
    (
      transition_internal,
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
      option(Js.box),
    )
  ) =>
  unit;
let filter_visible_elements:
  list(transition_internal) =>
  list(
    (
      transition_internal,
      Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
      option(Js.box),
    ),
  );
let go: unit => unit;
let last_caret_glide: ref(float);
let caret_glide_available: unit => bool;
let request: list(transition) => unit;
module Keyframes: {
  let transform_translate: (float, float) => Js.keyframe;
  let translate: (Js.box, Js.box) => list(Js.keyframe);
  let transform_scale_uniform: float => Js.keyframe;
  let scale_from_zero: list(Js.keyframe);
};
let easeOutExpo: string;
module Actions: {
  let move: string => transition;
};
