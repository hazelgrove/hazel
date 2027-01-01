open Util;
open Js_of_ocaml;
open Poly;

/* This implements arbitrary gpu-accelerated css position
 * and scale transition animations via the the FLIP technique
 * (https://aerotwist.com/blog/flip-your-animations/).
 *
 * From the client perspective, it suffices to call the request
 * method with a list of the DOM element ids to animate, as well
 * as some animation settings (keyframes, duration, easing).
 *
 * Some common keyframes are provided in the module at the bottom */

/* This is an extremely partial implementation of the Web Animations
 * API, which currently does not have Js_of_ocaml wrappers */
module Js = {
  /* CSS property-value pairs */
  type keyframe = (string, string);

  type options = {
    duration: int,
    easing: string,
  };

  /* Options for CSS Animations API animate method */
  type animation = {
    options,
    keyframes: list(keyframe),
  };

  /* Position & dimensions for a DOM element */
  type box = {
    top: float,
    left: float,
    height: float,
    width: float,
  };

  let box_of = (elem: Js.t(Dom_html.element)): box => {
    let container_rect = elem##getBoundingClientRect;
    {
      top: Js.to_float(container_rect##.top),
      left: Js.to_float(container_rect##.left),
      height: Js.to_float(container_rect##.height),
      width: Js.to_float(container_rect##.width),
    };
  };

  let viewport_height = v =>
    Js.Optdef.get(v, () => Js.float(0.)) |> Js.to_float;

  let client_height = () =>
    viewport_height(
      Js.Unsafe.get(Dom_html.document##.documentElement, "clientHeight"),
    );

  let inner_height = () =>
    viewport_height(Js.Unsafe.get(Dom_html.window, "innerHeight"));

  let check_visible = (client_height, inner_height, box: box): bool => {
    let viewHeight = Float.max(client_height, inner_height);
    !Float.(box.top +. box.height < 0.0 || box.top -. viewHeight >= 0.0);
  };

  let keyframes_unsafe = (keyframes: list(keyframe)): Js.t(Js.js_array('a)) =>
    keyframes
    |> List.map(~f=((prop: string, value: string)) =>
         Js.Unsafe.obj([|(prop, Js.Unsafe.inject(Js.string(value)))|])
       )
    |> Array.of_list
    |> Js.array;

  let options_unsafe =
      ({ duration, easing }: options): Js.t(Js.js_array('a)) =>
    [
      ("duration", Js.Unsafe.inject(duration)),
      ("easing", Js.Unsafe.inject(Js.string(easing))),
    ]
    |> Array.of_list
    |> Js.Unsafe.obj;

  let animate_unsafe =
      (
        keyframes: list(keyframe),
        options: options,
        elem: Js.t(Dom_html.element),
      ) =>
    Js.Unsafe.meth_call(
      elem,
      "animate",
      [|
        Js.Unsafe.inject(keyframes_unsafe(keyframes)),
        Js.Unsafe.inject(options_unsafe(options)),
      |],
    );

  let animate = ({ options, keyframes }, elem: Js.t(Dom_html.element)) =>
    if (!List.is_empty(keyframes)) {
      switch (animate_unsafe(keyframes, options, elem)) {
      | exception exn => print_endline("Animation: " ++ Exn.to_string(exn))
      | () => ()
      };
    };
};

open Js;

/* If an element is new, report its new metrics.
 * Otherwise, report both new & old metrics */
type change =
  | New(box)
  | Existing(box, box);

/* Specify a transition for an element */
type transition = {
  /* A unique id used as attribute for
   * the relevant DOM element */
  id: string,
  /* The animation function recieves the diffs
   * for the element's position and scale across a
   * change, which it may use to calculate the
   * parameters for a resulting animation */
  animate: change => animation,
};

/* Internally, transitions must track the initial
 * metrics for an element, gathered in the `Request ` phase */
type transition_internal = {
  id: string,
  animate: change => animation,
  box: option(box),
};

/* Keep the latest request for each element until layout. More than
   one display can run before the page becomes visible again. */
let tracked_elems: ref(list(transition_internal)) = ref([]);

let animate_elem = (({ box, animate, _ }, elem, new_box)): unit =>
  switch (box, new_box) {
  | (Some(init), Some(final)) =>
    Js.animate(animate(Existing(init, final)), elem)
  | (None, Some(final)) => Js.animate(animate(New(final)), elem)
  | (Some(_init), None) =>
    //TODO: Removed case (requires retaining old element somehow)
    ()
  | (None, None) => ()
  };

let filter_visible_elements = (tracked_elems: list(transition_internal)) => {
  let client_height = client_height();
  let inner_height = inner_height();
  List.filter_map(
    ~f=
      (tr: transition_internal) => {
        switch (JsUtil.get_elem_by_id_opt(tr.id)) {
        | None => None
        | Some(elem) =>
          let new_box = box_of(elem);
          check_visible(client_height, inner_height, new_box)
            ? Some((tr, elem, Some(new_box))) : None;
        }
      },
    tracked_elems,
  );
};

/* The request captured the old screen position before the edit. Read
   the destination after the caret reveal scrolls both axes, then play
   the animation once the other clients have measured their anchors. */
let take = () => {
  let requested = tracked_elems^;
  tracked_elems := [];
  List.is_empty(requested)
    ? None
    : Some(
        () => {
          let visible = filter_visible_elements(requested);
          () => List.iter(visible, ~f=animate_elem);
        },
      );
};

/* the caret glide is 125ms (Actions.move); a new request while the
   previous glide is still in flight reads as decoration lag */
let last_caret_glide: ref(float) = ref(0.);
let caret_glide_available = (): bool => {
  let now: float = JsUtil.timestamp();
  if (now -. last_caret_glide^ > 170.) {
    last_caret_glide := now;
    true;
  } else {
    last_caret_glide := now; /* keep suppressing until input pauses */
    false;
  };
};

/* Request animations. Call this during the MVU update */
let request = (transitions: list(transition)): unit => {
  let requested =
    List.map(
      ~f=
        ({ id, animate }: transition) =>
          {
            id,
            box: Option.map(~f=box_of, JsUtil.get_elem_by_id_opt(id)),
            animate,
          },
      transitions,
    );
  tracked_elems :=
    List.stable_dedup(requested @ tracked_elems^, ~compare=(a, b) =>
      String.compare(a.id, b.id)
    );
};

module Keyframes = {
  let transform_translate = (top: float, left: float): keyframe => (
    "transform",
    sprintf("translate(%fpx, %fpx)", left, top),
  );

  let translate = (init: box, final: box): list(keyframe) => {
    [
      transform_translate(init.top -. final.top, init.left -. final.left),
      transform_translate(0., 0.),
    ];
  };

  let transform_scale_uniform = (scale: float): keyframe => (
    "transform",
    sprintf("scale(%f, %f)", scale, scale),
  );

  let scale_from_zero: list(keyframe) = [
    transform_scale_uniform(0.0),
    transform_scale_uniform(1.0),
  ];
};

let easeOutExpo = "cubic-bezier(0.16, 1, 0.3, 1)";

module Actions = {
  let move = id => {
    id,
    animate: change => {
      options: {
        duration: 125,
        easing: easeOutExpo,
      },
      keyframes:
        switch (change) {
        | New(_) => Keyframes.scale_from_zero
        | Existing(init, final) => Keyframes.translate(init, final)
        },
    },
  };
};
