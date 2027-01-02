/* One-shot horizontal follow for sample navigation and view changes:
 * reveal the target of navigation or keep a visible sample in place.
 * Vertical shifts (drawers reflowing above the probe) are RefractorShift's. */

open Js_of_ocaml;

/* These match a sample's chip (ProbeProj.sample_view) or, in Many mode, its
 * place in the drawer (rich_samples). */

/* Caret-adjacent sample, for the focus-bar arrows. Probe-level arrows pass
 * ~scope/~sample_id instead, since the arrowed probe may not be caret-adjacent. */
let default_selector = ".projector.probe.indicated .indicated-sample";

/* As JsUtil.get_elem_in_selected_cell */
let cell = ".code-editor.selected ";

let selector_for = (~scope: option(string), ~sample_id: option(int)) =>
  switch (scope, sample_id) {
  | (Some(dom_id), Some(sid)) =>
    Printf.sprintf("%s#%s [data-sample-id='%d']", cell, dom_id, sid)
  | (Some(dom_id), None) => cell ++ "#" ++ dom_id ++ " .indicated-sample"
  | (None, _) => default_selector
  };

/* `fallback`: the probe's indicated sample, for when the exact target
 * isn't what rendered. */
type anchor = {
  primary: string,
  fallback: string,
};

type request =
  | Preserve(unit => unit)
  | Navigate(anchor)
  | RestoreFocus;
let pending: ref(option(request)) = ref(None);

let restore_focus = () => pending := Some(RestoreFocus);

let find = (sel: string): option(Js.t(Dom_html.element)) =>
  Js.Opt.to_option(Dom_html.document##querySelector(Js.string(sel)));

let find_anchor = (a: anchor): option(Js.t(Dom_html.element)) =>
  switch (find(a.primary)) {
  | Some(el) => Some(el)
  | None => find(a.fallback)
  };

let capture =
    (~scope: option(string)=?, ~sample_id: option(int)=?, ()): unit =>
  pending :=
    Some(
      Navigate({
        primary: selector_for(~scope, ~sample_id),
        fallback: selector_for(~scope, ~sample_id=None),
      }),
    );

let position = selector =>
  Option.bind(find(selector), ~f=sample =>
    Option.map(JsUtil.CodeScroll.containing(sample), ~f=box =>
      (box, Js.to_float(sample##getBoundingClientRect##.left))
    )
  );

/* Measure before the samples change width. After placement the code box
   may already have clamped scrollLeft, so correct only the remaining shift. */
let preserve = (~scope=?, ()) => {
  let selector =
    switch (scope) {
    | Some(_) => selector_for(~scope, ~sample_id=None)
    | None => cell ++ default_selector
    };
  Option.iter(
    position(selector),
    ~f=((box, left)) => {
      let (first, last) = JsUtil.CodeScroll.visible_x(box);
      if (Float.(first <= left && left < last)) {
        pending :=
          Some(
            Preserve(
              () =>
                switch (position(selector)) {
                | Some((parent, next)) when phys_equal(parent, box) =>
                  JsUtil.CodeScroll.scroll_by(box, next -. left)
                | Some(_)
                | None => ()
                },
            ),
          );
      };
    },
  );
};

/* How far to scroll sideways to bring a sample into a comfort band of the
 * viewport, with minimal motion. Margin adapts to width: small samples get a
 * lookahead preview; one that fits is shown fully; one wider than the
 * viewport aligns its left edge (read from the start). */
let horizontal_delta =
    (~vp_left: float, ~vp_right: float, ~el_left: float, ~el_right: float)
    : float => {
  let width = vp_right -. vp_left;
  let pad = 16.;
  let lookahead = width *. 0.10;
  let el_width = el_right -. el_left;
  let m = Float.max(pad, Float.min(lookahead, width -. el_width -. pad));
  if (Float.(el_width > width -. 2. *. pad)) {
    el_left -. (vp_left +. pad);
  } else if (Float.(el_left < vp_left +. m)) {
    el_left -. (vp_left +. m);
  } else if (Float.(el_right > vp_right -. m)) {
    el_right -. (vp_right -. m);
  } else {
    0.;
  };
};

/* Scroll the sample's code box to bring it into its comfort band
 * (horizontal_delta). Every sample is in one: the only cells without, a
 * derivation's conclusions, have nothing to probe. Scrolls directly: smooth
 * scrolling queues badly. */
let scroll_horizontally =
    (~only_if_clipped, el: Js.t(Dom_html.element)): unit =>
  switch (JsUtil.CodeScroll.containing(el)) {
  | None => ()
  | Some(scroller) =>
    let (vp_left, vp_right) = JsUtil.CodeScroll.visible_x(scroller);
    let el_rect = el##getBoundingClientRect;
    let el_left = Js.to_float(el_rect##.left);
    let el_right = Js.to_float(el_rect##.right);
    if (!only_if_clipped || Float.(el_left < vp_left || el_right > vp_right)) {
      JsUtil.CodeScroll.scroll_by(
        scroller,
        horizontal_delta(~vp_left, ~vp_right, ~el_left, ~el_right),
      );
    };
  };

/* The browser can focus a probe before its drawer has its final place.
   Follow a clipped sample once in that case. Explicit navigation also
   asks for a margin and has a more specific target. */
let take = (~focused) => {
  let target = pending^;
  pending := None;
  switch (target) {
  | Some(Preserve(restore)) => Some(restore)
  | Some(Navigate(a)) =>
    Some(
      () =>
        Option.iter(
          find_anchor(a),
          ~f=scroll_horizontally(~only_if_clipped=false),
        ),
    )
  | None when !focused => None
  | Some(RestoreFocus)
  | None =>
    Some(
      () =>
        Option.iter(
          find(cell ++ ".live-offside:focus .indicated-sample"),
          ~f=scroll_horizontally(~only_if_clipped=true),
        ),
    )
  };
};
