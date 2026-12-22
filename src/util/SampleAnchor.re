/* Gesture-keyed one-shot scroll for Left/Right sample nav: capture the
 * target's rect at keydown, consume after the next render — keeping the
 * sample under the eye (vertical) and in a comfort band (horizontal).
 * Gesture-keyed so it never fires on unrelated re-renders. */

open Js_of_ocaml;

/* Caret-adjacent sample, for the focus-bar arrows. Probe-level arrows pass
 * ~scope/~sample_id instead, since the arrowed probe may not be caret-adjacent. */
let default_selector = ".projector.probe.indicated .sample.indicated-sample";

let selector_for = (~scope: option(string), ~sample_id: option(int)) =>
  switch (scope, sample_id) {
  | (Some(dom_id), Some(sid)) =>
    Printf.sprintf("#%s .sample[data-sample-id='%d']", dom_id, sid)
  | (Some(dom_id), None) => "#" ++ dom_id ++ " .sample.indicated-sample"
  | (None, _) => default_selector
  };

/* `fallback` covers Single window mode: the target sample isn't in the DOM
 * until the action renders, so capture measures the in-place predecessor. */
type anchor = {
  primary: string,
  fallback: string,
  top: float,
};

let pending: ref(option(anchor)) = ref(None);

let find = (sel: string): option(Js.t(Dom_html.element)) =>
  Js.Opt.to_option(Dom_html.document##querySelector(Js.string(sel)));

let find_anchor = (a: anchor): option(Js.t(Dom_html.element)) =>
  switch (find(a.primary)) {
  | Some(el) => Some(el)
  | None => find(a.fallback)
  };

let top_of = (el: Js.t(Dom_html.element)): float =>
  Js.to_float(el##getBoundingClientRect##.top);

let capture =
    (~scope: option(string)=?, ~sample_id: option(int)=?, ()): unit => {
  let primary = selector_for(~scope, ~sample_id);
  let fallback = selector_for(~scope, ~sample_id=None);
  let a = {
    primary,
    fallback,
    top: 0.,
  };
  switch (find_anchor(a)) {
  | None => pending := None
  | Some(el) =>
    pending :=
      Some({
        ...a,
        top: top_of(el),
      })
  };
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

/* What scrolls a sample sideways, and the x-range it shows the sample in: the
 * sample's code scroller, or #main for a cell without one (a derivation's
 * conclusion). */
let horizontal_scroller =
    (el: Js.t(Dom_html.element))
    : option((Js.t(Dom_html.element), (float, float))) =>
  switch (JsUtil.CodeScroll.containing(el)) {
  | Some(scroller) =>
    Some((scroller, JsUtil.CodeScroll.visible_x(scroller)))
  | None =>
    JsUtil.get_elem_by_id_opt("main")
    |> Option.map(~f=main => {
         let rect = main##getBoundingClientRect;
         (main, (Js.to_float(rect##.left), Js.to_float(rect##.right)));
       })
  };

/* Bring the indicated sample into its comfort band (horizontal_delta).
 * Scrolls directly: smooth scrolling queues badly. */
let scroll_horizontally = (el: Js.t(Dom_html.element)): unit =>
  switch (horizontal_scroller(el)) {
  | None => ()
  | Some((scroller, (vp_left, vp_right))) =>
    let el_rect = el##getBoundingClientRect;
    JsUtil.CodeScroll.scroll_by(
      scroller,
      horizontal_delta(
        ~vp_left,
        ~vp_right,
        ~el_left=Js.to_float(el_rect##.left),
        ~el_right=Js.to_float(el_rect##.right),
      ),
    );
  };

let consume = (): unit =>
  switch (pending^) {
  | None => ()
  | Some(a) =>
    pending := None;
    switch (find_anchor(a)) {
    | None => ()
    | Some(el) =>
      let delta = top_of(el) -. a.top;
      if (Float.(delta != 0.0)) {
        let doc = Dom_html.document;
        Js.Opt.iter(
          doc##getElementById(Js.string("main")),
          main => {
            let st: float = Js.Unsafe.get(main, Js.string("scrollTop"));
            Js.Unsafe.set(main, Js.string("scrollTop"), st +. delta);
          },
        );
      };
      /* runs even when the vertical delta was zero */
      scroll_horizontally(el);
    };
  };
