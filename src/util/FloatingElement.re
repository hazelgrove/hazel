/* FloatingElement: Escape overflow clipping while preserving logical positioning.

      == THE PROBLEM ==

      CSS `overflow: auto/hidden/scroll` on a container clips ALL descendants to
      the container's bounding box. This is fundamental to how overflow works -
      it's not about z-index or stacking contexts, it's geometric clipping.

      This creates an impossible situation when:
      1. You have a scrollable container (requires overflow: auto)
      2. An element inside needs to visually extend beyond the container bounds
      3. That element must stay logically positioned relative to content inside

      Z-index cannot help here. Even z-index: 999999 won't escape clipping because
      z-index controls paint order within the document flow, not geometric bounds.

      == WHY SIMPLER SOLUTIONS DON'T WORK ==

      - "Just use higher z-index": Doesn't escape overflow clipping
      - "Remove overflow from container": Breaks scrolling
      - "Move element outside container in DOM": Loses logical positioning context;
        also complex in virtual DOM frameworks where the view tree should match
        the logical component tree
      - "Extend container to overlap target area": Works but causes other issues
        (scrollbars in wrong places, click-through problems, layout complexity)

      == THE SOLUTION: position:fixed + viewport coordinate calculation ==

      Elements with `position: fixed` are positioned relative to the viewport,
      completely outside the normal document flow. They are NOT subject to
      ancestor overflow clipping because they're not geometrically contained
      by any ancestor.

      The challenge is maintaining the element's logical position (e.g., "near
      the caret") when its positioning is now viewport-relative. We solve this by:

      1. Rendering the element with position:fixed inside its logical parent
      2. Storing the desired local position as data attributes
      3. After render, querying the anchor element's viewport position
      4. Computing: viewport_pos = anchor_rect + local_offset
      5. Updating the element's fixed position to those viewport coordinates

      == EXAMPLE: HAZEL'S BACKPACK ==

      Hazel's page layout:
        #page (CSS grid)
          #top-bar     (row 1, z-index 31)
          #main        (row 2, overflow: auto - THIS CLIPS CHILDREN)
            code-container
              caret
              backpack  <- needs to float above top-bar when caret is near top

      The backpack shows incomplete syntax (like unmatched parens) and floats
      above the caret. When the caret is on a line near the top of the visible
      area, the backpack needs to extend into/above the top bar region.

      Previous attempts:
      - Making #main span rows 1-2 with padding: caused scrollbar issues
      - Higher z-index on backpack: didn't escape overflow clipping

      With FloatingElement:
      - Backpack renders with position:fixed, visibility:hidden
      - Stores local position relative to code-container
      - After render, update_all() computes viewport position and makes visible
      - Scroll listener keeps position updated during scroll

      This works regardless of which editor mode is active or how many editors
      exist, because each backpack finds its own code-container ancestor.

      == USAGE ==

      1. Add to your element:
         - class "floating-fixed"
         - data-float-anchor-class: class name of ancestor to position relative to
         - data-float-local-top: local Y offset in pixels
         - data-float-local-left: local X offset in pixels
         - data-float-flip (optional): flip up/left when out of room
         - data-float-local-height (optional): the height of what it hangs from
           at the local offset (a caret's line), which it opens below, or with
           flip above
         - style "position: fixed; visibility: hidden; top: 0; left: 0;"

      2. Call setup_scroll_listener() once at app startup

      3. Call update_all() after each render (e.g., in Bonsai's after_display)

      The element will be positioned at:
        viewport_top = anchor.getBoundingClientRect().top + local_top
        viewport_left = anchor.getBoundingClientRect().left + local_left
   */

open Js_of_ocaml;

let code_anchor = (~left, ~top) => [
  Virtual_dom.Vdom.Attr.create("data-float-anchor-class", "code-container"),
  Virtual_dom.Vdom.Attr.create("data-float-local-top", Float.to_string(top)),
  Virtual_dom.Vdom.Attr.create(
    "data-float-local-left",
    Float.to_string(left),
  ),
];

/* Get a data attribute as a float */
let get_data_float = (el: Js.t(Dom_html.element), name: string): float => {
  let value =
    el##getAttribute(Js.string("data-float-" ++ name)) |> Js.Opt.to_option;
  switch (value) {
  | Some(v) => float_of_string(Js.to_string(v))
  | None => 0.0
  };
};

/* Get a data attribute as a string */
let get_data_string =
    (el: Js.t(Dom_html.element), name: string): option(string) => {
  el##getAttribute(Js.string("data-float-" ++ name))
  |> Js.Opt.to_option
  |> Option.map(~f=Js.to_string);
};

/* The part of a span that shows through a clip, if any does. With 1px of
 * slack, as a caret may stand on the very edge of its box. */
let clip_span =
    (~clip as (lo, hi): (float, float), (start, stop): (float, float))
    : option((float, float)) =>
  Float.(stop < lo - 1. || start > hi + 1.)
    ? None
    : Some((
        Float.clamp_exn(start, ~min=lo, ~max=Float.max(lo, hi)),
        Float.clamp_exn(stop, ~min=lo, ~max=Float.max(lo, hi)),
      ));

/* The part of a box, given as its spans in the viewport, that shows through
 * every ancestor of el that clips its contents: an ancestor whose overflow
 * on an axis isn't `visible` clips that axis to its box, a code scroller
 * sideways to the code beside its line numbers. A floating element escapes
 * these clips, so it hangs from the visible part of its anchor, and hides
 * itself once there is none: a menu whose sample scrolled out of its code
 * box or under the top bar. With ~vertical=false, only the horizontal clips
 * count. */
let rec visible_part =
        (~vertical: bool, el: Js.t(Dom_html.element), (xs, ys))
        : option(((float, float), (float, float))) =>
  switch (
    Js.Opt.to_option(el##.parentNode)
    |> Option.bind(~f=p => Dom_html.CoerceTo.element(p) |> Js.Opt.to_option)
  ) {
  | None => Some((xs, ys))
  | Some(parent) =>
    /* Placement already measured the display before scrolling.
       A menu only needs a fresh rectangle for an axis that clips. */
    let clips = axis =>
      !String.equal(JsUtil.computed_overflow(parent, axis), "visible");
    let x_range = () =>
      Js.to_bool(
        parent##.classList##contains(
          Js.string(JsUtil.CodeScroll.class_name),
        ),
      )
        ? JsUtil.CodeScroll.visible_x(parent)
        : {
          let rect = AfterLayout.bounds(parent);
          (Js.to_float(rect##.left), Js.to_float(rect##.right));
        };
    let y_range = () => {
      let rect = AfterLayout.bounds(parent);
      (Js.to_float(rect##.top), Js.to_float(rect##.bottom));
    };
    let xs = clips("X") ? clip_span(~clip=x_range(), xs) : Some(xs);
    let ys =
      vertical && clips("Y") ? clip_span(~clip=y_range(), ys) : Some(ys);
    Option.both(xs, ys) |> Option.bind(~f=visible_part(~vertical, parent));
  };

/* Read where a floating element goes; the write puts it there */
let measure_one = (el: Js.t(Dom_html.element)): option(unit => unit) => {
  switch (get_data_string(el, "anchor-class")) {
  | None => None
  | Some(anchor_class) =>
    switch (JsUtil.find_ancestor_with_class(el, anchor_class)) {
    | None => None
    | Some(anchor) =>
      let rect = AfterLayout.bounds(anchor);
      let spans = (
        (Js.to_float(rect##.left), Js.to_float(rect##.right)),
        (Js.to_float(rect##.top), Js.to_float(rect##.bottom)),
      );
      let origin_top = fst(snd(spans));
      let (local_left, local_top) =
        switch (get_data_string(el, "pointer")) {
        | Some(element) =>
          OpenMenu.local_anchor(
            ~origin=(fst(fst(spans)), origin_top),
            element,
          )
          |> Option.value(~default=(0., 0.))
        | None => (
            get_data_float(el, "local-left"),
            get_data_float(el, "local-top"),
          )
        };
      /* Raised completion flags stay in the viewport while their pole
         still reaches a visible caret. Other floating elements opt out. */
      let min_top =
        get_data_string(el, "min-top") |> Option.map(~f=float_of_string);
      /* What the element hangs from, as a box in the viewport, and how far off
       * its edges it stands: all of an anchor whose edge it names (a sample, a
       * table's header cell), or a caret's line in an anchor that only gives
       * the origin (the code). A line of no height is a point. */
      let (hung_from, edge_y, (gap_x, gap_y)) =
        switch (get_data_string(el, "anchor-edge")) {
        | Some(edge) => (spans, edge, (local_left, local_top))
        | None =>
          let (x, y) = (
            fst(fst(spans)) +. local_left,
            origin_top +. local_top,
          );
          let height = get_data_float(el, "local-height");
          (((x, x), (y, y +. height)), "bottom", (0., 0.));
        };
      /* A min-top element rises past the vertical clips by design, and
       * shows while its pole reaches below min-top. */
      let shown =
        visible_part(~vertical=Option.is_none(min_top), anchor, hung_from);
      let ((left, right), (top, bottom)) =
        Option.value(shown, ~default=hung_from);
      /* `anchor-edge: bottom`: open below a variable-height anchor (e.g. a
       * multi-line drawer sample) without knowing its height at build time. */
      let raw_top = (String.equal(edge_y, "bottom") ? bottom : top) +. gap_y;
      let viewport_top =
        switch (min_top) {
        | Some(y) => Float.max(y, raw_top)
        | None => raw_top
        };
      let shift = viewport_top -. raw_top;
      /* `anchor-edge-x: right`: line up with the anchor's right edge. */
      let base_left =
        switch (get_data_string(el, "anchor-edge-x")) {
        | Some("right") => right
        | Some(_)
        | None => left
        };
      let viewport_left = base_left +. gap_x;
      /* `flip`: a menu that opens down-right of its anchor flips above it
       * and/or right-aligns to it when its measured size doesn't fit within
       * #main (Menu.fit_direction); the open-* class names the side taken.
       * A menu wider than either side has its left edge at #main's, as its
       * items start there. */
      let (viewport_top, viewport_left, direction) =
        switch (get_data_string(el, "flip")) {
        | None => (viewport_top, viewport_left, None)
        | Some(_) =>
          let height = float_of_int(el##.offsetHeight) +. gap_y;
          let width = float_of_int(el##.offsetWidth) +. gap_x;
          let dir =
            Menu.fit_direction(
              ~menu_height=height,
              ~menu_width=width,
              Menu.space_from(
                ~anchor_top=top,
                ~anchor_bot=bottom,
                ~anchor_left=left,
                ~anchor_right=right,
              ),
            );
          (
            switch (dir.vertical) {
            | `Down => viewport_top
            | `Up => top -. height
            },
            switch (dir.horizontal) {
            | `Right => viewport_left
            | `Left =>
              Float.max(
                right -. width,
                Js.to_float(Menu.main_viewport_rect()##.left),
              )
            },
            Some(dir),
          );
        };
      /* A chip centered on its anchor may overlap the toolbar. Leave
         buttons clickable there, and allow modifier-clicks in the editor. */
      let overlap =
        get_data_string(el, "pass-through-above")
        |> Option.bind(~f=JsUtil.get_elem_by_id_opt)
        |> Option.map(~f=pane => {
             let edge = Js.to_float(AfterLayout.bounds(pane)##.top);
             let height = Js.to_float(AfterLayout.bounds(el)##.height);
             /* Round into the editor so a fractional hit box cannot
                intercept the last pixel of the toolbar. */
             Float.(round_up(max(0., edge - (viewport_top - height / 2.))));
           });
      let visible =
        Option.is_some(shown)
        && (
          switch (min_top, get_data_string(el, "local-bottom")) {
          | (Some(y), Some(bottom)) =>
            Float.(origin_top + float_of_string(bottom) >= y)
          | (None, _)
          | (_, None) => true
          }
        );
      Some(
        () => {
          Option.iter(direction, ~f=dir =>
            Menu.set_open_class(el, Some(dir))
          );
          let _ =
            el##.style##setProperty(
              Js.string("--float-top-shift"),
              Js.string(sprintf("%fpx", shift)),
              Js.undefined,
            );
          Option.iter(
            overlap,
            ~f=height => {
              el##.style##.pointerEvents :=
                Js.string(Float.(height > 0.) ? "none" : "auto");
              el##.style##setProperty(
                Js.string("--float-overlap"),
                Js.string(sprintf("%fpx", height)),
                Js.undefined,
              )
              |> ignore;
            },
          );
          el##.style##.top := Js.string(sprintf("%fpx", viewport_top));
          el##.style##.left := Js.string(sprintf("%fpx", viewport_left));
          el##.style##.visibility := Js.string(visible ? "visible" : "hidden");
        },
      );
    }
  };
};

/* Row items get their local position from the parent. Their inline style
   belongs to measure_one, so clearing it restores ordinary positioning. */
let place_row_item = (row, el: Js.t(Dom_html.element)) => {
  let edge = Js.string("float-at-edge");
  switch (get_data_string(el, "row")) {
  | Some(r) when String.equal(row, r) =>
    Option.map(
      measure_one(el),
      ~f=(write, ()) => {
        el##.classList##add(edge);
        write();
      },
    )
  | Some(_)
  | None =>
    Some(
      () => {
        el##.classList##remove(edge);
        el##removeAttribute(Js.string("style"));
      },
    )
  };
};

/* Chips straddle a row boundary and are shorter than a row. Only the
   boundary nearest the pane top can cross it. Include the old row to
   restore it in the same paint, without measuring every chip. */
let measure_row = (group: Js.t(Dom_html.element), height) =>
  switch (
    JsUtil.get_elem_by_id_opt("main"),
    JsUtil.find_ancestor_with_class(group, "code-container"),
  ) {
  | (Some(pane), Some(code)) when Float.(height > 0.) =>
    let top = el => Js.to_float(AfterLayout.bounds(el)##.top);
    let row =
      Float.iround_nearest_exn((top(pane) -. top(code)) /. height)
      |> Int.to_string;
    let writes =
      group##querySelectorAll(
        Js.string("[data-float-row='" ++ row ++ "'], .float-at-edge"),
      )
      |> Dom.list_of_nodeList
      |> List.filter_map(~f=place_row_item(row));
    Some(() => List.iter(writes, ~f=write => write()));
  | (Some(_), Some(_))
  | (Some(_), None)
  | (None, Some(_))
  | (None, None) => None
  };

let elements = () =>
  Dom_html.document##getElementsByClassName(Js.string("floating-fixed"));

let position =
  AfterLayout.once(() => {
    let els = elements();
    let writes =
      List.init(els##.length, ~f=i =>
        switch (els##item(i) |> Js.Opt.to_option) {
        /* In sticky mode only the focused sample's menu has a place. */
        | Some(el) when el##getClientRects##.length > 0 =>
          switch (get_data_string(el, "row-height")) {
          | Some(height) => measure_row(el, float_of_string(height))
          | None => measure_one(el)
          }
        | Some(_)
        | None => None
        }
      )
      |> List.filter_opt;
    () => List.iter(~f=write => write(), writes);
  });

let update_all = (): unit =>
  if (elements()##.length > 0) {
    position();
  };

/* Setup scroll listener on #main to update floating elements.
   This ensures floating elements stay positioned correctly during scroll.
   Scroll events don't bubble, so the listener captures, to also hear the
   scrollers inside #main (a cell's code scrolls sideways in its own box). */
let scroll_listener_attached = ref(false);

let setup_scroll_listener = (): unit =>
  if (! scroll_listener_attached^) {
    switch (JsUtil.get_elem_by_id_opt("main")) {
    | None => ()
    | Some(main) =>
      scroll_listener_attached := true;
      let main_coerced = Js.Unsafe.coerce(main);
      let handler =
        Js.wrap_callback(_ => {
          update_all();
          ();
        });
      let _ = main_coerced##addEventListener("scroll", handler, Js._true);
      ();
    };
  };
