/* Lets an element render outside an ancestor's `overflow` clipping while
   staying positioned relative to content inside it -- Hazel's backpack
   floating above the caret, past the scroll container that would clip it.
   CSS clips descendants geometrically, so z-index cannot buy this; the
   element is `position: fixed` and its viewport coordinates are recomputed
   from its anchor's bounding box. FloatingElement.re explains why the
   simpler alternatives don't work.

   To float an element: give it class `floating-fixed`, the data attributes
   `data-float-anchor-class` (the ancestor to measure against),
   `data-float-local-top`/`-left` (offset from that ancestor, in pixels) and
   optionally `data-float-anchor-edge="bottom"` to hang off the anchor's
   bottom rather than its top, `data-float-anchor-edge-x="right"` to measure
   from its right edge rather than its left, `data-float-flip` to open up or
   left when it doesn't fit down or right, `data-float-local-height` to hang
   from a line of this height at the offset, rather than from a point, or use
   `data-float-pointer` with the open menu's element id in place of local
   offsets to follow the point clicked in its first layout. Set inline `position: fixed;
   visibility: hidden`. It stays hidden until positioned, so nothing
   flashes at 0,0, and while what it hangs from is clipped by an ancestor of
   its anchor (scrolled out of a code box or the pane). One that hangs from
   an edge of an anchor partly in view hangs from the visible part. */

let code_anchor: (~left: float, ~top: float) => list(Virtual_dom.Vdom.Attr.t);

/* The part of a span (start, stop) that shows through a clip, if any. */
let clip_span:
  (~clip: (float, float), (float, float)) => option((float, float));

/* Position every `.floating-fixed` in the document that is displayed, in this
   frame's layout pass (AfterLayout). Call after each render. */
let update_all: unit => unit;

/* Keep floating elements positioned while `#main`, or a scroller inside it,
   scrolls. Call once at startup; repeat calls are ignored. */
let setup_scroll_listener: unit => unit;
