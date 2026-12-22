/* Viewport-aware placement for the probe sample menu, for menus drawn inline
   beside their sample; the drawer's float and flip in FloatingElement. Call
   after each render. `open_id` is the DOM id of the open menu; with `sticky`
   every sample menu on the page is placed. */
let update_all: (~open_id: option(string), ~sticky: bool) => unit;
