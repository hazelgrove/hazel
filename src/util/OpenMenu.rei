/* The open menu of the page's probes: a sample's menu, or the menu of a
   column in a probe's table. At most one is open; only its owner can close or
   change it; and what moves away from it closes it for good (see OpenMenu.re).
   */

module Effect = Virtual_dom.Vdom.Effect;

type owner = {
  probe: Id.t,
  /* The DOM id of the menu's element. */
  element: string,
};

/* None: closed. */
let state: owner => Menu.t;
let is_open: owner => bool;
/* Resolve a click in viewport coordinates against the first displayed
   anchor origin. Later layouts reuse that offset until the menu closes. */
let local_anchor:
  (~origin: (float, float), string) => option((float, float));
let of_probe: Id.t => option((string, Menu.state));

/* Open this menu, in place of any other; or close it, if it is open, or was
   until the press that this is part of. */
let toggle: (~anchor: (float, float)=?, owner) => Effect.t(unit);
/* These do nothing if another menu is open when they run. */
let update: (owner, Menu.action) => Effect.t(unit);
let close: owner => Effect.t(unit);

/* Call when a press begins, before anything closes a menu for it, with whether
   it is in the cell that draws the open menu (the selected one). */
let press: (~in_its_cell: bool) => unit;

/* Call after each render: a menu it left out is closed. */
let close_undrawn: unit => unit;

/* How to have the page rendered again. Page.view sets it. */
let redraw: ref(unit => Effect.t(unit));
