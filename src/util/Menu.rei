/* A transient menu: state, items, rendering and keyboard handling, shared
   by the editor context menu and the table column menu. A vertical list of
   selectable rows with optional dividers and right-aligned decorations;
   arrow keys move, Enter activates, Escape closes.

   Items form a tree: a `Submenu` carries its children. The menu tracks the
   submenu path and the selected row; a caller stores one `t`, forwards
   `action`s through `update`, and passes the whole item tree to `render`
   and `handle_key`. A "← Back" row is added below the root. */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type state;
/* None is closed. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = option(state);

[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Toggle
  | Open
  | Close
  | Up
  | Down
  | EnterSubmenu(string)
  | BackSubmenu
  | SetSelected(int);

/* Open at the root, with the first row selected. */
let opened: t;
let is_open: t => bool;
let update: (action, t) => t;

type item('a) =
  | Action({
      label: string,
      decoration: option(string),
      tooltip: option(string),
      on_hover: bool,
      enabled: bool,
      action: 'a,
    })
  | Submenu({
      label: string,
      tooltip: option(string),
      children: list(item('a)),
    })
  | Divider;
let action_item:
  (
    ~decoration: string=?,
    ~tooltip: string=?,
    ~on_hover: bool=?,
    ~enabled: bool=?,
    string,
    'a
  ) =>
  item('a);
let submenu_item: (~tooltip: string=?, string, list(item('a))) => item('a);
let divider: item('a);

/* The rows at the menu's current path. */
let render:
  (
    ~inject_action: 'a => Ui_effect.t(unit),
    ~inject_menu: action => Ui_effect.t(unit),
    ~item_class: string,
    ~items: list(item('a)),
    t
  ) =>
  list(WebUtil.Node.t);

type key_result('a) =
  | MenuUpdate(action)
  | RunAction('a)
  | Unhandled;
let handle_key: (~items: list(item('a)), Key.key, t) => key_result('a);
/* Adapts `handle_key` for `MenuListener.sync(~handle_key)`: Some(effect) for
   a handled key, None to leave it to other listeners. */
let key_dispatcher:
  (
    ~items: list(item('a)),
    ~dispatch_menu: action => Ui_effect.t(unit),
    ~dispatch_action: 'a => Ui_effect.t(unit),
    t,
    string
  ) =>
  option(Ui_effect.t(unit));

/* Which way to open a menu so that it fits in the `#main` viewport. */
type vertical_dir = [
  | `Down
  | `Up
];
type horizontal_dir = [
  | `Left
  | `Right
];
type open_direction = {
  vertical: vertical_dir,
  horizontal: horizontal_dir,
};
type available_space = {
  above: float,
  below: float,
  left: float,
  right: float,
};
/* The box of `#main`, or without one of the window. */
let main_viewport_rect:
  unit => Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.clientRect);
/* The room around an anchor rectangle, within `#main`. */
let space_from:
  (
    ~anchor_top: float,
    ~anchor_bot: float,
    ~anchor_left: float,
    ~anchor_right: float
  ) =>
  available_space;
let direction_of:
  (~menu_height: float, ~menu_width: float, available_space) => open_direction;
/* For a menu measured after render: flips only toward the side with more
   room, so a menu too big for either side keeps opening down and right. */
let fit_direction:
  (~menu_height: float, ~menu_width: float, available_space) => open_direction;
/* Give the element the open-* class for the direction (None: no such
   class). */
let set_open_class:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), option(open_direction)) =>
  unit;
let direction_from_elem:
  (
    ~menu_height: float,
    ~menu_width: float,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)
  ) =>
  open_direction;
/* Opens down and right when no element has the id. */
let direction_from_id:
  (~menu_height: float, ~menu_width: float, string) => open_direction;
