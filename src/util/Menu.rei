[@deriving (show({with_path: false}), sexp, yojson)]
type state = {
  selected_idx: int,
  path: list(string),
};
[@deriving (show({with_path: false}), sexp, yojson)]
type t = option(state);
[@deriving (show({with_path: false}), sexp, yojson)]
type action =
  | Toggle
  | Open
  | Close
  | Up
  | Down
  | EnterSubmenu(string)
  | BackSubmenu
  | SetSelected(int);
let opened: t;
let is_open: t => bool;
let path: t => list(string);
let selected: t => int;
let parent_of_path: list(string) => list(string);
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
let items_at: (list(string), list(item('a))) => list(item('a));
type visible_item('a) =
  | VBack
  | VAction({
      label: string,
      decoration: option(string),
      tooltip: option(string),
      on_hover: bool,
      enabled: bool,
      action: 'a,
    })
  | VSubmenu({
      label: string,
      tooltip: option(string),
      submenu_name: string,
    })
  | VDivider;
let to_visible: item('a) => visible_item('a);
let visible_items: (~items: list(item('a)), t) => list(visible_item('a));
let is_visible_selectable: visible_item('a) => bool;
let count_selectable_visible: list(visible_item('a)) => int;
let nth_selectable_visible:
  (list(visible_item('a)), int) => option(visible_item('a));
let clamp_visible: (list(visible_item('a)), int) => int;
let update: (action, t) => t;
let shortcut_view: string => WebUtil.Node.t;
let divider_view: unit => WebUtil.Node.t;
let pointerdown_attr: (unit => Ui_effect.t(unit)) => WebUtil.Attr.t;
let item_classes:
  (~item_class: string, ~is_selected: bool, ~enabled: bool) => list(string);
let row_view:
  (
    ~item_class: string,
    ~is_selected: bool,
    ~enabled: bool,
    ~tooltip: option(string),
    ~decoration: option(string),
    ~on_pointerdown: unit => Ui_effect.t(unit),
    ~on_hover: option(Ui_effect.t(unit)),
    string
  ) =>
  WebUtil.Node.t;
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
let key_dispatcher:
  (
    ~items: list(item('a)),
    ~dispatch_menu: action => Ui_effect.t(unit),
    ~dispatch_action: 'a => Ui_effect.t(unit),
    t,
    string
  ) =>
  option(Ui_effect.t(unit));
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
let main_viewport_rect:
  unit => Js_of_ocaml__.Js.t(Js_of_ocaml.Dom_html.clientRect);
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
let direction_from_elem:
  (
    ~menu_height: float,
    ~menu_width: float,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)
  ) =>
  open_direction;
let direction_from_id:
  (~menu_height: float, ~menu_width: float, string) => open_direction;
