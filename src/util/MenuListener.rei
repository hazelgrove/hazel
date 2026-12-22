/* Document-level listeners shared by transient menus (the context menu, the
   table column menu, the sample menu). An instance closes its menu on a
   click outside any element with `Config.menu_class` and on window blur,
   and can route keys to the menu and keep its selection scrolled into view.

   Each instance owns its own state, so several menus can be wired up
   independently. One instance serves several owners (the column menu of each
   table on the page): `sync` says whose menu it is about. */

module Effect = Bonsai.Effect;

module type Config = {
  /* CSS class marking the menu's elements, to tell a click outside it. */
  let menu_class: string;
  /* Route capture-phase keydowns to the latest `handle_key` given to `sync`. */
  let supports_keys: bool;
  /* Scroll `.{menu_class} .menu-item.selected` (or else the menu) into view
     after each `sync` while the menu is open. */
  let scroll_into_view: bool;
  /* Also close on a scroll of `#main`, for position:fixed menus that would
     otherwise drift from what they're anchored to. */
  let close_on_scroll: bool;
};

/* What one `sync` call does, given the owner whose menu is active. */
type transition =
  | Activate
  | Refresh
  | Deactivate
  | Ignore;
let transition:
  (~active: option(string), ~owner: string, ~menu_open: bool) => transition;

/* An instance's state, apart from the DOM. `'e` is the effect type. */
module State: {
  type t('e);
  let create: unit => t('e);
  /* Whose menu is open. */
  let owner: t('e) => option(string);
  let sync:
    (
      t('e),
      ~now: float,
      ~owner: string,
      ~menu_open: bool,
      ~on_close: unit => 'e,
      ~handle_key: option(string => option('e))
    ) =>
    transition;
  /* An outside click or blur: the effect that closes the open menu. None
     right after opening, or if the menu has left the DOM. */
  let close:
    (t('e), ~now: unit => float, ~menu_in_dom: unit => bool) => option('e);
  /* A key press: the open menu's effect for it, if it handles the key. */
  let key: (t('e), ~menu_in_dom: unit => bool, string) => option('e);
};

module type S = {
  /* Call on every render: attaches the listeners once, and records whether
     the menu is open and the latest closures to run. */
  let sync:
    (
      ~owner: string=?,
      ~menu_open: bool,
      ~on_close: unit => Effect.t(unit),
      ~handle_key: string => option(Effect.t(unit))=?,
      unit
    ) =>
    unit;
};

module Make: (Config) => S;
