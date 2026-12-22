/* Document-level listeners shared by transient menus (the context menu, the
   table column menu, the sample menu). An instance closes its menu on a
   click outside any element with `Config.menu_class` and on window blur,
   and can route keys to the menu and keep its selection scrolled into view.

   Each instance owns its own state, so several menus can be wired up
   independently. */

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

module type S = {
  /* set beforehand, [sync] attaches nothing: for tests, which have no
     document */
  let listener_attached: ref(bool);
  /* Call on every render: attaches the listeners once, and records whether
     the menu is open and the latest closures to run. */
  let sync:
    (
      ~menu_open: bool,
      ~on_close: unit => Effect.t(unit),
      ~handle_key: string => option(Effect.t(unit))=?,
      unit
    ) =>
    unit;
};

module Make: (Config) => S;
