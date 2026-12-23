/* Document-level listeners shared by transient menus (the context menu, the
   table column menu, the sample menu). An instance closes its menu on a
   click outside any element with `Config.menu_class` and on window blur,
   and can route keys to the menu and keep its selection scrolled into view.

   Each kind of menu is an instance, which serves several owners (the column
   menu of each table on the page): `sync` says whose menu it is about. All
   instances on a page share its state, so that one menu is open at a time:
   opening one closes the other, whoever owns it. */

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
  /* A key that `handle_key` has no use for closes the menu, and then does
     what it does without one. */
  let close_on_other_keys: bool;
};

/* A menu: the kind, and which rendering of that kind. */
type owner = {
  menu_class: string,
  name: string,
};

/* What one `sync` call does, given the owner whose menu is active. */
type transition =
  | Activate
  | Refresh
  | Deactivate
  | Ignore;
let transition:
  (~active: option(owner), ~owner: owner, ~menu_open: bool) => transition;

/* A page's state, apart from the DOM. `'e` is the effect type. */
module State: {
  type t('e);
  let create: unit => t('e);
  /* Whose menu is open. */
  let owner: t('e) => option(owner);
  /* Also gives the effect that closes the menu this one replaces. Until that
     is run, the replaced menu may still be rendered open: that is ignored. */
  let sync:
    (
      t('e),
      ~now: float,
      ~owner: owner,
      ~menu_open: bool,
      ~on_close: unit => 'e,
      ~handle_key: option(string => option('e))
    ) =>
    (transition, option(unit => 'e));
  /* The effect that closes the open menu, unless it has left the DOM. */
  let dismiss: (t('e), ~menu_in_dom: unit => bool) => option('e);
  /* As `dismiss`, for an outside click or blur: not right after opening. */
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

/* The state and the listeners that the menus of a page share. */
module type Page = {
  let sync:
    (
      ~config: (module Config),
      ~name: string,
      ~menu_open: bool,
      ~on_close: unit => Effect.t(unit),
      ~handle_key: option(string => option(Effect.t(unit)))
    ) =>
    transition;
};
/* A page of its own, for tests. */
module MkPage: () => Page;
/* Hazel's page. */
module App: Page;

module Make: (Page, Config) => S;
