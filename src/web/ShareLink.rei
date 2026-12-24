/* A link that carries a scratchpad: ?name=<name>&share=<text>. */

[@deriving (show({ with_path: false }), eq)]
type t = {
  name: string,
  text: string,
};

let to_params: t => list((string, string));
/** The link in a query, given a parameter's value by name. None if there is
    none, or if its text does not decode. */
let of_params: (string => option(string)) => option(t);

/** This page's address, carrying `t`. */
let url: t => string;

/** Whether the address bar holds a link, readable or not. */
let in_address: unit => bool;
/** The link in the address bar. */
let current: unit => option(t);
/** Takes the link out of the address bar, in place of the current history
    entry, so that neither a reload nor the back button opens it again. */
let clear_address: unit => unit;

/* What a link opens has opened well once autosave has succeeded or the user
   has edited it without crashing the page, whichever is first. From then on it
   is saved like anything else. Until then the link stays in the address, and a
   reload opens it again. A program that crashes the page as it opens is not
   saved, so Hazel still opens without the link. */

/** Takes a link that cannot be read out of the address: it opens nothing, so
    there is nothing to wait for. */
let clear_unreadable: unit => unit;
/** Whether leaving the page may save it: not on the crash screen, nor while
    autosave has yet to save what a link opened. */
let may_save_on_leave: (~crashed: bool) => bool;
/** Call after each autosave: takes the saved link out of the address. */
let after_save: (~crashed: bool) => unit;
/** Call before the open slide or mode changes: if autosave has yet to save
    what a link opened, saves it now, unless the page has crashed. */
let before_leaving_slide: (~crashed: bool, ~save: unit => unit) => unit;
/** Whether this page has ever crashed, as after_change was told. */
let has_crashed: ref(bool);
/** Call after each action, with `crashed` if the page was on the crash screen
    before or after it. If the action was the first edit to what a link opened,
    as `changed` says, saves it now. Not on a page that has ever crashed: past
    the crash screen an edit can pass before the program crashes it again, so
    there only a successful autosave counts. */
let after_change:
  (~crashed: bool, ~changed: unit => bool, ~save: unit => unit) => unit;
