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

/* What a link opens is first saved by autosave, after a second of quiet, by
   which time its program has been checked and evaluation has begun to show. A
   program that crashes the page on the way is not saved, so Hazel still opens
   without the link. Until then the link stays in the address, and a reload
   opens it again. */

/** Whether leaving the page may save it: not on the crash screen, nor while
    autosave has yet to save what a link opened. */
let may_save_on_leave: (~crashed: bool) => bool;
/** Call after each autosave: takes the saved link out of the address. */
let after_save: (~crashed: bool) => unit;
/** Call before the open slide or mode changes: if autosave has yet to save
    what a link opened, saves it now, unless the page has crashed. */
let before_leaving_slide: (~crashed: bool, ~save: unit => unit) => unit;
