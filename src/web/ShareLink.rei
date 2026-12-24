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
/** When the address bar holds a share link, runs `save` and clears the link
    from the address bar once every IndexedDB write it starts has committed. */
let persist_and_clear: (unit => unit) => unit;
