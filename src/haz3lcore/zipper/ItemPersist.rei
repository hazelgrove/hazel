/* The caller stores t and all changed definitions in one transaction. */
type store = {
  get: string => option(string),
  set: (string, string) => unit,
  remove: string => unit,
};
[@deriving sexp]
type t;
/* Immutable keys referenced by this list, in order. */
let keys: t => list(string);
let is_key: string => bool;
/* Copy every referenced item to a fresh key so a recovered slide never
   shares deletable items with another slide. */
let clone:
  (~get: string => option(string), ~put: (string, string) => unit, t) => t;
/* Saving with the preceding snapshot reuses items equal down to their
   ids and removes those no longer named. */
type saved;
let save: (~store: store, ~prev: option(saved), Zipper.t) => (t, saved);
/* A failed decode falls back to the text, a missing item to a hole.
   Only an exact load returns a snapshot safe for the next autosave. */
let load: (~store: store, ~root: Sort.t, t) => (Zipper.t, option(saved));
