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
/* In-memory pieces shared with the editor. Saving with the preceding
   snapshot reuses unchanged items and removes those no longer named. */
type saved;
let save: (~store: store, ~prev: option(saved), Zipper.t) => (t, saved);
/* A missing item fails the load. If the zipper format has changed, read
   the backup text instead and return no reusable snapshot. */
let load:
  (~store: store, ~root: Sort.t, t) => option((Zipper.t, option(saved)));
