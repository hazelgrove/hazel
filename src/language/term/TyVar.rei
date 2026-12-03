/* The name of a type variable. Most are as the user wrote them. Statics
   renames a binder whose written name is already bound, so that it cannot
   capture the earlier binding; the renamed binder keeps its written name
   and is numbered apart from it. Its text is its written name; only
   `tag`, for display, tells renamings apart. */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t;

let compare: (t, t) => int;

/* A type variable as written. */
let of_written: string => t;

/* The name the type variable was written as. */
let written: t => string;

/* The name, when the type variable is as written; None for a renaming,
   which no written name refers to. */
let as_written: t => option(string);

/* A renaming of [x] that [taken] does not hold of: the first in a fixed
   sequence, so the same context gives the same renaming. */
let fresh: (~taken: t => bool, t) => t;

/* For display only: a short text telling a renaming apart from its written
   name and from the other renamings of it. None for a written name. */
let tag: t => option(string);
