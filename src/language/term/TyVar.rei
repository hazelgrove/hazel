/* The name of a type variable. Most are as the user wrote them. The rest
   are renamings, which keep no binder from capturing a variable it should
   not: statics renames a binder whose written name is already bound
   (shadowing), and substitution renames a binder that would capture a free
   variable of what it substitutes. This is Barendregt's variable
   convention, kept only for the binders that would break it rather than
   for all of them. A renaming keeps its written name and is numbered apart
   from it. Its text is its written name; only `tag`, for display, tells
   renamings apart. */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t;

let compare: (t, t) => int;

/* Agrees with [equal] and [compare], so TyVar serves as a Core Hashtbl key:
   Hashtbl.create((module TyVar)). */
let hash: t => int;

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

/* Names to print binders of the type variables [xs] apart by: for a
   variable another of [xs] is written as, its written name followed by a
   number, a name none of [xs] is written as and no other of them gets; a
   renaming takes its own number where no name has it. Any other variable,
   in [xs] or not, gets its written name. */
let written_apart: (list(t), t) => string;
