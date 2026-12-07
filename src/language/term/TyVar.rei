/* What a type variable refers to. As parsed, it is the name the user
   wrote. Statics resolves each (Typ.resolve_vars) to the binding it means,
   so that no later binding of the same written name can capture it:
   - a binding of a context, by its written name and the site that binds
     it (`at`);
   - a binder of the type it is in, a rec or a forall, by number
     (`bound`).
   A renaming is for display only: where a type is shown and two of its
   binders would print alike, one is numbered apart (Typ.named). Every
   variable keeps the name it was written as, which is its text. */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t;

let compare: (t, t) => int;

/* A type variable as written. */
let of_written: string => t;

/* Where a binding is: a binder in the program, by its id; the builtins;
   or a binder of a type being walked, by how many of them were open when
   it was opened (see Typ.open_binder). */
type site =
  | Builtin
  | Binder(Id.t)
  | Opened(int);

/* The binding written as [x] at the site. Statics names every binding it
   puts in a context this way, so two bindings of one written name are
   different variables wherever they are read, and a type naming one is
   never read as naming the other. */
let at: (string, site) => t;

/* The site of a binding named by `at`; None for any other variable. */
let site: t => option(site);

/* A reference, inside a type, to one of that type's own binders (rec,
   forall): the one [n] of them out from the reference, 0 the innermost,
   written as [x]. Which binder it is does not depend on any name, so
   nothing can capture it, and two such references are equal when their
   numbers are, whatever each is written as. */
let bound: (string, int) => t;

/* The number of a reference made by `bound`; None for any other
   variable. */
let index: t => option(int);

/* The name the type variable was written as. */
let written: t => string;

/* The name, when the type variable is as written; None for a renaming,
   which no written name refers to. */
let as_written: t => option(string);

/* A renaming of [x] that [taken] does not hold of: the first in a fixed
   sequence, so the same type is shown with the same renaming. */
let fresh: (~taken: t => bool, t) => t;

/* For display only: a short text telling a renaming apart from its written
   name and from the other renamings of it. None for a written name. */
let tag: t => option(string);

/* Names to print binders of the type variables [xs] apart by: for a
   variable another of [xs] is written as, its written name followed by a
   number, a name none of [xs] is written as and no other of them gets:
   the lowest free when it is first asked for, a renaming starting from
   its own number. Any other variable, in [xs] or not, gets its written
   name. */
let written_apart: (list(t), t) => string;
