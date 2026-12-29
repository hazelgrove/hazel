/* What a type variable refers to. As parsed, it is the name the user
   wrote. Statics names each binding it puts in a context by the place in the
   program that makes it, once, and every copy of the binding keeps that name;
   it resolves each use (Typ.resolve_vars) to the binding it means, so no other
   binding of the same written name is ever read for it, whatever is written
   above or around it.

   A binder inside a type (`poly`, `rec`, `abs`) can keep its written name
   unless it binds across a quotation, where a written name is local to
   the quotation. Capture-avoiding substitution and reading inside an
   earlier copy of a binder can also rename it. */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t;

let compare: (t, t) => int;

/* Agrees with [equal] and [compare], so TyVar serves as a Core Hashtbl key:
   Hashtbl.create((module TyVar)). */
let hash: t => int;

/* A type variable as written. */
let of_written: string => t;

/* Where a binding is made: at a binder in the program, by its id, or in the
   builtins. A PathRoot is a member of a module that has run, by its item's id:
   the types of the items after it still have paths that start at it (`P.T`), but
   it is no variable of their expressions, which have its value. */
type site =
  | Builtin
  | Binder(Id.t)
  | PathRoot(Id.t);

/* The binding written as [x] at the site: a different variable from any made
   at another. */
let at: (string, site) => t;

/* The site of a binding named by `at`; None for any other variable. */
let site: t => option(site);

/* The name the type variable was written as. */
let written: t => string;

/* The name, when the type variable is as written; None for a renaming,
   which no written name refers to. */
let as_written: t => option(string);

/* The name a type binder, written [x] at the pattern of the id, gives its
   mentions: [x] at that site, unless it was given one already. */
let named_at: (t, Id.t) => t;

/* A renaming of [x] that [taken] does not hold of: the first in a fixed
   sequence, so the same type is shown with the same renaming. */
let fresh: (~taken: t => bool, t) => t;

/* Names to print binders of the type variables [xs] apart by: for a
   variable another of [xs] is written as, its written name followed by a
   number, a name none of [xs] is written as and no other of them gets:
   the lowest free when it is first asked for, a renaming starting from
   its own number. Any other variable, in [xs] or not, gets its written
   name. */
let written_apart: (list(t), t) => string;
