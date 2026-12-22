/* What printing a term keeps, to compare a term with its print read back. */

/* The term in a normal form: its type variables named apart as the printer
   names them (see Any.written_apart), what a print doesn't show dropped, and
   what prints alike written one way. */
let form: Any.t => Any.t;

/* Equal up to what printing a term and reading it back loses: whether two
   terms have the same `form`. */
let equal: Equality.equality;
