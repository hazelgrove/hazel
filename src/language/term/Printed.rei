/* What a correct print of a term keeps, to compare a term with its print read
   back. */

/* The term in a normal form: its type variables named apart as the printer
   names them (see Any.written_apart), what a correct print loses dropped,
   and what prints alike written one way. */
let form: Any.t => Any.t;

/* The parts of an annotation preserved by printing. */
let annotation_key: IdTagged.IdTag.t => (option(string), bool);

/* Equal up to what a correct print loses: whether two terms have the same
   `form`. A printer that loses more makes a term differ from its print read
   back. Tests that compare the two are there to find that, so it is mended in
   the printer and not overlooked here. */
let equal: Equality.equality;
