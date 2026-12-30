/* RULE (the page, §5). What is known of a value beside its type: which thing it
   is, `σ@P`, and which things its parts are. It is no type. Two types are
   compared without it, and it only says whose types a module has.

   [at]: a path to the thing. The names in it are those of the places where it
   was bound. They can have gone out of scope since ([Path.here] asks that): two
   parts at one such path are one thing still. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  at: option(TermBase.typ_t),
  parts,
}
and parts =
  | Nothing
  /* Of a tuple, in the order of the entries of its type. */
  | Entries(list(t))
  /* Of a module: those of its values of which something is known. */
  | Members(list((string, t)))
  /* Of what a function gives, whatever it is given. */
  | Result(t)
  /* Of each element of a list. */
  | Elements(t);

let nothing: t;
let is_nothing: t => bool;
let at: TermBase.typ_t => t;

/* Nothing is kept of parts of which nothing is known. */
let entries: list(t) => t;
let members: list((string, t)) => t;
let result: t => t;
let elements: t => t;

/* What is known of a part. */
let entry: (t, int) => t;
let member: (t, string) => t;
let result_of: t => t;
let element_of: t => t;

/* [f] of each path in it, None if that is not kept. */
let map: (~f: TermBase.typ_t => option(TermBase.typ_t), t) => t;

/* What both have at one place. [same]: whether two paths are one. */
let common: (~same: (TermBase.typ_t, TermBase.typ_t) => bool, t, t) => t;
