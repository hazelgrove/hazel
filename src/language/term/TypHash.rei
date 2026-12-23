/* Merkle hash of a type, ignoring ids and remembered per type object in a
   JS WeakMap. */

type t = (int, int, int);

let of_int: int => t;
let of_string: string => t;
let combine: (int, list(t)) => t;
let hash: TermBase.Typ.t => option(t);

/* What is known of each type object, by the object itself. A type whose names
   are resolved can hold one object in many places, and be huge to walk through
   for its few objects: a function of a type that goes through such a table
   takes each once. The table holds no object that nothing else does. Without
   JavaScript, where there are no such tables, nothing is remembered. */
type table('a);
let table: unit => table('a);
let find: (table('a), TermBase.Typ.t) => option('a);
let set: (table('a), TermBase.Typ.t, 'a) => unit;
let find_or_add: (table('a), TermBase.Typ.t, unit => 'a) => 'a;
