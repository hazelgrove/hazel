/* Merkle hash of a type, ignoring ids and remembered per type object. None if
   the type may hold an expression. */

type t = (int, int, int);

let of_int: int => t;
let of_string: string => t;
let combine: (int, list(t)) => t;
let hash: TermBase.Typ.t => option(t);

/* What is known of each type object, by the object itself. A type whose names
   are resolved can hold one object in many places, and be huge to walk through
   for its few objects: a function of a type that goes through such a table
   takes each once. */
type table('a) = Util.WeakTable.t(TermBase.Typ.t, 'a);
let table: unit => table('a);
let find: (table('a), TermBase.Typ.t) => option('a);
let set: (table('a), TermBase.Typ.t, 'a) => unit;
let find_or_add: (table('a), TermBase.Typ.t, unit => 'a) => 'a;
/* `f`, called once for each type object, for as long as the function it gives
   is used. What `f` does with a type must not depend on where the type is. Its
   first argument, a `continue` say, must be the same one, in effect, for all. */
let once: (('b, TermBase.Typ.t) => 'a, 'b, TermBase.Typ.t) => 'a;
