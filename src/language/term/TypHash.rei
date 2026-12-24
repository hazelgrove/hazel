/* Merkle hash of a type, ignoring ids and remembered per type object in a
   JS WeakMap. */

type t = (int, int, int);

let of_int: int => t;
let of_string: string => t;
let combine: (int, list(t)) => t;
let hash: TermBase.Typ.t => option(t);

/* Forget the names hashed so far, if they are more than [names_kept]: a session
   goes on for days, and each name it ever had is one. Two hashes of a type, one
   from before and one from after, differ, so this is called where a run of
   statics or an evaluation starts and never in one, where a type hashed before
   may be compared with one hashed after. What is remembered by hash from run to
   run stays right, as no hash comes up again for another type; it is only not
   found. */
let start_over: unit => unit;
let names_kept: int;
/* For tests. */
let names_known: unit => int;
