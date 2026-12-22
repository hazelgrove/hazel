/* Merkle hash of a type, ignoring ids and remembered per type object in a
   JS WeakMap. */

type t = (int, int, int);

let of_int: int => t;
let of_string: string => t;
let combine: (int, list(t)) => t;
let hash: TermBase.Typ.t => option(t);
