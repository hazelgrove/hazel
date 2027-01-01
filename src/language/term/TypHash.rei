/* Merkle hash of a type, ignoring ids and remembered per type object
   (ObjectTable). */

type t = (int, int, int);

let of_int: int => t;
let of_string: string => t;
let combine: (int, list(t)) => t;
let hash: TermBase.Typ.t => option(t);

/* Typ.hash_for_cast also hashes the sites of signature holes. Its memo
   table must live exactly as long as the ordinary hashes. */
let remember_cast: (TermBase.Typ.t, unit => option(t)) => option(t);

/* Recreate a global cache when the name numbering changes. Call only at
   module initialization, since the reset keeps the cache for the session. */
let global_cache: (unit => 'a) => ref('a);

/* At the start of statics or evaluation, forget names above the limit.
   Existing answers keyed by hash may miss, since numbers keep increasing. */
let start_over: unit => unit;
/* For tests. */
let names_kept: int;
let names_known: unit => int;
