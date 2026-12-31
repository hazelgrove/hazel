/* Foreign data, kept beside the program by a ForeignRef's id (see
   ForeignStore.re). Not persisted. */
/* how many writes there have been: changes when the store does */
let version: ref(int);
/* Monotone across snapshots, including reads that fall back to init. */
let read_count: unit => int;
let find: string => option(Exp.t);
/* the stored value, else init */
let get: (string, ~init: Exp.t) => Exp.t;
let set: (string, Exp.t) => unit;
/* every entry, sorted by id: the copy an eval worker's run is sent */
let snapshot: unit => list((string, Exp.t));
/* make the store exactly these entries (the eval worker, from its copy) */
let replace_all: list((string, Exp.t)) => unit;
