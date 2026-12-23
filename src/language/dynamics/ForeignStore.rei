/* Foreign data, kept beside the program by a ForeignRef's id (see
   ForeignStore.re). Not persisted. */
let store: Stdlib.Hashtbl.t(string, Exp.t);
/* how many writes there have been: changes when the store does */
let version: ref(int);
let find: string => option(Exp.t);
/* the stored value, else init */
let get: (string, ~init: Exp.t) => Exp.t;
let set: (string, Exp.t) => unit;
let clear: unit => unit;
let strip: Exp.t => Exp.t;
/* ForeignRef(id, v) ~> (id, v) */
let of_ref: Exp.t => option((string, Exp.t));
