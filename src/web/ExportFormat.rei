let message: string;
exception Refused;
let write: Yojson.Safe.t => Yojson.Safe.t;
/* Raises Refused on a missing, incompatible or unreadable envelope. */
let read: (Yojson.Safe.t => 'a, string) => 'a;
let write_sexp: ('a => Sexplib.Sexp.t, 'a) => Sexplib.Sexp.t;
let read_sexp: (Sexplib.Sexp.t => 'a, Sexplib.Sexp.t) => 'a;
