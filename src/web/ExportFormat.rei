let message: string;
exception Refused;
let decode_import: (string => 'a, string) => 'a;
/* Raises Refused on a missing, incompatible or unreadable file. */
let read: (Yojson.Safe.t => 'a, string) => 'a;
let write_sexp: ('a => Sexplib.Sexp.t, 'a) => Sexplib.Sexp.t;
let read_sexp: (Sexplib.Sexp.t => 'a, Sexplib.Sexp.t) => 'a;
