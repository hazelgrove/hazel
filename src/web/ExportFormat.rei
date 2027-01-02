let version: int;
let alert: string => unit;
let export_message: string;
let message: string;
exception Refused;
let write: Yojson.Safe.t => Yojson.Safe.t;
/* Raises Refused on a missing, incompatible or unreadable envelope. */
let read: (Yojson.Safe.t => 'a, string) => 'a;
