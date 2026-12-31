let message: string;
exception Refused;
let write: Yojson.Safe.t => Yojson.Safe.t;
/* Raises Refused on a missing, incompatible or unreadable envelope. */
let read: (Yojson.Safe.t => 'a, string) => 'a;
let download_source: (~filename: string, ~contents: string) => unit;
