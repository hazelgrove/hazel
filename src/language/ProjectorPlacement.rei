type t =
  | Inline
  | Sidebar;
let pp: (Format.formatter, t) => unit;
let show: t => string;
let t_of_sexp: Sexp.t => t;
let sexp_of_t: t => Sexp.t;
let t_of_yojson: Yojson.Safe.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let equal: (t, t) => bool;
let toggle: t => t;
let is_sidebar: t => bool;
