include (module type of {
  include Ptmap;
});
module Sexp = Sexplib.Sexp;
[@deriving (sexp, yojson)]
type binding('v) = (int, 'v);
let pp: ((Format.formatter, 'a) => unit, Format.formatter, t('a)) => unit;
let of_list: list((int, 'v)) => t('v);
let sexp_of_t: ('v => Sexp.t, t('v)) => Sexp.t;
let t_of_sexp: (Sexp.t => 'v, Sexp.t) => t('v);
let yojson_of_t: ('v => Yojson.Safe.t, t('v)) => Yojson.Safe.t;
let t_of_yojson: (Yojson.Safe.t => 'v, Yojson.Safe.t) => t('v);
