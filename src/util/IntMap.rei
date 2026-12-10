/* Ptmap (Patricia-tree maps on int keys), plus the converters `[@deriving]`
   expects. Serialized as a list of (key, value) pairs. */

include (module type of {
  include Ptmap;
});

let pp: ((Format.formatter, 'a) => unit, Format.formatter, t('a)) => unit;
let of_list: list((int, 'v)) => t('v);
let sexp_of_t: ('v => Sexplib.Sexp.t, t('v)) => Sexplib.Sexp.t;
let t_of_sexp: (Sexplib.Sexp.t => 'v, Sexplib.Sexp.t) => t('v);
let yojson_of_t: ('v => Yojson.Safe.t, t('v)) => Yojson.Safe.t;
let t_of_yojson: (Yojson.Safe.t => 'v, Yojson.Safe.t) => t('v);
