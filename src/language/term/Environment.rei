[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type binding('a) = (Var.t, 'a);
type t('a) =
  | Empty
  | E({
      id: Util.Id.t,
      binding: binding('a),
      prev_env: t('a),
      cached_search_tree: Util.Maps.StringMap.t('a),
    })
  /* A theorem's statement as it was recorded there, with the values and types
     of that run, by the id of the theorem's name. It is no variable's value:
     only lookup_fact finds it. */
  | Fact({
      id: Util.Id.t,
      fact: (Util.Id.t, 'a),
      prev_env: t('a),
      cached_search_tree: Util.Maps.StringMap.t('a),
    });
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type serialized_t'('a, 'b) =
  | EmptyS
  | ES({
      id: Util.Id.t,
      binding: (Var.t, 'a),
      prev_env: 'b,
    })
  | FactS({
      id: Util.Id.t,
      fact: (Util.Id.t, 'a),
      prev_env: 'b,
    });
let extend: (~id: Util.Id.t=?, t('a), (Var.t, 'a)) => t('a);
let extend_fact: (~id: Util.Id.t=?, t('a), (Util.Id.t, 'a)) => t('a);
[@deriving (show({ with_path: false }), sexp, yojson)]
type serialized_t('a) =
  | A(serialized_t'('a, serialized_t('a)));
let pp: ((Format.formatter, 'a) => unit, Format.formatter, t('a)) => unit;
let sexp_of_t: ('a => Sexplib.Sexp.t, t('a)) => Sexplib0.Sexp.t;
let t_of_sexp: (Sexplib.Sexp.t => 'a, Sexplib.Sexp.t) => t('a);
let yojson_of_t:
  ('a => Yojson.Safe.t, t('a)) => Ppx_yojson_conv_lib.Yojson.Safe.t;
let t_of_yojson: (Yojson.Safe.t => 'a, Yojson.Safe.t) => t('a);
let id_equal: (t('a), t('a)) => bool;
let equal: ('a, t('b), t('b)) => bool;
let empty: t('a);
let add_bindings: (t('a), list(binding('a))) => t('a);
let of_bindings: list(binding('a)) => t('a);
/* Rebuilding creates fresh identities. Share one memo across a single
   mapping, comparing prefixes by physical equality or by id. */
type memo('a, 'b);
let memo: (~same: (t('a), t('a)) => bool) => memo('a, 'b);
let map: (~memo: memo('a, 'b)=?, 'a => 'b, t('a)) => t('b);
let fold: (((Var.t, 'a), 'b) => 'b, 'b, t('a)) => 'b;
let lookup: (t('a), Var.t) => option('a);
let lookup_fact: (t('a), Util.Id.t) => option('a);
let of_list: list(binding('a)) => t('a);
let to_list: t('a) => list(binding('a));
