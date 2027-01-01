/* Unique identifiers for tiles and terms. See the FAQ in Id.re. */

type t = Uuidm.t;

let sexp_of_t: t => Sexplib.Sexp.t;
let t_of_sexp: Sexplib.Sexp.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let t_of_yojson: Yojson.Safe.t => t;

/* Renders as the OCaml expression `Haz3lcore.Id.v("<uuid>")`, which
   generated exercise and derivation files compile. */
let pp: (Format.formatter, t) => unit;
let show: t => string;

let mk: unit => t;
/* An id source independent of mk's, its counter starting just after
   (~hi, ~lo) (~lo in [0, 2^30), ~hi in [0, 2^28), else Invalid_argument).
   For tests that need to reach the counter's wrap. */
let minter: (~lo: int=?, ~hi: int=?, unit, unit) => t;
let next: t => t;
let mk_str: string => t;
/* Deterministic derivation from a base id. Distinct salts give independent
   streams that collide neither with each other nor with `next` chains. */
let derive: (~salt: string, t) => t;
/* Ids of nodes the statics adds that the program does not show: derived as
   above, but recognizable by is_implicit. */
let derive_implicit: (~salt: string, t) => t;
let is_implicit: t => bool;
/* A fresh implicit id, for re-iding an implicit node. */
let mk_implicit: unit => t;

let compare: (t, t) => int;
let equal: (t, t) => bool;
let hash: t => int;
let to_string: (~upper: bool=?, t) => string;
let of_string: (~pos: int=?, string) => option(t);
/* Raises on a string that is not a UUID. */
let v: string => t;

let str3: t => string;
let str8: t => string;
let cls: t => string;

module Key: {
  type nonrec t = t;
  let pp: (Format.formatter, t) => unit;
  let show: t => string;
  let sexp_of_t: t => Sexplib.Sexp.t;
  let t_of_sexp: Sexplib.Sexp.t => t;
  let yojson_of_t: t => Yojson.Safe.t;
  let t_of_yojson: Yojson.Safe.t => t;
  let compare: (t, t) => int;
  let hash: t => int;
  type comparator_witness;
  let comparator: Comparator.t(t, comparator_witness);
};

/* Tree forms, for the same reason as MapUtil: ids end up inside values
   that cross the worker boundary by Marshal. */
module Set: {
  include (module type of Set.Make_tree(Key));

  let mem: (t, Key.t) => bool;
  let add: (t, Key.t) => t;
  let is_subset: (t, ~of_: t) => bool;
  let is_empty: t => bool;
  let to_list: t => list(Key.t);
  let union: (t, t) => t;
  let diff: (t, t) => t;
  let inter: (t, t) => t;
  let equal: (t, t) => bool;
  let length: t => int;
  let fold: (t, ~init: 'acc, ~f: ('acc, Key.t) => 'acc) => 'acc;
  let iter: (t, ~f: Key.t => unit) => unit;
  let filter: (t, ~f: Key.t => bool) => t;
  let exists: (t, ~f: Key.t => bool) => bool;
  let remove: (t, Key.t) => t;
};

module Map: {
  include (module type of MapUtil.Make(Key));

  /* A map of all the table's bindings, built in linear time. */
  let of_table: Hashtbl.t(Key.t, 'a) => t('a);

  /* Prints only the empty map; raises on any other. */
  let pp: ('a, Format.formatter, t('b)) => unit;
};

let invalid: t;
/* Marks a trivial (empty) function application. */
let nullary_ap_flag: t;
let is_nullary_ap_flag: list(t) => bool;

/* Union-find over ids. */
module Uf: {
  type store('a);
  let init: unit => store('a);
  let add: (t, 'a, store('a)) => unit;
  let get: (t, store('a)) => 'a;
  let get_opt: (t, store('a)) => option('a);
  let set: (t, 'a, store('a)) => unit;
  let merge: (('a, 'a) => 'a, t, t, store('a)) => unit;
};
