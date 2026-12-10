/* A Core map in tree form, plus the converters `[@deriving (show, yojson)]`
   expects of a type that contains one. See MapUtil.re for why tree form.

   Serialized as a list of (key, value) pairs, sexp and JSON alike. */

module type Key = {
  [@deriving (show, sexp, yojson)]
  type t;
  include Comparator.S with type t := t;
};

module Make:
  (K: Key) =>
   {
    include (module type of Map.Make_tree(K));

    let pp: ((Format.formatter, 'v) => unit, Format.formatter, t('v)) => unit;

    /* A repeated key keeps its last binding, as Stdlib's `of_list` does. */
    let of_list: list((K.t, 'v)) => t('v);

    /* Adds every binding of `added` to `map`; `combine` resolves a key both
       hold. Costs O(|added| log |map|): unlike `merge_skewed`, it never walks
       `map`, so it suits folding small maps into a growing one. */
    let add_all:
      (t('v), t('v), ~combine: (~key: K.t, 'v, 'v) => 'v) => t('v);

    /* `t_of_sexp` raises on a repeated key; `t_of_yojson` keeps the last
       binding, as `of_list` does. */
    let yojson_of_t: ('v => Yojson.Safe.t, t('v)) => Yojson.Safe.t;
    let t_of_yojson: (Yojson.Safe.t => 'v, Yojson.Safe.t) => t('v);
  };
