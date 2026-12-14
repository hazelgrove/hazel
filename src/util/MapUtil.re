open Ppx_yojson_conv_lib.Yojson_conv;

/* A Core map in tree form, plus the converters `[@deriving (show, yojson)]`
   expects of a type that contains one.

   Tree form because a map built with Core's `Map.Make` carries its
   comparator, which is made of closures: Marshal (the worker transport)
   rejects it, and polymorphic equality raises on it. A tree holds only keys
   and values, and every accessor is specialised to the key here instead.

   Serialized as a list of (key, value) pairs, sexp and JSON alike. */

module type Key = {
  [@deriving (show, sexp, yojson)]
  type t;
  include Comparator.S with type t := t;
};

/* Uses the key's own comparator, so a map's keys and a set of the same
   key type share a comparator witness (`key_set` gives that set). */
module Make = (K: Key) => {
  include Map.Make_tree(K);

  let pp = (pp_v, f, map) =>
    iteri(map, ~f=(~key, ~data) =>
      Format.fprintf(f, "%a -> %a@\n", K.pp, key, pp_v, data)
    );

  /* A repeated key keeps its last binding, as Stdlib's `of_list` does. */
  let of_list = bindings =>
    of_alist_reduce(bindings, ~f=(_, latest) => latest);

  /* Adds every binding of `added` to `map`; `combine` resolves a key both
     hold. Costs O(|added| log |map|). Unlike `merge_skewed`, it never walks
     `map`, so it suits folding small maps into a growing one. */
  let add_all = (map, added, ~combine) =>
    fold(added, ~init=map, ~f=(~key, ~data, acc) =>
      update(
        acc,
        key,
        ~f=
          fun
          | None => data
          | Some(existing) => combine(~key, existing, data),
      )
    );

  /* `t_of_sexp` (from `Map.Make_tree`) raises on a repeated key, while
     `t_of_yojson` below keeps the last binding, as `of_list` does. */
  [@deriving yojson]
  type binding('v) = (K.t, 'v);

  let yojson_of_t = (yojson_of_v, map) =>
    map |> to_alist |> yojson_of_list(yojson_of_binding(yojson_of_v));
  let t_of_yojson = (v_of_yojson, yojson) =>
    yojson |> list_of_yojson(binding_of_yojson(v_of_yojson)) |> of_list;
};
