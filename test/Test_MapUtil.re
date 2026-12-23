open Alcotest;
open Util;

let m = Maps.StringMap.of_alist_exn([("a", 1), ("b", 2)]);
let sexp = Sexplib.Sexp.of_string("((a 1) (b 2))");
let json = Yojson.Safe.from_string({|[["a",1],["b",2]]|});

let tests = (
  "MapUtil",
  [
    test_case("sexp_of_t writes (key value) pairs", `Quick, () =>
      check(
        string,
        "sexp",
        Sexplib.Sexp.to_string(sexp),
        Sexplib.Sexp.to_string(Maps.StringMap.sexp_of_t(sexp_of_int, m)),
      )
    ),
    test_case("t_of_sexp reads (key value) pairs", `Quick, () =>
      check(
        list(pair(string, int)),
        "bindings",
        [("a", 1), ("b", 2)],
        Maps.StringMap.to_alist(Maps.StringMap.t_of_sexp(int_of_sexp, sexp)),
      )
    ),
    test_case("yojson_of_t writes [key, value] pairs", `Quick, () =>
      check(
        string,
        "json",
        Yojson.Safe.to_string(json),
        Yojson.Safe.to_string(
          Maps.StringMap.yojson_of_t(
            Ppx_yojson_conv_lib.Yojson_conv.yojson_of_int,
            m,
          ),
        ),
      )
    ),
    test_case(
      "t_of_yojson keeps the last binding of a repeated key", `Quick, () =>
      check(
        list(pair(string, int)),
        "bindings",
        [("a", 3), ("b", 2)],
        Maps.StringMap.to_alist(
          Maps.StringMap.t_of_yojson(
            Ppx_yojson_conv_lib.Yojson_conv.int_of_yojson,
            Yojson.Safe.from_string({|[["a",1],["b",2],["a",3]]|}),
          ),
        ),
      )
    ),
    test_case("Marshal round-trips a map", `Quick, () =>
      check(
        list(pair(string, int)),
        "bindings",
        [("a", 1), ("b", 2)],
        Maps.StringMap.to_alist(
          Stdlib.Marshal.from_string(Stdlib.Marshal.to_string(m, []), 0),
        ),
      )
    ),
    test_case("of_list keeps the last binding of a repeated key", `Quick, () =>
      check(
        list(pair(string, int)),
        "bindings",
        [("a", 3), ("b", 2)],
        Maps.StringMap.to_alist(
          Maps.StringMap.of_list([("a", 1), ("b", 2), ("a", 3)]),
        ),
      )
    ),
    test_case(
      "add_all keeps both maps' keys and combines (existing, added) on a shared key",
      `Quick,
      () =>
      check(
        list(pair(string, string)),
        "bindings",
        [("a", "a1"), ("b", "b1+b2"), ("c", "c2")],
        Maps.StringMap.to_alist(
          Maps.StringMap.add_all(
            Maps.StringMap.of_alist_exn([("a", "a1"), ("b", "b1")]),
            Maps.StringMap.of_alist_exn([("b", "b2"), ("c", "c2")]),
            ~combine=(~key as _, existing, added) =>
            existing ++ "+" ++ added
          ),
        ),
      )
    ),
    test_case(
      "Id.Map iterates keys in Id.compare order, whatever the insertion order",
      `Quick,
      () => {
        let ids = List.init(50, ~f=i => Id.mk_str(Int.to_string(i * 7919)));
        let sorted = List.sort(ids, ~compare=Id.compare);
        let map =
          List.fold_left(List.rev(ids), ~init=Id.Map.empty, ~f=(map, id) =>
            Id.Map.set(map, ~key=id, ~data=())
          );
        let keys = List.map(Id.Map.to_alist(map), ~f=fst);
        check(bool, "to_alist", true, List.equal(Id.equal, sorted, keys));
        check(
          bool,
          "fold",
          true,
          List.equal(
            Id.equal,
            sorted,
            List.rev(
              Id.Map.fold(map, ~init=[], ~f=(~key, ~data as _, acc) =>
                [key, ...acc]
              ),
            ),
          ),
        );
        check(
          bool,
          "min_elt_exn",
          true,
          Id.equal(List.hd_exn(sorted), fst(Id.Map.min_elt_exn(map))),
        );
      },
    ),
    test_case(
      "Id.Map.add_all combines (existing, added) on a shared id",
      `Quick,
      () => {
        let a = Id.mk_str("a");
        let b = Id.mk_str("b");
        let c = Id.mk_str("c");
        let merged =
          Id.Map.add_all(
            Id.Map.of_alist_exn([(a, "a1"), (b, "b1")]),
            Id.Map.of_alist_exn([(b, "b2"), (c, "c2")]),
            ~combine=(~key as _, existing, added) =>
            existing ++ "+" ++ added
          );
        check(
          list(string),
          "values by id",
          ["a1", "b1+b2", "c2"],
          List.map([a, b, c], ~f=id => Id.Map.find_exn(merged, id)),
        );
      },
    ),
    test_case(
      "equal compares keys and values",
      `Quick,
      () => {
        let equal = Maps.StringMap.equal(Int.equal);
        check(
          bool,
          "same bindings",
          true,
          equal(m, Maps.StringMap.of_list([("b", 2), ("a", 1)])),
        );
        check(
          bool,
          "different value",
          false,
          equal(m, Maps.StringMap.of_list([("a", 1), ("b", 3)])),
        );
        check(
          bool,
          "different keys",
          false,
          equal(m, Maps.StringMap.of_list([("a", 1)])),
        );
      },
    ),
    test_case(
      "Poly.equal works on a map (it holds no comparator closures)",
      `Quick,
      () => {
        check(
          bool,
          "equal",
          true,
          Poly.equal(m, Maps.StringMap.of_alist_exn([("a", 1), ("b", 2)])),
        );
        check(
          bool,
          "unequal",
          false,
          Poly.equal(m, Maps.StringMap.of_list([("a", 1)])),
        );
      },
    ),
    test_case(
      "pp writes one `key -> value` line per binding, ascending", `Quick, () =>
      check(
        string,
        "pp",
        "\"a\" -> 1\n\"b\" -> 2\n",
        Format.asprintf("%a", Maps.StringMap.pp(Format.pp_print_int), m),
      )
    ),
    test_case("key_set is a set over the key's own comparator", `Quick, () =>
      check(
        bool,
        "String.Set.equal",
        true,
        String.Set.equal(
          Maps.StringMap.key_set(m),
          String.Set.of_list(["a", "b"]),
        ),
      )
    ),
    test_case(
      "Id.Map.key_set is an Id.Set",
      `Quick,
      () => {
        let id = Id.mk();
        let ids: Id.Set.t =
          Id.Map.key_set(Id.Map.singleton(id, ())) |> Set.to_tree;
        check(bool, "Id.Set.mem", true, Id.Set.mem(ids, id));
      },
    ),
  ],
);
