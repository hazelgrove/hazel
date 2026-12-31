open Alcotest;
module IdentityTable = Util.IdentityTable;
module Bigint = Util.Bigint;

/* Util.IdentityTable: a table keyed by an object's identity, in a JS
   WeakMap. (2681/F15, F16, F17) */

/* A key that is not a JS object is never remembered, and none of the
   operations throws on it. Before F15's fix, replace threw a TypeError
   on a string: Obj.is_block says "not a number", not "an object". */
let ignored = (name: string, key: 'k) =>
  test_case(
    name ++ " is not remembered",
    `Quick,
    () => {
      let table: IdentityTable.t('k, int) = IdentityTable.create();
      IdentityTable.replace(table, key, 1);
      check(
        option(int),
        "not found",
        None,
        IdentityTable.find_opt(table, key),
      );
      IdentityTable.remove(table, key);
      check(
        bool,
        "and no map was made for it",
        false,
        IdentityTable.allocated(table),
      );
    },
  );

let tests = (
  "IdentityTable",
  [
    test_case(
      "an object is found again as itself, not as its equal",
      `Quick,
      () => {
        let table: IdentityTable.t(ref(int), int) = IdentityTable.create();
        let k = ref(0);
        let k' = ref(0);
        IdentityTable.replace(table, k, 1);
        check(
          option(int),
          "found",
          Some(1),
          IdentityTable.find_opt(table, k),
        );
        check(
          option(int),
          "an equal object is another key",
          None,
          IdentityTable.find_opt(table, k'),
        );
        IdentityTable.replace(table, k, 2);
        check(
          option(int),
          "replaced",
          Some(2),
          IdentityTable.find_opt(table, k),
        );
        IdentityTable.replace(table, k', 3);
        check(
          option(int),
          "the first is kept",
          Some(2),
          IdentityTable.find_opt(table, k),
        );
        check(
          option(int),
          "beside the second",
          Some(3),
          IdentityTable.find_opt(table, k'),
        );
      },
    ),
    test_case(
      "a function is a key",
      `Quick,
      () => {
        let table: IdentityTable.t(int => int, int) = IdentityTable.create();
        let f = (x: int) => x + 1;
        IdentityTable.replace(table, f, 1);
        check(
          option(int),
          "found",
          Some(1),
          IdentityTable.find_opt(table, f),
        );
      },
    ),
    test_case(
      "remove takes one key out",
      `Quick,
      () => {
        let table: IdentityTable.t(ref(int), int) = IdentityTable.create();
        let k = ref(0);
        let k' = ref(0);
        IdentityTable.replace(table, k, 1);
        IdentityTable.replace(table, k', 2);
        IdentityTable.remove(table, k);
        check(
          option(int),
          "removed",
          None,
          IdentityTable.find_opt(table, k),
        );
        check(
          option(int),
          "the other stays",
          Some(2),
          IdentityTable.find_opt(table, k'),
        );
        IdentityTable.remove(table, k);
        check(
          option(int),
          "removing again does nothing",
          None,
          IdentityTable.find_opt(table, k),
        );
      },
    ),
    test_case(
      "clear empties the table, which is usable after",
      `Quick,
      () => {
        let table: IdentityTable.t(ref(int), int) = IdentityTable.create();
        let k = ref(0);
        IdentityTable.replace(table, k, 1);
        IdentityTable.clear(table);
        check(option(int), "gone", None, IdentityTable.find_opt(table, k));
        IdentityTable.replace(table, k, 2);
        check(
          option(int),
          "found again",
          Some(2),
          IdentityTable.find_opt(table, k),
        );
      },
    ),
    /* (F16) Only replace makes the WeakMap. */
    test_case(
      "an empty table has no map until something is put in it",
      `Quick,
      () => {
        let table: IdentityTable.t(ref(int), int) = IdentityTable.create();
        let k = ref(0);
        check(bool, "new", false, IdentityTable.allocated(table));
        check(
          option(int),
          "nothing found",
          None,
          IdentityTable.find_opt(table, k),
        );
        check(bool, "after a lookup", false, IdentityTable.allocated(table));
        IdentityTable.remove(table, k);
        check(
          bool,
          "after a removal",
          false,
          IdentityTable.allocated(table),
        );
        IdentityTable.replace(table, k, 1);
        check(bool, "after a put", true, IdentityTable.allocated(table));
        IdentityTable.clear(table);
        check(bool, "after clearing", false, IdentityTable.allocated(table));
        check(
          option(int),
          "nothing found in a cleared table",
          None,
          IdentityTable.find_opt(table, k),
        );
        check(
          bool,
          "after a lookup in a cleared table",
          false,
          IdentityTable.allocated(table),
        );
      },
    ),
    /* (2681/F18) The same once the table has made its map. */
    test_case(
      "a table in use ignores a key that is not an object",
      `Quick,
      () => {
        let table: IdentityTable.t(Obj.t, int) = IdentityTable.create();
        let k = Obj.repr(ref(0));
        IdentityTable.replace(table, k, 1);
        check(
          option(int),
          "a string is not found",
          None,
          IdentityTable.find_opt(table, Obj.repr("abc")),
        );
        IdentityTable.remove(table, Obj.repr(3));
        check(
          option(int),
          "removing an int leaves the object",
          Some(1),
          IdentityTable.find_opt(table, k),
        );
      },
    ),
    ignored("an int", 3),
    ignored("a constant constructor", None),
    ignored("the empty list", []),
    ignored("a float", 1.5),
    ignored("a string", "abc"),
    ignored("the empty string", ""),
    /* A big integer past the small-integer range. Whether it is a JS
       bigint (not a WeakMap key) or an object of the bignum library (a
       key) is the library's choice, so this checks only that nothing
       throws and that the table still works. */
    test_case(
      "a big integer does not throw",
      `Quick,
      () => {
        let table: IdentityTable.t(Bigint.t, int) = IdentityTable.create();
        let n = Bigint.of_string("123456789012345678901234567890");
        IdentityTable.replace(table, n, 1);
        ignore(IdentityTable.find_opt(table, n));
        IdentityTable.remove(table, n);
        check(
          option(int),
          "not found after removal",
          None,
          IdentityTable.find_opt(table, n),
        );
      },
    ),
  ],
);
