open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The ids of the `=` tiles of the one labeled tuple pattern or product type
   in `program`'s statics, and the term to mark */
let labeled_tuple = (map: Statics.Map.t): (Any.t, list(Id.t)) =>
  switch (
    Id.Map.fold(map, ~init=None, ~f=(~key as _, ~data as info: Info.t, found) =>
      switch (info) {
      | InfoPat({user_term: {term: Tuple(entries), _} as p, _}) =>
        Some((Pat(p): Any.t, TupleEntry.eq_ids(entries)))
      | InfoTyp({user_term: {term: Prod(entries), _} as t, _}) =>
        Some((Typ(t): Any.t, TupleEntry.eq_ids(entries)))
      | InfoExp(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoLabel(_)
      | InfoDrv(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | Secondary(_) => found
      }
    )
  ) {
  | Some(found) => found
  | None => fail("no labeled tuple pattern or product type")
  };

/* append_mark_any marks a tuple pattern or product type at its `=` tiles,
   which its info also owns */
let marks_eq_tiles = (name, program) =>
  test_case(
    name,
    `Quick,
    () => {
      let map = statics(parse_exp(program));
      let (tuple, eq_ids) = labeled_tuple(map);
      let map = StaticsBase.append_mark_any(map, tuple, [Mark.IsMulti]);
      check(
        Alcotest.list(Alcotest.int),
        "marks at each =",
        List.map(eq_ids, ~f=_ => 1),
        List.map(eq_ids, ~f=id =>
          switch (Statics.Map.lookup(id, map)) {
          | Some(info) => List.length(Info.marks_of(info))
          | None => fail("no info at an =")
          }
        ),
      );
    },
  );

let tests = (
  "StaticsBase",
  [
    marks_eq_tiles(
      "append_mark_any marks a tuple pattern's = tiles",
      "fun (a=x, b=y) -> x + y",
    ),
    marks_eq_tiles(
      "append_mark_any marks a product type's = tiles",
      "(a=1, b=2) : (a=Int, b=Int)",
    ),
  ],
);
