open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The ids of the `=` tiles of the one labeled tuple pattern or product type
   in `program`'s statics, and the term to mark */
let labeled_tuple = (map: Statics.Map.t): (Any.t, list(Id.t)) =>
  switch (
    Id.Map.fold(map, ~init=None, ~f=(~key as _, ~data as info: Info.t, found) =>
      switch (info) {
      | InfoPat({ user_term: { term: Tuple(entries), _ } as p, _ }) =>
        Some((Pat(p): Any.t, TupleEntry.eq_ids(entries)))
      | InfoTyp({ user_term: t, _ }) =>
        switch (Language.Typ.written_term(t)) {
        | Prod(entries) =>
          Some((Typ(t): Any.t, TupleEntry.eq_ids(entries)))
        | _ => found
        }
      | InfoExp(_)
      | InfoPat(_)
      | InfoLabel(_)
      | InfoDrv(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoHyp(_)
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

/* The one type pattern in `program`'s statics */
let type_pattern = (map: Statics.Map.t): TPat.t =>
  switch (
    Id.Map.fold(map, ~init=None, ~f=(~key as _, ~data as info: Info.t, found) =>
      switch (info) {
      | InfoTPat({ user_term, _ }) => Some(user_term)
      | InfoExp(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoLabel(_)
      | InfoDrv(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoHyp(_)
      | InfoMPat(_)
      | Secondary(_) => found
      }
    )
  ) {
  | Some(found) => found
  | None => fail("no type pattern")
  };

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
    test_case(
      "append_mark_any marks a type pattern",
      `Quick,
      () => {
        let map = statics(parse_exp("type T = Int in 1"));
        let tp = type_pattern(map);
        let map =
          StaticsBase.append_mark_any(map, TPat(tp), [Mark.IsMulti]);
        check(
          Alcotest.int,
          "one mark",
          1,
          switch (Statics.Map.lookup(TPat.rep_id(tp), map)) {
          | Some(info) => List.length(Info.marks_of(info))
          | None => fail("no info at the type pattern")
          },
        );
      },
    ),
    test_case(
      "A labeled tuple applied as a pattern is marked at its = tiles",
      `Quick,
      () => {
        /* case 1 | (a=x, b=y)(z) => 1 end, without parentheses around the
           tuple, as a term built rather than parsed may be */
        let map =
          statics(
            IdTagged.FreshGrammar.(
              Exp.match(
                Exp.int(1),
                [
                  (
                    Pat.ap(
                      Pat.tuple_entries([
                        Pat.labeled("a", Pat.var("x")),
                        Pat.labeled("b", Pat.var("y")),
                      ]),
                      Pat.var("z"),
                    ),
                    Exp.int(1),
                  ),
                ],
              )
            ),
          );
        let (_, eq_ids) = labeled_tuple(map);
        check(
          Alcotest.list(Alcotest.bool),
          "ExpectedConstructor at each =",
          List.map(eq_ids, ~f=_ => true),
          List.map(eq_ids, ~f=id =>
            switch (Statics.Map.lookup(id, map)) {
            | Some(info) =>
              List.exists(Info.marks_of(info), ~f=mark =>
                Mark.Variants.to_rank(mark)
                == Mark.Variants.expectedconstructor.rank
              )
            | None => fail("no info at an =")
            }
          ),
        );
      },
    ),
  ],
);
