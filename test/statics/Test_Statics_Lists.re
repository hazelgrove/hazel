open Test_Statics_Prelude;
open FTemp;
open Alcotest;
open Typ;

let tests = (
  "Statics.Lists",
  [
    test_case("A @ A", `Quick, () => {
      annotated_tree_test(
        "A @ A",
        list(unknown(Internal)),
        FIError.Exp.(
          let a =
            constructor(
              ~ann=Some(Marks([FreeConstructor("A")])),
              "A",
              None,
            );
          list_concat(~ty=FIError.Typ.unknown(SynSwitch), a, a)
        ),
      )
    }),
    test_case("Free variable list concatenation", `Quick, () => {
      annotated_tree_test(
        "a @ a",
        list(unknown(Internal)),
        FIError.Exp.(
          let a = var(~ann=Some(Marks([Free("a")])), "a");
          list_concat(~ty=FIError.Typ.unknown(SynSwitch), a, a)
        ),
      )
    }),
    inconsistent_typecheck("list cons inconsistent tail", {|1::["str"]|}),
    fully_consistent_typecheck(
      "list cons consistent tail",
      {|1::[2]|},
      Some(list(int())),
    ),
    /* Marks are left unconstrained here: the missing mark is #2305. */
    synthesizes(
      "list of inconsistent types synthesizes a list of unknown (#1716)",
      {|[1, ""]|},
      Some(list(unknown(Internal))),
    ),
    test_case(
      "unrefined list pattern keeps unlabeled tuple expectation",
      `Quick,
      () => {
        let exp =
          parse_exp({|let [(_=x, _=y)] = (1, 2) :: [("a", "b")] in x|});
        let s = statics(exp);
        let pat_info =
          Language.Id.Map.fold(
            s, ~init=None, ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
            switch (info) {
            | InfoPat({ user_term: { term: Tuple(_), _ }, _ } as info) =>
              Some(info)
            | _ => acc
            }
          )
          |> Option.value_exn;
        let has_only_unlabeled =
          switch (Language.Grammar.written(pat_info.ana).term) {
          | Prod(entries) =>
            List.for_all(
              entries,
              ~f=
                fun
                | Unlabeled(_) => true
                | Labeled(_) => false,
            )
          | _ => false
          };
        check(
          Alcotest.bool,
          "ana stays unlabeled (Int, Int), not (_=Int, _=Int)",
          true,
          has_only_unlabeled,
        );
      },
    ),
    test_case(
      "unrefined cons pattern keeps empty-hole expectation",
      `Quick,
      () => {
        let exp =
          parse_exp(
            {|fun (t : [?]) -> case t | (x :: xs) => x | _ => ? end|},
          );
        let s = statics(exp);
        let x_info =
          Language.Id.Map.fold(
            s, ~init=None, ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
            switch (info) {
            | InfoPat({ user_term: { term: Var("x"), _ }, _ } as info) =>
              Some(info)
            | _ => acc
            }
          )
          |> Option.value_exn;
        let is_empty_hole =
          switch (Language.Grammar.written(x_info.ana).term) {
          | Unknown(Hole(EmptyHole)) => true
          | _ => false
          };
        check(
          Alcotest.bool,
          "x ana keeps Unknown(Hole(EmptyHole)) instead of Unknown(Internal)",
          true,
          is_empty_hole,
        );
      },
    ),
    test_case(
      "unrefined list pattern with ascription keeps parens ana and type infos",
      `Quick,
      () => {
        let exp =
          parse_exp(
            {|fun (t : [((Int, Bool))]) -> case t | [(x : (Int, Bool))] => x | _ => (1, true) end|},
          );
        let s = statics(exp);
        let asc_info =
          Language.Id.Map.fold(
            s, ~init=None, ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
            switch (info) {
            | InfoPat(
                {
                  user_term: { term: Asc({ term: Var("x"), _ }, _), _ },
                  _,
                } as info,
              ) =>
              Some(info)
            | _ => acc
            }
          )
          |> Option.value_exn;
        let is_parens =
          switch (Language.Grammar.written(asc_info.ana).term) {
          | Parens(_) => true
          | _ => false
          };
        check(Alcotest.bool, "asc ana keeps Parens wrapper", true, is_parens);
        let ann_atom_count =
          Language.Id.Map.fold(
            s, ~init=0, ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              switch (Language.Typ.written_term(user_term)) {
              | Atom(Int) => acc + 1
              | _ => acc
              }
            | _ => acc
            }
          );
        check(
          Alcotest.int,
          "both Int type annotations (in t and in x) have InfoTyp entries",
          2,
          ann_atom_count,
        );
      },
    ),
    test_case(
      "unrefined list pattern with multihole keeps multihole child infos",
      `Quick,
      () => {
        let exp = parse_exp({|let [1 2] = [1] in 0|});
        let s = statics(exp);
        let atom_pat_count =
          Language.Id.Map.fold(
            s, ~init=0, ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
            switch (info) {
            | InfoPat({ user_term: { term: Atom(Int(_)), _ }, _ }) =>
              acc + 1
            | _ => acc
            }
          );
        check(
          Alcotest.int,
          "multihole element tiles inside unrefined list pattern have infos",
          2,
          atom_pat_count,
        );
      },
    ),
    test_case(
      "unrefined cons pattern tail keeps unlabeled tuple and empty-hole expectations",
      `Quick,
      () => {
        let exp =
          parse_exp(
            {|let (_=x, _=y) :: [(_=a, _=b)] = (1, 2) :: [("a", "b")] in x|},
          );
        let s = statics(exp);
        let tail_tuple_info =
          Language.Id.Map.fold(
            s, ~init=None, ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
            switch (info) {
            | InfoPat(
                {
                  user_term:
                    {
                      term:
                        Tuple([
                          Labeled(_, _, { term: Var("a"), _ }),
                          Labeled(_, _, { term: Var("b"), _ }),
                        ]),
                      _,
                    },
                  _,
                } as info,
              ) =>
              Some(info)
            | _ => acc
            }
          )
          |> Option.value_exn;
        let has_only_unlabeled =
          switch (Language.Grammar.written(tail_tuple_info.ana).term) {
          | Prod(entries) =>
            List.for_all(
              entries,
              ~f=
                fun
                | Unlabeled(_) => true
                | Labeled(_) => false,
            )
          | _ => false
          };
        check(
          Alcotest.bool,
          "tail element ana stays unlabeled (Int, Int), not (_=Int, _=Int)",
          true,
          has_only_unlabeled,
        );
        let hole_exp =
          parse_exp(
            {|fun (t : [?]) -> case t | (x :: xs) => x | _ => ? end|},
          );
        let hole_s = statics(hole_exp);
        let xs_info =
          Language.Id.Map.fold(
            hole_s,
            ~init=None,
            ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
            switch (info) {
            | InfoPat({ user_term: { term: Var("xs"), _ }, _ } as info) =>
              Some(info)
            | _ => acc
            }
          )
          |> Option.value_exn;
        let tail_has_empty_hole =
          switch (Language.Grammar.written(xs_info.ana).term) {
          | List(t) =>
            switch (Language.Typ.written_term(t)) {
            | Unknown(Hole(EmptyHole)) => true
            | _ => false
            }
          | _ => false
          };
        check(
          Alcotest.bool,
          "xs ana keeps [?] (EmptyHole) instead of Internal",
          true,
          tail_has_empty_hole,
        );
      },
    ),
  ],
);
