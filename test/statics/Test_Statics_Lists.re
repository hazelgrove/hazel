open Test_Statics_Prelude;
open FTemp;
open Alcotest;
open Typ;

let var_use_type = (map, name) =>
  info_where(
    map,
    fun
    | Var(v) => String.equal(v, name)
    /* Only a variable expression can be a use of this name. */
    | _ => false,
  ).
    elab_syn_ty;

/* For compatible elements, splitting the list preserves the type of x
   inside the arm, and non-wildcard constraints refine x beyond ?. */
let same_head_type = ((whole, split, must_refine)) => {
  let program = pat => "case ? | " ++ pat ++ " => x | _ => ? end";
  let check_pat = pat => {
    let exp = parse_exp(program(pat));
    let map = statics(exp);
    check(
      Alcotest.list(testable_issue),
      pat,
      [],
      List.map(errors(map), ~f=((_, ms)) => Marks(ms)),
    );
    var_use_type(map, "x");
  };
  let expected = check_pat(whole);
  if (must_refine) {
    check(
      Alcotest.bool,
      whole ++ " refines x beyond ?",
      false,
      Language.Typ.written_unknown(expected),
    );
  };
  let actual = check_pat(split);
  check(testable_typ, split, expected, actual);
  true;
};

/* m is a module X beside a list of this element. The element can speak of X or
   of Y, and neither has a name where the pattern is. */
let beside_a_module = (~element, pat) => {
  Test_ModuleHoles.(
    s0
    ++ "case "
    ++ hides("X", hides("Y", "(X, [" ++ element ++ "])"))
    ++ " | (m, "
    ++ pat
    ++ ") => m.read(x) | _ => 0 end"
  );
};

/* An x of a list pattern can be read by the module beside the list exactly if it
   is of that module's hidden type, whether the list is in brackets or split. */
let hidden_type_is_kept = ((whole, split, element, is_of_m)) => {
  let refused = pat => {
    let map = statics(parse_exp(beside_a_module(~element, pat)));
    List.map(errors(map), ~f=((id, _)) =>
      switch (Language.Statics.Map.lookup_exp(id, map)) {
      | Some({ user_term: { term: Var(name), _ }, _ }) => name
      | Some(_)
      | None => "not a variable"
      }
    );
  };
  let expected = is_of_m ? [] : ["x"];
  List.iter([whole, split], ~f=pat =>
    check(Alcotest.list(Alcotest.string), pat, expected, refused(pat))
  );
  true;
};

/* A list of these patterns in brackets, and split by :: at random. */
let in_brackets_and_split = (rs, elems) => {
  open Test_Evaluator_ListTypes;
  let split =
    List.fold_right(elems, ~init="[]", ~f=(p, tail) =>
      String.equal(tail, "[]") && below(2, rs) == 0
        ? "[" ++ p ++ "]"
        : p ++ " :: " ++ (below(2, rs) == 0 ? "(" ++ tail ++ ")" : tail)
    );
  ("[" ++ String.concat(~sep=", ", elems) ++ "]", split);
};

let hidden_list_patterns = rs => {
  open Test_Evaluator_ListTypes;
  let is_of_m = below(3, rs) == 0;
  let hidden = is_of_m ? "X.x" : "Y.x";
  /* The last one also binds a name that the rest speaks of. */
  let (head, rest, element) =
    switch (below(4, rs)) {
    | 0 => ("x", "_", hidden)
    | 1 => ("(_, x)", "(1, _)", "(1, " ++ hidden ++ ")")
    | 2 => ("[x]", "_", "[" ++ hidden ++ "]")
    | _ => (
        "((k : { type U = Int }), _, x)",
        "(_, (_ : k.U), _)",
        "({ type U = Int }, 1, " ++ hidden ++ ")",
      )
    };
  let wilds = () => List.init(below(3, rs), ~f=_ => "_");
  let elems =
    wilds() @ [head] @ wilds() @ (below(2, rs) == 0 ? [rest] : []);
  let (whole, split) = in_brackets_and_split(rs, elems);
  (whole, split, element, is_of_m);
};

let list_patterns = rs => {
  open Test_Evaluator_ListTypes;
  let part = () => fst(literal(random_ty(rs)));
  let (head, rest, must_refine) =
    switch (below(3, rs)) {
    | 0 =>
      let t = below(2, rs) == 0 ? "Int" : "Bool";
      let (h, r) =
        switch (below(3, rs)) {
        | 0 => ("((m : { type T = " ++ t ++ " }), x)", ["(_, (_ : m.T))"])
        | 1 => ("(x, (m : { type T = " ++ t ++ " }))", ["((_ : m.T), _)"])
        | _ => ("(_, x)", ["((m : { type T = " ++ t ++ " }), (_ : m.T))"])
        };
      (h, r, true);
    | 1 => ("x", ["(" ++ part() ++ ", _)", "(_, " ++ part() ++ ")"], true)
    | _ =>
      let ty = random_ty(rs);
      (
        "x",
        [fst(literal(ty))],
        switch (ty) {
        | Hole => false
        | Int
        | String
        | List(_)
        | Pair(_, _) => true
        },
      );
    };
  let leading = below(2, rs) == 0 ? ["_"] : [];
  let middle = List.init(below(4, rs), ~f=_ => "_");
  let elems = leading @ [head, ...middle @ rest];
  let (whole, split) = in_brackets_and_split(rs, elems);
  (whole, split, must_refine);
};

/* Doubling a chain should not recheck every suffix. Count constructed
   terms, including temporary elaborations, instead of elapsed time. */
let chain_work = (~wrap, n) => {
  open Language.IdTagged.FreshGrammar;
  let pat =
    List.fold(
      List.init(n, ~f=i => i + 1),
      ~init=Pat.list_lit([Pat.int(1)]),
      ~f=(rest, step) =>
      Pat.cons(Pat.wild(), wrap(step, rest))
    );
  let e =
    Exp.match(
      Exp.empty_hole(),
      [(pat, Exp.int(1)), (Pat.wild(), Exp.int(2))],
    );
  let before = Language.IdTagged.built^;
  let map = statics(e);
  let built = Language.IdTagged.built^ - before;
  check(
    Alcotest.list(testable_issue),
    "chain errors",
    [],
    List.map(errors(map), ~f=((_, ms)) => Marks(ms)),
  );
  built;
};

let tests = (
  "Statics.Lists",
  [
    fully_consistent_typecheck(
      "A literal in the tail gives the head its type",
      "case ? | x :: [1] => x | _ => ? end",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "The head and tail each supply one component of the element type",
      "case ? | (x, 1) :: [(true, y)] => (x, y) | _ => ? end",
      Some(prod([bool(), int()])),
    ),
    fully_consistent_typecheck(
      "A cons tail type alias bound in the head refines the head",
      "case ? | ((m : { type L = [({ type L = ? }, Int)] }), x) :: (_ : m.L) => x | _ => ? end",
      Some(int()),
    ),
    test_case(
      "A conflict with a head-bound type member does not refine sibling variables",
      `Quick,
      () => {
        let exp =
          parse_exp(
            {|case ? | ((m : { type T = Bool }), 1, x) :: [(_, (_ : m.T), "hi")] => x + 1 | _ => ? end|},
          );
        let map = statics(exp);
        check(
          Alcotest.bool,
          "x stays unknown",
          true,
          Language.Typ.written_unknown(var_use_type(map, "x")),
        );
        check(
          Alcotest.list(Alcotest.string),
          "only the type-member conflict is marked",
          ["Expecting type Int but got inconsistent type m.T"],
          messages(map),
        );
      },
    ),
    fully_consistent_typecheck(
      "A leading wildcard preserves dependent cons refinement",
      "case ? | _ :: ((m : { type T = Int }), x) :: [(_, (_ : m.T))] => x | _ => ? end",
      Some(int()),
    ),
    Test_Statics_Settling.marked_shown(
      "An abstract type member bound in the head stays in scope in the tail",
      "case ? | ((m : { type T }), (y : m.T)) :: [(_, x)] => (x : Bool) | _ => ? end",
      ~show=
        (info, message) =>
          Haz3lcore.ErrorPrint.term_string_of(info) ++ ": " ++ message,
      ["x: Expecting type Bool but got inconsistent type m.T"],
    ),
    fully_consistent_typecheck(
      "A tail ascription starts a fresh chain for binding variables",
      "case ? | _ :: ((x :: [1]) : [?]) => x | _ => ? end",
      Some(int()),
    ),
    test_case(
      "Wrapped cons chains check their tails once",
      `Quick,
      () => {
        open Language.IdTagged.FreshGrammar;
        let check_growth = wrap => {
          let short = chain_work(~wrap, 12);
          let long = chain_work(~wrap, 24);
          check(
            Alcotest.bool,
            Printf.sprintf("%d nodes then %d", short, long),
            true,
            short > 0 && 2 * long < 5 * short,
          );
        };
        let unknown = () => Typ.unknown(Hole(EmptyHole));
        let annotated = (ty, rest) =>
          Pat.parens(Pat.asc(Pat.parens(rest), Typ.list(ty)));
        /* Int refines the ? around it at every other step. */
        let alternating = step =>
          annotated(step mod 2 == 1 ? Typ.int() : unknown());
        check_growth((_, rest) => Pat.parens(rest));
        check_growth((_, rest) => annotated(unknown(), rest));
        check_growth(alternating);
        check_growth((step, rest) =>
          Pat.cons(Pat.wild(), alternating(step, rest))
        );
      },
    ),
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
    test_case(
      "An inconsistent list reports the conflict and has unknown element type",
      `Quick,
      () => {
        let e = parse_exp({|[1, ""]|});
        let map = statics(e);
        check(
          Alcotest.option(testable_typ),
          "list type",
          Some(list(unknown(Internal))),
          synthesized_type(map, e),
        );
        check(
          Alcotest.bool,
          "NoMeet on the list",
          true,
          switch (
            Language.Statics.Map.lookup_exp(Language.Exp.rep_id(e), map)
          ) {
          | Some({ marks: [NoMeet(List, [_, _])], _ }) => true
          | _ => false
          },
        );
      },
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
    ...QuickAndSlow.law(
         ~quick=6,
         ~count=100,
         "Compatible list patterns give x the same type in brackets and with ::",
         QCheck.make(
           ~print=
             QCheck.Print.triple(
               QCheck.Print.string,
               QCheck.Print.string,
               QCheck.Print.bool,
             ),
           list_patterns,
         ),
         same_head_type,
       )
       @ QuickAndSlow.law(
           ~quick=6,
           ~count=100,
           "A list pattern keeps apart the types that two modules hide",
           QCheck.make(
             ~print=
               QCheck.Print.quad(
                 QCheck.Print.string,
                 QCheck.Print.string,
                 QCheck.Print.string,
                 QCheck.Print.bool,
               ),
             hidden_list_patterns,
           ),
           hidden_type_is_kept,
         ),
  ],
);
