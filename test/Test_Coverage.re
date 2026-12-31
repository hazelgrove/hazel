open Alcotest;
open Language;
open Mark;
open Test_Statics_Prelude;
open Poly;

/* The example pattern is compared up to its ids. */
let rec equal_mark_for_coverage = (m1: Mark.t, m2: Mark.t): bool =>
  switch (m1, m2) {
  | (InexhaustiveMatch(ms1, p1), InexhaustiveMatch(ms2, p2)) =>
    List.equal(equal_mark_for_coverage, ms1, ms2) && Any.fast_equal(p1, p2)
  | _ => m1 == m2
  };

let equal_issue_for_coverage =
    (a: Test_Statics_Prelude.issue, b: Test_Statics_Prelude.issue): bool =>
  switch (a, b) {
  | (Marks(xs), Marks(ys)) => List.equal(equal_mark_for_coverage, xs, ys)
  | (Warnings(_), _)
  | (_, Warnings(_)) => equal_issue(a, b)
  };

let equal_errors_map_coverage = Id.Map.equal(equal_issue_for_coverage);

let issue_map_of_marks_map =
    (m: Id.Map.t(list(Mark.t))): Id.Map.t(Test_Statics_Prelude.issue) =>
  Id.Map.map(m, ~f=ms => Marks(ms));

let testable_error_map =
  testable(
    Fmt.using(
      m =>
        Id.Map.to_alist(m)
        |> List.sort(~compare=(a, b) => Id.compare(fst(a), fst(b)))
        |> List.map(~f=((id, iss)) =>
             Id.show(id) ++ " => " ++ show_issue(iss)
           )
        |> String.concat(~sep="\n"),
      Fmt.string,
    ),
    equal_errors_map_coverage,
  );

let statics = term =>
  fst(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term));

let parse_menhir = (s: string) => {
  MenhirParser.Conversion.Exp.of_menhir_ast(
    Haz3lcore.FastParse.parse_program(s),
  );
};

let has_errors =
    (
      ~actual_errors_filter=?,
      name: string,
      exp: string,
      errors: list(Test_Statics_Prelude.issue),
    ) => {
  test_case(
    name,
    `Quick,
    () => {
      print_endline("yet to parse indicated exp");
      let indicated_exp: Grammar.exp_t(bool) = parse_menhir(exp);
      print_endline("parsed indicated exp");
      let (e, ids) =
        MenhirParser.Conversion.Exp.get_indicated_ids(indicated_exp);

      print_endline("Parsed expression: " ++ Exp.show(e));
      let s = statics(e);
      let errors_map = collect_errors(s) |> issue_map_of_marks_map;
      let actual_errors =
        switch (actual_errors_filter) {
        | Some(f) => f(errors_map)
        | None => errors_map
        };

      let show_error_map = (m: Id.Map.t(Test_Statics_Prelude.issue)): string =>
        Id.Map.to_alist(m)
        |> List.sort(~compare=(a, b) => Id.compare(fst(a), fst(b)))
        |> List.map(~f=((id, iss)) =>
             Id.show(id) ++ " => " ++ show_issue(iss)
           )
        |> String.concat(~sep="\n");
      print_endline("Actual errors: " ++ show_error_map(actual_errors));
      let expected_errors = Id.Map.of_list(List.zip_exn(ids, errors));

      print_endline("Expected errors: " ++ show_error_map(expected_errors));

      Alcotest.check(
        testable_error_map,
        "Static Errors",
        expected_errors,
        actual_errors,
      );
    },
  );
};

let no_errors = (name: string, exp: string) => has_errors(name, exp, []);

let parameterized_sum_exhaustive =
  no_errors(
    "Exhaustive case on a parameterized sum type",
    {|
type PEither(a) = +A + B(a) in
let f = fun (xs : PEither(Int)) ->
  case xs
    | A => 0
    | B(x) => x
  end
in ?|},
  );

let parameterized_sum_inexhaustive =
  has_errors(
    "Inexhaustive case on a parameterized sum type",
    {|
type PEither(a) = +A + B(a) in
let f = fun (xs : PEither(Int)) ->
  {{{case xs
    | B(x) => x
  end}}}
in ?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(constructor("A", None))),
        ),
      ]),
    ],
  );

/* The example of a missing case that the inexhaustive match in [src] gives. */
let missing_case = (src: string): Any.t => {
  let marks =
    parse_menhir(src)
    |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
    |> statics
    |> errors
    |> List.concat_map(~f=snd);
  switch (marks) {
  | [InexhaustiveMatch(_, example)] => example
  /* Any other marks mean the source does not test what it should. */
  | _ => fail("expected one inexhaustive match in " ++ src)
  };
};

/* The example is a pattern of the structure the scrutinee's type unrolls
   to, whether or not the type is recursive or has a parameter. */
let missing_case_of_recursive_types =
  test_case(
    "The missing case of a recursive type, with and without a parameter",
    `Quick,
    () => {
      open IdTagged.FreshGrammar.Pat;
      let ctr = c => constructor(c, None);
      let gives = (example: Pat.t, srcs) =>
        List.iter(srcs, ~f=src =>
          check(
            testable(Fmt.using(Any.show, Fmt.string), Any.fast_equal),
            src,
            Pat(example),
            missing_case(src),
          )
        );
      gives(
        tuple([bool(false), wild()]),
        [
          "type R(a) = (a, [R(a)]) in fun (r : R(Bool)) -> case r | (true, _) => 0 end",
          "type R = (Bool, [R]) in fun (r : R) -> case r | (true, _) => 0 end",
        ],
      );
      gives(
        ctr("Nil"),
        [
          "type List(a) = + Nil + Cons(a, List(a)) in fun (xs : List(Int)) -> case xs | Cons(_, _) => 0 end",
          "type List = + Nil + Cons(Int, List) in fun (xs : List) -> case xs | Cons(_, _) => 0 end",
        ],
      );
      gives(
        ctr("Leaf"),
        [
          "type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in fun (t : Tree(Int)) -> case t | Node(_, _, _) => 0 end",
          "type Tree(a, b) = + Leaf + Node(Tree(b, a), a) in fun (t : Tree(Int, Bool)) -> case t | Node(_, _) => 0 end",
        ],
      );
      gives(
        ap(ctr("Cons"), wild()),
        [
          "type List(a) = + Nil + Cons(a, List(a)) in fun (xs : List(Int)) -> case xs | Nil => 0 end",
          "type List = + Nil + Cons(Int, List) in fun (xs : List) -> case xs | Nil => 0 end",
        ],
      );
      gives(
        list_lit([]),
        [
          "type T(a) = [T(a)] in fun (t : T(Int)) -> case t | _::_ => 0 end",
          "type T = [T] in fun (t : T) -> case t | _::_ => 0 end",
        ],
      );
    },
  );

/* The user-reported bug: a parameterized *recursive* sum type. After
   normalization the scrutinee type is `TypParamAp(Rec(PList,
   TypAbs(a, Sum[…])), Int)`, which the pre-fix coverage checker
   treated as `Infinite` (no known constructors), so any case
   expression with all constructors covered would still be marked
   inexhaustive. The fix in `all_ctrs_of_typ` unfolds one step of
   higher-kinded recursion. */
let parameterized_recursive_list_exhaustive =
  no_errors(
    "Exhaustive case on a parameterized recursive list",
    {|
type PList(a) = +Nil + Cons(a, PList(a)) in
let f = fun (xs : PList(Int)) ->
  case xs
    | Nil => 0
    | Cons(x, _) => x
  end
in ?|},
  );

/* The exact shape from the user-reported screenshot: a self-referential
   parameterized sum type. */
let parameterized_recursive_self_ref_exhaustive =
  no_errors(
    "Exhaustive case on a parameterized self-referential sum type",
    {|
type PEither(a) = +Leaf + Branch(PEither(a)) in
let f = fun (xs : PEither(Int)) ->
  case xs
    | Leaf => 0
    | Branch(x) => 1
  end
in ?|},
  );

let bare_let =
  no_errors("Bare let has no error on pattern", "let x = 1 in x");

let bare_fun = no_errors("Bare fun has no error on pattern", "fun x -> x");

let annotated_let =
  no_errors("Annotated let has no error on pattern", "let x : Int = 1 in x");

let annotated_fun =
  no_errors("Annotated fun has no error on pattern", "fun (x : Int) -> x");

let let_tuple =
  no_errors(
    "Let binding a tuple has no error on pattern",
    "let (x, y, z) = (1, 2, 3) in x",
  );

let fun_tuple =
  no_errors(
    "Fun binding a tuple has no error on pattern",
    "fun (x, y, z) -> x",
  );

let annotated_let_tuple =
  no_errors(
    "Annotated let binding a tuple has no error on pattern",
    "let (x, y, z): (Int, Int, Int) = (1, 2, 3) in x",
  );

let annotated_fun_tuple =
  no_errors(
    "Annotated fun binding a tuple has no error on pattern",
    "fun ((x, y, z) : (Int, Int, Int)) -> x",
  );

let peanut_1a =
  no_errors(
    "Peanut Figure 1a: Exhaustive + Irredundant Tree",
    {|
type Tree = +Empty + Leaf(Int) + Node([Tree]) in
let f = fun (x : Tree) ->
  case x
    | Node([]) => Empty
    | Node([x]) => Node([f(x), Empty])
    | Node([x, y]) => Node([f(x), f(y)])
    | Node(x::y::tl) => Node(f(x)::[f(Node(y::tl))])
    | Leaf(x) => Leaf(x)
    | Empty => Empty
  end
in ?|},
  );

let peanut_1b =
  has_errors(
    "Peanut Figure 1b: Inexhaustive + Redundant (Second Pattern)",
    {|
type Tree = +Empty + Leaf(Int) + Node([Tree]) in
let f = fun (x : Tree) ->
  {{{case x
    | Node(x::y::tl) => Node(f(x)::[f(Node(y::tl))])
    | {{{Node([x, y])}}} => Node([f(x), f(y)])
    | Node([x]) => Node([f(x), Empty])
    | Node([]) => Empty
    | Empty => Empty
  end}}}
in ?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              ap(constructor("Leaf", None), wild())
            ),
          ),
        ),
      ]),
      Marks([Redundant]),
    ],
  );

let peanut_2a =
  no_errors(
    "Peanut Figure 2a: Indeterminately Exhaustive",
    {|
let odd_length : [Int] -> Bool =
  fun xs ->
    case xs
    | [] => false
    | x::? => true
    end
in ?|},
  );

let peanut_2b =
  has_errors(
    "Peanut Figure 2b: Necessarily Exhaustive",
    {|
let odd_length : [Int] -> Bool =
  fun xs ->
    {{{case xs
      | [] => false
      | x::?::? => true
    end}}} in ?
|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(cons(wild(), list_lit([]))),
          ),
        ),
      ]),
    ],
  );

let peanut_2c =
  no_errors(
    "Peanut Figure 2c: Necessarily Exhaustive",
    {|
let not : Bool -> Bool = ? in
let odd_length : [Int] -> Bool =
  fun xs ->
    case xs
      | [] => false
      | x::? => true
      | x::tl => not(odd_length(tl))
    end in ?
|},
  );

let peanut_3a =
  no_errors(
    "Peanut Figure 3a: Necessarily Irredundant (first two patterns) + Indeterminately Redundant (third pattern)",
    {|
let odd_length : [Int] -> Bool =
  fun xs ->
    case xs
      | [] => false
      | x::? => true
      | x::y::tl => odd_length(tl)
    end in ?|},
  );

let peanut_3b =
  has_errors(
    "Peanut Figure 3b: Necessarily Redundant (third pattern)",
    {|
let odd_length : [Int] -> Bool =
  fun xs ->
    case xs
      | [] => false
      | x::tl => odd_length(tl)
      | {{{x::?}}} => true
    end in ?|},
    [Marks([Redundant])],
  );

let loooong_list =
  no_errors(
    "Loooong List: Exhaustive",
    {|let x : [Int] = ? in
case x
| [] => 1
| [_] => 2
| [_, _] => 3
| [_, _, _] => 4
| [_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _] => 5
| [_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _] => 6
| _ => 7
end|},
  );

let list_inexhaustive_nil =
  has_errors(
    "List: Inexhaustive Nil",
    {|
    let x : [Int] = ? in
    {{{case x
    | _::_ => 1
    end}}}
|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(list_lit([]))),
        ),
      ]),
    ],
  );

let list_inexhaustive_cons =
  has_errors(
    "List: Inexhaustive Cons",
    {|
      let x : [Int] = ? in
      {{{case x
      | [] => 0
      | a::[] => 1
      end}}}
|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(cons(wild(), cons(wild(), wild()))),
          ),
        ),
      ]),
    ],
  );

let list_inexhaustive_cons_long =
  has_errors(
    "List: Inexhaustive Cons Long",
    {|
      let x : [Int] = ? in
      {{{case x
      | [] => 0
      | _::[] => 0
      | _::_::[] => 1
      | _::_::_::_::[] => 1
      end}}}
|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              cons(
                wild(),
                cons(
                  wild(),
                  cons(wild(), cons(wild(), cons(wild(), wild()))),
                ),
              )
            ),
          ),
        ),
      ]),
    ],
  );

let list_inexhaustive_tuple_with_elt =
  has_errors(
    "List: Inexhaustive In Tuple with Second Element",
    {|
  let x : ([Int], Int) = ? in
  {{{case x
  | (hd::[], _) => 0
  end}}}
  |},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple([cons(wild(), cons(wild(), wild())), wild()])
            ),
          ),
        ),
      ]),
    ],
  );

let list_inexhaustive_triple =
  has_errors(
    "List: Inexhaustive Triple",
    {|
    let x : ([Int], [Int], Int) = ? in
    {{{case x
    | (_::_, [], _) => 0
    | ([], [], _) => 0
    end}}}
      |},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple([cons(wild(), wild()), cons(wild(), wild()), wild()])
            ),
          ),
        ),
      ]),
    ],
  );

let list_inexhaustive_triple_elt_first =
  has_errors(
    "List: Inexhaustive In Triple with First Element",
    {|
    let x : (Int, [Int], [Int]) = ? in
    {{{case x
    | (0, _, []) => 0
    | (0, _, _::_) => 1
    end}}}
    |},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple([big_int(Bigint.of_int(1)), wild(), wild()])
            ),
          ),
        ),
      ]),
    ],
  );

let list_inexhaustive_middle_quad =
  has_errors(
    "List: Inexhaustive List Middle Element In Quad",
    {|
    let x : ([Int], [Int], Int, [Int]) = ? in
    {{{case x
    | (_::_, [], _, []) => 1
    | (_::_, [], _, _::_) => 2
    end}}}
    |},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple([
                cons(wild(), wild()),
                cons(wild(), wild()),
                wild(),
                wild(),
              ])
            ),
          ),
        ),
      ]),
    ],
  );

let integers_exhaustive =
  no_errors(
    "Integers: Exhaustive",
    {|
let x : Int = ? in
case x
  | 1 => 1
  | 2 => 2
  | _ => 3
end|},
  );

let integers_non_exhaustive =
  has_errors(
    "Integers: Non-Exhaustive",
    {|
let x : Int = ? in
{{{case x
  | 1 => 1
  | 2 => 2
end}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(big_int(Bigint.of_int(0))),
          ),
        ),
      ]),
    ],
  );

let integers_tuple_non_exhaustive =
  has_errors(
    "Integers: Non-Exhaustive Tuple",
    {|
let x : (Int, Int) = ? in
{{{case x
  | (0, 0) => 1
  | (0, _) => 2
end}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple([big_int(Bigint.of_int(1)), wild()])
            ),
          ),
        ),
      ]),
    ],
  );

let integers_redundant =
  has_errors(
    "Integers: Redundant",
    {|
let x : Int = ? in
case x
  | 1 => 1
  | 2 => 2
  | {{{1}}} => 1
  | _ => 3
end|},
    [Marks([Redundant])],
  );

let floats_exhaustive =
  no_errors(
    "Floats: Exhaustive",
    {|
let x : Float = ? in
case x
  | 1.0 => 1
  | 2.0 => 2
  | _ => 3
end|},
  );

/* Which branches of [src]'s only match are redundant, counted from 1. The
   Menhir parser reads no negative float patterns, so these parse with the
   editor's parser. */
let redundant_branches = (name, src, expected: list(int)) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(src);
      check(
        list(int),
        src,
        expected,
        marked_arms(statics(exp), exp)
        |> List.filter_mapi(~f=(i, marked) => marked ? Some(i + 1) : None),
      );
    },
  );

/* The distinct witnesses that [src]'s inexhaustive matches report. A term's
   marks are stored under each of its ids, so one match can list its witness
   more than once. */
let inexhaustive_witnesses = (name, src, expected: list(Pat.t)) =>
  test_case(name, `Quick, () =>
    check(
      list(testable(Fmt.using(Any.show, Fmt.string), Any.fast_equal)),
      src,
      List.map(~f=p => Grammar.Pat(p), expected),
      statics(parse_exp(src))
      |> collect_errors
      |> Id.Map.data
      |> List.concat
      |> List.filter_map(~f=mark =>
           switch (mark) {
           | InexhaustiveMatch(_, witness) => Some(witness)
           /* Only this mark carries a witness; the source's other errors
              aren't under test. */
           | _ => None
           }
         )
      |> List.fold(~init=[], ~f=(seen, witness) =>
           List.mem(seen, witness, ~equal=Any.fast_equal)
             ? seen : seen @ [witness]
         ),
    )
  );

/* A label type survives normalization. It is no sum, so coverage treats it as
   it does Int: only a wildcard covers it. */
let label_typed_tests =
  IdTagged.FreshGrammar.Pat.[
    inexhaustive_witnesses(
      "Label types: no arms",
      "case (1 : `a`) end",
      [wild()],
    ),
    inexhaustive_witnesses(
      "Label types: in a later column",
      "case (true, (1 : `a`)) | (true, _) => () end",
      [tuple([bool(false), wild()])],
    ),
  ];

/* An example has the labels that are known of the type, in its order. An entry
   whose label is not known, or that has none, is written without one. */
let labels_in_example_tests =
  IdTagged.FreshGrammar.Pat.(
    [
      (
        "all known, the arm in another order",
        "fun x : (a=Bool, b=Bool) -> case x | (b=true, a=_) => () end",
        [labeled("a", wild()), labeled("b", bool(false))],
      ),
      (
        "all known, the arm without labels",
        "fun x : (a=Bool, b=Int) -> case x | (true, _) => () end",
        [labeled("a", bool(false)), labeled("b", wild())],
      ),
      (
        "one entry",
        "fun x : (a=Bool) -> case x | (a=true) => () end",
        [labeled("a", bool(false))],
      ),
      (
        "an entry without a label",
        "fun x : (Bool, b=Bool) -> case x | (true, b=_) => () end",
        [Grammar.Unlabeled(bool(false)), labeled("b", bool(false))],
      ),
      (
        "a label hole",
        "case (?=true, b=2) | (true, b=_) => () end",
        [Unlabeled(bool(false)), labeled("b", wild())],
      ),
      (
        "a product after a missing Boolean",
        "case (true, (a=1, b=2)) | (true, (_, _)) => () end",
        [
          Unlabeled(bool(false)),
          Unlabeled(
            tuple_entries([labeled("a", wild()), labeled("b", wild())]),
          ),
        ],
      ),
      (
        "an entry of type `?`",
        "fun x : (?, b=Bool) -> case x | (_, b=true) => () end",
        [Unlabeled(wild()), labeled("b", bool(false))],
      ),
    ]
    |> List.map(~f=((name, src, entries)) =>
         inexhaustive_witnesses(
           "Labels in an example: " ++ name,
           src,
           [tuple_entries(entries)],
         )
       )
  )
  @ IdTagged.FreshGrammar.Pat.[
      inexhaustive_witnesses(
        "Labels in an example: a tuple in a list in a tuple",
        "fun x : (a=[(c=Bool, Int)], Bool) -> case x | (a=[], _) => () | (a=(c=true, _)::_, _) => () end",
        [
          tuple_entries([
            labeled(
              "a",
              cons(
                tuple_entries([
                  labeled("c", bool(false)),
                  Unlabeled(wild()),
                ]),
                wild(),
              ),
            ),
            Unlabeled(bool(false)),
          ]),
        ],
      ),
    ];

/* A constructor can appear in a column whose type lists none: any at type `?`,
   or one ascribed `?` at the others. The witness shows that column as one
   wildcard. */
let ctr_at_type_without_ctrs_tests =
  IdTagged.FreshGrammar.Pat.(
    [
      (
        "Label type, literal",
        "case ((1 : `a`), true) | ((1 : ?), true) => () end",
      ),
      (
        "Label type, tuple",
        "case ((1 : `a`), true) | (((1, 2) : ?), true) => () end",
      ),
      (
        "Function type, literal",
        "case ((fun x -> x), true) | ((1 : ?), true) => () end",
      ),
      (
        "Function type, tuple",
        "case ((fun x -> x), true) | (((1, 2) : ?), true) => () end",
      ),
    ]
    |> List.map(~f=((name, src)) =>
         inexhaustive_witnesses(
           "Constructor at a type without any: " ++ name,
           src,
           [tuple([wild(), bool(false)])],
         )
       )
    |> List.cons(
         inexhaustive_witnesses(
           "An unknown type is that of a tuple beside it",
           "case ((1 : ?), true) | ((1, 2), true) => () end",
           [tuple([tuple([int(1), int(2)]), bool(false)])],
         ),
       )
  );

/* A pattern ascribed `?` can put a constructor in a column whose type has
   others, or literals of another kind. Its arm matches no value of the type,
   so the example is that of the other arms, and all `_` if there are none. The
   example still has one part for each column. */
let foreign_ctr_tests =
  IdTagged.FreshGrammar.Pat.(
    [
      (
        "Bool, no other arm",
        "case (true, true) | (((1, 2) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "Int, no other arm",
        "case (1, true) | (((1, 2) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "SInt, no other arm",
        "use SInt in case (1, true) | (((1, 2) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "Float, no other arm",
        "case (1.5, true) | (((1, 2) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "String, no other arm",
        "case (\"a\", true) | (((1, 2) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "String, a literal of another type",
        "case (\"a\", true) | ((12 : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "List, no other arm",
        "case ([1], true) | (((1, 2) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "Tuple, no other arm",
        "case ((1, 2), true) | (((1, 2, 3) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "Sum, no other arm",
        "type T = A + B in case (A, true) | (((1, 2) : ?), true) => () end",
        [wild(), wild()],
      ),
      (
        "Bool, unseen in its own column",
        "case (true, 1) | (true, _) => () | (((1, 2) : ?), _) => () end",
        [bool(false), wild()],
      ),
      (
        "Int, unseen in its own column",
        "case (1, 1) | (0, _) => () | (((1, 2) : ?), _) => () end",
        [big_int(Bigint.one), wild()],
      ),
      (
        "List, unseen in its own column",
        "case ([1], 1) | (_::_, _) => () | (((1, 2) : ?), _) => () end",
        [list_lit([]), wild()],
      ),
      (
        "Sum, unseen in its own column",
        "type T = A + B(Int) in case (A, 1) | (A, _) => () | (((1, 2) : ?), _) => () end",
        [ap(constructor("B", None), wild()), wild()],
      ),
      (
        "Bool, unseen in an earlier column",
        "case (true, true) | (true, ((1, 2) : ?)) => () | (true, _) => () end",
        [bool(false), bool(false)],
      ),
    ]
    |> List.map(~f=((name, src, witness)) =>
         inexhaustive_witnesses(
           "Constructor of another type: " ++ name,
           src,
           [tuple(witness)],
         )
       )
  );

/* No value of the column's type has a constructor that the type lacks, so the
   arm with it neither leaves a case missing nor adds an example. */
let foreign_ctr_no_row_tests =
  IdTagged.FreshGrammar.Pat.(
    [
      (
        "Bool, exhaustive",
        "case (true, true) | (true, _) => () | (false, _) => () | (((1, 2) : ?), true) => () end",
        [],
      ),
      (
        "Sum, exhaustive",
        "type T = A + B in case (A, true) | (A, _) => () | (B, _) => () | (((1, 2) : ?), true) => () end",
        [],
      ),
      (
        "Tuple, exhaustive",
        "case ((1, 2), true) | ((_, _), _) => () | (((1, 2, 3) : ?), true) => () end",
        [],
      ),
      (
        "Bool, an example that no arm matches",
        "case (true, true) | (true, _) => () | (((1, 2) : ?), true) => () end",
        [tuple([bool(false), bool(false)])],
      ),
      (
        "Nat, a negative literal",
        "fun n : Nat -> case (n, true) | ((-1 : ?), true) => () end",
        [tuple([wild(), wild()])],
      ),
      (
        "Nat, a negative SInt literal",
        "use SInt in fun n : Nat -> case (n, true) | ((-1 : ?), true) => () end",
        [tuple([wild(), wild()])],
      ),
    ]
    |> List.map(~f=((name, src, witnesses)) =>
         inexhaustive_witnesses(
           "Constructor of another type is no arm's: " ++ name,
           src,
           witnesses,
         )
       )
  );

/* A constructor named like a literal's, but with an argument, is not one. No
   parser reads such a name, so these constraints are built by hand. */
let literal_named_ctr_with_arg_tests =
  IdTagged.FreshGrammar.(
    [
      ("String", "\"a", Typ.string()),
      ("Int", "1", Typ.int()),
      ("SInt", "s1", Typ.sint()),
      ("Nat", "1", Typ.nat()),
    ]
    |> List.map(~f=((name, ctr, ty)) =>
         test_case(
           "Constructor with an argument, named like a literal: " ++ name,
           `Quick,
           () =>
           check(
             testable(
               Fmt.using(
                 Coverage.CheckMatrix.show_exhaustiveness,
                 Fmt.string,
               ),
               (a, b) =>
               switch (a, b) {
               | (Exhaustive, Exhaustive) => true
               | (Inexhaustive(p), Inexhaustive(q)) => Any.fast_equal(p, q)
               | (Exhaustive, Inexhaustive(_))
               | (Inexhaustive(_), Exhaustive) => false
               }
             ),
             ctr,
             Inexhaustive(Pat(Pat.(tuple([wild(), wild()])))),
             Coverage.check(
               Coverage.Constraint.[Tuple([Ap(ctr, Some(Truth)), true_])],
               Typ.(prod([ty, bool()])),
             ).
               exhaustiveness,
           )
         )
       )
  );

/* An exhaustive column still has its part in the witness. */
let exhaustive_column_tests = {
  let abstract =
    Typ.project(
      Typ.temp(
        TypeMember({
          up: 0,
          root: ValueRoot("B"),
        }),
      ),
      ["T"],
    );
  IdTagged.FreshGrammar.Pat.[
    test_case(
      "An abstract type in a sibling module",
      `Quick,
      () => {
        let column = IdTagged.FreshGrammar.Typ.(prod([abstract, bool()]));
        let witness =
          Coverage.check(
            Coverage.Constraint.[Tuple([Truth, true_])],
            column,
          ).
            exhaustiveness;
        switch (witness) {
        | Inexhaustive(Pat(p)) =>
          check(
            Alcotest.bool,
            "no constructor of B.T",
            true,
            Any.fast_equal(Pat(p), Pat(tuple([wild(), bool(false)]))),
          )
        | _ => fail("Missing a pair with false")
        };
      },
    ),
    inexhaustive_witnesses(
      "Exhaustive column of unknown type",
      "case (true, (1 : ?)) | (true, _) => () end",
      [tuple([bool(false), wild()])],
    ),
    inexhaustive_witnesses(
      "Exhaustive column of a type with no values",
      "fun v : Void -> case (true, v) | (true, _) => () end",
      [tuple([bool(false), wild()])],
    ),
  ];
};

/* An arm is redundant only "if that branch will never be matched no matter how
   the pattern holes are filled" (Yuan et al., Theorem 4.10): its own holes
   count as wildcards, and an arm with a hole covers nothing for later ones. */
let holes_redundancy_tests =
  [
    ("a hole before", "case 5 | ? => 1 | 5 => 2 | _ => 3 end", []),
    (
      "a hole before, in a column that another arm covers",
      "case (5, true) | (?, true) => 1 | (_, false) => 2 | (5, true) => 3 | _ => 4 end",
      [],
    ),
    (
      "the same without the arm that covers the column",
      "case (5, true) | (?, true) => 1 | (5, true) => 3 | _ => 4 end",
      [],
    ),
    (
      "a hole before, in a constructor's argument",
      "type T = A + B((Int, Bool)) in case A | B((?, true)) => 1 | A => 2 | B((_, false)) => 3 | B((3, true)) => 4 | B(_) => 5 end",
      [],
    ),
    (
      "a hole before, and an arm that covers alone",
      "case (true, 5) | (true, ?) => 1 | (_, 5) => 2 | (true, 5) => 3 | _ => 4 end",
      [3],
    ),
    ("only the arm itself", "case 5 | _ => 1 | ? => 2 end", [2]),
    (
      "only the arm itself, after arms that cover together",
      "case true | true => 1 | false => 2 | ? => 3 end",
      [3],
    ),
    ("both", "case 5 | ? => 1 | ? => 2 end", []),
    /* a label hole (3419/F2) */
    (
      "a label hole before",
      "fun (t : ?) -> case t | (?=_, b=_) => 1 | (a=_, b=_) => 2 | _ => 3 end",
      [],
    ),
    (
      "a label hole before, and an arm that covers alone",
      "fun (t : (a=Int, b=Int)) -> case t | (?=_, b=_) => 1 | (a=_, b=_) => 2 | (a=1, b=_) => 3 end",
      [3],
    ),
    (
      "a label hole in a constructor's argument",
      "type T = A + B(?) in fun (t : T) -> case t | A => 1 | B((?=_, b=_)) => 2 | B((a=_, b=_)) => 3 | B(_) => 4 end",
      [],
    ),
    (
      "a label hole before, at a known type",
      "case (a=1, b=2) | (?=_, b=_) => 1 | (a=_, b=_) => 2 end",
      [],
    ),
    /* a label that may not be the value's, whose type is not known */
    (
      "another label before",
      "fun (t : ?) -> case t | (a=1) => 1 | (b=1) => 2 | _ => 3 end",
      [],
    ),
    (
      "other labels before",
      "fun (t : ?) -> case t | (a=_, b=_) => 1 | (c=_, d=_) => 2 | _ => 3 end",
      [],
    ),
    (
      "the same label before, in each place",
      "fun (t : (?, ?)) -> case t | (b=_, _) => 1 | (_, b=_) => 2 | _ => 3 end",
      [],
    ),
  ]
  |> List.map(~f=((name, src, expected)) =>
       redundant_branches("Redundancy with holes: " ++ name, src, expected)
     );

/* Under `use SInt`, `1 : ?` is an SInt, so its arm matches no Int and does not
   make the later 1 redundant. */
let sint_in_int_column =
  redundant_branches(
    "Constructor of another type: SInt in an Int column",
    "use SInt in fun x : (Int, Bool) -> case x | (1, false) => 1 | ((1 : ?), true) => 2 | (1, true) => 3 | _ => 4 end",
    [],
  );

/* An arm that fits no value leaves the marks of the others as they are. */
let foreign_ctr_redundancy_tests = {
  let foreign = Coverage.Constraint.BigInt(Util.Bigint.of_int(1));
  let marks = (name, arms, expected) =>
    test_case(
      "Redundant arms beside a constructor of another type: " ++ name,
      `Quick,
      () =>
      check(
        list(int),
        name,
        expected,
        Coverage.check(
          arms,
          IdTagged.FreshGrammar.Typ.(prod([bool(), bool()])),
        ).
          redundant_rows
        |> List.sort(~compare=Int.compare),
      )
    );
  Coverage.Constraint.[
    marks(
      "after a wildcard",
      [
        Tuple([true_, Truth]),
        Tuple([false_, Truth]),
        Tuple([Truth, Truth]),
        Tuple([foreign, Truth]),
      ],
      [2, 3],
    ),
    marks(
      "before a hole",
      [
        Tuple([true_, Truth]),
        Tuple([foreign, true_]),
        Tuple([false_, Truth]),
        Tuple([Hole(None), Truth]),
      ],
      [3],
    ),
    has_errors(
      "Redundant wildcard after a literal of another type",
      {|
case (true, true)
  | (true, _) => 1
  | ((1 : ?), true) => 2
  | (false, _) => 3
  | {{{(_, _)}}} => 4
end|},
      [Marks([Redundant])],
    ),
  ];
};

let void_column_redundant =
  redundant_branches(
    "Redundant arm before a column of a type with no values",
    "fun v : Void -> case (true, v) | (false, _) => 1 | (true, _) => 2 | (true, _) => 3 end",
    [3],
  );

/* A recursive type can unroll to a type other than a sum. */
let recursive_non_sum_tests =
  IdTagged.FreshGrammar.Pat.[
    inexhaustive_witnesses(
      "Recursive type: tuple",
      "type R = (Bool, [R]) in fun x : R -> case x | (true, _) => () end",
      [tuple([bool(false), wild()])],
    ),
    inexhaustive_witnesses(
      "Recursive type: tuple in an earlier column",
      "type R = (Bool, [R]) in fun x : (R, Bool) -> case x | ((true, _), true) => () end",
      [tuple([tuple([bool(true), wild()]), bool(false)])],
    ),
    inexhaustive_witnesses(
      "Recursive type: list, `[]` missing",
      "type R = [R] in fun x : R -> case x | _::_ => () end",
      [list_lit([])],
    ),
    inexhaustive_witnesses(
      "Recursive type: list, `::` missing",
      "type R = [R] in fun x : R -> case x | [] => () end",
      [cons(wild(), wild())],
    ),
  ];

let floats_signed_zeros =
  redundant_branches(
    "Floats: -0.0 is a different arm from 0.0",
    "let x : Float = ? in case x | 0.0 => 1 | -0.0 => 2 | _ => 3 end",
    [],
  );

let floats_signed_zero_redundant =
  redundant_branches(
    "Floats: a repeated -0.0 is redundant",
    "let x : Float = ? in case x | -0.0 => 1 | -0.0 => 2 | _ => 3 end",
    [2],
  );

/* In a later column, 0.0 and -0.0 key different submatrices. */
let floats_signed_zeros_tuple =
  redundant_branches(
    "Floats: (-0.0, true) is a different arm from (0.0, true)",
    "let x : (Float, Bool) = ? in case x | (0.0, true) => 1 | (-0.0, true) => 2 | _ => 3 end",
    [],
  );

/* Coverage keys a later column by bits too, not by a 12-digit
   `string_of_float`. */
let floats_twelve_digits_tuple =
  redundant_branches(
    "Floats: floats that agree to 12 digits are different arms",
    "let x : (Float, Bool) = ? in case x | (_, true) => 1 | (1.0000000000001, false) => 2 | (1.0000000000002, false) => 3 | _ => 4 end",
    [],
  );

let floats_ints_unknown =
  redundant_branches(
    "Floats: 0.0 is a different arm from 0 under ? in one column",
    "let x : ? = ? in case x | 0 => 1 | 0.0 => 2 | _ => 3 end",
    [],
  );

/* Under `?`, int and float arms key different submatrices, so 0 and 0.0
   don't merge: (0.0, true) reaches arm 3. */
let floats_ints_unknown_tuple =
  redundant_branches(
    "Floats: 0.0 is a different arm from 0 under ?",
    "let x : ? = ? in case x | (0, true) => 1 | (0.0, false) => 2 | (0.0, true) => 3 | _ => 4 end",
    [],
  );

let floats_non_exhaustive =
  has_errors(
    "Floats: Non-Exhaustive",
    {|
let x : Float = ? in
{{{case x
  | 1.0 => 1
  | 2.0 => 2
end}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(float(0.0))),
        ),
      ]),
    ],
  );

let floats_tuple_non_exhaustive =
  has_errors(
    "Floats: Non-Exhaustive Tuple",
    {|
let x : (Float, Float) = ? in
{{{case x
  | (0.0, 0.0) => 1
  | (0, _) => 2
end}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(tuple([float(1.0), wild()])),
          ),
        ),
      ]),
    ],
  );

let floats_redundant =
  has_errors(
    "Floats: Redundant",
    {|
let x : Float = ? in
case x
  | 1.0 => 1
  | 2.0 => 2
  | {{{1.0}}} => 1
  | _ => 3
end|},
    [Marks([Redundant])],
  );

let strings_exhaustive =
  no_errors(
    "Strings: Exhaustive",
    {|
let x : String = ? in
case x
  | "ABC" => 1
  | "" => 2
  | _ => 3
end|},
  );

let strings_non_exhaustive =
  has_errors(
    "Strings: Non-Exhaustive",
    {|
let x : String = ? in
{{{case x
  | "ABC" => 1
  | "" => 2
end}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(string("*"))),
        ),
      ]),
    ],
  );

let strings_non_exhaustive_empty =
  has_errors(
    "Strings: Non-Exhaustive Empty",
    {|
let x : String = ? in
{{{case x
  | "ABC" => 1
  | "a" => 2
end}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(string(""))),
        ),
      ]),
    ],
  );

let strings_non_exhaustive_tuple =
  has_errors(
    "Strings: Non-Exhaustive Tuple",
    {|
let x : (String, String) = ? in
{{{case x
  | ("", "")  => 1
  | ("", "*")  => 2
  | ("", _)  => 3
end}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(tuple([string("*"), wild()])),
          ),
        ),
      ]),
    ],
  );

let strings_redundant =
  has_errors(
    "Strings: Redundant",
    {|
let x : String = ? in
case x
  | "ABC" => 1
  | "" => 2
  | {{{""}}} => 2
  | {{{"ABC"}}} => 1
  | _ => 3
end|},
    [Marks([Redundant]), Marks([Redundant])],
  );

let bools_exhaustive =
  no_errors(
    "Bools: Exhaustive",
    {|
let x : Bool = ? in
case x
  | true => 1
  | false => 2
end|},
  );

let bools_non_exhaustive =
  has_errors(
    "Bools: Non-Exhaustive",
    {|
let x : Bool = ? in
let y = {{{case x
  | true => 1
end}}} in
let z = {{{case x
  | false => 2
end}}} in ?
|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(bool(true))),
        ),
      ]),
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(bool(false))),
        ),
      ]),
    ],
  );

let bools_redundant =
  has_errors(
    "Bools: Redundant",
    {|
let x : Bool = ? in
case x
  | true => 1
  | false => 2
  | {{{true}}} => 2
  | {{{false}}} => 1
  | {{{_}}} => 3
end|},
    [Marks([Redundant]), Marks([Redundant]), Marks([Redundant])],
  );

let unit_exhaustive =
  no_errors(
    "Unit: Exhaustive",
    {|
let x : () = ? in
case x
| () => 1
end
    |},
  );

let unit_redundant =
  has_errors(
    "Unit: Redundant",
    {|
let x : () = ? in
case x
| () => 1
| {{{()}}} => 1
| {{{_}}} => 2
end
    |},
    [Marks([Redundant]), Marks([Redundant])],
  );

let rank_compare =
  has_errors(
    "Rank Compare -- Andrew's Example from Issue #1473",
    {|
type Rank =
  + Ace
  + King
  + Queen
  + Jack in
let rank_compare: (Rank, Rank) -> Int =
  fun (r1, r2) ->
    case (r1, r2)
      | (Ace, Ace) => 0
      | (Ace, _) => -1
      | (_, Ace) => 1
      | (King, King) => 0
      | (King, _) => -1
      | (_, King) => 1
      | (Queen, Queen) => 0
      | (Queen, _) => -1
      | (_, Queen) => 1
      | (Jack, Jack) => 0
      | {{{(Jack, _)}}} => -1
      | {{{_}}} => 1
end in ?
|},
    [Marks([Redundant]), Marks([Redundant])],
  );

let rank_compare_inexhaustive =
  has_errors(
    "Rank Compare -- Andrew's Example from Issue #1473 with cases removed",
    {|
type Rank =
  + Ace
  + King
  + Queen
  + Jack in
let rank_compare: (Rank, Rank) -> Int =
  fun (r1, r2) ->
    {{{case (r1, r2)
      | (Ace, Ace) => 0
      | (Ace, _) => -1
      | (_, Ace) => 1
      | (King, King) => 0
      | (King, _) => -1
      | (_, King) => 1
      | (Queen, Queen) => 0
      | (Queen, _) => -1
      | (_, Queen) => 1
end}}} in ?
|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple([wild(), constructor("Jack", None)])
            ),
          ),
        ),
      ]),
    ],
  );

let rank_let_inexhaustive =
  has_errors(
    "Rank Compare -- Let Inexhaustive",
    {|
type Rank =
  + Ace
  + King
  + Queen
  + Jack in
let x : Rank = ? in
{{{let Ace = x in
?}}}|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(constructor("Jack", None))),
        ),
      ]),
    ],
  );

let rank_fun_inexhaustive =
  has_errors(
    "Rank Compare -- Fun Inexhaustive",
    {|
type Rank =
  + Ace
  + King
  + Queen
  + Jack in
let x : Rank = ? in
let f = {{{fun Ace -> ?}}} in
?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(constructor("Jack", None))),
        ),
      ]),
    ],
  );

let nested_constructors_inexhaustive =
  has_errors(
    "Nested Constructors: Inexhaustive",
    {|
type Tree = +Empty + Leaf(Int) + Node([Tree]) in
let f = fun (x : Tree) ->
  {{{case x
    | Node([]) => Empty
    | Node([Node(_)]) => Empty
    | Node([x, y]) => Node([f(x), f(y)])
    | Node(x::y::tl) => Node(f(x)::[f(Node(y::tl))])
    | Leaf(x) => Leaf(x)
    | Empty => Empty
  end}}}
in ?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              ap(constructor("Node", None), cons(wild(), list_lit([])))
            ),
          ),
        ),
      ]),
    ],
  );

let nested_constructors_exhaustive =
  no_errors(
    "Nested Constructors: Inexhaustive",
    {|
type Tree = +Empty + Leaf(Int) + Node([Tree]) in
let f = fun (x : Tree) ->
  case x
    | Node([]) => Empty
    | Node([Node(_)]) => Empty
    | Node([Empty]) => Empty
    | Node([Leaf(_)]) => Empty
    | Node([x, y]) => Node([f(x), f(y)])
    | Node(x::y::tl) => Node(f(x)::[f(Node(y::tl))])
    | Leaf(x) => Leaf(x)
    | Empty => Empty
  end
in ?|},
  );

let seen_ctrs_then_truth_exhaustive =
  no_errors(
    "Seen constructors, ints and strings followed by a wildcard column",
    {|
type T = +A + B(Int) + C(String) in
let f = fun (x : (T, Int)) ->
  case x
    | (A, 1) => 0
    | (B(2), 2) => 0
    | (C("s"), _) => 0
    | (A, _) => 0
    | (B(_), _) => 0
    | (C(_), _) => 0
  end
in ?|},
  );

let multiple_holes_irredundant =
  no_errors(
    "Multiple Holes: Irredundant",
    {|
type Tree = +Empty + Leaf(Int) + Node([Tree]) in
let f = fun (x : Tree) ->
  case x
    | Node([]) => Empty
    | ? => Empty
    | ? => Empty
  end
in ?|},
  );

/* Asked in a context where `3` is an Int, the patterns that were read as those of
   a Float cover no more than they did. */
let read_again =
  test_case(
    "A pattern gets no hole by being read again",
    `Quick,
    () => {
      let map =
        statics(
          parse_exp(
            "fun x : (Float, ?) -> case x | (3, true) => 0 | (4, false) => 1 end",
          ),
        );
      let arms =
        Id.Map.data(map)
        |> List.filter_map(~f=(info: Info.t) =>
             switch (info) {
             | InfoPat({ user_term: { term: Tuple(_), _ }, _ } as p) =>
               Some(p)
             /* only the two arms are tuples */
             | _ => None
             }
           )
        |> List.dedup_and_sort(~compare=(a: Info.pat, b: Info.pat) =>
             Id.compare(Pat.rep_id(a.user_term), Pat.rep_id(b.user_term))
           );
      check(int, "arms", 2, List.length(arms));
      let ty =
        IdTagged.FreshGrammar.Typ.(prod([float(), unknown(Internal)]));
      let covered =
        switch (
          Statics.check_coverage(~ctx=Builtins.ctx_init(None), ty, arms).
            exhaustiveness
        ) {
        | Exhaustive => true
        | Inexhaustive(_) => false
        };
      check(bool, "covered", false, covered);
    },
  );

/* A `?` in the type of the value matched is what the patterns say of it. */
let unknown_scrutinee_tests = {
  open IdTagged.FreshGrammar.Pat;
  let ctr = c => constructor(c, None);
  let missing = (name, src, example) =>
    inexhaustive_witnesses("Unknown scrutinee: " ++ name, src, [example]);
  let complete = (name, src) =>
    no_errors("Unknown scrutinee: " ++ name, src);
  let two = "type T = +A +B in ";
  let two_with_a = two ++ "type U = +A +C in ";
  let recursive = "type L = +Nil +Cons(Int, L) in ";
  let flip = "type Flip(a,b) = +A(a) +B(Flip(b,a)) in ";
  [
    missing(
      "an unknown value member",
      "module M : { let x : ? } = { let x = 1 } in case M.x | 3 => 0 end",
      int(0),
    ),
    missing(
      "a type member used through a second name",
      "fun (m : { type T = ?; let x : T }) -> module N = m in case N.x | [] => 0 end",
      cons(wild(), wild()),
    ),
    complete(
      "both list constructors cover an unknown type in a signature",
      "type S = { type T = ?; let x : T } in fun (m : S) -> case m.x | [] => 0 | _::_ => 1 end",
    ),
    missing(
      "a constructor selected through a second name",
      "module M = { type T = + A + B } in module N = M in fun x -> case x | N.A => 3 end",
      ctr("B"),
    ),
    missing(
      "a second constructor of a disputed type",
      "module M : { type T = + A + B; let f : T -> Int } = { type T = Int; let f = fun A -> 1 } in M.f",
      ctr("B"),
    ),
    missing(
      "the other constructor of the sum",
      two ++ "let f = fun x -> case x | A => 3 end in f(2)",
      ctr("B"),
    ),
    complete(
      "both constructors of the sum",
      two ++ "let f = fun x -> case x | A => 3 | B => 4 end in f(2)",
    ),
    missing(
      "an ascribed constructor",
      two ++ "fun x -> case x | (A : T) => 3 end",
      ctr("B"),
    ),
    missing(
      "a constructor ascribed ?",
      two ++ "fun x -> case x | (A : ?) => 3 end",
      ctr("B"),
    ),
    missing(
      "a constructor in a pair",
      two ++ "fun x -> case x | (A, _) => 3 end",
      tuple([ctr("B"), wild()]),
    ),
    complete("a sum of one", "type T = +A in fun x -> case x | A => 3 end"),
    missing(
      "the sum that a name of two is of",
      two_with_a ++ "fun x -> case x | A => 0 end",
      ctr("C"),
    ),
    missing(
      "the sum that such a name is ascribed",
      two_with_a ++ "fun x -> case x | (A : T) => 0 end",
      ctr("B"),
    ),
    missing(
      "constructors of two sums",
      two_with_a ++ "fun x -> case x | B => 0 | C => 1 end",
      ctr("A"),
    ),
    /* `A` is of `U` here, as statics resolves it without a type. */
    missing(
      "a name of two sums beside one of the other",
      two_with_a ++ "fun x -> case x | A => 0 | B => 1 end",
      ctr("C"),
    ),
    /* At `?` a later arm can run after all cases of what the patterns say. */
    complete(
      "an arm after both Booleans is not redundant",
      "let f = fun x -> case x | true => 1 | false => 2 | _ => 3 end in f(5)",
    ),
    complete(
      "nor one after a pair",
      "fun x -> case x | (a, b) => 1 | _ => 2 end",
    ),
    missing(
      "a literal",
      "let f = fun x -> case x | 3 => 3 end in f(2)",
      int(0),
    ),
    missing(
      "literals under use Float",
      "use Float in fun x : (Float, ?) -> case x | (3, true) => 0. | (4, false) => 1. end",
      tuple([float(4.), bool(true)]),
    ),
    missing(
      "a let under use Float",
      "use Float in let (3, true) = (? : (Float, ?)) in ()",
      tuple([float(3.), bool(false)]),
    ),
    missing(
      "a parameter under use Float",
      "use Float in fun ((3, true) : (Float, ?)) -> ()",
      tuple([float(3.), bool(false)]),
    ),
    read_again,
    missing("one Boolean", "fun x -> case x | true => 1 end", bool(false)),
    complete(
      "both Booleans, even when given an integer",
      "let f = fun x -> case x | true => 1 | false => 2 end in f(5)",
    ),
    missing(
      "the empty list",
      "fun x -> case x | [] => 0 end",
      cons(wild(), wild()),
    ),
    complete("both lists", "fun x -> case x | [] => 0 | _::_ => 1 end"),
    missing(
      "lists of none and one",
      "fun x -> case x | [] => 0 | [_] => 1 end",
      cons(wild(), cons(wild(), wild())),
    ),
    complete(
      "elements that only a tail tells",
      "fun x -> case x | [] => 0 | [_] => 1 | _::true::_ => 2 | _::false::_ => 3 end",
    ),
    complete("a pair", "fun x -> case x | (a, b) => a end"),
    complete("a pair in a let", "let ((a,b) : ?) = ? in a"),
    complete("a pair as a parameter", "fun ((a,b) : ?) -> a"),
    missing(
      "a part of a pair in a pair",
      "fun x -> case x | ((true, _), _) => 0 end",
      tuple([tuple([bool(false), wild()]), wild()]),
    ),
    complete(
      "all parts of a pair in a pair",
      "fun x -> case x | ((true, _), []) => 0 | ((false, _), []) => 1 | (_, _::_) => 2 end",
    ),
    missing("no arms", "fun (x : ?) -> case x end", wild()),
    complete("no arms at Void", "fun v : Void -> case v end"),
    complete("a hole", "fun x -> case x | ? => 0 end"),
    missing(
      "a hole in a pair",
      "fun x -> case x | (?, true) => 0 end",
      tuple([wild(), bool(false)]),
    ),
    missing("a let", "let (3 : ?) = (2 : ?) in ()", int(0)),
    missing("a parameter", "fun (3 : ?) -> ()", int(0)),
    missing(
      "an argument of a constructor",
      "type T = +A +B(Int) in fun x -> case x | A => 0 | B(3) => 1 end",
      ap(ctr("B"), int(0)),
    ),
    missing(
      "the argument of a parameterized sum",
      "type P(a) = +N +S(a) in fun x -> case x | N => 0 | S(true) => 1 end",
      ap(ctr("S"), bool(false)),
    ),
    complete(
      "all of a parameterized sum",
      "type P(a) = +N +S(a) in fun x -> case x | N => 0 | S(true) => 1 | S(false) => 2 end",
    ),
    complete(
      "all of a parameterized sum at ?",
      "type P(a) = +N +S(a) in fun x : P(?) -> case x | N => 0 | S(true) => 1 | S(false) => 2 end",
    ),
    missing(
      "None of Option",
      "fun x -> case x | Some(_) => 0 end",
      ctr("None"),
    ),
    complete(
      "all of Option",
      "fun x -> case x | None => 0 | Some(_) => 1 end",
    ),
    missing(
      "a recursive sum",
      recursive ++ "fun x -> case x | Nil => 0 | Cons(_, Nil) => 1 end",
      ap(ctr("Cons"), tuple([wild(), ap(ctr("Cons"), wild())])),
    ),
    complete(
      "all of a recursive sum",
      recursive
      ++ "fun x -> case x | Nil => 0 | Cons(_, Nil) => 1 | Cons(_, Cons(_)) => 2 end",
    ),
    missing(
      "a recursive sum through a list",
      "type Tree = +Empty +Leaf(Int) +Node([Tree]) in fun x -> case x | Node([]) => Empty | Leaf(_) => Empty end",
      ap(ctr("Node"), cons(wild(), wild())),
    ),
    missing(
      "labels",
      "fun x -> case x | (a=true, b=_) => 0 end",
      tuple_entries([labeled("a", bool(false)), labeled("b", wild())]),
    ),
    complete(
      "labels in another order",
      "fun x -> case x | (a=true, b=_) => 0 | (b=_, a=false) => 1 end",
    ),
    /* Only the place of a contradiction stays unknown. */
    missing(
      "two types that contradict",
      "fun x -> case x | 3 => 0 | true => 1 | false => 2 end",
      int(0),
    ),
    missing(
      "a list and a number",
      "fun x -> case x | [] => 0 | 3 => 1 end",
      cons(wild(), wild()),
    ),
    missing(
      "the first type is complete",
      "fun x -> case x | true => 0 | false => 1 | 3 => 2 end",
      int(0),
    ),
    missing(
      "all types are complete",
      "fun x -> case x | true => 0 | [] => 1 | false => 2 | _::_ => 3 end",
      wild(),
    ),
    missing(
      "both parts of a pair",
      "fun x -> case x | (3, true) => 0 | (true, 3) => 1 end",
      tuple([int(3), bool(false)]),
    ),
    missing(
      "labels in another order beside another type",
      "type G = +Y +W(?, G) in fun x -> case x | (W(1, Y), (r=true, l=true)) => 0 | (_, (l=_, r=false)) => 1 | 3 => 2 end",
      tuple([
        ap(ctr("W"), tuple([int(0), wild()])),
        tuple_entries([
          labeled("r", bool(true)),
          labeled("l", bool(false)),
        ]),
      ]),
    ),
    missing(
      "labels beside a complete type",
      "fun x -> case x | true => 0 | false => 1 | (a=3, b=_) => 2 end",
      tuple_entries([labeled("a", int(0)), labeled("b", wild())]),
    ),
    missing(
      "two in a pair",
      "fun x -> case x | (3, _) => 0 | (true, _) => 1 end",
      tuple([int(0), wild()]),
    ),
    complete(
      "beside a contradiction",
      "fun x -> case x | (3, true) => 0 | (true, _) => 1 | (_, true) => 2 | (_, false) => 3 end",
    ),
    missing(
      "a pair and no pair in the two branches of a Bool",
      "fun v : (Bool, ?) -> case v | (true, ()) => 0 | (false, (_, _)) => 1 end",
      tuple([bool(false), tuple([])]),
    ),
    missing(
      "a Bool beside an unknown",
      "fun x : (Bool, ?) -> case x | (true, ()) => 0 end",
      tuple([bool(false), tuple([])]),
    ),
    /* Each place that a recursive type unrolls to is one of its own. */
    complete(
      "arguments that change places",
      flip
      ++ "fun x : Flip(?,?) -> case x | A(()) => 0 | B(A((_,_))) => 1 | B(B(_)) => 2 end",
    ),
    complete(
      "arguments that change places, at types",
      flip
      ++ "fun x : Flip((),(Bool,Bool)) -> case x | A(()) => 0 | B(A((_,_))) => 1 | B(B(_)) => 2 end",
    ),
    complete(
      "an argument that stays",
      "type T(a,b) = +A(a) +B(T(a,[b])) in fun x : T(?,Bool) -> case x | A(()) => 0 | B(A((_,_))) => 1 | B(B(_)) => 2 end",
    ),
    complete(
      "an argument that grows",
      "type Grow(a) = +A(a) +B(Grow([a])) in fun x : Grow(?) -> case x | A(()) => 0 | B(A([])) => 1 | B(A((_,_)::_)) => 2 | B(B(_)) => 3 end",
    ),
    complete(
      "an argument used twice",
      "type D(a) = (a,a) in fun x : D(?) -> case x | ((),(_,_)) => 0 end",
    ),
  ];
};

let unknown_scrutinee_redundant_vars =
  has_errors(
    "Unknown Scrutinee is Exhaustive",
    {|
type Tree = +Empty + Leaf(Int) + Node([Tree]) in
let f = fun (x : ?) ->
  case x
    | x => Empty
    | {{{x}}} => Empty
    | {{{_}}} => Empty
  end
in ?|},
    [Marks([Redundant]), Marks([Redundant])],
  );

let unknown_scrutinee_tuples_of_many_lengths =
  has_errors(
    "Unknown Scrutinee: Tuples of Many Lengths",
    {|
    let x : ? = ? in
    case x
    | (x, y) => 1
    | (x, y, z) => 2
    | {{{(x, y, z)}}} => 3
    | {{{(a, b)}}} => 4
    | _ => 5
    end|},
    [Marks([Redundant]), Marks([Redundant])],
  );

let partially_unknown_scrutinee_inexhaustive =
  has_errors(
    "Partially Unknown Scrutinee: Inxhaustive",
    {|
type Tree = +Empty + Leaf(?) + Node([Tree]) in
let f = fun (x : Tree) ->
  {{{case x
    | Empty => 1
    | Leaf(_) => 2
  end}}}
in ?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              ap(constructor("Node", None), wild())
            ),
          ),
        ),
      ]),
    ],
  );

let partially_unknown_scrutinee_redundancy =
  has_errors(
    "Partially Unknown Scrutinee: Redundancy",
    {|
type Tree = +Empty + Leaf(?) + Node([Tree]) in
let f = fun (x : Tree) ->
  {{{case x
    | Empty => 1
    | Leaf(_) => 2
    | {{{Leaf(x)}}} => 3
  end}}}
in ?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              ap(constructor("Node", None), wild())
            ),
          ),
        ),
      ]),
      Marks([Redundant]),
    ],
  );

let labeled_tuple_exhaustiveness =
  no_errors(
    "Labeled Tuple Exhaustiveness Stress Test",
    {|
type ATree = +A + B + C + D in
type BTree = +E + F + G + H in
type Tuple = (x=ATree, y=BTree, z=ATree) in
let f = fun (tpl : Tuple) ->
  case tpl
    | (A, E, A) => 1
    | (x=B, y=E, z=C) => 2
    | (y=_, x=C, _) => 3
    | (z=C, y=_, x=D) => 5
    | (B, _, _) => 6
    | (x=A, _, _) => 7
    | (x=D, z=_, y=_) => 8
  end
in ?|},
  );

let labeled_tuple_inexhaustiveness =
  has_errors(
    "Labeled Tuple Inexhaustiveness Stress Test",
    {|
type ATree = +A + B + C + D in
type BTree = +E + F + G + H in
type Tuple = (x=ATree, y=BTree, z=ATree) in
let f = fun (tpl : Tuple) ->
  {{{case tpl
    | (A, E, A) => 1
    | (x=B, y=E, z=C) => 2
    | (y=_, x=C, _) => 3
    | (z=C, y=_, x=D) => 5
    | (B, _, _) => 6
    | (x=A, _, _) => 7
  end}}}
in ?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple_entries([
                labeled("x", constructor("D", None)),
                labeled("y", wild()),
                labeled("z", constructor("A", None)),
              ])
            ),
          ),
        ),
      ]),
    ],
  );

let labeled_tuple_redundancy =
  has_errors(
    "Labeled Tuple Redundancy Stress Test",
    {|
type ATree = +A + B + C + D in
type BTree = +E + F + G + H in
type Tuple = (x=ATree, y=BTree, z=ATree) in
let f = fun (tpl : Tuple) ->
  {{{case tpl
    | (A, E, A) => 1
    | {{{(x=A, y=E, z=A)}}} => 2
    | {{{(y=E, x=A, z=A)}}} => 3
    | {{{(A, z=A, y=E)}}} => 4
    | {{{(x=A, E, A)}}} => 5
  end}}}
in ?|},
    [
      Marks([
        InexhaustiveMatch(
          [],
          Grammar.Pat(
            IdTagged.FreshGrammar.Pat.(
              tuple_entries([
                labeled("x", constructor("A", None)),
                labeled("y", constructor("E", None)),
                labeled("z", constructor("B", None)),
              ])
            ),
          ),
        ),
      ]),
      Marks([Redundant]),
      Marks([Redundant]),
      Marks([Redundant]),
      Marks([Redundant]),
    ],
  );

let labeled_tuple_additional_error = {
  test_case(
    "Labeled Tuple Additional Error Test",
    `Quick,
    () => {
      /* the tuple owns its entries' `=` tiles, so they show its marks */
      let tuple_ann =
        Test_Statics_Prelude.(
          Some(
            Marks([
              Redundant,
              ExpectationMismatch({
                ana: FTemp.Typ.prod([]),
                syn:
                  FTemp.Typ.(
                    prod_entries([
                      Unlabeled(list(unknown(Internal))),
                      labeled("a", unknown(Internal)),
                    ])
                  ),
                written_size: Some(2),
                is_undecided: false,
              }),
            ]),
          )
        );
      Test_Statics_Prelude.(
        annotated_tree_test(
          {|case () | _ => ""| {{{([], a=?)}}} => "" end|},
          FTemp.Typ.(string()),
          FIError.(
            Exp.(
              match(
                tuple([]),
                [
                  (Pat.wild(), string("")),
                  (
                    Pat.(
                      tuple_entries(
                        ~ann=tuple_ann,
                        [
                          Unlabeled(list_lit([])),
                          labeled(
                            ~ann=tuple_ann,
                            ~label_ann=Some(Marks([InvalidLabel("a", [])])),
                            "a",
                            empty_hole(),
                          ),
                        ],
                      )
                    ),
                    string(""),
                  ),
                ],
              )
            )
          ),
        )
      );
    },
  );
};

let function_scrutinee =
  has_errors(
    "Function Scrutinee",
    {|let f: Int -> Int = fun x -> x in
case f
| g => g
| {{{h}}} => h
end|},
    [Marks([Redundant])],
  );

let type_function_scrutinee =
  has_errors(
    "Function Scrutinee",
    {|let f: poly a -> a -> a = typfun a -> fun x -> x in
case f
| g => g
| {{{h}}} => h
end|},
    [Marks([Redundant])],
  );

// tests a weird edge case where the label has no argument
let fun_labeled_tuple =
  no_errors(
    "Exhaustive fun w/ labeled tuple",
    {|
      let _ = fun (a=_) -> 0 in ?
    |},
  );

let exhaustive_ints_with_wilds =
  no_errors(
    "Exhaustive Int Tuples with Wilds",
    {|
      let f : (Int, Int, Int) -> Bool =
      fun x ->
        case x
          | (0, _, 0) => false
          | _ => false
        end
      in ?
    |},
  );

/* Menhir reads no label hole, so these parse as the editor does */
let no_errors_editor_parse = (name: string, code: string) =>
  test_case(name, `Quick, () =>
    Alcotest.check(
      testable_error_map,
      "Static Errors",
      Id.Map.empty,
      collect_errors(statics(parse_exp(code))) |> issue_map_of_marks_map,
    )
  );

/* An entry without a label matches whatever the value's is, so after such
   entries nothing is left, even while the value's label is not known
   (2782/F90). One with a label may not match then, nor may one whose own
   label is not known: the wildcard after it is needed. */
let unknown_label_scrutinee_redundant =
  test_case(
    "Unknown label in the scrutinee: a wildcard after unlabeled entries is redundant",
    `Quick,
    () =>
    Alcotest.check(
      list(testable_issue),
      "Static Errors",
      [Marks([Redundant])],
      collect_errors(
        statics(parse_exp("case (?=1, b=2) | (x, y) => x | _ => 0 end")),
      )
      |> issue_map_of_marks_map
      |> Id.Map.data,
    )
  );

let unknown_label_scrutinee_irredundant =
  no_errors_editor_parse(
    "Unknown label in the scrutinee: a wildcard after a labeled entry is not redundant",
    "case (?=1, b=2) | (a=x, y) => x | _ => 0 end",
  );

let unknown_label_pattern_irredundant =
  no_errors_editor_parse(
    "Unknown label in a pattern: a later wildcard is not redundant",
    "case (a=1, b=2) | (?=x, b=y) => x | _ => 0 end",
  );

/* 2782/F73: both raised an exception */
let label_type =
  no_errors_editor_parse(
    "A scrutinee whose type is a label",
    "fun (x : `a`) -> case x | y => 1 end",
  );

let label_type_in_entry =
  no_errors_editor_parse(
    "A scrutinee with an entry whose type is a label",
    "fun (x : (a=`b`, Bool)) -> case x | (y, true) => 1 | (_, false) => 2 end",
  );

/* 2782/F75: a label does not match a value with another one */
let labeled_pattern_irredundant =
  no_errors_editor_parse(
    "A label against an unknown value: another label is not redundant",
    "fun (x : ?) -> case x | (a=p) => 1 | (b=q) => 2 | _ => 3 end",
  );

let labeled_entry_irredundant =
  no_errors_editor_parse(
    "Labels against unknown entries: a later wildcard is not redundant",
    "fun (x : (?, ?)) -> case x | (a=p, b=q) => p | _ => 0 end",
  );

let exhaustive_strings_with_wilds =
  no_errors(
    "Exhaustive Strings Tuples with Wilds",
    {|
      let f : (String, String, String) -> Bool =
      fun x ->
        case x
          | ("", _, "") => false
          | _ => false
        end
      in ?
    |},
  );

let exhaustive_bools_with_wilds =
  no_errors(
    "Exhaustive Bools Tuples with Wilds",
    {|
      let f : (Bool, Bool, Bool) -> Bool =
      fun x ->
        case x
          | (false, _, false) => false
          | _ => false
        end
      in ?
    |},
  );

// Regression for #2074.
let regression_2074_tuplabel_emptyhole_label =
  test_case(
    "TupLabel with EmptyHole label in let-binding doesn't crash", `Quick, () =>
    switch (Haz3lcore.Parser.to_term("let (?=?) = 1 in 1", ~root=Exp)) {
    | None => Alcotest.fail("parse failed")
    | Some(term) =>
      let _ = statics(term);
      ();
    }
  );

/* `Ctr.float_of_ctr` decodes the ctrs `Ctr.of_float` makes, compared by
   bits so -0.0 survives, and gives `None` (shown as a wildcard) for any
   other ctr: one without the "f" prefix, one whose payload after it is not
   an int64, or one `of_float` wouldn't write even though the payload
   parses as an int64. */
let float_ctr_decoding = (name, ctr, expected: option(float)) =>
  test_case(name, `Quick, () =>
    check(
      option(int64),
      name,
      Option.map(~f=Util.FloatUtil.bits, expected),
      Option.map(~f=Util.FloatUtil.bits, Coverage.Ctr.float_of_ctr(ctr)),
    )
  );

let float_ctr_decoding_tests = [
  float_ctr_decoding(
    "Float ctr: round-trips 1.5",
    Coverage.Ctr.of_float(1.5),
    Some(1.5),
  ),
  float_ctr_decoding(
    "Float ctr: round-trips -0.0",
    Coverage.Ctr.of_float(-0.0),
    Some(-0.0),
  ),
  float_ctr_decoding(
    "Float ctr: missing prefix (int ctr)",
    Coverage.Ctr.of_sint(5),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: missing prefix (string ctr)",
    Coverage.Ctr.of_string("f1"),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: missing prefix (empty)",
    Coverage.Ctr.mk("", 0),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: malformed payload (false ctr)",
    Coverage.Ctr.false_ctr,
    None,
  ),
  float_ctr_decoding(
    "Float ctr: malformed payload (empty)",
    Coverage.Ctr.mk("f", 0),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: malformed payload (int64 overflow)",
    Coverage.Ctr.mk("f99999999999999999999", 0),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: non-canonical payload (leading zeros)",
    Coverage.Ctr.mk("f007", 0),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: non-canonical payload (plus sign)",
    Coverage.Ctr.mk("f+5", 0),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: non-canonical payload (hex)",
    Coverage.Ctr.mk("f0x10", 0),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: non-canonical payload (underscore)",
    Coverage.Ctr.mk("f1_0", 0),
    None,
  ),
  float_ctr_decoding(
    "Float ctr: canonical payload with arguments",
    Coverage.Ctr.mk("f0", 1),
    None,
  ),
];

/* Although Void has no values, the checker keeps the first A arm and
   marks the repeated A arm. Together A and B cover a later wildcard. */
let empty_argument_redundant = {
  open Coverage;
  let variant = (ctr, arg) =>
    ConstructorMap.Variant(ctr, ConstructorMap.empty_variant_ann, arg);
  let void = Typ.temp(Sum([]));
  let typ = Typ.temp(Sum([variant("A", Some(void)), variant("B", None)]));
  let a = Constraint.Ap("A", Some(Truth));
  let b = Constraint.Ap("B", None);
  let redundant = (name, pats, expected) =>
    Alcotest.check(
      list(int),
      name,
      expected,
      Coverage.check(pats, typ).redundant_rows,
    );
  test_case(
    "Redundant rules for a constructor of an empty type",
    `Quick,
    () => {
      redundant("A, A, B", [a, a, b], [1]);
      redundant("B, A, A", [b, a, a], [2]);
      redundant("A, B, _", [a, b, Truth], [2]);
    },
  );
};

/* With no arms, use the type alone to name a missing pattern. */
let empty_case_tests = {
  open IdTagged.FreshGrammar.Pat;
  let zero = big_int(Bigint.of_int(0));
  let no = bool(false);
  let pair = (a, b) => tuple([a, b]);
  let a = ap(constructor("A", None), wild());
  let recursive = x => pair(x, wild());
  [
    (
      "(a=Int, b=Bool)",
      tuple_entries([labeled("a", zero), labeled("b", no)]),
    ),
    ("+A + ?", constructor("A", None)),
    ("Int", zero),
    ("String", string("")),
    ("Bool", no),
    ("[Int]", list_lit([])),
    ("+A + B", constructor("A", None)),
    ("+A(Int) + B", constructor("B", None)),
    ("+A(Int)", a),
    ("rec T -> +Cons(Int, T)", ap(constructor("Cons", None), wild())),
    ("rec T -> +Nil + Cons(Int, T)", constructor("Nil", None)),
    ("(+A(+B(Bool)), Bool)", pair(a, no)),
    ("(+A(Int), +A(Int), +A(Int), +A(Int))", tuple([a, a, a, a])),
    ("(Int, Bool)", pair(zero, no)),
    (
      "(Int, (Int, (Int, (Int, Bool))))",
      pair(zero, pair(zero, pair(zero, pair(zero, no)))),
    ),
    ("rec T -> (Int, T)", recursive(zero)),
    ("(rec T -> (Bool, T), Bool)", pair(recursive(no), no)),
  ]
  |> List.map(~f=((ty, pat)) =>
       inexhaustive_witnesses(
         "Empty case on " ++ ty,
         "let x : " ++ ty ++ " = ? in case x end",
         [pat],
       )
     );
};

/* Each sibling gets the same space, even for the same recursive alias. */
let empty_case_limits = {
  open IdTagged.FreshGrammar.Pat;
  let r = tuple([int(0), wild()]);
  let double = p => tuple([p, p]);
  [
    no_errors("No known tags in an open sum", "fun x : (+ ?) -> case x end"),
    inexhaustive_witnesses(
      "Recursive siblings expand independently",
      "type R = (Int, R) in fun x : (R, R) -> case x end",
      [double(r)],
    ),
    inexhaustive_witnesses(
      "Stop on the first recursive return",
      "fun x : rec T -> (T,T,T) -> case x end",
      [tuple([wild(), wild(), wild()])],
    ),
    inexhaustive_witnesses(
      "Bound the expansion of repeated pairs",
      "type P(a) = (a,a) in fun x : P(P(P(P(P(P(Int)))))) -> case x end",
      [Fn.apply_n_times(~n=5, double, wild())],
    ),
  ];
};

let tests = (
  "Pattern Coverage Checker",
  empty_case_limits
  @ empty_case_tests
  @ [
    bare_let,
    bare_fun,
    annotated_let,
    annotated_fun,
    let_tuple,
    fun_tuple,
    annotated_let_tuple,
    annotated_fun_tuple,
    peanut_1a,
    peanut_1b,
    peanut_2a,
    peanut_2b,
    peanut_2c,
    peanut_3a,
    peanut_3b,
    loooong_list,
    list_inexhaustive_nil,
    list_inexhaustive_cons,
    list_inexhaustive_cons_long,
    list_inexhaustive_tuple_with_elt,
    list_inexhaustive_triple,
    list_inexhaustive_triple_elt_first,
    list_inexhaustive_middle_quad,
    integers_exhaustive,
    integers_non_exhaustive,
    integers_tuple_non_exhaustive,
    integers_redundant,
    floats_exhaustive,
    floats_signed_zeros,
    floats_signed_zero_redundant,
    floats_signed_zeros_tuple,
    floats_twelve_digits_tuple,
    floats_ints_unknown,
    floats_ints_unknown_tuple,
    floats_non_exhaustive,
    floats_tuple_non_exhaustive,
    floats_redundant,
    strings_exhaustive,
    strings_non_exhaustive,
    strings_non_exhaustive_empty,
    strings_non_exhaustive_tuple,
    strings_redundant,
    bools_exhaustive,
    bools_non_exhaustive,
    bools_redundant,
    unit_exhaustive,
    unit_redundant,
    rank_compare,
    rank_compare_inexhaustive,
    rank_let_inexhaustive,
    rank_fun_inexhaustive,
    nested_constructors_inexhaustive,
    nested_constructors_exhaustive,
    seen_ctrs_then_truth_exhaustive,
    multiple_holes_irredundant,
    redundant_branches(
      "A hole inside Graded leaves the third arm reachable",
      {|type Exam = + Graded(Bool) + Missed in
        case (Graded(true), true)
        | (Graded(?), true) => 1
        | (Graded(true), false) => 2
        | (Graded(true), true) => 3 end|},
      [],
    ),
    redundant_branches(
      "A hole in an earlier column does not complete a later column for redundancy",
      {|case (true, true)
        | (?, true) => 1
        | (true, false) => 2
        | (true, _) => 3 end|},
      [],
    ),
    no_errors(
      "Distinct tuples ascribed `?` in a Bool match",
      "case true | ((1, 2) : ?) => 1 | ((1, 3) : ?) => 2 | _ => 3 end",
    ),
    has_errors(
      "A repeated tag is redundant even if the sum is open",
      "type T = + A + ? in fun x : T -> case x | A => 1 | {{{A}}} => 2 | _ => 3 end",
      [Marks([Redundant])],
    ),
    inexhaustive_witnesses(
      "Unfolding a recursive payload does not refine a missing case",
      "type G = + Y + W(?, G) in fun x : ? -> case x | (_, Y) => 0 | (false, W((_, _))) => 1 end",
      [
        IdTagged.FreshGrammar.Pat.(
          tuple([wild(), ap(constructor("W", None), wild())])
        ),
      ],
    ),
    inexhaustive_witnesses(
      "A sum hole leaves a missing known tag visible",
      "type T = + A + B + ? in fun x : T -> case x | A => 1 end",
      [IdTagged.FreshGrammar.Pat.constructor("B", None)],
    ),
    no_errors(
      "A sum with no known tag supplies no witness in a pair",
      "type T = + ? in fun x : (T, Bool) -> case x | (_, true) => 1 end",
    ),
    no_errors(
      "A hole alone can stand for a variant that reaches the wildcard",
      "module M : { let x : + ? } = { type T = + B; let x = B } in case M.x | _ => 1 end",
    ),
    inexhaustive_witnesses(
      "Conflicting arms before a sum with no known constructors",
      "type T = + ? in fun x : (?, T) -> case x | (true, _) => 1 | (1, _) => 2 end",
      [IdTagged.FreshGrammar.Pat.(tuple([bool(false), wild()]))],
    ),
    no_errors(
      "A value passed through a sum hole reaches the arm after the named variants",
      "module M : { type T = + A + ?; let x : T } = { type T = + A + B; let x = B } in case M.x | A => 0 | _ => 1 end",
    ),
    no_errors(
      "Naming the sum locally keeps its open remainder",
      "type U = + A + B in let x : (+ A + ?) = B in case x | A => 0 | _ => 1 end",
    ),
    no_errors(
      "The remaining column distinguishes arms reached through a sum hole",
      "type T = + A + ? in fun x : (T, Bool) -> case x | (A, _) => 0 | (_, true) => 1 | (_, false) => 2 end",
    ),
    no_errors(
      "A sum hole adds no witness to the declared tags",
      "type T = + A + ? in fun x : (T, Bool) -> case x | (A, _) => 0 | (_, true) => 1 end",
    ),
    has_errors(
      "A wildcard covers a sum hole and makes the next wildcard redundant",
      "type T = + A + ? in fun x : T -> case x | A => 0 | _ => 1 | {{{_}}} => 2 end",
      [Marks([Redundant])],
    ),
    inexhaustive_witnesses(
      "A sum hole leaves missing payloads of its known tags visible",
      "type T = + A(Bool) + ? in fun x : T -> case x | A(true) => 1 end",
      [
        IdTagged.FreshGrammar.Pat.(ap(constructor("A", None), bool(false))),
      ],
    ),
    no_errors(
      "One constructor cannot exhaust an unknown type",
      "fun x : ? -> case x | true => 1 | _ => 2 end",
    ),
    unknown_scrutinee_redundant_vars,
    unknown_scrutinee_tuples_of_many_lengths,
    partially_unknown_scrutinee_inexhaustive,
    partially_unknown_scrutinee_redundancy,
    labeled_tuple_exhaustiveness,
    labeled_tuple_inexhaustiveness,
    labeled_tuple_redundancy,
    labeled_tuple_additional_error,
    function_scrutinee,
    inexhaustive_witnesses(
      "A literal ascribed `?` leaves the function itself uncovered",
      "case (fun x -> x) | (1 : ?) => () end",
      [IdTagged.FreshGrammar.Pat.wild()],
    ),
    type_function_scrutinee,
    fun_labeled_tuple,
    unknown_label_scrutinee_redundant,
    unknown_label_scrutinee_irredundant,
    unknown_label_pattern_irredundant,
    label_type,
    label_type_in_entry,
    labeled_pattern_irredundant,
    labeled_entry_irredundant,
    exhaustive_ints_with_wilds,
    exhaustive_strings_with_wilds,
    exhaustive_bools_with_wilds,
    parameterized_sum_exhaustive,
    parameterized_sum_inexhaustive,
    parameterized_recursive_list_exhaustive,
    parameterized_recursive_self_ref_exhaustive,
    missing_case_of_recursive_types,
    regression_2074_tuplabel_emptyhole_label,
    empty_argument_redundant,
  ]
  @ unknown_scrutinee_tests
  @ float_ctr_decoding_tests
  @ label_typed_tests
  @ labels_in_example_tests
  @ ctr_at_type_without_ctrs_tests
  @ foreign_ctr_tests
  @ foreign_ctr_no_row_tests
  @ foreign_ctr_redundancy_tests
  @ literal_named_ctr_with_arg_tests
  @ [sint_in_int_column, void_column_redundant]
  @ holes_redundancy_tests
  @ exhaustive_column_tests
  @ recursive_non_sum_tests,
);
