open Alcotest;
open Language;
open Mark;
open Test_Statics_Prelude;
open Poly;

/* InexhaustiveMatch carries elab_syn_ty for the match head; statics may use a type
   alias (e.g. Var("Tree")) vs Unknown. Coverage tests care about the example
   pattern and nested marks, not the exact syntactic type form. */
let rec equal_mark_for_coverage = (m1: Mark.t, m2: Mark.t): bool =>
  switch (m1, m2) {
  | (InexhaustiveMatch(_, ms1, p1), InexhaustiveMatch(_, ms2, p2)) =>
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
    MenhirParser.Interface.parse_program(s),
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
          FTemp.Typ.unknown(Internal),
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
  | [InexhaustiveMatch(_, _, example)] => example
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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

/* The Menhir parser reads no negative float patterns, so these parse
   with the editor's parser. */
let has_redundant_arm = (name, src, expected) =>
  test_case(name, `Quick, () =>
    check(
      bool,
      src,
      expected,
      statics(parse_exp(src))
      |> collect_errors
      |> Id.Map.exists(~f=marks => List.mem(marks, Redundant, ~equal=(==))),
    )
  );

/* The witness that the match in `src` misses, if one is marked */
let has_witness = (name, src, expected: Pat.t) =>
  test_case(name, `Quick, () =>
    check(
      list(testable(Fmt.using(Any.show, Fmt.string), Any.fast_equal)),
      src,
      [Grammar.Pat(expected)],
      statics(parse_exp(src))
      |> collect_errors
      |> Id.Map.data
      |> List.concat
      |> List.filter_map(~f=mark =>
           switch (mark) {
           | InexhaustiveMatch(_, _, witness) => Some(witness)
           /* Only this mark has a witness, and no other is under test. */
           | _ => None
           }
         )
      |> List.fold(~init=[], ~f=(seen, witness) =>
           List.mem(seen, witness, ~equal=Any.fast_equal)
             ? seen : [witness, ...seen]
         ),
    )
  );

/* A label's type is no sum: only a wildcard covers it, as it does Int. */
let label_type_tests =
  IdTagged.FreshGrammar.Pat.[
    has_witness("Label types: no arms", "case (1 : `a`) end", wild()),
    has_witness(
      "Label types: in a later column",
      "case (true, (1 : `a`)) | (true, _) => () end",
      tuple([bool(false), wild()]),
    ),
  ];

let floats_signed_zeros =
  has_redundant_arm(
    "Floats: -0.0 is a different arm from 0.0",
    "let x : Float = ? in case x | 0.0 => 1 | -0.0 => 2 | _ => 3 end",
    false,
  );

let floats_signed_zero_redundant =
  has_redundant_arm(
    "Floats: a repeated -0.0 is redundant",
    "let x : Float = ? in case x | -0.0 => 1 | -0.0 => 2 | _ => 3 end",
    true,
  );

/* In a later column, 0.0 and -0.0 key different submatrices. */
let floats_signed_zeros_tuple =
  has_redundant_arm(
    "Floats: (-0.0, true) is a different arm from (0.0, true)",
    "let x : (Float, Bool) = ? in case x | (0.0, true) => 1 | (-0.0, true) => 2 | _ => 3 end",
    false,
  );

/* Coverage keys a later column by bits too, not by a 12-digit
   `string_of_float`. */
let floats_twelve_digits_tuple =
  has_redundant_arm(
    "Floats: floats that agree to 12 digits are different arms",
    "let x : (Float, Bool) = ? in case x | (_, true) => 1 | (1.0000000000001, false) => 2 | (1.0000000000002, false) => 3 | _ => 4 end",
    false,
  );

let floats_ints_unknown =
  has_redundant_arm(
    "Floats: 0.0 is a different arm from 0 under ? in one column",
    "let x : ? = ? in case x | 0 => 1 | 0.0 => 2 | _ => 3 end",
    false,
  );

/* Under `?`, int and float arms key different submatrices, so 0 and 0.0
   don't merge: (0.0, true) reaches arm 3. */
let floats_ints_unknown_tuple =
  has_redundant_arm(
    "Floats: 0.0 is a different arm from 0 under ?",
    "let x : ? = ? in case x | (0, true) => 1 | (0.0, false) => 2 | (0.0, true) => 3 | _ => 4 end",
    false,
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
          [],
          Grammar.Pat(IdTagged.FreshGrammar.Pat.(bool(true))),
        ),
      ]),
      Marks([
        InexhaustiveMatch(
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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

let unknown_scrutinee_exhaustive =
  no_errors(
    "Unknown Scrutinee is Exhaustive",
    {|
type Tree = +Empty + Leaf(Int) + Node([Tree]) in
let f = fun (x : ?) ->
  case x
    | Node([]) => Empty
  end
in ?|},
  );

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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
          FTemp.Typ.unknown(Internal),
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
    "fun (x : ?) -> case x | (a=p) => 1 | (b=q) => 2 end",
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

let tests = (
  "Pattern Coverage Checker",
  [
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
    unknown_scrutinee_exhaustive,
    unknown_scrutinee_redundant_vars,
    unknown_scrutinee_tuples_of_many_lengths,
    partially_unknown_scrutinee_inexhaustive,
    partially_unknown_scrutinee_redundancy,
    labeled_tuple_exhaustiveness,
    labeled_tuple_inexhaustiveness,
    labeled_tuple_redundancy,
    labeled_tuple_additional_error,
    function_scrutinee,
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
  ]
  @ float_ctr_decoding_tests
  @ label_type_tests,
);
