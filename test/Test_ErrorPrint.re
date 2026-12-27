/* Printing a static error, and a node's type, for the user to read. */

open Alcotest;
open Haz3lcore;
open Language;

let info_map = (code: string): Statics.Map.t =>
  switch (Parser.to_zipper(~root=Exp, code)) {
  | None => fail("parse failure: " ++ code)
  | Some(z) =>
    fst(
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
      ),
    )
  };

/* Programs where a type binder shadows another, each with an error mentioning
   a type one of the two is in. */
let shadowing = [
  "typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> (t : T)",
  "typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> ((t, u) : (T, T))",
  "(typfun T -> fun (t : T) -> typfun T -> t) && true",
  "type a' = Bool in (typfun a -> fun (x : a) -> typfun a -> fun (y : a') -> fun (z : a) -> (x, y, z)) && true",
  "type T = Int in let x : T = 1 in type T = Bool in !x",
  "typfun T -> fun (t : T) -> type T = Int -> T in fun (g : T) -> (g, t) && true",
  "typfun T -> type X = T in fun (g : poly T -> T) -> (g : poly T -> X)",
];

let errors_of = (code: string): list(string) =>
  ErrorPrint.all(info_map(code));

/* Whether one of [code]'s messages matches [pattern]. */
let reports = (code: string, pattern: string) => {
  let messages = errors_of(code);
  let matches = m =>
    switch (Str.search_forward(Str.regexp(pattern), m, 0)) {
    | _ => true
    | exception Stdlib.Not_found => false
    };
  check(
    bool,
    String.concat(~sep="\n", messages),
    true,
    List.exists(messages, ~f=matches),
  );
};

/* A tag naming the site of a binding, as a pattern for [reports]. */
let tag = "~[0-9a-f][0-9a-f][0-9a-f]";

let contains = (needle: string, hay: string): bool =>
  String.is_substring(hay, ~substring=needle);

let check_has = (code: string, expected: string) => {
  let errs = errors_of(code);
  if (!List.exists(errs, ~f=contains(expected))) {
    fail(
      Printf.sprintf(
        "expected an error containing %S, got: [%s]",
        expected,
        String.concat(~sep="; ", errs),
      ),
    );
  };
};

/* What is said of a program whose signature declares a module, `%` in it: the
   same whether by `module` or by `let`. */
let module_in_signature = (name, program, expected) =>
  test_case(name, `Quick, () =>
    List.iter(["module", "let"], ~f=keyword =>
      check(
        list(string),
        keyword,
        expected,
        errors_of(
          String.substr_replace_all(program, ~pattern="%", ~with_=keyword),
        ),
      )
    )
  );

let marked = (code: string): list(string) =>
  errors_of(code) |> List.sort(~compare=String.compare);

let error_on = (term: string, message: string): string =>
  "Error in term:\n  " ++ term ++ "\nNature of error: " ++ message;

/* An entry that takes no label shows as `?`, so a message says where a label
   does not fit it */
let unknown_entry_tests = (
  "ErrorPrint.UnknownEntries",
  [
    test_case("types that look the same", `Quick, () =>
      check_has(
        "let x : ((?), Int) = ? in let y : (?, Int) = ? in "
        ++ "let z : (a=Int, Int) = ? in [x, y, z]",
        "Expecting elements to have consistent types but got types: "
        ++ "(?, Int), (?, Int), (a=Int, Int); missing label a",
      )
    ),
    test_case("an expected label", `Quick, () =>
      check_has(
        "let x : ((?), (?)) = ? in let z : (a=Int, b=Int) = x in z",
        "Expecting type (a=Int, b=Int) but got inconsistent type (?, ?); "
        ++ "missing labels a, b",
      )
    ),
    test_case("an unexpected label", `Quick, () =>
      check_has(
        "let x : (a=Int, Int) = ? in let z : [((?), Int)] = [x] in z",
        "Expecting type (?, Int) but got inconsistent type (a=Int, Int); "
        ++ "unexpected label a; no labels were expected",
      )
    ),
    test_case("types with parameters", `Quick, () =>
      List.iter(
        ~f=((src, message)) => check_has(src, message),
        [
          (
            "type R(a) = ((?), a) in type S(a) = (l=Int, a) in "
            ++ "let x : R(Int) = ? in let y : S(Int) = x in y",
            "Expecting type S(Int) but got inconsistent type R(Int); "
            ++ "missing label l",
          ),
          (
            "let x : Option(((?), Int)) = None in "
            ++ "let y : Option((l=Int, Int)) = x in y",
            "Expecting type Option((l=Int, Int)) but got inconsistent type "
            ++ "Option((?, Int)); missing label l",
          ),
          /* A recursive family, at an argument and in its definition */
          (
            "type L(a) = + N + C(a, L(a)) in let x : L(((?), Int)) = N in "
            ++ "let y : L((l=?, Int)) = N in [x, y]",
            "Expecting elements to have consistent types but got types: "
            ++ "L((?, Int)), L((l=?, Int)); missing label l",
          ),
          (
            "type L(a) = + N + C((?), a, L(a)) in "
            ++ "type K(a) = + N + C(l=?, a, K(a)) in "
            ++ "let x : L(Int) = N in let y : K(Int) = x in y",
            "Expecting type K(Int) but got inconsistent type L(Int); "
            ++ "missing label l",
          ),
          (
            "let f : poly a -> ((?), a) -> a = ? in "
            ++ "let g : poly b -> (l=Int, b) -> b = f in g",
            "Expecting type poly b -> (l=Int, b) -> b but got inconsistent "
            ++ "type poly a -> (?, a) -> a; missing label l",
          ),
        ],
      )
    ),
    test_case(
      "a mismatch of the types themselves says nothing more", `Quick, () =>
      check(
        list(string),
        "messages",
        [
          error_on(
            "x",
            "Expecting type (a=Int, Int) but got inconsistent type (?, Bool)",
          ),
        ],
        marked("let x : ((?), Bool) = ? in let z : (a=Int, Int) = x in z"),
      )
    ),
  ],
);

let hint_case = (name, code, expected) =>
  test_case(name, `Quick, () =>
    check(list(string), code, expected, marked(code))
  );

let not_a_literal = term => error_on(term, "Expected a string literal");

/* `module M = { ... }` of 12 items, each [item] with its number for `%d`. */
let many = (item: string): string =>
  "module M = { "
  ++ String.concat(
       ~sep="; ",
       List.init(12, ~f=i =>
         String.substr_replace_all(
           item,
           ~pattern="%d",
           ~with_=Int.to_string(i + 1),
         )
       ),
     )
  ++ " }";

let hint_tests = (
  "ErrorPrint.HintedTest",
  [
    hint_case(
      "an expression of type String",
      {|hint "a" ++ "b" test false end|},
      [not_a_literal({|"a" ++ "b"|})],
    ),
    hint_case(
      "a variable, which is still used",
      {|let s = "a" in hint s test false end|},
      [not_a_literal("s")],
    ),
    hint_case(
      "a parenthesized expression is marked once",
      {|hint ("a" ++ "b") test false end|},
      [not_a_literal({|("a" ++ "b")|})],
    ),
    hint_case(
      "an ascribed literal",
      {|hint "a" : String test false end|},
      [not_a_literal({|"a":String|})],
    ),
    hint_case(
      "a literal of another type",
      {|hint 1 test false end|},
      [not_a_literal("1")],
    ),
    hint_case(
      "a parenthesized literal of another type",
      {|hint (1) test false end|},
      [not_a_literal("(1)")],
    ),
    hint_case(
      "an error inside the hint keeps its own",
      {|hint 1 + true test false end|},
      [
        not_a_literal("1 + true"),
        error_on("true", "Expecting type Int but got inconsistent type Bool"),
      ],
    ),
    hint_case(
      "a literal ascribed a type it does not have",
      {|hint "a" : Int test false end|},
      [
        error_on(
          {|"a"|},
          "Expecting type Int but got inconsistent type String",
        ),
        not_a_literal({|"a":Int|}),
      ],
    ),
    hint_case("a literal", {|hint "a" test false end|}, []),
    hint_case("a parenthesized literal", {|hint (("a")) test false end|}, []),
    hint_case("a projected literal", {|hint ^^text("a") test false end|}, []),
    hint_case("an empty hole", {|hint ? test false end|}, []),
    hint_case("a parenthesized hole", {|hint (?) test false end|}, []),
    test_case("a term with an error of its own gets no second one", `Quick, () =>
      List.iter(
        [
          "hint x test false end",
          "hint (x) test false end",
          "hint 1.2.3 test false end",
        ],
        ~f=code => {
          let messages = marked(code);
          check(int, code, 1, List.length(messages));
          check(
            bool,
            code,
            false,
            List.exists(messages, ~f=contains("Expected a string literal")),
          );
        },
      )
    ),
    test_case("a variable in the hint is not unused", `Quick, () =>
      check(
        int,
        "warnings",
        0,
        List.length(
          Statics.Map.warning_ids(
            info_map({|let s = "a" in hint s test false end|}),
          ),
        ),
      )
    ),
    hint_case(
      "a module where a type goes",
      "module M = { type T = Int } in let y : M = ? in y",
      [error_on("M", "M is a module, not a type; its types are M.T")],
    ),
    hint_case(
      "a module of many types where a type goes",
      many("type T%d = Int") ++ " in let y : M = ? in y",
      [
        error_on(
          "M",
          "M is a module, not a type; its types are M.T1, M.T2, M.T3, M.T4, M.T5 and 7 more",
        ),
      ],
    ),
    hint_case(
      "a member that a module of many has not",
      many("let v%d = 1") ++ " in M.v",
      [
        error_on(
          "v",
          "Module has no member v; its members are v1, v2, v3, v4, v5 and 7 more",
        ),
      ],
    ),
    hint_case(
      "a second name of a module where a type goes",
      "module M : { type T = Int } = { type T = Int; type U = T } in module N = M in let y : N = ? in y",
      [error_on("N", "N is a module, not a type; its types are N.T")],
    ),
    hint_case(
      "errors inside the hint show",
      {|hint x ++ "b" test false end|},
      [
        error_on("x", "Variable x is not bound"),
        not_a_literal({|x ++ "b"|}),
      ],
    ),
  ],
);

/* A list or a tuple has several ids, with an Info at each. Statics says after
   that Info what the program has there (Statics.in_program), at all of them:
   else the errors at each would count as others. */
let repeated_error_tests = (
  "ErrorPrint.RepeatedErrors",
  List.map(
    ~f=
      code =>
        test_case(code, `Quick, () =>
          check(int, "errors", 1, List.length(errors_of(code)))
        ),
    [
      "let l = [1, true, 2] in l",
      "let m : (a=Int, b=Int, c=Int) = { let a = 1; let b = 2 } in m",
      "let f = fun (x : Int, y : Int) -> x in f(1, 2, 3)",
    ],
  ),
);

let tests = [
  unknown_entry_tests,
  hint_tests,
  repeated_error_tests,
  (
    "ErrorPrint.TypeNames",
    [
      test_case(
        "the reported term keeps its type annotation",
        `Quick,
        () => {
          module Fresh = IdTagged.FreshGrammar;
          check(
            string,
            "expression",
            "1:Bool",
            ErrorPrint.Print.term(
              Exp(Fresh.Exp.asc(Fresh.Exp.int(1), Fresh.Typ.bool())),
            ),
          );
        },
      ),
      test_case("a renamed binder's own info shows it as written", `Quick, () =>
        List.iter(shadowing, ~f=code =>
          check(
            list(string),
            code,
            [],
            Id.Map.fold(
              info_map(code),
              ~init=[],
              ~f=(~key as _, ~data as info: Info.t, renamed) =>
              switch (info) {
              | InfoTPat({ user_term, _ }) =>
                switch (TPat.tyvar_of_utpat(user_term)) {
                | Some(x) when Option.is_none(TyVar.as_written(x)) => [
                    TyVar.show(x),
                    ...renamed,
                  ]
                | Some(_)
                | None => renamed
                }
              | _ => renamed
              }
            ),
          )
        )
      ),
      test_case(
        "a mismatch between two bindings of one name tags the one not meant here",
        `Quick,
        () =>
        reports(
          "typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> (t : T)",
          "Expecting type T but got inconsistent type T~[0-9a-f][0-9a-f][0-9a-f]$",
        )
      ),
      test_case(
        "a binder inside a type with nothing else of its name in scope is not tagged",
        `Quick,
        () =>
        reports(
          "typfun T -> type X = T in fun (g : poly T -> T) -> (g : poly T -> X)",
          "Expecting type poly T -> X but got inconsistent type poly T -> T$",
        )
      ),
      test_case(
        "a name a binder inside the type shadows is tagged, the binder is not",
        `Quick,
        () =>
        reports(
          "typfun T -> fun (x : T) -> ((typfun T -> x) : Int)",
          "inconsistent type poly T -> T" ++ tag ++ "$",
        )
      ),
      test_case(
        "each binding shadowed inside a type is tagged where it is shadowed",
        `Quick,
        () =>
        reports(
          "(typfun T -> fun (a : T) -> typfun T -> fun (b : T) -> typfun T -> fun (c : T) -> (a, b, c)) : Int",
          "inconsistent type poly T -> T -> (poly T -> T -> (poly T -> T -> (T"
          ++ tag
          ++ ", T"
          ++ tag
          ++ ", T)))$",
        )
      ),
      test_case(
        "a binding is tagged also in a sum's entry that is no constructor",
        `Quick,
        () =>
        reports(
          "typfun T -> fun (x : (+ [T] + N)) -> typfun T -> fun (y : T) -> (x : Int)",
          "inconsistent type \\+ \\[T" ++ tag ++ "\\] \\+ N$",
        )
      ),
      /* The instances of a polymorphic type share the ids of its
         annotation, and only an instance whose argument mentions its
         binder's name has that binder renamed apart. */
      test_case(
        "instances of one polymorphic type each tag what their own binder shadows",
        `Quick,
        () => {
          let f = "let f : poly A -> poly X -> (A, X) = ? in typfun X -> ";
          reports(
            f ++ "((f@<X>, f@<Int>) : Bool)",
            "inconsistent type ((poly X -> (X"
            ++ tag
            ++ ", X)), (poly X -> (Int, X)))$",
          );
          reports(
            f ++ "((f@<Int>, f@<X>) : Bool)",
            "inconsistent type ((poly X -> (Int, X)), (poly X -> (X"
            ++ tag
            ++ ", X)))$",
          );
        },
      ),
      test_case(
        "a binding shadowed in several instances has one tag", `Quick, () =>
        reports(
          "let f : poly A -> poly X -> (A, X) = ? in typfun X -> typfun Y -> ((f@<X>, f@<Y>, f@<(X, Y)>) : Int)",
          "inconsistent type ((poly X -> (X\\("
          ++ tag
          ++ "\\), X)), (poly X -> (Y, X)), (poly X -> ((X\\1, Y), X)))$",
        )
      ),
      test_case(
        "an argument instantiated outside and inside a binder of its name is tagged only inside",
        `Quick,
        () =>
        reports(
          "let f : poly A -> (A, poly X -> (A, X)) = ? in typfun X -> (f@<X> : Int)",
          "inconsistent type (X, (poly X -> (X" ++ tag ++ ", X)))$",
        )
      ),
      /* https://github.com/hazelgrove/hazel/issues/2478 */
      test_case(
        "a type whose name means another binding here is written out",
        `Quick,
        () =>
        reports(
          "type T = Int in let x : T = 1 in type T = Bool in !x",
          "Expecting type Bool but got inconsistent type Int$",
        )
      ),
      test_case(
        "a type of a module that is shadowed is written out", `Quick, () =>
        reports(
          "module M = {type T = Int} in let x : M.T = 1 in module M = {type T = Bool} in (x : M.T)",
          "Expecting type M.T but got inconsistent type Int$",
        )
      ),
      test_case(
        "so is one in a message that expects no particular type", `Quick, () =>
        reports(
          "type T = Int in let x : T = 1 in type T = Bool in x(1)",
          "but got inconsistent type Int$",
        )
      ),
      /* An unbound type name is unknown to statics, and a message shows it
         as any unknown: shown by name, it would read as a type of that
         name, which a type bound later, and shown beside it, may be. */
      test_case(
        "an unbound type name in an annotation is shown as unknown", `Quick, () =>
        reports(
          "let f : T -> Int = fun x -> 1 in (f : Bool)",
          "Expecting type Bool but got inconsistent type \\? -> Int$",
        )
      ),
      test_case(
        "an unbound type name inside a list type is shown as unknown",
        `Quick,
        () =>
        reports(
          "let xs : [T] = [] in (xs : Int)",
          "Expecting type Int but got inconsistent type \\[\\?\\]$",
        )
      ),
      test_case(
        "an unbound type name beside a written unknown is shown as it is",
        `Quick,
        () =>
        reports(
          "let f = fun (x : T) -> fun (y : ?) -> y in (f : Int)",
          "Expecting type Int but got inconsistent type \\? -> \\? -> \\?$",
        )
      ),
      test_case(
        "an unbound type name is not shown as the type bound to its name later",
        `Quick,
        () =>
        reports(
          "let f = fun (x : T) -> x in type T = Int in let h : T = f in h",
          "Expecting type T but got inconsistent type \\? -> \\?$",
        )
      ),
      test_case(
        "an unknown from an unbound type name is told from a bound type of its name",
        `Quick,
        () =>
        reports(
          "let f = fun (x : T) -> x in type T = Int in let g = fun (y : T) -> (f(1), y) in (g : Bool)",
          "Expecting type Bool but got inconsistent type T -> (\\?, T)$",
        )
      ),
      test_case(
        "an unbound type name in a let annotation is told from a bound type of its name",
        `Quick,
        () =>
        reports(
          "let xs : [T] = [] in type T = Int in let ys : [T] = [1] in ((xs, ys) : Bool)",
          "Expecting type Bool but got inconsistent type (\\[\\?\\], \\[T\\])$",
        )
      ),
      test_case(
        "a payload of a recursive type has the type's name",
        `Quick,
        () => {
          let tree = "type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in ";
          let expects = (expected, code) =>
            reports(code, "Expecting type " ++ expected ++ " but got ");
          expects(
            "Tree(Int)",
            tree ++ "let t : Tree(Int) = Node(Leaf, 1, 5) in t",
          );
          expects(
            "Tree(Int)",
            tree
            ++ "type IntTree = Tree(Int) in let t : IntTree = Node(Leaf, 1, 5) in t",
          );
          /* The name written, where it is another alias for the family. */
          expects(
            "T(Int)",
            tree ++ "type T = Tree in let t : T(Int) = Node(Leaf, 1, 5) in t",
          );
          expects("T", "type T = + A(T) + B in let t : T = A(5) in t");
          /* Any shape, not only a sum's. */
          expects(
            "S(Bool)",
            "type S(a) = Int -> (a, S(a)) in let s : S(Bool) = fun x -> (true, 2) in s",
          );
          expects(
            "P((Int, Int))",
            "type P(a) = + N + C(a, P((a, a))) in let p : P(Int) = C(1, 2) in p",
          );
        },
      ),
      test_case(
        "a payload's type is not called by a name that means another type",
        `Quick,
        () => {
          let tree = "type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in ";
          /* Shadowed where the payload is used: tagged, as any such type. */
          reports(
            tree
            ++ "fun (t : Tree(Int)) -> type Tree(a) = + Bud(a) in case t | Node(l, _, _) => (l : Bool) | _ => true end",
            "Expecting type Bool but got inconsistent type Tree"
            ++ tag
            ++ "(Int)$",
          );
          /* Out of its scope: the type itself. */
          reports(
            "let f = "
            ++ tree
            ++ "fun (t : Tree(Int)) -> case t | Node(l, _, _) => l | _ => t end in (f : Int)",
            "got inconsistent type (rec Tree -> .*)(Int) -> (rec Tree -> .*)(Int)$",
          );
          /* A module's name can come to mean another module. */
          let tree = "module M = { type Tree(a) = + Leaf + Node(Tree(a), a) } in ";
          reports(
            tree ++ "let t : M.Tree(Int) = Node(5, 1) in t",
            "Expecting type M.Tree(Int) but got inconsistent type Int$",
          );
          reports(
            tree
            ++ "let t : M.Tree(Int) = Leaf in module M = { type Tree(a) = Int } in (t : Bool)",
            "Expecting type Bool but got inconsistent type M"
            ++ tag
            ++ ".Tree(Int)$",
          );
        },
      ),
    ],
  ),
  /* Unknown types read as "?" (issue #2977), never as nothing. */
  (
    "ErrorPrint unknown types",
    [
      test_case("unbound type name prints ? (? -> ?), not blank", `Quick, () =>
        check_has(
          "let f = fun (x : T) -> x in (f : Int)",
          "got inconsistent type ? -> ?",
        )
      ),
      test_case(
        "labeled tuple with unknown entries prints a=?, b=?", `Quick, () =>
        check_has(
          "let x : Int = (a=?, b=?) in x",
          "got inconsistent type (a=?, b=?)",
        )
      ),
      test_case("plain unknown type prints ?", `Quick, () =>
        check_has(
          "let f : Int = fun (x : ?) -> x in f",
          "got inconsistent type ? -> ?",
        )
      ),
      test_case("unknown expected type prints ?", `Quick, () =>
        check_has("let x : ? -> Bool = 1 in x", "Expecting type ? -> Bool")
      ),
      test_case(
        "abs( function call suggests abs_int",
        `Quick,
        () => {
          check_has("abs(0 - 3)", "abs_int");
          check_has("type F = Int -> Int in let f : F = abs in f", "abs_int");
          /* Bare `abs` not in call position reports the plain free-var error. */
          let errs = errors_of("let x = abs in x");
          check(
            bool,
            "no abs_int hint on non-call abs",
            false,
            List.exists(errs, ~f=contains("abs_int")),
          );
          /* Bound `abs` is not an error. */
          check(
            list(string),
            "bound abs has no error",
            [],
            errors_of("let abs = fun x -> x in abs(3)"),
          );
        },
      ),
      test_case(
        "shadowed parameterized alias is written out in mismatch", `Quick, () =>
        reports(
          "type Box(a) = (a, a) in let mk : poly a -> a -> Box(a) = typfun a -> fun x -> (x, x) in type Box(a) = [a] in let b : Box(Int) = mk@<Int>(3) in b",
          "Expecting type Box(Int) but got inconsistent type (Int, Int)$",
        )
      ),
      /* Regression (2955/F4): static error messages must show outermost
         implicit `poly` quantifiers so the mismatch is intelligible. */
      test_case(
        "implicit poly is shown in type mismatch error messages",
        `Quick,
        () => {
          check_has(
            "let id : a -> a = fun x -> x in let n : Int = id in n",
            "Expecting type Int but got inconsistent type poly a -> a -> a",
          );
          check_has(
            "let n : Int = None in n",
            "Expecting type Int but got inconsistent type poly a -> Option(a)",
          );
          check_has(
            "None + 1",
            "Expecting type Int but got inconsistent type Option(?)",
          );
          let src = "let f : a -> a = fun x -> x in [f, fun (x : ?) -> x]";
          check(list(string), src, [], errors_of(src));
        },
      ),
    ],
  ),
  (
    "ErrorPrint type application",
    [
      test_case(
        "a value of a module's type shows with its type functions applied",
        `Quick,
        () =>
        check_has(
          "module M = { type F(a) = + N + C(a); type G = K(F(Int)) + J } in type T = M.G in (K : Bool)",
          "got inconsistent type (+ N + C(Int)) -> T",
        )
      ),
      /* Matches the cursor inspector's message, without the dropped
         `poly` / `e@<T>` hint. */
      test_case(
        "applying a non-function type prints only the short diagnostic",
        `Quick,
        () =>
        check(
          list(string),
          "errors of let x : Int(Bool) = 1 in x",
          [
            "Error in term:\n  Int(Bool)\nNature of error: Only type functions take type arguments",
          ],
          errors_of("let x : Int(Bool) = 1 in x"),
        )
      ),
    ],
  ),
  (
    "ErrorPrint module in a signature",
    [
      module_in_signature(
        "a definition of another type",
        "module M : { % n : { let x : Int; let z : Bool }; let y : Int } = { % n = { let x = true; let z = true }; let y = 1 } in M",
        [
          "Error in term:\n  true\nNature of error: Expecting type Int but got inconsistent type Bool",
        ],
      ),
      module_in_signature(
        "a missing definition",
        "module M : { % n : { let x : Int; let z : Bool }; let y : Int } = { % n = { let x = 1 }; let y = 1 } in M",
        [
          "Error in term:\n  { let x = 1 }\nNature of error: Module is missing members required by its signature: z",
        ],
      ),
      module_in_signature(
        "a missing module",
        "module M : { % n : { let x : Int }; let y : Int } = { let y = 1 } in M",
        [
          "Error in term:\n  { let y = 1 }\nNature of error: Module is missing members required by its signature: n",
        ],
      ),
      module_in_signature(
        "an unbound type",
        "module M : { % n : { let x : T; let z : Bool }; let y : Int } = { % n = { let x = 1; let z = true }; let y = 1 } in M",
        [
          "Error in term:\n  T\nNature of error: Type variable T is not bound",
        ],
      ),
    ],
  ),
  (
    "ErrorPrint shadowed types",
    [
      test_case(
        "a shadowed type is written out in a message of one type, and in a proposition",
        `Quick,
        () => {
          check_has(
            "type T = Int -> Int in let f : T = fun x -> x in type T = Int in f == f",
            "Values of type Int -> Int cannot be compared",
          );
          check_has(
            "type T = Int in let f : T -> Int = fun x -> x in type T = Bool in f()",
            "Function argument type \"Int\"",
          );
          check_has(
            "let id = typfun a -> fun (x : a) -> x in type T = Int in theorem thm = id@<T>(1) == 1 in type T = Bool in (thm : proof_of id@<T>(1) == 1 end)",
            "id @< Int >",
          );
          /* The two propositions differ in the type of `z` alone: one is the `n` in
             scope, and the other is written out. */
          check_has(
            "type n = Int in let p : proof_of (fun (z : n) -> true)(?) end = ? in type n = Bool in (p : proof_of (fun (z : n) -> true)(?) end)",
            "z:Int",
          );
          /* A module's name is not the type that has the same name. */
          check_has(
            "let id = typfun a -> fun (x : a) -> x in type M = Int in let p : proof_of module M = { type T = Bool; let x = true } in id@<M.T>(M.x) end = 1 in p",
            "id @< M.T >",
          );
        },
      ),
    ],
  ),
  (
    "ErrorPrint label errors",
    [
      test_case("a projected label missing from the tuple", `Quick, () =>
        check_has(
          "(a=1, b=2).c",
          "Label c not found; the tuple's labels are a, b",
        )
      ),
      test_case("a label used twice in one tuple", `Quick, () =>
        check_has("(a=1, a=2)", "Duplicate label")
      ),
      test_case("a type where a type label belongs", `Quick, () =>
        check_has("let t : (Int -> Bool = Int) = ? in t", "Invalid label")
      ),
      /* MakeTerm gives a label one term at most, which owns the label's
         tiles, so the label's own message is checked on its info */
      test_case(
        "several terms where a label belongs",
        `Quick,
        () => {
          let l =
            IdTagged.FreshGrammar.(
              Label.multi_hole([Exp(Exp.var("a")), Exp(Exp.var("b"))])
            );
          let info =
            Info.InfoLabel({
              user_term: l,
              cls: Label(Label.cls_of_term(l.term)),
              ctx: Builtins.ctx_init(Some(Operators.default_mode)),
              ancestors: [],
              marks: [IsMulti],
              dot_labels: [],
              labels_to_apply: [],
            });
          check(
            string,
            "message",
            "Expected a single label",
            ErrorPrint.string_of_marks(info, [IsMulti]),
          );
        },
      ),
    ],
  ),
  (
    "ErrorPrint.Modules",
    [
      hint_case(
        "a type member of other parameters: both sides as types",
        "module M : { type T = Int } = { type T(a) = Int } in M",
        [
          error_on(
            "Int",
            "Type member T is defined as abs a -> Int but its signature declares Int",
          ),
        ],
      ),
      hint_case(
        "a type member of the same parameters",
        "module M : { type F(a) = a } = { type F(a) = (a, a) } in M",
        [
          error_on(
            "(a, a)",
            "Type member F is defined as abs a -> (a, a) but its signature declares abs a -> a",
          ),
        ],
      ),
      hint_case(
        "a recursive type member",
        "module M : { type T = + A(T) } = { type T = + A(T) + B } in M",
        [
          error_on(
            "+ A(T) + B",
            "Type member T is defined as rec T -> (+ A(T) + B) but its signature declares rec T -> (+ A(T))",
          ),
        ],
      ),
      test_case(
        "a mismatched member is reported, and one that is left out is not",
        `Quick,
        () =>
        reports(
          "type T = + A(Int) in let m : { let x : Bool } = { let A(x) = A(1); let z = 2 } in m.x && true",
          "Nature of error: Expecting type { let x:Bool } but got inconsistent type { let x:Int }",
        )
      ),
      test_case(
        "where writing the signature at a module helps, the error says so",
        `Quick,
        () => {
          let help = "; to leave out its other members, write the signature at the module, e\\.g\\. (m : S)";
          reports(
            "type S = { let x : Int } in let w = { let h = 1; let x = 2 } in (fun (m : S) -> 0)(w)",
            "Expecting type S but got inconsistent type { let h:Int; let x:Int }"
            ++ help,
          );
          /* It would lack a member all the same. */
          reports(
            "type S = { let x : Int } in let w = { let h = 1 } in (fun (m : S) -> 0)(w)",
            "Expecting type S but got inconsistent type { let h:Int }$",
          );
        },
      ),
      /* A member that doesn't fit is reported beside the missing ones, which
         come first (2493/F17). */
      test_case(
        "a mismatched member is reported beside a missing one", `Quick, () =>
        check_has(
          "type T = + A(Int) in let m : { let x : Bool; let y : Int } = { let A(x) = A(1) } in m",
          "Module is missing members required by its signature: y; Expecting type { let x:Bool; let y:Int }",
        )
      ),
      test_case(
        "a path is shown only where its root is read as it was",
        `Quick,
        () => {
          reports(
            "type M = { type T = Int } in let x : M.T = 1 in module M = { type T = Bool } in let y : M.T = x in y",
            "Expecting type M\\.T but got inconsistent type Int",
          );
          check_has(
            "module M = { type T = Int; let x : T = 1 } in type M = Int in let y : Bool = M.x in y",
            "Expecting type Bool but got inconsistent type M.T",
          );
          check_has(
            "type m = { type T = Int } in let v : m.T = 1 in let bad : Int = { type R = (a=Int); let m : R = (a=1); let y = v } in bad",
            "{ type R = (a=Int); let m:R; let y:m.T }",
          );
        },
      ),
      test_case(
        "a type of a module that one in the signature hides is written out",
        `Quick,
        () => {
          reports(
            "module M = { type T = Int } in let v : M.T = 1 in let bad : Int = { module M = { type T = Bool }; let y = v } in bad",
            "{ module M:{ type T = Bool }; let y:Int }",
          );
          reports(
            "module Outer = { module M = { type T = Int }; let v : M.T = 1; module Inner = { module M = { type T = Bool }; let y = v } } in let bad : Int = Outer in bad",
            "module Inner:{ module M:{ type T = Bool }; let y:Int }",
          );
        },
      ),
    ],
  ),
];
