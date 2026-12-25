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

/* Programs where statics renames a shadowing type binder (Typ.unshadow),
   each with an error mentioning a type it renamed. */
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
    test_case("only the label at fault is named", `Quick, () =>
      check_has(
        "let x : (((?), Int), (a=Int, Int), (b=Int, Int)) = ? in "
        ++ "let y : ((a=Int, Int), (a=Int, Int), (?, Int)) = x in y",
        "Expecting type ((a=Int, Int), (a=Int, Int), (?, Int)) but got "
        ++ "inconsistent type ((?, Int), (a=Int, Int), (b=Int, Int)); "
        ++ "missing label a",
      )
    ),
    test_case("fault inside a list", `Quick, () =>
      check_has(
        "let x : [(((?), Int), (a=Int, Int), (b=Int, Int))] = ? in "
        ++ "let y : [((a=Int, Int), (a=Int, Int), (?, Int))] = x in y",
        "Expecting type [((a=Int, Int), (a=Int, Int), (?, Int))] but got "
        ++ "inconsistent type [((?, Int), (a=Int, Int), (b=Int, Int))]; "
        ++ "missing label a",
      )
    ),
    test_case("fault inside a function's argument", `Quick, () =>
      check_has(
        "let f : (b=Int, Int) -> (a=Int, Int) = ? in "
        ++ "let g : ((?), Int) -> (a=Int, Int) = f in g",
        "Expecting type (?, Int) -> (a=Int, Int) but got "
        ++ "inconsistent type (b=Int, Int) -> (a=Int, Int); "
        ++ "unexpected label b; no label was expected there",
      )
    ),
    test_case("fault inside a recursive type ends", `Quick, () =>
      check_has(
        "type T = (((?), Int), T) in "
        ++ "let x : T = ? in let y : ((a=Int, Int), T) = x in y",
        "; missing label a",
      )
    ),
    test_case("fault inside a polymorphic type", `Quick, () =>
      check_has(
        "let f : poly T -> (b=T, a=T) = ? in "
        ++ "let g : poly T -> ((?), a=T) = f in g",
        "Expecting type poly T -> (?, a=T) but got "
        ++ "inconsistent type poly T -> (b=T, a=T); "
        ++ "unexpected label b; no label was expected there",
      )
    ),
    test_case("fault inside a sum type", `Quick, () =>
      check_has(
        "let x : + ? + Z + A((b=Int, a=Int)) = ? in "
        ++ "let y : + ? + Z + A(((?), a=Int)) + B(Int) = x in y",
        "Expecting type + ? + Z+ A((?, a=Int))+ B(Int) but got "
        ++ "inconsistent type + ? + Z+ A((b=Int, a=Int)); "
        ++ "unexpected label b; no label was expected there",
      )
    ),
    test_case("fault inside two recursive types", `Quick, () =>
      check_has(
        "type T = (((?), a=Int), T) in "
        ++ "type U = ((b=Int, a=Int), U) in "
        ++ "let x : ((?, a=Int), U) = ? in let y : T = x in y",
        "Expecting type T but got inconsistent type ((?, a=Int), U); "
        ++ "unexpected label b; no label was expected there",
      )
    ),
    test_case("fault inside an expected recursive type", `Quick, () =>
      check_has(
        "type T = (((?), a=Int), T) in "
        ++ "let x : ((b=Int, a=Int), ?) = ? in let y : T = x in y",
        "Expecting type T but got inconsistent type ((b=Int, a=Int), ?); "
        ++ "unexpected label b; no label was expected there",
      )
    ),
    test_case("fault inside an actual recursive type", `Quick, () =>
      check_has(
        "type T = ((b=Int, a=Int), T) in "
        ++ "let x : T = ? in let y : (((?), a=Int), ?) = x in y",
        "Expecting type ((?, a=Int), ?) but got inconsistent type T; "
        ++ "unexpected label b; no label was expected there",
      )
    ),
    test_case("fault inside a recursive type that repeats", `Quick, () =>
      check_has(
        "type T = ((a=Int, Int), (b=Int, Int), T) in "
        ++ "let x : ((a=Int, Int), (?, Int), (((?), Int), (?, Int), ?)) = ? in "
        ++ "let y : T = x in y",
        "Expecting type T but got inconsistent type "
        ++ "((a=Int, Int), (?, Int), ((?, Int), (?, Int), ?)); "
        ++ "missing label a",
      )
    ),
    test_case("fault between later elements of a list", `Quick, () =>
      check_has(
        "let x : ((?, Int), (?, Int)) = ? in "
        ++ "let y : (((?), Int), (b=Int, Int)) = ? in "
        ++ "let z : ((a=Int, Int), (?, Int)) = ? in [x, y, z]",
        "Expecting elements to have consistent types but got types: "
        ++ "((?, Int), (?, Int)), ((?, Int), (b=Int, Int)), ((a=Int, Int), (?, Int)); "
        ++ "missing label a",
      )
    ),
    test_case("label at fault also present elsewhere", `Quick, () =>
      check_has(
        "let x : (((?), Int), (a=Int, Int), ((?), Int)) = ? in "
        ++ "let y : ((a=Int, Int), ((?), Int), (b=Int, Int)) = x in y",
        "Expecting type ((a=Int, Int), (?, Int), (b=Int, Int)) but got "
        ++ "inconsistent type ((?, Int), (a=Int, Int), (?, Int)); "
        ++ "missing labels a, b",
      )
    ),
    test_case("label at fault also present elsewhere in a list", `Quick, () =>
      check_has(
        "let x : (((?), Int), (a=Int, Int), ((?), Int)) = ? in "
        ++ "let y : ((a=Int, Int), ((?), Int), (b=Int, Int)) = ? in [x, y]",
        "Expecting elements to have consistent types but got types: "
        ++ "((?, Int), (a=Int, Int), (?, Int)), ((a=Int, Int), (?, Int), (b=Int, Int)); "
        ++ "missing labels a, b",
      )
    ),
  ],
);

let hint_case = (name, code, expected) =>
  test_case(name, `Quick, () =>
    check(list(string), code, expected, marked(code))
  );

let not_a_literal = term => error_on(term, "Expected a string literal");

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
      "errors inside the hint show",
      {|hint x ++ "b" test false end|},
      [
        error_on("x", "Variable x is not bound"),
        not_a_literal({|x ++ "b"|}),
      ],
    ),
  ],
);

let tests = [
  unknown_entry_tests,
  hint_tests,
  (
    "ErrorPrint.TypeNames",
    [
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
        "a type shown alone is tagged when its name means another binding here",
        `Quick,
        () =>
        reports(
          "type T = Int in let x : T = 1 in type T = Bool in !x",
          "Expecting type Bool but got inconsistent type T~[0-9a-f][0-9a-f][0-9a-f]$",
        )
      ),
      test_case(
        "a type in a message that expects no particular type is tagged too",
        `Quick,
        () =>
        reports(
          "type T = Int in let x : T = 1 in type T = Bool in x(1)",
          "but got inconsistent type T~[0-9a-f][0-9a-f][0-9a-f]$",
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
    ],
  ),
  (
    "ErrorPrint label errors",
    [
      test_case("a projected label missing from the tuple", `Quick, () =>
        check_has("(a=1, b=2).c", "Label not found")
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
];
