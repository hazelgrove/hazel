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

/* That [code] has one error, and [expected] is what it says. */
let says = (code, expected) =>
  check(
    list(string),
    code,
    [expected],
    List.map(errors_of(code), ~f=message =>
      snd(String.lsplit2_exn(message, ~on='\n'))
      |> String.split_lines
      |> List.last_exn
      |> String.chop_prefix_exn(~prefix="Nature of error: ")
    ),
  );

/* One body under two `poly`s of its variables, which may bind more, in any order;
   the first can be a written one. The second type can have a `?` for what follows
   the variables. */
let gen_reading_the_same: QCheck.Gen.t((Typ.t, Typ.t)) =
  QCheck.Gen.(
    let var = x => Typ.temp(Var(TyVar.of_written(x)));
    let arrow = (t1, t2) => Typ.temp(Arrow(t1, t2));
    let* used = map(List.take(["a", "b", "c"]), int_range(0, 3));
    let* used = shuffle_list(used);
    let* last =
      oneof_list([Typ.temp(Atom(Int)), ...List.map(used, ~f=var)]);
    let poly = (~written, end_) => {
      let+ unused = map(List.take(["u", "v"]), int_range(0, 2))
      and+ order = shuffle_list(used)
      and+ first = bool;
      let binder = x =>
        IdTagged.mk_internal(
          [written ? Id.mk() : Id.mk_implicit()],
          Var(TyVar.of_written(x)): TPat.term,
        );
      let body =
        List.fold_right(used, ~init=end_, ~f=(x, ty) => arrow(var(x), ty));
      let names = written ? used : first ? unused @ order : order @ unused;
      switch (List.map(names, ~f=binder)) {
      | [] => body
      | [tp] => Typ.temp(Poly(tp, body))
      | tps => Typ.temp(Poly(TPat.temp(Tuple(tps)), body))
      };
    };
    let* written = bool;
    let* t1 = poly(~written, last);
    let* unknown = bool;
    let+ t2 =
      poly(~written=false, unknown ? Typ.temp(Unknown(Internal)) : last);
    (t1, t2)
  );

/* Two different types in one message never have the same text. */
let have_different_texts = ((t1: Typ.t, t2: Typ.t)): bool => {
  let text = ErrorPrint.Print.typ_among(Ctx.empty, [t1, t2]);
  Typ.fast_equal(t1, t2) || !String.equal(text(t1), text(t2));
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
      "a filter around a literal",
      {|hint pause true in "ok" test true end|},
      [not_a_literal({|pause true in "ok"|})],
    ),
    hint_case(
      "an explicit fixpoint",
      "hint let f = fix f -> f in f test true end",
      [not_a_literal("let f = fix f -> f in\nf")],
    ),
    hint_case(
      "a function without parentheses",
      "hint fun x -> x test true end",
      [not_a_literal("fun x -> x")],
    ),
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

let suggests_only = (name, code) =>
  switch (errors_of(code)) {
  | [message] => contains("Did you mean " ++ name ++ "?", message)
  | []
  | [_, _, ..._] => false
  };

/* Dropping one letter from a fresh binding suggests precisely that binding. */
let a_missing_letter_finds_the_binding = ((stem, pos)) => {
  let name = "student_" ++ stem;
  let misspelled = Token.rm_nth(name, pos);
  suggests_only(name, "let " ++ name ++ " = 1 in " ++ misspelled);
};

/* The prefix and the generated grapheme give nine possible deletions. */
let omitted_letter =
  QCheck.make(
    ~print=((x, i)) => x ++ " at " ++ Int.to_string(i),
    QCheck.Gen.pair(
      MenhirParser.AST.gen_ident(~minimal_idents=false),
      QCheck.Gen.int_range(0, 8),
    ),
  );

let missing_letter_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=60,
    "a_missing_letter_finds_the_binding",
    omitted_letter,
    a_missing_letter_finds_the_binding,
  );

/* A deletion after the capital finds the applied constructor even when
   an equally near constructor belongs to another sum. */
let an_applied_pattern_finds_the_constructor = ((stem, pos)) => {
  let name = "StudentX_" ++ stem;
  let typo = Token.rm_nth(name, pos + 1);
  let code =
    "type U = + "
    ++ typo
    ++ "Q(Int) in type T = + "
    ++ name
    ++ "(Int) in case "
    ++ name
    ++ "(1) | "
    ++ typo
    ++ "(x) => x end";
  suggests_only(name, code);
};

/* Two equally close functions differ in the result of the whole call. */
let calls = [
  ("(x) = 1", "(x) = true", "Int", "(1)"),
  ("(x : Int) = 1", "(x : Int) = true", "Int -> Int", "(_)"),
  ("(x : Int) = 1", "(x : Bool) = 1", "Int -> Int", "(_)"),
  ("(x) = fun y -> 1", "(x) = fun y -> true", "Int", "(1)(2)"),
  ("(x) = fun y -> 1", "(x) = fun y -> true", "Int -> Int", "(1)(_)"),
  ("(x : Int) = 1", "(x : Int) = true", "Int", "(_)(1)"),
  (
    "(x : Int, y : Int) = 1",
    "(x : Int, y : Bool) = 1",
    "Int -> Int",
    "(1, _)",
  ),
  (" = typfun a -> 1", " = typfun a -> true", "Int", "@<Int>"),
  (
    " = typfun a -> fun (x : a) -> x",
    " = typfun a -> fun (x : a) -> true",
    "Int -> Int",
    "@<Int>(_)",
  ),
  (
    " = typfun a -> fun (x : a) -> x",
    " = typfun a -> fun (x : a) -> true",
    "Int",
    "@<Int>(1)",
  ),
];

/* A deletion finds the only binding that fits after all applications. */
let an_application_finds_the_only_fit =
    (((stem, pos), (good, bad, expected, args))) => {
  let name = "StudentX_" ++ stem;
  let typo = Token.rm_nth(name, pos + 1);
  let fn = String.uncapitalize(name);
  let call = String.uncapitalize(typo);
  suggests_only(
    fn,
    Printf.sprintf(
      "let %s%s in let %sQ%s in let y : %s = %s%s in y",
      fn,
      good,
      call,
      bad,
      expected,
      call,
      args,
    ),
  )
  && suggests_only(
       name,
       Printf.sprintf(
         "type %s(a) = [a] in type %sQ(a) = abs b -> (a, b) in let y : %s(_)(Int) = ? in y",
         name,
         typo,
         typo,
       ),
     );
};

let application_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    "an_application_finds_the_only_fit",
    QCheck.pair(
      omitted_letter,
      QCheck.oneof_list(
        ~print=
          ((good, bad, ty, args)) =>
            String.concat(~sep=" ", [good, bad, ty, args]),
        calls,
      ),
    ),
    an_application_finds_the_only_fit,
  );

let applied_pattern_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    "an_applied_pattern_finds_the_constructor",
    omitted_letter,
    an_applied_pattern_finds_the_constructor,
  );

let tests = [
  unknown_entry_tests,
  hint_tests,
  repeated_error_tests,
  (
    "ErrorPrint.TypeNames",
    missing_letter_law
    @ applied_pattern_law
    @ application_law
    @ [
      test_case("livelits have their own names", `Quick, () =>
        says("let foo = 1 in ^fo(2)", "Variable fo is not bound")
      ),
      test_case(
        "Boolean expressions under implicit type functions", `Quick, () =>
        check_has("let b : poly a -> Bool = tru in b", "Did you mean true?")
      ),
      test_case(
        "modules hide constructors only in expressions",
        `Quick,
        () => {
          let scope = "type T = + Read(Int) in module Read = {} in ";
          let pat = "let t : T = ? in case t | Reed(x) => x end";
          check_has(scope ++ pat, "Did you mean Read?");
          check_has(
            "type U = + Read(Bool) in " ++ scope ++ pat,
            "Did you mean Read?",
          );
          says(
            scope ++ "let x : T = Reed(1) in x",
            "Constructor is not defined",
          );
        },
      ),
      test_case("parenthesized patterns pass on the application", `Quick, () =>
        check_has(
          "type T = + Read(Int) in case Read(1) | (Reed)(x) => x end",
          "Did you mean Read?",
        )
      ),
      test_case("a function scrutinee does not supply an argument", `Quick, () =>
        says(
          "type T = + Read(Int) in case Read | Reed => 1 end",
          "Constructor is not defined",
        )
      ),
      test_case(
        "an unbound name suggests only a unique nearby spelling in scope",
        `Quick,
        () => {
          check_has("let foo = 1 in fo", "Did you mean foo?");
          check_has("true && True", "Did you mean true?");
          check(
            int,
            "both type names",
            2,
            List.count(
              errors_of("let f : int -> int = ? in f"),
              ~f=contains("Did you mean Int?"),
            ),
          );
          check_has("let foo = 1 in let foo = 2 in fo", "Did you mean foo?");
          check_has("type S = + Trus in True", "Did you mean true?");
          check_has("let learnt = 1 in learλt", "Did you mean learnt?");
          check_has(
            "type Color = + Red + Green in Gren",
            "Did you mean Green?",
          );
          check_has(
            "type Color = + Red + Green in case Red | Gren => 1 end",
            "Did you mean Green?",
          );
          check_has(
            "type Resultant = Int in let x : Resultnt = ? in x",
            "Did you mean Resultant?",
          );
          check_has("string_lengh", "Did you mean string_length?");
          says(
            "let foo = 1 in let fog = 2 in fo",
            "Variable fo is not bound",
          );
          says("(let foo = 1 in foo), fo", "Variable fo is not bound");
          says("let foo = 1 in distant", "Variable distant is not bound");
          check(
            list(string),
            "valid label",
            [],
            errors_of("let x = 1 in x = 1"),
          );
        },
      ),
      test_case(
        "only candidates that fit the expected type compete",
        `Quick,
        () => {
          says("let foo = true in fo + 1", "Variable fo is not bound");
          check_has(
            "let foo = true in let fog = 1 in fo + 1",
            "Did you mean fog?",
          );
          check_has("type A = + Trus in true && True", "Did you mean true?");
        },
      ),
      test_case(
        "only bare constructors compete at a bare use",
        `Quick,
        () => {
          says(
            "type T = + Read(Int) in let f:Int -> T = Reed in f",
            "Constructor is not defined. Did you mean Read?",
          );
          says(
            "type T = + Read(Int) in let x:T = Reed in x",
            "Constructor is not defined",
          );
          says(
            "type T = + Read(Int) in case Read(1) | Reed => 1 end",
            "Constructor is not defined",
          );
          check_has(
            "type T = + Red + Redo(Int) in case Red | Redx => 1 end",
            "Did you mean Red?",
          );
        },
      ),
      test_case(
        "call heads use the expected result",
        `Quick,
        () => {
          says(
            "let foo(x) = true in let y : Int = fo(1) in y",
            "Variable fo is not bound",
          );
          check_has(
            "let foo(x) = true in let fog(x) = 1 in let y : Int = fo(1) in y",
            "Did you mean fog?",
          );
          says(
            "type T = + Read(Int) in let x : Bool = Reed(1) in x",
            "Constructor is not defined",
          );
          check_has(
            "type U = + Reedy(Int) in type T = + Read(Int) in let x : T = Reed(1) in x",
            "Did you mean Read?",
          );
          check_has("type T = + Read(Int) in Reed(1)", "Did you mean Read?");
        },
      ),
      test_case("a nested call uses the final expected result", `Quick, () =>
        says(
          "let foo(x : Int) = fun (y : Int) -> true in let z : Int = fo(1)(2) in z",
          "Variable fo is not bound",
        )
      ),
      test_case(
        "a type application uses the final expected result", `Quick, () =>
        says(
          "let foo = typfun a -> fun (x : a) -> true in let y : Int = fo@<Int>(1) in y",
          "Variable fo is not bound",
        )
      ),
      test_case("a partial call checks the remaining input", `Quick, () =>
        says(
          "let foo(x : Bool) = 1 in let y : Int -> Int = fo(_) in y",
          "Variable fo is not bound",
        )
      ),
      test_case("a partial call must produce a function", `Quick, () =>
        reports(
          "let foo(x : Int) = 1 in let y : Int = fo(_) in y",
          "Variable fo is not bound$",
        )
      ),
      test_case(
        "an explicit constructor argument fixes the result", `Quick, () =>
        says(
          "type T(a) = + Read(a) in let y : T(Int) = Reed@<Bool>(true) in y",
          "Constructor is not defined",
        )
      ),
      test_case("a partial call keeps the expected output", `Quick, () =>
        says(
          "let foo(x : Int) = true in let y : Int -> Int = fo(_) in y",
          "Variable fo is not bound",
        )
      ),
      test_case(
        "type names fit the written arguments",
        `Quick,
        () => {
          let forest = "type Forest(a) = [a] in ";
          says(
            forest ++ "let x : Fores = 1 in x",
            "Type variable Fores is not bound",
          );
          says(
            "type Tree = Int in let x : Tre(Int) = ? in x",
            "Type variable Tre is not bound",
          );
          let both = forest ++ "type Foress = Int in ";
          check_has(both ++ "let x : Fores = 1 in x", "Did you mean Foress?");
          check_has(
            both ++ "let x : Fores(Int) = ? in x",
            "Did you mean Forest?",
          );
          check_has(forest ++ "type A = Fores in 1", "Did you mean Forest?");
        },
      ),
      test_case("patterns use the scrutinee type", `Quick, () =>
        says(
          "type T = + Red in case 1 | Reed => 1 end",
          "Constructor is not defined",
        )
      ),
      test_case(
        "Unicode case and edit limits",
        `Quick,
        () => {
          let near = String.make(64, 'a');
          check_has(
            "let " ++ near ++ "b = 1 in " ++ near,
            "Did you mean " ++ near ++ "b?",
          );
          says(
            "let " ++ near ++ "bb = 1 in " ++ near ++ "b",
            "Variable " ++ near ++ "b is not bound",
          );
          check_has("let λλ = 1 in ΛΛ", "Did you mean λλ?");
        },
      ),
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
        "each binding shadowed inside a type has primes where it is shadowed",
        `Quick,
        () =>
        reports(
          "(typfun T -> fun (a : T) -> typfun T -> fun (b : T) -> typfun T -> fun (c : T) -> (a, b, c)) : Int",
          "inconsistent type poly T -> T -> (poly T -> T -> (poly T -> T -> (T', T'', T)))$",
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
            "inconsistent type (poly X -> (X"
            ++ tag
            ++ ", X), poly X -> (Int, X))$",
          );
          reports(
            f ++ "((f@<Int>, f@<X>) : Bool)",
            "inconsistent type (poly X -> (Int, X), poly X -> (X"
            ++ tag
            ++ ", X))$",
          );
        },
      ),
      test_case(
        "a binding shadowed in several instances has one tag", `Quick, () =>
        reports(
          "let f : poly A -> poly X -> (A, X) = ? in typfun X -> typfun Y -> ((f@<X>, f@<Y>, f@<(X, Y)>) : Int)",
          "inconsistent type (poly X -> (X\\("
          ++ tag
          ++ "\\), X), poly X -> (Y, X), poly X -> ((X\\1, Y), X))$",
        )
      ),
      test_case(
        "an argument instantiated outside and inside a binder of its name is tagged only inside",
        `Quick,
        () =>
        reports(
          "let f : poly A -> (A, poly X -> (A, X)) = ? in typfun X -> (f@<X> : Int)",
          "inconsistent type (X, poly X -> (X" ++ tag ++ ", X))$",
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
          /* As the definition writes it, also by another alias for the family. */
          expects(
            "Tree(Int)",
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
          /* A hidden recursive alias can spell itself out with a local
             binder. The text has to read back as the original type. */
          reports(
            tree
            ++ "fun (t : Tree(Int)) -> type Tree(a) = + Bud(a) in case t | Node(l, _, _) => (l : Bool) | _ => true end",
            "Expecting type Bool but got inconsistent type (rec Tree -> abs a -> (\\+ Leaf \\+ Node(Tree(a), a, Tree(a))))(Int)$",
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
            "Expecting type Bool but got inconsistent type (rec Tree -> abs a -> (\\+ Leaf \\+ Node(Tree(a), a)))(Int)$",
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
      test_case(
        "missing type arguments are said, and no implicit poly is shown",
        `Quick,
        () => {
          let id = "let id : a -> a = fun x -> x in ";
          says(
            id ++ "id(1)",
            "id has type a -> a; it needs a type argument, e.g. id@<Int>",
          );
          says(
            "let swap : (a, b) -> (b, a) = fun (x, y) -> (y, x) in swap((1, 2))",
            "swap has type (a, b) -> (b, a); it needs type arguments, e.g. swap@<Int, Int>",
          );
          says(
            "let id : poly a -> a -> a = fun x -> x in id(1)",
            "id has type poly a -> a -> a; it needs a type argument, e.g. id@<Int>",
          );
          says(
            id ++ "type a = Int in id(1)",
            "id has type a' -> a'; it needs a type argument, e.g. id@<Int>",
          );
          says(
            id ++ "(fun (x : Int) -> id)(3)(1)",
            "This has type a -> a; it needs a type argument, e.g. e@<Int>",
          );
          says(
            id ++ "let g : Int -> Int = id in g",
            "id has type a -> a; it needs a type argument, e.g. id@<Int>",
          );
          says(
            "let map : (a -> b, [a]) -> [b] = fun (f, xs) -> case xs | [] => [] | x :: rest => f(x) :: map(f, rest) end in 1",
            "map has type (a' -> b', [a']) -> [b']; it needs type arguments, e.g. map@<a, b>",
          );
          says(
            id ++ "let n : Int = id in n",
            "Expecting type Int but got inconsistent type a -> a",
          );
          says(
            id ++ "type a = Int in let n : Int = id in n",
            "Expecting type Int but got inconsistent type a' -> a'",
          );
          says(
            "let id : poly a -> a -> a = fun x -> x in let n : Int = id in n",
            "Expecting type Int but got inconsistent type poly a -> a -> a",
          );
          says(
            "let f : a -> a = fun x -> x in [f, fun (x : ?) -> x]",
            "Expecting elements to have consistent types but got types: a -> a, ? -> ?",
          );
          says(
            "(typfun a -> fun (x : a) -> x)(1)",
            "This has type poly a -> a -> a; it needs a type argument, e.g. e@<Int>",
          );
          /* Of a recursive type, which is unfolded for its type argument, and
             not for ever. */
          says(
            "type R = poly a -> a -> R in let r : R = ? in r(1)",
            "r has type R; it needs a type argument, e.g. r@<Int>",
          );
          says(
            "type R = poly a -> R in let r : R = ? in r(1)",
            "Expecting type ? -> ? but got inconsistent type R",
          );
          says(
            "type R = poly a -> a -> R in let x : a = ? in let r : R = x in r",
            "Expecting type R but got inconsistent type a",
          );
          /* Of a module's item, whose type is read outside of its own `poly`. */
          says(
            "module M : { let f : a -> a } = { let f(x : a, y : b) = x } in M",
            "Expecting type a -> a but got inconsistent type (a, b) -> a",
          );
          says(
            "module M : { let f : poly a, b -> a -> a } = { let f = fun (x : a) -> x } in M",
            "Expecting type poly a, b -> a -> a but got inconsistent type poly a -> a -> a",
          );
          /* Not of an item: here `a` is the one that the value's `typfun` binds. */
          says(
            "type a = Int in let f : poly a -> a -> a = 1 in f",
            "Expecting type a -> a but got inconsistent type Int",
          );
          /* One variable has one name, also under a binder of that name. */
          says(
            "let mk : poly x -> poly a -> (x, a) = ? in let f(x : a) = mk@<a> in (f : Int)",
            "Expecting type Int but got inconsistent type a' -> (poly a -> (a', a))",
          );
        },
      ),
      test_case(
        "types that would read the same without their implicit polys show them",
        `Quick,
        () => {
          let f = "let f : poly a, b -> (b, a) -> (a, b) = fun (x, y) -> (y, x) in ";
          says(
            "let f : (a, b) -> (b, a) -> a = ? in let g : (b, a) -> (a, b) -> a = f in g",
            "Expecting type (b, a) -> (a, b) -> a but got inconsistent type (a, b) -> (b, a) -> a",
          );
          says(
            f ++ "let h : (b, a) -> (a, b) = f in h",
            "Expecting type poly b, a -> (b, a) -> (a, b) but got inconsistent type poly a, b -> (b, a) -> (a, b)",
          );
          let swapped = "let f = (type Swap(x, y) = (y, x) in let g : Swap(a, b) -> (a, b) = ? in g) in ";
          says(
            swapped ++ "let h : (b, a) -> (a, b) = f in h",
            "Expecting type poly b, a -> (b, a) -> (a, b) but got inconsistent type poly a, b -> (b, a) -> (a, b)",
          );
          says(
            swapped ++ "let k : (b, a) -> (a, b) = ? in [f, 1, k]",
            "Expecting elements to have consistent types but got types: poly a, b -> (b, a) -> (a, b), Int, poly b, a -> (b, a) -> (a, b)",
          );
          says(
            "let f = (type Const(x, y) = x in let g : Const(Int, a) -> Int = ? in g) in let w : poly t -> t -> t = ? in [f, fun (x : Int) -> x, w]",
            "Expecting elements to have consistent types but got types: poly a -> Int -> Int, Int -> Int, poly t -> t -> t",
          );
          /* In scope, use the signature's own words, as at a let. */
          says(
            "let g : Int -> Int = ? in module N : { type Const(x, y) = x; let f : Const(Int, a) -> Int } = { type Const(x, y) = x; let f = g } in N",
            "Expecting type Const(Int, a) -> Int but got inconsistent type Int -> Int",
          );
          /* Nothing quantifies the variables of an annotation in a pattern. */
          check_has(
            "let id : a -> a = fun x -> x in case id | (k : a -> a) => 1 end",
            "Expecting type poly a -> a -> a but got inconsistent type a -> a",
          );
        },
      ),
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Quick,
        QCheck.Test.make(
          ~name="two different types in one message never have the same text",
          ~count=300,
          QCheck.make(
            ~print=((t1, t2)) => Typ.show(t1) ++ "\n" ++ Typ.show(t2),
            gen_reading_the_same,
          ),
          have_different_texts,
        ),
      ),
      test_case(
        "variables of the definitions around have tags, and no primes",
        `Quick,
        () => {
          reports(
            "let f : a -> Int = fun x -> let g : poly a -> (a, a -> Int) -> Int = fun (y, h) -> type a = Bool in h(x) in 1 in f",
            "Expecting type a"
            ++ tag
            ++ " but got inconsistent type a"
            ++ tag
            ++ "$",
          );
          /* One place, and two variables. */
          reports(
            "type P = poly a -> (a, a -> Int) -> Int in let f : P = fun (x, k) -> let g : P = fun (y, h) -> type a = Bool in h(x) in 1 in f",
            {|Expecting type a\(~[0-9a-f]+\) but got inconsistent type a\1/2$|},
          );
          reports(
            "let f = fun (x : a) -> type a = Bool in let n : Int = x in n in f",
            "Expecting type Int but got inconsistent type a" ++ tag ++ "$",
          );
        },
      ),
      test_case(
        "variables of three definitions have tags of three characters",
        `Quick,
        () =>
        reports(
          "let f : a -> Int = fun x -> let g : poly a -> a -> Int = fun y -> let h : poly b -> b -> Int = typfun b -> fun u -> type a = Bool in type b = Bool in let z : Int = (x, y, u) in z in 1 in 1 in f",
          "(a~[0-9a-f][0-9a-f][0-9a-f], a~[0-9a-f][0-9a-f][0-9a-f], b~[0-9a-f][0-9a-f][0-9a-f])$",
        )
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
          "got inconsistent type M.F(Int) -> T",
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
      test_case(
        "inconsistent branches and lists report the same member order",
        `Quick,
        () => {
          let program = expr =>
            "let f = fun (a : { let x : Int; let y : Bool }, b : { let y : Bool; let x : Int }) -> ("
            ++ expr
            ++ " : Int) in 0";
          let test = expr => {
            let messages = errors_of(program(expr));
            let all = String.concat(~sep="\n", messages);
            check(
              bool,
              all,
              true,
              contains("{ let x:Int; let y:Bool }", all),
            );
            check(
              bool,
              all,
              false,
              contains("{ let y:Bool; let x:Int }", all),
            );
          };
          List.iter(
            [
              "if true then a else b",
              "if true then b else a",
              "(if true then a else b)",
              "(if true then b else a)",
              "[a,b]",
              "[b,a]",
            ],
            ~f=test,
          );
        },
      ),
      test_case(
        "a tuple expected through its pattern reports only written labels",
        `Quick,
        () => {
          says(
            "module P : {let a : Int; let b : Int} = {let (a, b) = 1} in P",
            "Expecting type (Int, Int) but got inconsistent type Int",
          );
          says(
            "module P : {let a : Int; let b : Int} = {let (?=a,b)=1} in P",
            "Expecting type (?=Int, Int) but got inconsistent type Int",
          );
          says(
            "module P : {let a : Int; let b : Int} = {let (_=a,b)=1} in P",
            "Expecting type (_=Int, Int) but got inconsistent type Int",
          );
          says(
            "module P : {let a : Int; let b : Int} = {let (a,(b,c))=1} in P",
            "Expecting type (Int, (Int, ?)) but got inconsistent type Int",
          );
          says(
            "module M : {let a : (?=Int, ?=Int); let b:Int}={let (a,b)=1} in M",
            "Expecting type ((?=Int, ?=Int), Int) but got inconsistent type Int",
          );
        },
      ),
      test_case("a wildcard declares no field", `Quick, () =>
        check_has(
          "type S = { let _ : Int } in 1",
          "Expected a variable name in a signature",
        )
      ),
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
        "a shadowed type is written out in a message and in a theorem statement",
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
            "type T = Int -> Int in let f : T = fun x -> x in type T = Int in theorem t = f == f in ()",
            "Values of type Int -> Int cannot be compared",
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
              dot_labels: lazy([]),
              labels_to_apply: lazy([]),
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
      test_case(
        "Comparison names the offending function inside a member",
        `Quick,
        () => {
          check_has(
            "let m={let f=fun x:Int -> x} in m == m",
            "member f includes the function type Int -> Int",
          );
          check_has(
            "let m={module N={let fs=[fun x:Int -> x]}} in m == m",
            "member N.fs includes the function type Int -> Int",
          );
        },
      ),
      test_case(
        "members inside a compound expression survive in its diagnostic",
        `Quick,
        () =>
        List.iter(
          [
            ("[{let x=1}]", "[{ let x:Int }]"),
            ("[{let x=1}] @ []", "[{ let x:Int }]"),
            ("({let x=1}, 2)", "({ let x:Int }, Int)"),
            ("fun x -> {let y=1}", "? -> { let y:Int }"),
            ("typfun X -> {let x=1}", "poly X -> { let x:Int }"),
            ("fun x -> [({let x=1},1)]", "? -> [({ let x:Int }, Int)]"),
            /* An item hole declares no members. A written signature
               with a hole stays visible. */
            ("[{?}]", "[{}]"),
            ("[({let x=1}:{?})]", "[{ ? }]"),
          ],
          ~f=((def, got)) =>
          says(
            "let g : Int = " ++ def ++ " in g",
            "Expecting type Int but got inconsistent type " ++ got,
          )
        )
      ),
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
      hint_case(
        "a mismatched member is reported, and one that is left out is not",
        "type T = + A(Int) in let m : { let x : Bool } = { let A(x) = A(1); let z = 2 } in m.x && true",
        [error_on("x", "Expecting type Bool but got inconsistent type Int")],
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
          let pre = "type S = { type T; let x : T } in let f = fun (m : S) -> 0 in ";
          let named = pre ++ "module A = { type T = Int; let x = 1 } in ";
          reports(named ++ "f(A)", "module B : S = A and call f(B)");
          List.iter(
            ["f(A : { type T; let x : T })", "module B : S = A in f(B)"],
            ~f=edit =>
            check(list(string), edit, [], errors_of(named ++ edit))
          );
          /* Hiding T would leave a value of the wrong type. */
          reports(
            pre ++ "module A = { type T = Int; let x = true } in f(A)",
            "let x:Bool }$",
          );
          /* It would lack a member all the same. */
          reports(
            "type S = { let x : Int } in let w = { let h = 1 } in (fun (m : S) -> 0)(w)",
            "Expecting type S but got inconsistent type { let h:Int }$",
          );
        },
      ),
      test_case(
        "a result that needs the parameter's type",
        `Quick,
        () => {
          reports(
            "fun (m : { type T; let x : T }) -> { type T = m.T; let x = m.x }",
            "Type m.T is hidden.*poly a -> { type T = a; let x : a } -> a",
          );
          let first = "let first : poly a -> { type T = a; let x : a } -> a = typfun a -> fun m -> m.x in ";
          let copy = "type S(a) = { type T = a; let x : a } in let copy : poly a -> S(a) -> S(a) = typfun a -> fun m -> { type T = m.T; let x = m.x } in ";
          let program =
            "module A : { type T; let x : T } = { type T = Int; let x = 1 } in "
            ++ first
            ++ copy
            ++ "first@<A.T>(copy@<A.T>(A))";
          check(list(string), program, [], errors_of(program));
        },
      ),
      /* The missing member is reported on the module. The mismatch
         belongs to the binder in the pattern. */
      hint_case(
        "a mismatched member is reported beside a missing one",
        "type T = + A(Int) in let m : { let x : Bool; let y : Int } = { let A(x) = A(1) } in m",
        [
          error_on("x", "Expecting type Bool but got inconsistent type Int"),
          error_on(
            "{ let A(x) = A(1) }",
            "Module is missing members required by its signature: y",
          ),
        ],
      ),
      test_case(
        "a path is shown only where its root is read as it was",
        `Quick,
        () => {
          reports(
            "type M = { type T = Int } in let x : M..T = 1 in module M = { type T = Bool } in let y : M.T = x in y",
            "Expecting type M\\.T but got inconsistent type M\\.\\.T",
          );
          check_has(
            "module M = { type T = Int; let x : T = 1 } in type M = Int in let y : Bool = M.x in y",
            "Expecting type Bool but got inconsistent type M.T",
          );
          check_has(
            "type m = { type T = Int } in let v : m..T = 1 in let bad : Int = { type R = (a=Int); let m : R = (a=1); let y = v } in bad",
            "{ type R = (a=Int); let m:R; let y:m..T }",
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
