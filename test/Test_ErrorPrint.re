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

let label_case = (name, code, message) =>
  test_case(name, `Quick, () => says(code, message));

/* Nested pairs may repeat a name elsewhere, even when it is missing here. */
let tuple_columns = {
  open QCheck.Gen;
  let* height = int_range(2, 5);
  let column = {
    let* name = oneof([oneof_list(["x", "y"]), MenhirParser.AST.gen_ident]);
    let entry = oneof_list(["?", "(?)", "?=Int", name ++ "=Int"]);
    let+ entries = list_size(return(height), entry);
    (name, entries);
  };
  list_size(int_range(2, 4), column);
};

let rows = columns => List.map(columns, ~f=snd) |> List.transpose_exn;

let tuple_types = columns =>
  List.map(
    rows(columns),
    ~f=entries => {
      let pair = e => "(" ++ e ++ ", Int)";
      "(" ++ String.concat(~sep=", ", List.map(entries, ~f=pair)) ++ ")";
    },
  );

/* A label is missing exactly when it meets a closed entry in its own column. */
let conflicting_labels = columns => {
  let conflict = ((name, entries)) => {
    let has = List.mem(entries, ~equal=String.equal);
    has("(?)") && has(name ++ "=Int") ? Some(name) : None;
  };
  let refused = List.filter_map(columns, ~f=conflict);
  let label = e =>
    List.find(refused, ~f=name => String.equal(e, name ++ "=Int"));
  List.concat(rows(columns))
  |> List.filter_map(~f=label)
  |> List.stable_dedup(~compare=String.compare);
};

let read_tuple = src =>
  switch (AtOnce.exp("? : " ++ src).term) {
  | Asc(_, ty) => ty
  | _ => failf("Not an ascription: %s", src)
  };

/* The hint gives each conflicting label once in written order, or is absent. */
let names_only_conflicting_labels = columns => {
  let expected =
    switch (conflicting_labels(columns)) {
    | [] => None
    | [name] => Some("missing label " ++ name)
    | names => Some("missing labels " ++ String.concat(~sep=", ", names))
    };
  let types = List.map(tuple_types(columns), ~f=read_tuple);
  let hint =
    LabeledTupleStaticsHelpers.hidden_label_message(Ctx.empty, types);
  let actual = Option.map(hint, ~f=ErrorPrint.string_of_parts(Ctx.empty));
  Option.equal(String.equal, expected, actual);
};

let label_law = {
  let print = cols => String.concat(~sep="\n", tuple_types(cols));
  QuickAndSlow.law(
    ~quick=4,
    ~count=300,
    "names_only_conflicting_labels",
    QCheck.make(~print, tuple_columns),
    names_only_conflicting_labels,
  );
};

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
    label_case(
      "a label in an applied alias",
      "type R(a) = ((?), a) in type S(a) = (l=Int, a) in "
      ++ "let x : R(Int) = ? in let y : S(Int) = x in y",
      "Expecting type S(Int) but got inconsistent type R(Int); "
      ++ "missing label l",
    ),
    label_case(
      "a label in an Option argument",
      "let x : Option(((?), Int)) = None in "
      ++ "let y : Option((l=Int, Int)) = x in y",
      "Expecting type Option((l=Int, Int)) but got inconsistent type "
      ++ "Option((?, Int)); missing label l",
    ),
    /* A recursive family, at an argument and in its definition */
    label_case(
      "a label in a recursive argument",
      "type L(a) = + N + C(a, L(a)) in let x : L(((?), Int)) = N in "
      ++ "let y : L((l=?, Int)) = N in [x, y]",
      "Expecting elements to have consistent types but got types: "
      ++ "L((?, Int)), L((l=?, Int)); missing label l",
    ),
    label_case(
      "a label in a recursive definition",
      "type L(a) = + N + C((?), a, L(a)) in "
      ++ "type K(a) = + N + C(l=?, a, K(a)) in "
      ++ "let x : L(Int) = N in let y : K(Int) = x in y",
      "Expecting type K(Int) but got inconsistent type L(Int); "
      ++ "missing label l",
    ),
    label_case(
      "a label under a polymorphic binder",
      "let f : poly a -> ((?), a) -> a = ? in "
      ++ "let g : poly b -> (l=Int, b) -> b = f in g",
      "Expecting type poly b -> (l=Int, b) -> b but got inconsistent "
      ++ "type poly a -> (?, a) -> a; missing label l",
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
    label_case(
      "a hidden conflict takes precedence over an apparent missing name",
      "let x:(a=Int,?)=? in let y:((?),b=Int)=x in y",
      "Unexpected label a; no label was expected there",
    ),
    label_case(
      "the first entry's nested name precedes the next entry's name",
      "let x:(((?),Int),(?))=? in let y:((a=Int,Int),b=Int)=x in y",
      "Expecting type ((a=Int, Int), b=Int) but got inconsistent type ((?, Int), ?); missing labels a, b",
    ),
    label_case(
      "a later list element still sees the other closed slot",
      "let x:((?),(?))=? in let y:(a=Int,?)=? in let z:(?,b=Int)=? in [x,y,z]",
      "Expecting elements to have consistent types but got types: (?, ?), (a=Int, ?), (?, b=Int); missing labels a, b",
    ),
    label_case(
      "only the label at fault is named",
      "let x : (((?), Int), (a=Int, Int), (b=Int, Int)) = ? in "
      ++ "let y : ((a=Int, Int), (a=Int, Int), (?, Int)) = x in y",
      "Expecting type ((a=Int, Int), (a=Int, Int), (?, Int)) but got "
      ++ "inconsistent type ((?, Int), (a=Int, Int), (b=Int, Int)); "
      ++ "missing label a",
    ),
    label_case(
      "fault inside a list",
      "let x : [(((?), Int), (a=Int, Int), (b=Int, Int))] = ? in "
      ++ "let y : [((a=Int, Int), (a=Int, Int), (?, Int))] = x in y",
      "Expecting type [((a=Int, Int), (a=Int, Int), (?, Int))] but got "
      ++ "inconsistent type [((?, Int), (a=Int, Int), (b=Int, Int))]; "
      ++ "missing label a",
    ),
    label_case(
      "fault inside a function's argument",
      "let f : (b=Int, Int) -> (a=Int, Int) = ? in "
      ++ "let g : ((?), Int) -> (a=Int, Int) = f in g",
      "Expecting type (?, Int) -> (a=Int, Int) but got "
      ++ "inconsistent type (b=Int, Int) -> (a=Int, Int); "
      ++ "unexpected label b; no label was expected there",
    ),
    label_case(
      "fault inside a recursive type ends",
      "type T = (((?), Int), T) in "
      ++ "let x : T = ? in let y : ((a=Int, Int), T) = x in y",
      "Expecting type ((a=Int, Int), T) but got inconsistent type T; missing label a",
    ),
    label_case(
      "fault inside a polymorphic type",
      "let f : poly T -> (b=T, a=T) = ? in "
      ++ "let g : poly T -> ((?), a=T) = f in g",
      "Expecting type poly T -> (?, a=T) but got "
      ++ "inconsistent type poly T -> (b=T, a=T); "
      ++ "unexpected label b; no label was expected there",
    ),
    label_case(
      "fault inside a sum type",
      "let x : + ? + Z + A((b=Int, a=Int)) = ? in "
      ++ "let y : + ? + Z + A(((?), a=Int)) + B(Int) = x in y",
      "Expecting type + ? + Z + A((?, a=Int)) + B(Int) but got "
      ++ "inconsistent type + ? + Z + A((b=Int, a=Int)); "
      ++ "unexpected label b; no label was expected there",
    ),
    label_case(
      "fault inside two recursive types",
      "type T = (((?), a=Int), T) in "
      ++ "type U = ((b=Int, a=Int), U) in "
      ++ "let x : ((?, a=Int), U) = ? in let y : T = x in y",
      "Expecting type T but got inconsistent type ((?, a=Int), U); "
      ++ "unexpected label b; no label was expected there",
    ),
    label_case(
      "fault inside an expected recursive type",
      "type T = (((?), a=Int), T) in "
      ++ "let x : ((b=Int, a=Int), ?) = ? in let y : T = x in y",
      "Expecting type T but got inconsistent type ((b=Int, a=Int), ?); "
      ++ "unexpected label b; no label was expected there",
    ),
    label_case(
      "fault inside an actual recursive type",
      "type T = ((b=Int, a=Int), T) in "
      ++ "let x : T = ? in let y : (((?), a=Int), ?) = x in y",
      "Expecting type ((?, a=Int), ?) but got inconsistent type T; "
      ++ "unexpected label b; no label was expected there",
    ),
    label_case(
      "fault inside a recursive type that repeats",
      "type T = ((a=Int, Int), (b=Int, Int), T) in "
      ++ "let x : ((a=Int, Int), (?, Int), (((?), Int), (?, Int), ?)) = ? in "
      ++ "let y : T = x in y",
      "Expecting type T but got inconsistent type "
      ++ "((a=Int, Int), (?, Int), ((?, Int), (?, Int), ?)); "
      ++ "missing label a",
    ),
    label_case(
      "fault between later elements of a list",
      "let x : ((?, Int), (?, Int)) = ? in "
      ++ "let y : (((?), Int), (b=Int, Int)) = ? in "
      ++ "let z : ((a=Int, Int), (?, Int)) = ? in [x, y, z]",
      "Expecting elements to have consistent types but got types: "
      ++ "((?, Int), (?, Int)), ((?, Int), (b=Int, Int)), ((a=Int, Int), (?, Int)); "
      ++ "missing label a",
    ),
    label_case(
      "label at fault also present elsewhere",
      "let x : (((?), Int), (a=Int, Int), ((?), Int)) = ? in "
      ++ "let y : ((a=Int, Int), ((?), Int), (b=Int, Int)) = x in y",
      "Expecting type ((a=Int, Int), (?, Int), (b=Int, Int)) but got "
      ++ "inconsistent type ((?, Int), (a=Int, Int), (?, Int)); "
      ++ "missing labels a, b",
    ),
    label_case(
      "label at fault also present elsewhere in a list",
      "let x : (((?), Int), (a=Int, Int), ((?), Int)) = ? in "
      ++ "let y : ((a=Int, Int), ((?), Int), (b=Int, Int)) = ? in [x, y]",
      "Expecting elements to have consistent types but got types: "
      ++ "((?, Int), (a=Int, Int), (?, Int)), ((a=Int, Int), (?, Int), (b=Int, Int)); "
      ++ "missing labels a, b",
    ),
    label_case(
      "a list has another fault after the first",
      "let x : (((?), Bool), (?, Bool)) = ? in "
      ++ "let y : ((a=Int, Bool), ((?), Bool)) = ? in "
      ++ "let z : ((?, Bool), (b=Int, Bool)) = ? in [x, y, z]",
      "Expecting elements to have consistent types but got types: "
      ++ "((?, Bool), (?, Bool)), ((a=Int, Bool), (?, Bool)), ((?, Bool), (b=Int, Bool)); "
      ++ "missing labels a, b",
    ),
    label_case(
      "a label hole gives an unlabeled entry a type",
      "let x : ((?), Bool) = ? in let y : (?=Int, Bool) = ? in "
      ++ "let z : (a=Int, Bool) = ? in [x, y, z]",
      "Expecting elements to have consistent types but got types: "
      ++ "(?, Bool), (?=Int, Bool), (a=Int, Bool); missing label a",
    ),
    label_case(
      "a projection leaves the other fields out",
      "type T = (x=((?), T..x), y=((?), Int)) in "
      ++ "type U = (x=(tag=Int, U..x), y=(spare=Int, Int)) in "
      ++ "let p : T..x = ? in let q : U..x = p in q",
      "Expecting type U..x but got inconsistent type T..x; missing label tag",
    ),
    label_case(
      "a projection from tuples of different widths",
      "type T = (x=((?), T..x)) in type U = (x=(tag=Int, U..x), y=Int) in "
      ++ "let p : T..x = ? in let q : U..x = p in q",
      "Expecting type U..x but got inconsistent type T..x; missing label tag",
    ),
    label_case(
      "constructor order stays as written",
      "let x : + Z(((?), Bool)) + A(((?), Bool)) = ? in "
      ++ "let y : + Z((z=Int, Bool)) + A((a=Int, Bool)) = x in y",
      "Expecting type + Z((z=Int, Bool)) + A((a=Int, Bool)) but got "
      ++ "inconsistent type + Z((?, Bool)) + A((?, Bool)); missing labels z, a",
    ),
  ]
  @ label_law,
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

/* --- A type argument that an error suggests can be given --- */

/* The types of the law: enough for a variable to be in more than one place, also
   in a type of the user's that is recursive or not. */
type simple =
  | S_unknown
  | S_atom(Atom.cls)
  | S_var(string)
  | S_list(simple)
  | S_pair(simple, simple)
  | S_arrow(simple, simple)
  /* + Nothing + Just(t) */
  | S_maybe(simple)
  /* rec r -> + End + More((t, r)) */
  | S_many(simple);

let rec typ_of_simple = (t: simple): Typ.t => {
  let pair = (a, b) =>
    Typ.temp(Prod([Grammar.Unlabeled(a), Grammar.Unlabeled(b)]));
  let sum = (nothing, just, payload) => {
    let variant = (name, payload) =>
      ConstructorMap.Variant(
        name,
        ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
        payload,
      );
    Typ.temp(Sum([variant(nothing, None), variant(just, Some(payload))]));
  };
  switch (t) {
  | S_unknown => Typ.temp(Unknown(Internal))
  | S_atom(cls) => Typ.temp(Atom(cls))
  | S_var(a) => Typ.temp(Var(TyVar.of_written(a)))
  | S_list(t) => Typ.temp(List(typ_of_simple(t)))
  | S_pair(a, b) => pair(typ_of_simple(a), typ_of_simple(b))
  | S_arrow(a, b) => Typ.temp(Arrow(typ_of_simple(a), typ_of_simple(b)))
  | S_maybe(t) => sum("Nothing", "Just", typ_of_simple(t))
  | S_many(t) =>
    /* Fresh ids: where a definition is written tells it from others. */
    let r = TyVar.of_written("r");
    Typ.fresh(
      Rec(
        TPat.fresh(Var(r)),
        sum("End", "More", pair(typ_of_simple(t), Typ.temp(Var(r)))),
      ),
    );
  };
};

/* The type arguments [found] with [a] made to be [b], None if they cannot be. Only
   [a] has variables, and a variable is given all that is wanted of it. */
let rec solve = (found: String.Map.t(simple), a: simple, b: simple) => {
  let both = (a1, b1, a2, b2) =>
    Option.bind(solve(found, a1, b1), ~f=solve(_, a2, b2));
  switch (a, b) {
  | (S_var(x), _) =>
    let met =
      switch (Map.find(found, x)) {
      | None => Some(b)
      | Some(before) => meet_simple(before, b)
      };
    Option.map(met, ~f=met => Map.set(found, ~key=x, ~data=met));
  | (S_unknown, _)
  | (_, S_unknown) => Some(found)
  | (S_atom(x), S_atom(y)) => Atom.equal_cls(x, y) ? Some(found) : None
  | (S_list(a), S_list(b))
  | (S_maybe(a), S_maybe(b))
  | (S_many(a), S_many(b)) => solve(found, a, b)
  | (S_pair(a1, a2), S_pair(b1, b2))
  | (S_arrow(a1, a2), S_arrow(b1, b2)) => both(a1, b1, a2, b2)
  | (
      S_atom(_) | S_list(_) | S_maybe(_) | S_many(_) | S_pair(_) | S_arrow(_),
      _,
    ) =>
    None
  };
}
/* What two types without variables say together. */
and meet_simple = (a, b) => {
  let two = (a1, b1, a2, b2, make) =>
    Option.map2(meet_simple(a1, b1), meet_simple(a2, b2), ~f=make);
  switch (a, b) {
  | (S_unknown, t)
  | (t, S_unknown) => Some(t)
  | (S_atom(x), S_atom(y)) => Atom.equal_cls(x, y) ? Some(a) : None
  | (S_list(a), S_list(b)) =>
    Option.map(meet_simple(a, b), ~f=t => S_list(t))
  | (S_maybe(a), S_maybe(b)) =>
    Option.map(meet_simple(a, b), ~f=t => S_maybe(t))
  | (S_many(a), S_many(b)) =>
    Option.map(meet_simple(a, b), ~f=t => S_many(t))
  | (S_pair(a1, a2), S_pair(b1, b2)) =>
    two(a1, b1, a2, b2, (x, y) => S_pair(x, y))
  | (S_arrow(a1, a2), S_arrow(b1, b2)) =>
    two(a1, b1, a2, b2, (x, y) => S_arrow(x, y))
  | (
      S_var(_) | S_atom(_) | S_list(_) | S_maybe(_) | S_many(_) | S_pair(_) |
      S_arrow(_),
      _,
    ) =>
    None
  };
};

let gen_simple = (~vars): QCheck.Gen.t(simple) => {
  open QCheck.Gen;
  let leaf =
    oneof_list(
      [S_atom(Int), S_atom(Bool), S_unknown]
      @ List.concat_map(vars, ~f=v => [S_var(v), S_var(v)]),
    );
  let rec go = fuel =>
    if (fuel <= 0) {
      leaf;
    } else {
      let part = go(fuel - 1);
      oneof_weighted([
        (3, leaf),
        (1, map(t => S_list(t), part)),
        (1, map(t => S_maybe(t), part)),
        (1, map(t => S_many(t), part)),
        (2, map2((a, b) => S_pair(a, b), part, part)),
        (3, map2((a, b) => S_arrow(a, b), part, part)),
      ]);
    };
  go(2);
};

/* A `poly` of one binder, of two at once, or of one inside another, its body, and a
   type that is expected. Mostly that is the body with types for its variables, at
   times one for each use. */
type wanted = {
  binders: list(list(string)),
  body: simple,
  ana: simple,
  same_shape: bool,
};
let gen_wanted: QCheck.Gen.t(wanted) = {
  open QCheck.Gen;
  let* binders = oneof_list([[["a"]], [["a", "b"]], [["a"], ["b"]]]);
  let* body = gen_simple(~vars=List.concat(binders));
  let ground =
    oneof_weighted([
      (3, oneof_list([S_atom(Int), S_atom(Bool), S_unknown])),
      (1, gen_simple(~vars=[])),
    ]);
  let rec filled = (t, st) =>
    switch (t) {
    | S_var(_) => ground(st)
    | S_unknown
    | S_atom(_) => t
    | S_list(t) => S_list(filled(t, st))
    | S_maybe(t) => S_maybe(filled(t, st))
    | S_many(t) => S_many(filled(t, st))
    | S_pair(a, b) => S_pair(filled(a, st), filled(b, st))
    | S_arrow(a, b) => S_arrow(filled(a, st), filled(b, st))
    };
  let* same_shape = map(n => n != 0, int_bound(3));
  let+ ana = same_shape ? filled(body) : gen_simple(~vars=[]);
  {
    binders,
    body,
    ana,
    same_shape,
  };
};
let poly_of = ({ binders, body, _ }) =>
  List.fold_right(
    binders,
    ~init=typ_of_simple(body),
    ~f=(names, body) => {
      let vars =
        List.map(names, ~f=v => TPat.temp(Var(TyVar.of_written(v))));
      let tp =
        switch (vars) {
        | [tp] => tp
        | _ => TPat.temp(Tuple(vars))
        };
      Typ.temp(Poly(tp, body));
    },
  );

/* An error suggests type arguments exactly where some make the type fit. */
let suggests_what_fits = (wanted, ~fits) => {
  let is_suggested =
    ImplicitQuantification.type_arguments_message(
      Ctx.empty,
      Exp.fresh(Var("f")),
      ~with_subject=true,
      ~ana=typ_of_simple(wanted.ana),
      ~syn=poly_of(wanted),
    )
    |> Option.is_some;
  Bool.equal(is_suggested, fits)
  || QCheck.Test.fail_reportf("suggested: %b, fits: %b", is_suggested, fits);
};

let type_argument_suggestion_law = {
  /* If independent fillings fit but no common filling does, some uses conflict. */
  let conflicts =
    QuickAndSlow.aim(~minimum=5, "conflicting uses of one variable");
  let refused = QuickAndSlow.aim(~minimum=60, "without fitting arguments");
  QuickAndSlow.law(
    ~quick=60,
    ~count=1000,
    ~aims=[refused, conflicts],
    "type arguments are suggested where some fit, and nowhere else",
    QCheck.make(
      ~print=
        wanted =>
          Printf.sprintf(
            "%s where %s is expected",
            Typ.pretty_print(poly_of(wanted)),
            Typ.pretty_print(typ_of_simple(wanted.ana)),
          ),
      gen_wanted,
    ),
    wanted => {
      let fits =
        Option.is_some(solve(String.Map.empty, wanted.body, wanted.ana));
      if (!fits) {
        QuickAndSlow.reach(refused);
        if (wanted.same_shape) {
          QuickAndSlow.reach(conflicts);
        };
      };
      suggests_what_fits(wanted, ~fits);
    },
  );
};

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
      test_case("one type argument cannot be both Int and Bool", `Quick, () =>
        says(
          "let id : a -> a = fun x -> x in (id : Int -> Bool)",
          "Expecting type Int -> Bool but got inconsistent type a -> a",
        )
      ),
      ...type_argument_suggestion_law,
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
      test_case("a value before a type item", `Quick, () =>
        List.iter(
          [
            "{ let x : Forest = 0; type Forest = Int }",
            "type S = { let x : Forest; type Forest = Int } in 0",
            "{ let x : Forest.T = 0; type Forest = { type T = Int } }",
            "{ module M = { let x : Forest(Int) = 0 }; type Forest(a) = a }",
          ],
          ~f=program =>
          check_has(
            program,
            "Forest is not in scope here. It is defined further down",
          )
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
