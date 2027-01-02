open Language;

/* Programs with modules and signatures, and what each gives. A signature is
   given both by its name and written out, and to a module in each of the ways
   there are: at `module M`, at `let m` and at a function's parameter. */

type outcome =
  /* No error, and the value. */
  | Runs(string)
  /* The errors, each once: the term, and what is said of it. */
  | Errors(list(string))
  | Unread(list(string))
  /* A program that uses a form that is not in the language yet, so that it has
     a hole there and is read around it: no error, and the value. */
  | Runs_around_a_hole(string);

let on_one_line = (text: string): string =>
  String.split_on_chars(text, ~on=[' ', '\n'])
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");

/* What tells a shadowed type apart are the digits, in base 16, of its id. */
let without_tags = (text: string): string =>
  switch (String.split(text, ~on='~')) {
  | [] => text
  | [first, ...rest] =>
    String.concat([
      first,
      ...List.map(rest, ~f=s =>
           "~" ++ String.lstrip(s, ~drop=Char.is_hex_digit)
         ),
    ])
  };

let value_of =
    (
      ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
      ~quantifiers=false,
      exp: Exp.t,
    )
    : string =>
  Test_Evaluator_Prelude.(evaluate(elaborate(exp)))
  |> Haz3lcore.ExpToSegment.exp_to_segment(
       ~ctx,
       ~settings={
         ...
           Haz3lcore.ExpToSegment.Settings.of_core(
             ~inline=true,
             CoreSettings.on,
           ),
         show_ascriptions: true,
         show_implicit_quantifiers: quantifiers,
         fold_fn_bodies: `NoFold,
         project_tables: false,
       },
     )
  |> Haz3lcore.Printer.of_segment(~holes="?")
  |> on_one_line;

let split_error = (error: string): (string, string) =>
  switch (
    String.substr_index(error, ~pattern="\nNature of error: "),
    String.chop_prefix(error, ~prefix="Error in term:"),
  ) {
  | (Some(i), Some(_)) => (
      String.slice(error, String.length("Error in term:"), i) |> on_one_line,
      String.drop_prefix(error, i + String.length("\nNature of error: "))
      |> on_one_line,
    )
  | _ => Alcotest.fail("Not an error as printed: " ++ error)
  };

/* Many times faster than typing the program into an editor, which only a form
   that is not in the language needs. */
let read = Test_Statics_ParameterizedTypes.parse_menhir_exp;

let outcome_of = (~unread=false, ~around_a_hole: bool, exp: Exp.t): outcome => {
  let errors =
    Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(exp))
    |> List.map(~f=split_error);
  switch (errors) {
  | [] when around_a_hole => Runs_around_a_hole(value_of(exp))
  | [] => Runs(value_of(exp))
  | [_, ..._] when unread =>
    Unread(
      List.dedup_and_sort(List.map(errors, ~f=snd), ~compare=String.compare),
    )
  | [_, ..._] =>
    Errors(
      List.map(errors, ~f=((term, said)) =>
        term ++ ": " ++ without_tags(said)
      )
      |> List.dedup_and_sort(~compare=String.compare),
    )
  };
};

/* What a program gives, asked in the way that the outcome expected of it is
   known. */
let gives = (~expected: outcome, program: string): outcome =>
  switch (expected) {
  | Unread(_) =>
    outcome_of(
      ~unread=true,
      ~around_a_hole=false,
      Test_Statics_Prelude.parse_exp(program),
    )
  | Runs_around_a_hole(_) =>
    outcome_of(~around_a_hole=true, Test_Statics_Prelude.parse_exp(program))
  | Runs(_)
  | Errors(_) => outcome_of(~around_a_hole=false, read(program))
  };

let show_outcome =
  fun
  | Runs(value)
  | Runs_around_a_hole(value) => ["no error", value]
  | Unread(errors)
  | Errors(errors) => errors;

let line = (name, program, expected: outcome) =>
  Alcotest.test_case(name, `Quick, () => {
    Alcotest.(check(list(string)))(
      program,
      show_outcome(expected),
      show_outcome(gives(~expected, program)),
    )
  });

/* `Counter` in a program, by its name and written out. */
let by_name = (~signature, program) =>
  "type Counter = " ++ signature ++ " in\n" ++ program;
let written_out = (~signature, program) =>
  String.substr_replace_all(program, ~pattern="Counter", ~with_=signature);

let with_hole = "{ type T = ?; let start : T; let next : T -> T; let read : T -> Int }";
let given = "{ type T = Int; let start : T; let next : T -> T; let read : T -> Int }";

let counter = name =>
  "module "
  ++ name
  ++ " : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in\n";
let a = counter("A");
let two = a ++ counter("Other");
let id = a ++ "let id : Counter -> Counter = fun m -> m in\n";

/* Each with its value where the signature gives the type T. Where it hides T,
   an ERR is an error, and any other program has the same value. */
let programs = [
  ("module B = A", a ++ "module B = A in\nB.read(A.next(B.start))", "1"),
  ("let b = A", a ++ "let b = A in\nb.read(A.next(b.start))", "1"),
  ("chain", a ++ "module B = A in\nmodule C = B in\nA.read(C.start)", "0"),
  (
    "nested",
    a ++ "module P = { module Inner = A } in\nA.read(P.Inner.start)",
    "0",
  ),
  (
    "nested let",
    a ++ "module P = { let inner = A } in\nA.read(P.inner.start)",
    "0",
  ),
  ("ERR plus", a ++ "A.start + 1", "1"),
  ("ERR two modules", two ++ "A.read(Other.start)", "0"),
  ("ERR hide", a ++ "let b : Counter = A in\nA.read(b.start)", "0"),
  ("ERR module hide", a ++ "module B : Counter = A in\nA.read(B.start)", "0"),
  ("if", two ++ "let m = if true then A else Other in\nm.read(m.start)", "0"),
  ("let of let", a ++ "let b = (let c = A in c) in\nA.read(b.start)", "0"),
  (
    "escape block",
    a ++ "let x = (module B = A in B.start) in\nA.read(x)",
    "0",
  ),
  ("parens", a ++ "let b = (A) in\nA.read(b.start)", "0"),
  (
    "function",
    a ++ "let f = fun (m : Counter) -> m.read(m.next(m.start)) in\nf(A)",
    "1",
  ),
  (
    "param alias",
    a ++ "let f = fun (m : Counter) -> let n = m in m.read(n.start) in\nf(A)",
    "0",
  ),
  ("result named", id ++ "let a = id(A) in\na.read(a.start)", "0"),
  (
    "result alias",
    id ++ "let a = id(A) in\nlet b = a in\na.read(b.start)",
    "0",
  ),
  (
    "result module alias",
    id ++ "let a = id(A) in\nmodule B = a in\na.read(B.start)",
    "0",
  ),
  ("ERR result vs arg", id ++ "let a = id(A) in\nA.read(a.start)", "0"),
  ("ERR result no name", id ++ "id(A).start + 1", "1"),
  ("tuple", a ++ "let (b, n) = (A, 1) in\nA.read(b.start)", "0"),
];

/* The members of `Counter`, as a value of it shows. */
let counter_value = "{ type T = Int; let start = 0; let next = fun n:Int:Int -> (n + 1):Int; let read = fun n:Int:Int -> n:Int }";
/* The same where the signature gives `type T = ?`: the module's own definition
   of T stays, and its other members are cast to the signature's types. */
let counter_value_around_a_hole = "{ type T = Int; let start = 0; let next = fun n:? -> n + 1; let read = fun n:? -> n:Int }";
let list_of_two = value => "[" ++ value ++ ", " ++ value ++ "]";

let design =
  List.concat_map(
    List.map(programs, ~f=((name, program, value)) =>
      (name, program, value, value)
    )
    @ [
      (
        "list",
        two ++ "[A, Other]",
        list_of_two(counter_value),
        list_of_two(counter_value_around_a_hole),
      ),
    ],
    ~f=((name, program, value, value_around_a_hole)) => {
    [
      line(
        name ++ ", T given",
        by_name(~signature=given, program),
        Runs(value),
      ),
      line(
        name ++ ", T given, written out",
        written_out(~signature=given, program),
        Runs(value),
      ),
      line(
        name ++ ", T given as a hole",
        by_name(~signature=with_hole, program),
        Runs(value_around_a_hole),
      ),
      line(
        name ++ ", T given as a hole, written out",
        written_out(~signature=with_hole, program),
        Runs(value_around_a_hole),
      ),
    ]
  });

/* `a` is a type variable of the definition of `f`, which uses it: so it gets a
   `typfun`, in which `same` is not at its type yet. A module `a` does neither. */
let variable_or_module = (binder, t) =>
  "let same : b -> b = fun x -> x in let f : a -> a = let n = ("
  ++ binder
  ++ " = { type t = Int } in type u = a in (1 : "
  ++ t
  ++ ")) in same in f@<Bool>(true)";
let variable_is_used = [
  "same: same has type b -> b; it needs a type argument, e.g. same@<Int>",
  "u: Expected a signature or tuple type, found type a",
];

/* Types used through a path. */
let paths =
  [
    ("a member", a ++ "let x : A.T = A.start in\nA.read(x) + x", Runs("0")),
    (
      "a value of the wrong type",
      a ++ "let x : A.T = true in\nx",
      Errors(["true: Expecting type A.T but got inconsistent type Bool"]),
    ),
    (
      "a second name",
      a
      ++ "module B = A in\nlet x : B.T = A.start in\nlet y : A.T = B.start in\nx + y",
      Runs("0"),
    ),
    (
      "a second name, by let",
      a ++ "let b = A in\nlet x : b.T = A.start in\nx",
      Runs("0"),
    ),
    (
      "a sub-module",
      a
      ++ "module P = { module Inner = A } in\nlet x : P.Inner.T = A.start in\nx",
      Runs("0"),
    ),
    (
      "a sub-module, a value of the wrong type",
      a ++ "module P = { module Inner = A } in\nlet x : P.Inner.T = true in\nx",
      Errors([
        "true: Expecting type P.Inner.T but got inconsistent type Bool",
      ]),
    ),
    (
      "a parameter",
      a
      ++ "let f = fun (m : Counter) -> let x : m.T = m.start in m.read(x) in\nf(A)",
      Runs("0"),
    ),
    (
      "a parameter, a value of the wrong type",
      a ++ "let f = fun (m : Counter) -> let x : m.T = true in x in\nf(A)",
      Errors(["true: Expecting type m.T but got inconsistent type Bool"]),
    ),
    (
      "a type of another module",
      a
      ++ "module D = { type U = A.T; let x : U = A.start } in\nlet y : D.U = D.x in\nA.read(y)",
      Runs("0"),
    ),
    (
      "another signature",
      a ++ "module D : { let x : A.T } = { let x = A.start } in\nD.x",
      Runs("0"),
    ),
    (
      "another signature, a value of the wrong type",
      a ++ "module D : { let x : A.T } = { let x = true } in\nD.x",
      Errors(["true: Expecting type A.T but got inconsistent type Bool"]),
    ),
    (
      "another signature's type member",
      a
      ++ "module D : { type U = A.T; let x : U } = { type U = Int; let x = 1 } in\nlet y : D.U = A.start in\ny",
      Runs("0"),
    ),
    (
      "another signature's type member, another type for it",
      a
      ++ "module D : { type U = A.T; let x : U } = { type U = Bool; let x = 1 } in\nD.x",
      Errors([
        "Bool: Type member U is defined as Bool but its signature declares A.T",
      ]),
    ),
    ("the signature", a ++ "let x : Counter..T = A.start in\nx", Runs("0")),
    (
      "a module shadowed by another",
      a
      ++ "let x : A.T = A.start in\nmodule A = { type T = Bool; let start = true } in\nlet y : A.T = A.start in\n(x + 1, y)",
      Runs("(1, true)"),
    ),
    (
      "a module shadowed by another, a value of the first",
      a
      ++ "let x : A.T = A.start in\nmodule A = { type T = Bool } in\nlet y : A.T = x in\ny",
      Errors(["x: Expecting type A.T but got inconsistent type Int"]),
    ),
    (
      "a type the module does not have",
      a ++ "let x : A.U = 1 in\nx",
      Errors(["U: Module has no type member U; its type members are T"]),
    ),
    (
      "a value of the module",
      a ++ "let x : A.start = 1 in\nx",
      Errors([
        "start: Module has no type member start; its type members are T",
      ]),
    ),
    (
      "a sub-module the module does not have",
      a ++ "let x : A.B.T = 1 in\nx",
      Errors(["B: Module has no sub-module B"]),
    ),
    (
      "a name that is not bound",
      a ++ "let x : B.T = 1 in\nx",
      Errors(["B: Module B is not bound"]),
    ),
    (
      "a value that is no module",
      a ++ "let n = A.start in\nlet x : n.T = 1 in\nx",
      Errors(["n: n is a value of type A.T, not a module"]),
    ),
    (
      "a module's name for a type",
      a ++ "let x : A = A in\nx",
      Errors(["A: A is a module, not a type; its types are A.T"]),
    ),
    /* #3546: a module's name is a value's name, and no type's. */
    (
      "a module's name for the type of a number",
      "module M = { type T = Int; let x = 1 } in let y : M = 5 in y",
      Errors(["M: M is a module, not a type; its types are M.T"]),
    ),
    (
      "a module's name for a type, by another name",
      "module M = { type T = Int; let x = 1 } in type U = M in (1 : U..T)",
      Errors(["M: M is a module, not a type; its types are M.T"]),
    ),
    (
      "a module named as a type variable around it, and the variable",
      variable_or_module("module a", "u..t"),
      Errors(variable_is_used),
    ),
    (
      "a module of another name, and the variable",
      variable_or_module("module m", "u..t"),
      Errors(variable_is_used),
    ),
    (
      "a module named as a type variable around it, and not the variable",
      "let same : b -> b = fun x -> x in let f : a -> a = let n = (module a = { type t = Int } in (1 : a.t)) in same in f@<Bool>(true)",
      Runs("true"),
    ),
    (
      "a type function that is not applied",
      "type M(a) = { type T = a } in (1 : M..T)",
      Errors([
        "M: Expected a type, but found a type function of kind Type -> Type; apply it to type arguments, e.g. T(Int)",
      ]),
    ),
    (
      "a type function of tuples that is not applied",
      "type M(a) = (b=a) in (1 : M..b)",
      Errors([
        "M: Expected a type, but found a type function of kind Type -> Type; apply it to type arguments, e.g. T(Int)",
      ]),
    ),
    (
      "a type for a value",
      a ++ "A.T",
      Errors([
        "T: T is a type member of the module, not a value; use it in a type position",
      ]),
    ),
  ]
  |> List.concat_map(~f=((name, program, expected)) =>
       [
         line(
           "through a path, " ++ name,
           by_name(~signature=given, program),
           expected,
         ),
         line(
           "through a path, " ++ name ++ ", written out",
           written_out(~signature=given, program),
           expected,
         ),
       ]
     );

/* What a type is called in a message: a name that can be written there and
   means that type, or else the type written out. */
let names_for_showing =
  [
    (
      "two names of one type",
      "type Age = Int in\ntype Size = Int in\nlet a : Age = 1 in\nlet s : Size = 2 in\n(a : Bool, s : Bool)",
      Errors([
        "a: Expecting type Bool but got inconsistent type Age",
        "s: Expecting type Bool but got inconsistent type Size",
      ]),
    ),
    (
      "a name that means another type by now",
      "type Age = Int in\nlet a : Age = 1 in\ntype Age = Bool in\n(a : Age)",
      Errors(["a: Expecting type Age but got inconsistent type Int"]),
    ),
    (
      "another name for it",
      "type T = Int in\ntype U = T in\nlet x : T = 1 in\ntype T = Bool in\n(x : Bool)",
      Errors(["x: Expecting type Bool but got inconsistent type U"]),
    ),
    (
      "a module of the same name",
      "module M = { type T = Int; let x : T = 1 } in\nlet y = M.x in\nmodule M = { type T = Bool } in\n(y : M.T)",
      Errors(["y: Expecting type M.T but got inconsistent type Int"]),
    ),
    (
      "the type of a member bound beside its module",
      "module Outer = { let (m : { type T = Int }, x : m.T) = ({ type T = Int }, 1) } in let y : String = Outer.x in y",
      Errors([
        "Outer.x: Expecting type String but got inconsistent type Outer.m.T",
      ]),
    ),
    (
      "the type of a member whose sibling was shadowed",
      "module Outer = { let (m : { type T = Int }, x : m.T) = ({ type T = Int }, 1); let m = { type T = Bool } } in let y : String = Outer.x in y",
      Errors([
        "Outer.x: Expecting type String but got inconsistent type Int",
      ]),
    ),
    (
      "the same type in a module that is left",
      "module A = { type T = Int; let x : T = 1 } in\nmodule P = { type T = A.T } in\nlet y = A.x in\nmodule A = { type T = Bool } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type P.T"]),
    ),
    (
      "a recursive type that is hidden",
      "type Tree(a) = + L + N(a, Tree(a)) in\nlet t : Tree(Int) = L in\ntype Tree = Int in\n(t : Bool)",
      Errors([
        "t: Expecting type Bool but got inconsistent type (rec Tree -> abs a -> (+ L + N(a, Tree(a))))(Int)",
      ]),
    ),
    (
      "one without parameters, and a type of it",
      "type Expr = + Num(Int) + Neg(Expr) in\ntype Many = [Expr] in\nlet e : Many = [] in\ntype Many = Int in\ntype Expr = Int in\n(e : Bool)",
      Errors([
        "e: Expecting type Bool but got inconsistent type [rec Expr -> (+ Num(Int) + Neg(Expr))]",
      ]),
    ),
    (
      "a recursive type that is hidden and has another name",
      "type Tree(a) = + L + N(a, Tree(a)) in\ntype Ints = Tree(Int) in\nlet t : Tree(Int) = L in\ntype Tree = Int in\n(t : Bool)",
      Errors(["t: Expecting type Bool but got inconsistent type Ints"]),
    ),
    (
      "the same type three modules deep",
      "module A = { type T = Int; let x : T = 1 } in\nmodule P = { module Q = { module R = { type T = A.T } } } in\nlet y = A.x in\nmodule A = { type T = Bool } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type P.Q.R.T"]),
    ),
    (
      "the same type four modules deep",
      "module A = { type T = Int; let x : T = 1 } in\nmodule P = { module Q = { module R = { module S = { type T = A.T } } } } in\nlet y = A.x in\nmodule A = { type T = Bool } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type P.Q.R.S.T"]),
    ),
    (
      "a family of a module",
      "module M = { type Tree(a) = + L + N(a, Tree(a)); let leaf : Tree(Int) = L } in\n(M.leaf : Bool)",
      Errors([
        "M.leaf: Expecting type Bool but got inconsistent type M.Tree(Int)",
      ]),
    ),
    (
      "a parameter's type, inside the function",
      "fun (m : { type T = Int; let x : T }) -> (m.x : Bool)",
      Errors(["m.x: Expecting type Bool but got inconsistent type m.T"]),
    ),
    (
      "two parameters' types",
      "fun (m : { type T = Int; let x : T }) -> fun (n : { type T = Bool }) -> (m.x : n.T)",
      Errors(["m.x: Expecting type n.T but got inconsistent type m.T"]),
    ),
    (
      "a parameter's type, outside the function",
      "let f = fun (m : { type T = Int; let x : T }) -> m.x in\nlet y = f({ type T = Int; let x = 1 }) in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type Int"]),
    ),
    (
      "a type that is gone",
      "let x = (type T = (Int, Int) in ((1, 2) : T)) in\n(x : Bool)",
      Errors(["x: Expecting type Bool but got inconsistent type (Int, Int)"]),
    ),
    (
      "a type of a module that is gone",
      "let x = (module M = { type T = Int; let x : T = 1 } in M.x) in\n(x : Bool)",
      Errors(["x: Expecting type Bool but got inconsistent type Int"]),
    ),
    (
      "a signature with a member of an outer type's name",
      "type T = Bool in\nlet m : { type U = T; type T = Int; let y : U } = { type U = Bool; type T = Int; let y = true } in\n(m : Bool)",
      Errors([
        "m: Expecting type Bool but got inconsistent type { type U = Bool; type T = Int; let y:U }",
      ]),
    ),
    (
      "an argument that means another type by now",
      "type Tag(a) = Int in\ntype T = Bool in\nlet x : Tag(T) = 1 in\ntype T = Int in\n(x : Bool)",
      Errors(["x: Expecting type Bool but got inconsistent type Tag(Bool)"]),
    ),
    (
      "a variable that stands for no type, hidden by another",
      "typfun a -> fun (x : a) -> typfun a -> (x : a)",
      Errors(["x: Expecting type a but got inconsistent type a~"]),
    ),
    (
      "a definition that differs from the signature's",
      "type T = Bool in\nmodule M : { type U = Int } = { type T = String; type U = T } in\n1",
      Errors([
        "T: Type member U is defined as T but its signature declares Int",
      ]),
    ),
    (
      "a result, whose types have no name outside",
      "module M = { type T = Int; type O = Option(T); let f = fun (x : O) -> (x : O) } in\nM.f",
      Runs("fun (x:Option(Int)):Option(Int) -> (x:Option(Int))"),
    ),
  ]
  |> List.map(~f=((name, program, expected)) =>
       line("shown, " ++ name, program, expected)
     );

/* A second name for a module, `module B = A` or `let b = A`, in every place a
   type is checked; and what a type is called by the names that are left. */
let m = "module M = { type T = Int; type L(a) = [a]; let x : T = 1; let l : L(T) = [2] } in\n";
let second_names_shown =
  [
    (
      "the second name hidden",
      m
      ++ "module N = M in\nlet y = N.x in\nmodule N = { type T = Bool } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type M.T"]),
    ),
    (
      "the first name hidden",
      m
      ++ "module N = M in\nlet y = M.l in\nmodule M = { type T = Bool } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type N.L(N.T)"]),
    ),
    (
      "two of three names hidden",
      m
      ++ "module N = M in\nlet k = N in\nlet y = k.x in\nlet k = 1 in\nmodule M = { let x = 1 } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type N.T"]),
    ),
    (
      "all names hidden",
      m
      ++ "module N = M in\nlet y = N.x in\nmodule N = { let x = 1 } in\nmodule M = { let x = 1 } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type Int"]),
    ),
    (
      "hidden, and another module with an equal type",
      m
      ++ "module K = { type T = Int } in\nmodule N = K in\nlet y = M.x in\nmodule M = { let x = 1 } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type Int"]),
    ),
    (
      "out of a block",
      m ++ "let y = (module N = M in N.x) in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type M.T"]),
    ),
    (
      "out of a case",
      m ++ "let y = (case (M, 1) | (n, _) => n.x end) in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type M.T"]),
    ),
    (
      "a module lifted into a labeled field",
      "module A = { type T = Bool; let x : T = true } in let z = (let (a=b) = A in b.x) in let y : Int = z in y",
      Errors(["z: Expecting type Int but got inconsistent type A.T"]),
    ),
    (
      "a part of a tuple",
      m ++ "let (n, k) = (M, 1) in\nlet y = n.x in\nlet n = k in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type M.T"]),
    ),
    (
      "a sub-module",
      "module P = { "
      ++ "module M = { type T = Int; let x : T = 1 } } in\nmodule Q = P in\nlet y = Q.M.x in\nmodule Q = { let x = 1 } in\n(y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type P.M.T"]),
    ),
    (
      "a parameter",
      "fun (m : { type T = Int; let x : T }) -> let n = m in let y = n.x in let n = 1 in (y : Bool)",
      Errors(["y: Expecting type Bool but got inconsistent type m.T"]),
    ),
  ]
  |> List.map(~f=((name, program, expected)) =>
       line("a second name, " ++ name, program, expected)
     );
/* A type that a signature does not list has no name outside its module, though a
   member that is kept was written by it. */
let names_left_out = {
  let pair = "{ type T = (Int, Int); let y : T = (1, 2) }";
  let m = "let m = " ++ pair ++ " in\n";
  let is_a_pair = at =>
    Errors([
      at ++ ": Expecting type Bool but got inconsistent type (Int, Int)",
    ]);
  [
    (
      "of a module written out",
      "module M : { let y : (Int, Int) } = " ++ pair ++ " in\n(M.y : Bool)",
      is_a_pair("M.y"),
    ),
    (
      "in a part that the signature leaves open",
      "module M : { let y : (?, Int) } =\n{ type T = Int; let y : (T, Int) = (1, 2) } in\n(M.y : Bool)",
      Errors(["M.y: Expecting type Bool but got inconsistent type (?, Int)"]),
    ),
    (
      "where the signature is written at another module",
      m ++ "let n : { let y : (Int, Int) } = m in\n(n.y : Bool)",
      is_a_pair("n.y"),
    ),
    (
      "under the module's own name",
      m ++ "let m : { let y : (Int, Int) } = m in\n(m.y : Bool)",
      is_a_pair("m.y"),
    ),
    (
      "beside another type of that name",
      "type T = Bool in\nmodule M : { let y : (Int, Int) } = "
      ++ pair
      ++ " in\n(M.y : T)",
      Errors(["M.y: Expecting type T but got inconsistent type (Int, Int)"]),
    ),
    (
      "of the module itself",
      "module M : { let y : (Int, Int) } = " ++ pair ++ " in\n(M : Bool)",
      Errors([
        "M: Expecting type Bool but got inconsistent type { let y:(Int, Int) }",
      ]),
    ),
    (
      "and is no type of it",
      "module M : { let y : (Int, Int) } = " ++ pair ++ " in\n(? : M.T)",
      Errors(["T: Module has no type member T"]),
    ),
    (
      "but it has one inside, where the error is",
      "module M : { let y : Int } =\n{ type T = Bool; let y : T = true } in\n1",
      Errors(["T: Expecting type Int but got inconsistent type T"]),
    ),
    (
      "of a member that differs, and one that is left out is of it",
      "module P : { type T = Int; let y : T } =\n{ type T = Bool; let h : T = true; let y : T = h } in\n(P.y : Bool)",
      Errors([
        "Bool: Type member T is defined as Bool but its signature declares Int",
        "P.y: Expecting type Bool but got inconsistent type P.T",
      ]),
    ),
    (
      "of a function's result",
      "module M : { let f : (Int, Int) -> (Int, Int) } =\n{ type T = (Int, Int); let f = fun (x : T) -> x } in\nM.f((1, 2))",
      Runs("(1, 2)"),
    ),
  ]
  |> List.map(~f=((name, program, expected)) =>
       line("the name of a type left out, " ++ name, program, expected)
     );
};

/* Second names, and members that a signature leaves out: a signature that is
   written makes a module of its own, which is not the one it was made of, and what
   it leaves out is gone by every name. */
let second_names_left_out = {
  let wide = "type W = { let h : Int; let x : Int } in\nlet w : W = { let h = 1; let x = 2 } in\n";
  let m = "module M = { type T = (Int, Int); let h = 1; let x : T = (1, 2) } in\n";
  let s = "{ type T = (Int, Int); let x : T }";
  let not_bool = (at, ty) =>
    Errors([at ++ ": Expecting type Bool but got inconsistent type " ++ ty]);
  let no_h = at =>
    Errors([at ++ ": Module has no member h; its members are x"]);
  [
    (
      "of a module with members left out",
      "module M : { let x : Int } = { type T = Int; let x : T = 2 } in\nmodule N = M in\n(N.x, (? : N.T))",
      Errors(["T: Module has no type member T"]),
    ),
    (
      "that a signature is written at",
      m ++ "module N : " ++ s ++ " = M in\nN.h",
      no_h("h"),
    ),
    (
      "in parentheses with the signature",
      m ++ "module N = (M : " ++ s ++ ") in\nN.h",
      no_h("h"),
    ),
    (
      "of what a signature is written at, both hidden",
      m
      ++ "module N : "
      ++ s
      ++ " = M in\nmodule K = N in\nlet y = K.x in\nmodule K = {} in\nmodule N = {} in\n(y : Bool)",
      not_bool("y", "M.T"),
    ),
    (
      "of what a signature is written at, one hidden",
      m
      ++ "module N : "
      ++ s
      ++ " = M in\nmodule K = N in\nlet y = N.x in\nmodule N = {} in\n(y : Bool)",
      not_bool("y", "M.T"),
    ),
    (
      "among the members left out",
      m
      ++ "module P : { let x : (Int, Int) } = { module J = M; let x : J.T = J.x } in\n(P.x : Bool)",
      not_bool("P.x", "(Int, Int)"),
    ),
    (
      "of a module among those left out",
      "module P : { module J : "
      ++ s
      ++ " } =\n{ module I = { type T = (Int, Int); let x : T = (1, 2); let h = 3 }; module J = I } in\n(P.J.x : Bool)",
      not_bool("P.J.x", "P.J.T"),
    ),
    (
      "for a member that lists less",
      m ++ "module P : { module J : " ++ s ++ " } = { module J = M } in\nP.J.h",
      no_h("h"),
    ),
    (
      "for a member that lists less, as the program runs",
      m ++ "module P : { module J : " ++ s ++ " } = { module J = M } in\nP",
      Runs("{ module J = { type T = (Int, Int); let x = (1, 2) } }"),
    ),
    (
      "where no signature is written",
      m
      ++ "module N = M in\nlet f = fun (m : { let x : (Int, Int) }) -> m.x in\nf(N)",
      Errors([
        "N: Expecting type { let x:(Int, Int) } but got inconsistent type { type T = (Int, Int); let h:Int; let x:T }; to leave out its other members, write the signature at the module, e.g. (m : S)",
      ]),
    ),
    (
      "in a module, for one with a wider signature",
      wide
      ++ "module M : { module J : { let x : Int }; let y : Int } =\n"
      ++ "{ module I : W = w; module J = I; let y = I.h } in\n"
      ++ "module K = M.J in\n(M.y, K.h)",
      no_h("h"),
    ),
    (
      "in a module, for one with a wider signature, as the program runs",
      wide
      ++ "module M : { module J : { let x : Int }; let y : Int } =\n"
      ++ "{ module I : W = w; module J = I; let y = I.h } in\nM",
      Runs("{ module J = { let x = 2 }; let y = 1 }"),
    ),
    (
      "for a module inside, whose type keeps its name",
      "module M = { module P = { type T = Bool; let x : T = true; let h = 1 } } in\n"
      ++ "module N : { module P : { type T = Bool; let x : T } } = M in\n"
      ++ "module K = N in\n(K.P.x : Int)",
      Errors(["K.P.x: Expecting type Int but got inconsistent type K.P.T"]),
    ),
  ]
  |> List.map(~f=((name, program, expected)) =>
       line("a second name, " ++ name, program, expected)
     );
};

/* A value whose type disagrees with the signature is unknown inside
   the rest of the module. The signature still determines its type outside. */
let values_that_differ = [
  line(
    "a submodule value disagrees only at its definition",
    {|module M : { module I : { let a : Int }; let y : String } = { module I = { let a = "bad" }; let y = I.a ++ "!" } in M|},
    Errors(["\"bad\": Expecting type Int but got inconsistent type String"]),
  ),
  line(
    "a submodule type used in a later declaration",
    {|module M : { module I : { type T = Int }; let y : I.T } = { module I = { type T = Bool }; let y = true } in M|},
    Errors([
      "Bool: Type member T is defined as Bool but its signature declares Int",
    ]),
  ),
  line(
    "a disputed type of a submodule value",
    {|module M : { module I : { type T = Int; let x : T }; let y : String } = { module I = { type T = String; let x : T = "a" }; let y = I.x ++ "!" } in M.y|},
    Errors([
      "String: Type member T is defined as String but its signature declares Int",
    ]),
  ),
  line(
    "a later value fits neither reading of the submodule type",
    {|module M : { module I : { type T = Int }; let y : I.T } = { module I = { type T = Bool }; let y = "s" } in M|},
    Errors([
      "\"s\": Expecting type Int but got inconsistent type String",
      "Bool: Type member T is defined as Bool but its signature declares Int",
    ]),
  ),
  line(
    "an independent member of the same submodule",
    {|module M : { module I : { type T = Int; let a:T; let b:Bool }; let y : String } = { module I = { type T=String; let a="s"; let b=true }; let y = I.a ++ I.b } in M|},
    Errors([
      "I.b: Expecting type String but got inconsistent type Bool",
      "String: Type member T is defined as String but its signature declares Int",
    ]),
  ),
  line(
    "outside the module its declaration holds",
    {|module M : { module I : { let a : Int }; let y : String } = { module I = { let a = "bad" }; let y = I.a ++ "!" } in (M.I.a:String)|},
    Errors([
      "\"bad\": Expecting type Int but got inconsistent type String",
      "M.I.a: Expecting type String but got inconsistent type Int",
    ]),
  ),
  line(
    "a dispute two modules down",
    {|module M : { module J : {module I : { let a : Int }}; let y : String } = { module J={module I = { let a = "bad" }}; let y = J.I.a ++ "!" } in M|},
    Errors(["\"bad\": Expecting type Int but got inconsistent type String"]),
  ),
  line(
    "a declaration two modules down",
    {|module M : { module J : {module I : { type T=Int }}; let y : J.I.T } = { module J={module I = { type T=Bool }}; let y = true } in M|},
    Errors([
      "Bool: Type member T is defined as Bool but its signature declares Int",
    ]),
  ),
  line(
    "a second name for a disputed submodule",
    {|module M : { module I : { let a : Int }; let y : String } = { module I = ({ let a = "bad" }); module J=I; let y = J.a ++ "!" } in M|},
    Errors(["\"bad\": Expecting type Int but got inconsistent type String"]),
  ),
  line(
    "a module in a pair of bindings",
    {|module M : { let i : { let a : Int }; let y : String } = { let (i,_) = ({ let a = "bad" },0); let y = i.a ++ "!" } in M|},
    Errors(["\"bad\": Expecting type Int but got inconsistent type String"]),
  ),
  line(
    "an undisputed member of a submodule",
    {|module M : {module I:{let a:Int}; let y:String}={module I = {let a = 3}; let y = I.a ++ "!"} in M|},
    Errors(["I.a: Expecting type String but got inconsistent type Int"]),
  ),
  line(
    "outside the module a later member has its declared type",
    {|module M : {module I:{type T=Int}; let y:I.T}={module I = {type T=Bool}; let y=true} in (M.y:Bool)|},
    Errors([
      "Bool: Type member T is defined as Bool but its signature declares Int",
      "M.y: Expecting type Bool but got inconsistent type M.I.T",
    ]),
  ),
  line(
    "a signature's recursive type member at growing arguments",
    {|type R = { type F(a) = (a, Option(R..F([a]))); let x : R..F(Int) } in
let m : R = { type F(a) = (a, Option(R..F([a]))); let x = (1, None) } in m.x|},
    Runs("(1, None)"),
  ),
  line(
    "a module parameter at an applied recursive member",
    {|type R = { type F(a) = { type T = (a, Option(R..F(a)..T)); let x : T } } in
let f = fun (m : R..F(Int)) -> m.x in 1|},
    Runs("1"),
  ),
  line(
    "a second seal at a recursive entry with arguments on either side",
    {|type R(b) = { type F(a) = { type T; let x : T; let back : [R(b)..F(a)] } } in
fun (m : R(Bool)..F(Int)) ->
  module N : R(Bool)..F(Int) = m in let x : m.T = N.x in 1|},
    Errors(["N.x: Expecting type m.T but got inconsistent type N.T"]),
  ),
  line(
    "an applied recursive member in the middle of a value path",
    {|type H = { type T; let x : T } in
type R = { type F(a) = { module J : a; let back : [R..F(a)] } } in
module Q : { module A : R..F(H) } = { module A = { module J = { type T = Int; let x = 1 }; let back = [] } } in
(Q.A.J.x : String)|},
    Errors([
      "Q.A.J.x: Expecting type String but got inconsistent type Q.A.J.T",
    ]),
  ),
  line(
    "a later declaration through a module supplied by a recursive tuple's argument",
    {|type R(a) = (slot = { module J : a; let back : [R(a)..slot] }) in
module B : { module M : R({type T=Int})..slot; let x : M.J.T; let f : M.J.T -> Int } = {
  module M = { module J = { type T = Int }; let back = [] };
  let x = "bad";
  let f(n) = n + 1
} in B.f(B.x)|},
    Errors([
      "\"bad\": Expecting type M.J.T but got inconsistent type String",
    ]),
  ),
  line(
    "a module supplied by an argument between two signature projections",
    {|type H = { type T = Int } in
type R(a) = { type Slot = { module J : a; let back : [R(a)..Slot] } } in
type Box(s) = { module I : R(s)..Slot } in
let x : Box(H)..I..J..T = "a" in x|},
    Errors([
      "\"a\": Expecting type Box(H)..I..J..T but got inconsistent type String",
    ]),
  ),
  line(
    "an unguarded recursive entry inside a submodule reports a cycle",
    {|type R = { module P : { type F = R..P..F } } in 1|},
    Errors(["R..P..F: The type of entry R..P..F depends on itself"]),
  ),
  line(
    "a guarded recursive family inside a submodule stays folded",
    {|type R = { module P : { type F(a) = [R..P..F(a)] } } in (([]: R..P..F(Int)) : [R..P..F(Int)])|},
    Runs("[]"),
  ),
  line(
    "a recursive sum family inside a submodule constructs values",
    {|type R = { module P : { type F(a) = + Nil + Cons(a, R..P..F(a)) } } in let x : R..P..F(Int) = Cons(1, Nil) in x|},
    Runs("Cons(1, Nil)"),
  ),
  line(
    "an alias of a recursive signature with a guarded submodule entry",
    {|type R = { module P : { type F = (R..P..F, Int) } } in type A = R in fun (x : A..P..F) -> x|},
    Runs(
      "fun (x:(rec R -> { module P:{ type F = (R..P..F, Int) } })..P..F):(rec R -> { module P:{ type F = (R..P..F, Int) } })..P..F -> x",
    ),
  ),
  line(
    "an unapplied recursive family inside a submodule reports its kind",
    {|type R = { module P : { type F(a) = [R..P..F] } } in 1|},
    Errors([
      "R..P..F: Expected a type, but found a type function of kind Type -> Type; apply it to type arguments, e.g. T(Int)",
    ]),
  ),
  line(
    "a deferred recursive family inside a submodule stays folded",
    {|type R = { module P : { type F(a, b) = [R..P..F(_, b)(a)] } } in (([]: R..P..F(Int, Bool)) : [R..P..F(Int, Bool)])|},
    Runs("[]"),
  ),
  line(
    "a submodule with both a recursive family and a parameter module keeps the family folded",
    {|type H = { type T = Int } in
type R(a) = { module P : { type F(b) = [R(a)..P..F(b)]; module J : a } } in
(([]: R(H)..P..F(Int)) : [R(H)..P..F(Int)])|},
    Runs("[]"),
  ),
  line(
    "a submodule with both a recursive family and a parameter module crosses the parameter",
    {|type H = { type T = Int } in
type R(a) = { module P : { type F(b) = [R(a)..P..F(b)]; module J : a } } in
("bad" : R(H)..P..J..T)|},
    Errors([
      "\"bad\": Expecting type R(H)..P..J..T but got inconsistent type String",
    ]),
  ),
  line(
    "a parameter module holding another recursive signature keeps the inner entry folded",
    {|type Inner = { module Q : { type G(x) = [Inner..Q..G(x)] } } in
type R(a) = { module J : a; type F = [R(a)..F] } in
(([]: R(Inner)..J..Q..G(Int)) : [R(Inner)..J..Q..G(Int)])|},
    Runs("[]"),
  ),
  line(
    "an argument mentioning the recursive signature itself stays folded",
    {|type H = { type T = Int } in
type R(a) = { module P : { type F(b) = [R(a)..P..F(b)]; module J : a } } in
(([]: R({ type T = R(H)..P..F(Int) })..P..J..T) : [R(H)..P..F(Int)])|},
    Runs("[]"),
  ),
  line(
    "an unguarded cycle through an argument module reports itself",
    {|type R(a) = { module J : a; type F = R({ type T = R(a)..F })..J..T } in 1|},
    Errors(["R(a)..F: The type of entry R(a)..F depends on itself"]),
  ),
  line(
    "two submodules deep keeps a recursive family folded",
    {|type H = { type T = Int } in
type R(a) = { module P : { module Q : { type F(b) = [R(a)..P..Q..F(b)]; module J : a } } } in
(([]: R(H)..P..Q..F(Int)) : [R(H)..P..Q..F(Int)])|},
    Runs("[]"),
  ),
  line(
    "two submodules deep crosses a parameter module",
    {|type H = { type T = Int } in
type R(a) = { module P : { module Q : { type F(b) = [R(a)..P..Q..F(b)]; module J : a } } } in
("bad" : R(H)..P..Q..J..T)|},
    Errors([
      "\"bad\": Expecting type R(H)..P..Q..J..T but got inconsistent type String",
    ]),
  ),
  line(
    "an unguarded cycle two submodules deep reports itself",
    {|type R = { module P : { module Q : { type F = R..P..Q..F } } } in 1|},
    Errors(["R..P..Q..F: The type of entry R..P..Q..F depends on itself"]),
  ),
  line(
    "mutually recursive submodule entries stay folded",
    {|type R = { module A : { type F(a) = [R..B..G(a)] }; module B : { type G(a) = [R..A..F(a)] } } in
(([]: R..A..F(Int)) : [[R..A..F(Int)]])|},
    Runs("[]"),
  ),
  line(
    "an unguarded cycle across two submodules reports itself",
    {|type R = { module A : { type F = R..B..G }; module B : { type G = R..A..F } } in 1|},
    Errors(["R..B..G: The type of entry R..B..G depends on itself"]),
  ),
  line(
    "an entry that returns through a module argument stays folded",
    {|type R(a) = { module J : a; type F = [R(R(a))..J..F] } in (([]: R(Int)..F) : [R(Int)..F])|},
    Runs("[]"),
  ),
  line(
    "types that end together are written out, though one comes back through the other",
    {|let y = (module M = { type S(a) = { type J = a; type F = [S(a)..J..F] };
        type Q = { type F = S(Q)..F }; let y : Q..F = [] } in M.y) in (y : Int)|},
    Errors([
      "S(a)..J: Expected a signature or tuple type, found type a",
      "y: Expecting type Int but got inconsistent type (rec Q -> { type F = (rec S -> abs a -> { type J = a; type F = [S(a)..J..F] })(Q)..F })..F",
    ]),
  ),
  line(
    "the variable of a type that comes back is not the type of that name outside",
    {|type Q = Int in let y = (type S(a) = { type J = a; type F = [S(a)..J..F] } in
        type Q = { type F = S(Q)..F } in ([] : Q..F)) in (y : Int)|},
    Errors([
      "S(a)..J: Expected a signature or tuple type, found type a",
      "y: Expecting type Int but got inconsistent type (rec Q -> { type F = [Q..F] })..F",
    ]),
  ),
  line(
    "a poly that never comes to an arrow is no function",
    {|type F = poly a -> F in let f : F = typfun a -> f@<a> in 1|},
    Errors(["f: Variable f is not bound"]),
  ),
  line(
    "nor is one whose argument grows",
    {|type F(b) = poly a -> F([b]) in let f : F(Int) = typfun a -> f@<a> in 1|},
    Errors(["f: Variable f is not bound"]),
  ),
  line(
    "a poly that comes to an arrow is one, also if it gives itself",
    {|type F = poly a -> (a -> F) in let f : F = typfun a -> fun (x : a) -> f in 1|},
    Runs("1"),
  ),
  line(
    "refining a binder ends for two definitions that both grow",
    {|type P(a) = (a, Int, [P((a, a))]) in type Q(a) = (a, Bool, [Q((a, a))]) in
      let (x : Q(Int)) : P(Int) = ? in 1|},
    Errors([
      "Q(Int): Expecting type P(Int) but got inconsistent type Q(Int)",
    ]),
  ),
  line(
    "a type of a submodule of a module that has ended is shown by both",
    {|type S = { type T; module J : S; let x : T } in
      let y = (module N : S = ? in N.J.x) in (y : Int)|},
    Errors(["y: Expecting type Int but got inconsistent type N~.J.T"]),
  ),
  line(
    "an unguarded return through an argument in a nested signature is reported",
    {|type R(a) = { type I = { module J : a; type F = R(R(a))..I..J..I..F } } in 1|},
    Errors([
      "R(R(a))..I..J..I..F: The type of entry R(R(a))..I..J..I..F depends on itself",
    ]),
  ),
  line(
    "an entry that returns through a type member's argument stays folded",
    {|type R(a) = { type J = a; type F = [R(R(a))..J..F] } in (([]: R(Int)..F) : [R(Int)..F])|},
    Runs("[]"),
  ),
  line(
    "an entry that returns through a tuple field's argument stays folded",
    {|type R(a) = (j = a, f = [R(R(a))..j..f]) in (([]: R(Int)..f) : [R(Int)..f])|},
    Runs("[]"),
  ),
  line(
    "an entry returns through an identity",
    {|type R = { type G(b) = b; type F = [R..G(R)..F] } in ([] : R..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through a type function that gives a module",
    {|type R = { type G(b) = { module J : b }; type F = [R..G(R)..J..F] } in ([] : R..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through a type function that gives a type member",
    {|type R = { type G(b) = { type J = b }; type F = [R..G(R)..J..F] } in ([] : R..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through a type function that gives a tuple field",
    {|type R = { type G(b) = (j = b); type F = [R..G(R)..j..F] } in ([] : R..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through a deferred type function",
    {|type R = { type G(x, y) = y; type F = [R..G(Int, _)(R)..F] } in ([] : R..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through two type functions",
    {|type R = { type G(b) = { type H(c) = c }; type F = [R..G(Int)..H(R)..F] } in ([] : R..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through an identity to a signature with a parameter",
    {|type R(a) = { type G(b) = b; type F = [R(a)..G(R(a))..F] } in ([] : R(Int)..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through an identity at a growing argument",
    {|type R(a) = { type G(b) = b; type F = [R(a)..G(R([a]))..F] } in ([] : R(Int)..F)|},
    Runs("[]"),
  ),
  line(
    "an entry returns through a module of another entry",
    {|type R = { type A(x) = { module K : x }; type B = { type F = [R..A(R..B)..K..F] } } in ([] : R..B..F)|},
    Runs("[]"),
  ),
  line(
    "two entries return to each other through an identity",
    {|type R = { type G(b) = b; type F = [R..G(R)..H]; type H = [R..G(R)..F] } in (([] : R..F) : [R..H])|},
    Runs("[]"),
  ),
  line(
    "an entry of a module's type returns through an identity",
    {|module M = { type R = { type G(b) = b; type F = [R..G(R)..F] } } in type T = M.R in ([] : T..F)|},
    Runs("[]"),
  ),
  line(
    "an entry that returns through an identity keeps the types of its fields",
    {|type R = { type G(b) = b; type F = (Int, [R..G(R)..F]) } in (1, [("x", [])]) : R..F|},
    Errors(["\"x\": Expecting type Int but got inconsistent type String"]),
  ),
  line(
    "a module that returns to itself through an identity keeps the types of its values",
    {|type R = { type G(b) = b; module M : { module N : G(R)..M; let x : Int } } in fun (r : R) -> (r.M.N.N.x : Bool)|},
    Errors(["r.M.N.N.x: Expecting type Bool but got inconsistent type Int"]),
  ),
  line(
    "a module that returns to itself by its name keeps the types of its values",
    {|type R = { module M : { module N : R..M; let x : Int } } in fun (r : R) -> (r.M.N.N.x : Bool)|},
    Errors(["r.M.N.N.x: Expecting type Bool but got inconsistent type Int"]),
  ),
  line(
    "a module that a type member leads back to can be followed",
    {|type S(a) = { type J = a; module M : { module N : S(a)..J..M; let x : Int } } in type Q = { module M : S(Q)..M } in let f = fun (q : S(Q)) -> (q.M.N.N.x : Int) in 1|},
    Errors(["S(a)..J: Expected a signature or tuple type, found type a"]),
  ),
  line(
    "and keeps the types of its values",
    {|type S(a) = { type J = a; module M : { module N : S(a)..J..M; let x : Int } } in type Q = { module M : S(Q)..M } in let f = fun (q : S(Q)) -> (q.M.N.N.x : Bool) in 1|},
    Errors([
      "S(a)..J: Expected a signature or tuple type, found type a",
      "q.M.N.N.x: Expecting type Bool but got inconsistent type Int",
    ]),
  ),
  line(
    "a module that the argument of an argument leads back to can be followed",
    {|type S(a) = { module J : a; module M : { module N : S(S(a))..J..M; let x : Int } } in type Q = { module M : S(Q)..M } in let f = fun (q : S(Q)) -> (q.M.N.N.x : Int) in 1|},
    Runs("1"),
  ),
  line(
    "and keeps the types of its values, too",
    {|type S(a) = { module J : a; module M : { module N : S(S(a))..J..M; let x : Int } } in type Q = { module M : S(Q)..M } in let f = fun (q : S(Q)) -> (q.M.N.N.x : Bool) in 1|},
    Errors(["q.M.N.N.x: Expecting type Bool but got inconsistent type Int"]),
  ),
  line(
    "a module that a module member leads back to can be followed",
    {|type S(a) = { module J : a; module M : { module N : S(a)..J..M; let x : Int } } in type Q = { module M : S(Q)..M } in let f = fun (q : Q) -> (q.M.N.N.x : Int) in 1|},
    Errors([
      "J: Module has no type member J; its type members are M",
      "S(a)..J: Expected a signature or tuple type, found type a",
    ]),
  ),
  line(
    "and keeps the types of its values, as well",
    {|type S(a) = { module J : a; module M : { module N : S(a)..J..M; let x : Int } } in type Q = { module M : S(Q)..M } in let f = fun (q : Q) -> (q.M.N.N.x : Bool) in 1|},
    Errors([
      "J: Module has no type member J; its type members are M",
      "S(a)..J: Expected a signature or tuple type, found type a",
      "q.M.N.N.x: Expecting type Bool but got inconsistent type Int",
    ]),
  ),
  line(
    "a harmless argument first does not hide the way back",
    {|type S(a) = { type J = a; module M : { module N : S(a)..J..M; let x : Int } } in type Q = { module M : S(Q)..M } in let f = fun (p : S({ module M : { let x : Int } }), q : S(Q)) -> (q.M.N.N.x : Bool) in 1|},
    Errors([
      "S(a)..J: Expected a signature or tuple type, found type a",
      "q.M.N.N.x: Expecting type Bool but got inconsistent type Int",
    ]),
  ),
  line(
    "a module is sealed by a signature that returns by another name",
    {|type Id(b) = b in type R = { type T; let x : Int; module N : Id(R) } in let f = fun (r : R) -> module B : { module K : R } = { module K = r } in (B.K.N.N.x : Int) in 1|},
    Runs("1"),
  ),
  line(
    "and keeps the types of the values in it",
    {|type Id(b) = b in type R = { type T; let x : Int; module N : Id(R) } in let f = fun (r : R) -> module B : { module K : R } = { module K = r } in (B.K.N.N.x : Bool) in 1|},
    Errors(["B.K.N.N.x: Expecting type Bool but got inconsistent type Int"]),
  ),
  line(
    "a module is sealed by a signature that returns through its own type function",
    {|type R = { type G(b) = b; type T; module N : G(R) } in let f = fun (r : R) -> module B : { module K : R } = { module K = r } in 0 in 1|},
    Runs("1"),
  ),
  line(
    "a module is sealed by a signature that returns, with a shared type",
    {|type Id(b) = b in type R = { type T; let x : Int; module N : Id(R) } in let f = fun (r : R) -> module B : { module K : { type T = r.T; module N : R } } = { module K = r } in 0 in 1|},
    Runs("1"),
  ),
  line(
    "an annotated name is labeled once",
    {|module M : { let x : (a=Int) } = { let (a=x : Int) = 1 } in M.x.a + 1|},
    Runs("2"),
  ),
  line(
    "an annotated name has the label of the signature",
    {|module M : { let x : (b=Int) } = { let (a=x : Int) = 1 } in M.x.b + 1|},
    Runs("2"),
  ),
  line(
    "an annotated name without a label gets that of the signature",
    {|module M : { let x : (a=Int) } = { let x : Int = 1 } in M.x.a + 1|},
    Runs("2"),
  ),
  line(
    "two annotated names are labeled once each",
    {|module M : { let x : (a=Int); let y : (c=Int) } = { let (a=x : Int, b=y : Int) = (1, 2) } in M.x.a + M.y.c|},
    Runs("3"),
  ),
  line(
    "an annotated function is labeled once",
    {|module M : { let f : (a=(Int -> Int)) } = { let (a=f : Int -> Int) = fun n -> n + 1 } in M.f.a(1)|},
    Runs("2"),
  ),
  line(
    "two annotated functions are labeled once each",
    {|module M : { let f : (a=(Int -> Int)); let g : (c=(Int -> Int)) } = { let (a=f : Int -> Int, b=g : Int -> Int) = (fun n -> n + 1, fun n -> n * 2) } in M.f.a(M.g.c(3))|},
    Runs("7"),
  ),
  line(
    "an annotated name is without the label of the signature inside the module",
    {|module M : { let x : (a=Int); let y : Int } = { let (a=x : Int) = 1; let y = x + 1 } in M.x.a + M.y|},
    Runs("3"),
  ),
  line(
    "an annotated name of another type does not fit with a label either",
    {|module M : { let x : (a=Bool) } = { let (a=x : Int) = 1 } in M.x|},
    Errors(["Int: Expecting type Bool but got inconsistent type Int"]),
  ),
  line(
    "a recursive family beside a parameter module keeps the types of its fields",
    {|type H = { type T = Int } in
type R(a) = { module P : { type F(b) = (b, [R(a)..P..F(b)]); module J : a } } in
(("bad", []) : R(H)..P..F(Int))|},
    Errors(["\"bad\": Expecting type Int but got inconsistent type String"]),
  ),
  line(
    "mutually recursive submodule entries keep the types of their fields",
    {|type R = { module A : { type F = (Int, [R..B..G]) }; module B : { type G = (Bool, [R..A..F]) } } in
((1, [(2, [])]) : R..A..F)|},
    Errors(["2: Expecting type Bool but got inconsistent type Int"]),
  ),
  line(
    "a parameter reaches a module through a type function of the signature",
    {|type H={type T=Int; let x:T} in
type R(a)={type P(a)={type S=a}; module J:P(a)..S;let back:[R(a)] } in
type Box(s)={module I:R(R(s)) } in let v:Box(H)..I..J..J..T="bad" in 1|},
    Errors([
      "\"bad\": Expecting type Box(H)..I..J..J..T but got inconsistent type String",
    ]),
  ),
  line(
    "a hidden type of a parameter stays hidden through a type function",
    {|type H={type T; let x:T} in
type R(a)={type P(a)={type S=a}; module J:P(a)..S;let back:[R(a)] } in
type Box(s)={module I:R(R(s)) } in let v:Box(H)..I..J..J..T=3 in 1|},
    Errors([
      "T: The signature hides type T. Select it through a module instead",
    ]),
  ),
  line(
    "a parameter reaches a module through another recursive signature",
    {|type H = { type T = Int } in
type S(b) = { module K : b; type G = [S(b)..G] } in
type R(a) = { module P : { module J : S(a); type F = [R(a)..P..F] } } in
("bad" : R(H)..P..J..K..T)|},
    Errors([
      "\"bad\": Expecting type R(H)..P..J..K..T but got inconsistent type String",
    ]),
  ),
  line(
    "a module in an applied entry wins over a type of the same name on the way to a sibling",
    {|type H = { type T = Int } in
type R = { type Slot(a) = { type J = { type T = String }; module J : a; let back : [R..Slot(a)] } } in
module B : { module M : R..Slot(H); let x : M.J.T } = {
  module M = { type J = { type T = String }; module J = { type T = Int }; let back = [] };
  let x = "bad"
} in B.x|},
    Errors([
      "\"bad\": Expecting type M.J.T but got inconsistent type String",
    ]),
  ),
  line(
    "a later application of a recursive member still checks the argument",
    {|type R = { type F(a) = { type T = (a, Option(R..F([a])..T)) } } in
let x : R..F(Int)..T = (1, Some([true], None)) in x|},
    Errors(["true: Expecting type Int but got inconsistent type Bool"]),
  ),
  line(
    "a disputed definition uses a member left out",
    {|module M:{module I:{type T=Int};let y:I.T}={module I={type U=Bool;type T=U};let y=true} in M|},
    Errors([
      "U: Type member T is defined as U but its signature declares Int",
    ]),
  ),
  line(
    "neither reading fits, even with a local alias",
    {|module M:{module I:{type T=Int};let y:I.T}={module I={type U=Bool;type T=U};let y="s"} in M|},
    Errors([
      "\"s\": Expecting type Int but got inconsistent type String",
      "U: Type member T is defined as U but its signature declares Int",
    ]),
  ),
  line(
    "a declaration reaches a name in a constructor pattern",
    "type T = + A(Bool) in ({ let A(x) = A(true) } : { let x : Int }).x",
    Errors(["x: Expecting type Int but got inconsistent type Bool"]),
  ),
  line(
    "the name in the payload is disputed only once",
    "type T = + A(Bool) in module M : { let x : Int; let y : Int } = { let A(x) = A(true); let y = x + 1 } in M.y",
    Errors(["x: Expecting type Int but got inconsistent type Bool"]),
  ),
  line(
    "a pattern taking the payload from another module",
    "type T = + A(Bool) in module V = {let v = A(true)} in module M : { let x : Int; let y : Int } = { let A(x) = V.v; let y = x + 1 } in M.y",
    Errors(["x: Expecting type Int but got inconsistent type Bool"]),
  ),
  line(
    "the rest of the pattern is still checked",
    "type T = + A(Bool) in module M : { let x : Int; let z : Int } = { let (A(x), z) = (A(true), 2); let w : Bool = z } in M.z",
    Errors([
      "x: Expecting type Int but got inconsistent type Bool",
      "z: Expecting type Bool but got inconsistent type Int",
    ]),
  ),
  line(
    "a later binder exports the member",
    "type T = + A(Bool) in let m : { let x : Int } = { let A(x) = A(true); let x = 3 } in m.x",
    Runs("3"),
  ),
  line(
    "a value mismatch is not repeated at a later item",
    "module M : { let x : Int } = { let x = true; let y : Bool = x } in M",
    Errors(["true: Expecting type Int but got inconsistent type Bool"]),
  ),
  line(
    "an incorrect annotation is unknown to later members and sealed outside",
    "module M : { let x : Int; let y : Int } = { let x : Bool = true; let y = x } in (M.x : Bool)",
    Errors([
      "Bool: Expecting type Int but got inconsistent type Bool",
      "M.x: Expecting type Bool but got inconsistent type Int",
    ]),
  ),
  line(
    "a disputed member leaves its tuple sibling known",
    "module M : { let x : Int; let z : Int } = { let (x, z) = (true, 42); let y : Bool = x; let w : Bool = z } in M",
    Errors([
      "true: Expecting type Int but got inconsistent type Bool",
      "z: Expecting type Bool but got inconsistent type Int",
    ]),
  ),
];

/* If the result is checked against the same signature, enclosing it in
   a scope or joining it with another branch cannot add a second error
   at a use of the disputed member. */
let nested_disagreements = {
  let named = term =>
    term
    ++ ": Expecting type { type T = Int } but got inconsistent type { type T = Bool }";
  let bool = "Bool: Type member T is defined as Bool but its signature declares Int";
  let string = {|"s": Expecting type Int but got inconsistent type String|};
  let definition = (name, wrap) => [
    line(
      "a disputed type through " ++ name,
      "module M:{module I:{type T=Int};let y:I.T}={module I=("
      ++ wrap("{type T=Bool}", "{type T=Int}")
      ++ ");let y=true} in M.y",
      Errors([bool]),
    ),
    line(
      "a disputed value through " ++ name,
      "module M:{module I:{let x:Int};let y:String}={module I=("
      ++ wrap({|{let x="s"}|}, "{let x=1}")
      ++ ");let y=I.x} in M.y",
      Errors([string]),
    ),
  ];
  List.concat([
    definition("a let", (m, _) => "let _=0 in " ++ m),
    definition("a type", (m, _) => "type D=Int in " ++ m),
    definition("a module", (m, _) => "module J={} in " ++ m),
    definition("use", (m, _) => "use Int in " ++ m),
    definition("a theorem", (m, _) => "theorem h=true in " ++ m),
    definition("a sequence", (m, _) => "1; " ++ m),
    definition("a fixpoint", (m, _) => "fix self -> " ++ m),
    definition("both branches", (m, _) =>
      "if true then " ++ m ++ " else " ++ m
    ),
    definition("the first branch", (m, n) =>
      "if true then " ++ m ++ " else " ++ n
    ),
    definition("the second branch", (m, n) =>
      "if true then " ++ n ++ " else " ++ m
    ),
    definition("a case", (m, n) =>
      "case true | false => " ++ n ++ " | true => " ++ m ++ " end"
    ),
    [
      line(
        "a named definition keeps its type in the next item",
        {|module M:{module I:{type T=Int};let y:I.T}={module I=(module J={type T=Bool} in J);let y=true} in M.y|},
        Errors([named("J")]),
      ),
      line(
        "a call supplies a conflicting definition",
        {|module M:{module I:{type T=Int};let y:I.T}={module I=(let f = fun u -> {type T=Bool} in f(1));let y=true} in M.y|},
        Errors([named("f(1)")]),
      ),
      line(
        "a projection supplies a conflicting definition",
        {|module M:{module I:{type T=Int};let y:I.T}={module I=({module J={type T=Bool}}).J;let y=true} in M.y|},
        Errors([named("({ module J = { type T = Bool } }).J")]),
      ),
      line(
        "one branch supplies a name",
        {|module M:{module I:{type T=Int};let y:I.T}={module I=(module J={type T=Bool} in if true then J else {type T=Int});let y=true} in M.y|},
        Errors([named("J")]),
      ),
      line(
        "a name checked at the same written signature",
        {|module J={type T=Bool} in module M:{module I:{type T=Int};let y:I.T}={module I=(J:{type T=Int});let y=true} in M.y|},
        Errors([named("J")]),
      ),
      line(
        "neither definition fits after a name",
        {|module M:{module I:{type T=Int};let y:I.T}={module I=(module J={type T=Bool} in J);let y="s"} in M.y|},
        Errors([string, named("J")]),
      ),
      line(
        "only the declared type escapes after a name",
        {|module J={type T=Bool} in module M:{module I:{type T=Int}; let y:I.T}={module I=J;let y=true} in (M.y:Bool)|},
        Errors([
          named("J"),
          "M.y: Expecting type Bool but got inconsistent type M.I.T",
        ]),
      ),
      line(
        "a second member of the named module still has its type",
        {|module M:{module I:{type T=Int; let b:Bool}; let y:Int}={module I=(let j={type T=Bool;let b=true} in j);let y=I.b} in M.y|},
        Errors([
          "I.b: Expecting type Int but got inconsistent type Bool",
          "j: Expecting type { type T = Int; let b:Bool } but got inconsistent type { type T = Bool; let b:Bool }",
        ]),
      ),
      line(
        "both sides resolve their own siblings",
        {|module J={type T=Bool;type U=T} in module M:{module I:{type T=Int;type U=T};let y:I.U}={module I=J;let y=true} in M.y|},
        Errors([
          "J: Expecting type { type T = Int; type U = T } but got inconsistent type { type T = Bool; type U = T }",
        ]),
      ),
      line(
        "a labeled pair supplies a module by name",
        {|module J={type T=Bool} in module M:{let i:{type T=Int};let y:i.T}={let (a=i,b=_)=(let p=(b=1,a=J) in p);let y=true} in M.y|},
        Errors([
          "p: Expecting type (a={ type T = Int }, b=?) but got inconsistent type (b=Int, a={ type T = Bool })",
        ]),
      ),
      line(
        "an element of a named list",
        {|module J={type T=Bool} in module M:{let i:{type T=Int};let y:i.T}={let [i]=(let p=[J] in p);let y=true} in M.y|},
        Errors([
          "let [i] = (let p = [J] in p): Match is not exhaustive",
          "p: Expecting type [{ type T = Int }] but got inconsistent type [{ type T = Bool }]",
        ]),
      ),
      line(
        "a module in a payload disagrees on just one member",
        {|type B=+Box({type T=Bool;let z:Int}) in module M:{let i:{type T=Int;let z:Int};let y:i.T}={let Box(i)=Box({type T=Bool;let z=1});let y=true;let a:Bool=i.z} in M.y|},
        Errors([
          "i.z: Expecting type Bool but got inconsistent type Int",
          "i: Expecting type { type T = Int; let z:Int } but got inconsistent type { type T = Bool; let z:Int }",
        ]),
      ),
      line(
        "a dispute on a wider signature leaves its other members in scope",
        {|module J={type T=Bool;let z=1} in module M:{module I:{type T=Int};let y:I.T}={module I=(J:{type T=Bool;let z:Int}); let z:Bool=I.z; let y=true} in M.y|},
        Errors([
          "I.z: Expecting type Bool but got inconsistent type Int",
          "{ type T = Bool; let z:Int }: Expecting type { type T = Int } but got inconsistent type { type T = Bool; let z:Int }",
        ]),
      ),
      line(
        "a local definition leaves scope and is known only inside",
        {|module M:{module I:{type T=Int};let y:I.T}={module I=(type B=Bool in {type T=B});let y=true} in (M.y:Bool)|},
        Errors([
          "B: Type member T is defined as B but its signature declares Int",
          "M.y: Expecting type Bool but got inconsistent type M.I.T",
        ]),
      ),
      line(
        "neither reading fits after a local module leaves scope",
        {|module M:{module I:{type T=Int};let y:I.T}={module I=(module J={type B=Bool} in {type T=J.B});let y="s"} in M.y|},
        Errors([
          string,
          "J.B: Type member T is defined as J.B but its signature declares Int",
        ]),
      ),
      line(
        "a different dispute in each branch",
        {|module M:{module I:{type T=Int; type U=String}; let a:I.T; let b:I.U}={module I=(if true then {type T=Bool;type U=String} else {type T=Int;type U=Bool});let a=true;let b=true} in M|},
        Errors([
          bool,
          "Bool: Type member U is defined as Bool but its signature declares String",
        ]),
      ),
      line(
        "a third member agrees in both branches",
        {|module M:{module I:{let x:Int; let y:Bool;let z:Int};let a:String}={module I=(if true then {let x="s";let y=true;let z=1} else {let x=1;let y="s";let z=1});let a=I.x++I.y++I.z} in M|},
        Errors([
          {|"s": Expecting type Bool but got inconsistent type String|},
          string,
          "I.z: Expecting type String but got inconsistent type Int",
        ]),
      ),
      line(
        "a dispute in a list",
        {|module M:{let i:{type T=Int};let y:i.T}={let [i]=[{type T=Bool}];let y=true} in M|},
        Errors([
          bool,
          "let [i] = [{ type T = Bool }]: Match is not exhaustive",
        ]),
      ),
      line(
        "the same dispute in both components of a pair of branches",
        {|module M:{let i:{type T=Int};let y:i.T}={let (i,_)=(if true then ({type T=Bool},1) else ({type T=Bool},2));let y=true} in M|},
        Errors([bool]),
      ),
      line(
        "two branches returning nested modules, each disagreeing elsewhere",
        {|module M:{module I:{module J:{type T=Int; type U=String}}; let a:I.J.T; let b:I.J.U}={module I=(if true then {module J={type T=Bool;type U=String}} else {module J={type T=Int;type U=Bool}});let a=true;let b=true} in M|},
        Errors([
          bool,
          "Bool: Type member U is defined as Bool but its signature declares String",
        ]),
      ),
      line(
        "a branch returning a pair",
        {|module M:{let i:{type T=Int};let y:i.T}={let (i,_)=(if true then ({type T=Bool},1) else ({type T=Int},2));let y=true} in M|},
        Errors([bool]),
      ),
      line(
        "branches returning a nested module",
        {|module M:{module J:{module I:{type T=Int}};let y:J.I.T}={module J=(if true then {module I={type T=Bool}} else {module I={type T=Int}});let y=true} in M|},
        Errors([bool]),
      ),
    ],
  ]);
};

/* A type that the module defines otherwise than its signature is marked once, at
   its definition. The members after it may be of either type, and only one that
   is of neither is marked too. */
let type_members_that_differ = {
  let differs = (~at="Bool", ~name="T", expected) =>
    at
    ++ ": Type member "
    ++ name
    ++ " is defined as "
    ++ at
    ++ " but its signature declares "
    ++ expected;
  let m = (~signature="let y : T", def) =>
    "module M : { type T = Int; "
    ++ signature
    ++ " } =\n{ type T = Bool; "
    ++ def
    ++ " } in\nM";
  let pair = (~members="let a:A; let b:B", def) =>
    "let m : { type A=Int; type B=Bool; "
    ++ members
    ++ " } = "
    ++ "{ type A=Bool; type B=Int; "
    ++ def
    ++ " } in m";
  let wrong_a = differs(~name="A", "Int");
  let wrong_b = differs(~at="Int", ~name="B", "Bool");
  [
    (
      "a sibling can use the local definition at its own kind",
      {|module M : { type F = Int; let x : F } = { type F(a) = a; let x : F(Int) = 1 } in M.x|},
      Errors([
        "a: Type member F is defined as abs a -> a but its signature declares Int",
      ]),
    ),
    (
      "a sibling's annotation keeps the local meaning",
      {|let m : { type T = Int; let x : Bool } = { type T = Bool; let x : T = true } in m.x|},
      Errors([differs("Int")]),
    ),
    (
      "an error only at the value of neither type in a pattern",
      m(~signature="let a:T; let b:T", {|let (a,b)=(true,"s")|}),
      Errors([
        {|"s": Expecting type Int but got inconsistent type String|},
        differs("Int"),
      ]),
    ),
    (
      "members in nested patterns with permuted labels",
      m(
        ~signature="let a:T; let b:T",
        "let (x=(a,_), y=b)=(y=true, x=(1,0))",
      ),
      Errors([differs("Int")]),
    ),
    (
      "two names, each fitting a different reading",
      pair("let (a,b) = (true,true)"),
      Errors([wrong_a, wrong_b]),
    ),
    (
      "reordered labels and a nested pair",
      pair("let (p=(a,_), q=b) = (q=1, p=(2,0))"),
      Errors([wrong_a, wrong_b]),
    ),
    (
      "an error beside a name that fits",
      pair("let (a,b) = (true,\"x\")"),
      Errors([
        "\"x\": Expecting type Bool but got inconsistent type String",
        wrong_a,
        wrong_b,
      ]),
    ),
    (
      "the other name fits",
      pair("let (a,b) = (\"x\",1)"),
      Errors([
        "\"x\": Expecting type Int but got inconsistent type String",
        wrong_a,
        wrong_b,
      ]),
    ),
    (
      "a single member must fit as a whole",
      pair(~members="let a:(A,B)", "let a = (true,true)"),
      Errors([
        wrong_a,
        wrong_b,
        "true: Expecting type Int but got inconsistent type Bool",
      ]),
    ),
    (
      "a disputed definition reached through a second submodule",
      {|let m : { module A : { type T = Bool }; module B : { type U = A.T }; let x : B.U } = { module A = { type T = String }; let x = ""; module B = { type U = A.T } } in m|},
      Errors([differs(~at="String", "Bool")]),
    ),
    (
      "a value that fits neither reading through a second submodule",
      {|let m : { module A : { type T = Bool }; module B : { type U = A.T }; let x : B.U } = { module A = { type T = String }; let x = 1; module B = { type U = A.T } } in m|},
      Errors([
        "1: Expecting type Bool but got inconsistent type Int",
        differs(~at="String", "Bool"),
      ]),
    ),
    (
      "two names using the same disputed type",
      m(~signature="let a:T;let b:T", "let (a,b) = (true,1)"),
      Errors([differs("Int")]),
    ),
    (
      "a name in a constructor pattern",
      "type U = + A(Bool) in " ++ m("let A(y) = A(true)"),
      Errors([differs("Int")]),
    ),
    (
      "an independent error in a constructor pattern",
      "type U = + A(String) in " ++ m("let A(y) = A(\"s\")"),
      Errors([
        differs("Int"),
        "y: Expecting type Int but got inconsistent type String",
      ]),
    ),
    (
      "an annotation in a later item naming the disputed type",
      "module M : { type T = Int } = { type T = Bool; let y : T = 1 } in M",
      Errors([differs("Int")]),
    ),
    (
      "an annotation at a use of the type function",
      "module M : { type T(a) = Int } = { type T(a) = Bool; let y : T(Int) = 1 } in M",
      Errors([
        "Bool: Type member T is defined as abs a -> Bool but its signature declares abs a -> Int",
      ]),
    ),
    (
      "a constructor in an expression and in a pattern",
      {|module Shape={type T= + Circle(Int)+Dot} in case Shape.Circle(1) | Shape.Circle(n)=>n | Shape.Dot=>0 end|},
      Runs("1"),
    ),
    (
      "a qualified constructor in a binding",
      {|module Shape={type T= + Circle(Int)} in let Shape.Circle(n)=Shape.Circle(1) in n|},
      Runs("1"),
    ),
    (
      "a public sum carries its hidden sibling",
      {|module M:{type U; type T= + Box(U);let x:U}={type U=Int;type T= + Box(U);let x=1} in M.Box(1)|},
      Errors(["1: Expecting type M.U but got inconsistent type Int"]),
    ),
    (
      "a constructor left out of a written signature",
      {|module M:{type T= + A}={type T= + A; type U= + B} in M.B|},
      Errors(["B: Module has no member B; its members are A"]),
    ),
    (
      "a constructor pattern declared in the signature",
      {|module M : { type T = + B; let f : T -> Int } = { type T = Int; let f = fun B -> 1 } in M.f|},
      Errors([differs(~at="Int", "+ B")]),
    ),
    (
      "a constructor in a case on a parameter",
      {|module M : { type T = + B; let f : T -> Int } = { type T = Int; let f = fun x -> case x | B => 1 end } in M.f|},
      Errors([differs(~at="Int", "+ B")]),
    ),
    (
      "a constructor supplied by the signature",
      {|module M : { type T = + B; let x : T } = { type T = Int; let x = B } in M.x|},
      Errors([differs(~at="Int", "+ B")]),
    ),
    (
      "an unrelated constructor remains unbound",
      {|module M : { type T = + B; let f : T -> Int } = { type T = Int; let f = fun D -> 1 } in M.f|},
      Errors(["D: Constructor is not defined", differs(~at="Int", "+ B")]),
    ),
    (
      "a constructor carrying a value in a parameter pattern",
      {|module M : { type T = + B(Int); let f : T -> Int } = { type T = Int; let f = fun B(x) -> x } in M.f|},
      Errors([differs(~at="Int", "+ B(Int)")]),
    ),
    (
      "a different item with no expected sum",
      {|module M : { type T = + Blue; let x:T } = { type T = Int; let x=Blue; let y=Blue } in M.x|},
      Errors([
        "Blue: Constructor is not defined",
        differs(~at="Int", "+ Blue"),
      ]),
    ),
    (
      "a constructor of a type with parameters",
      {|module M:{type T(a)= + B(a);let x:T(Int)}={type T(a)=a;let x=B(1)} in M.x|},
      Errors([
        "a: Type member T is defined as abs a -> a but its signature declares abs a -> (+ B(a))",
      ]),
    ),
    (
      "the declared payload checked at the supplied type argument",
      {|module M:{type T(a)= + B(a);let x:T(Int)}={type T(a)=a;let x=B(true)} in M.x|},
      Errors([
        "a: Type member T is defined as abs a -> a but its signature declares abs a -> (+ B(a))",
        "true: Expecting type Int but got inconsistent type Bool",
      ]),
    ),
    (
      "the local constructor in both declarations",
      {|module M:{type T= + B(Bool);let x:T}={type T= + B(Int);let x=B(1)} in M.x|},
      Errors([differs(~at="+ B(Int)", "+ B(Bool)")]),
    ),
    (
      "a constructor supplied by a named submodule",
      {|module J={type T=Int} in module M:{module I:{type T= + B}; let x:I.T}={module I=J;let x=B} in M.x|},
      Errors([
        "J: Expecting type { type T = + B } but got inconsistent type { type T = Int }",
      ]),
    ),
    (
      "a constructor of a submodule returned by two branches",
      {|module M:{module I:{type T= + B}; let x:I.T}={module I=if true then {type T=Int} else {type T=Int};let x=B} in M.x|},
      Errors([differs(~at="Int", "+ B")]),
    ),
    (
      "the declared constructor at the member's own annotation",
      {|module M:{type T= + B; let x:T}={type T=Int;let x=B; let y:T=B} in M.x|},
      Errors([differs(~at="Int", "+ B")]),
    ),
    (
      "a value of the module's type",
      m("let y = true"),
      Errors([differs("Int")]),
    ),
    (
      "a value of the module's type used at the signature's type",
      m("let y = true; let z : Int = y"),
      Errors([differs("Int")]),
    ),
    (
      "a value of the signature's",
      m("let y = 1"),
      Errors([differs("Int")]),
    ),
    (
      "a value of neither",
      m("let y = \"s\""),
      Errors([
        "\"s\": Expecting type Int but got inconsistent type String",
        differs("Int"),
      ]),
    ),
    (
      "a value of neither, by its annotation",
      m("let y : String = \"s\""),
      Errors([
        differs("Int"),
        "String: Expecting type Int but got inconsistent type String",
      ]),
    ),
    (
      "a function of the module's type",
      m(~signature="let f : T -> T", "let f = fun x -> !x"),
      Errors([differs("Int")]),
    ),
    (
      "a value in a module of it",
      m(
        ~signature="module N : { let y : T; let z : T }",
        "module N = { let y = true; let z = false }",
      ),
      Errors([differs("Int")]),
    ),
    (
      "values of neither, in a module that differs too",
      m(
        ~signature=
          "let y : T; module N : { type U = Int; let z : U; let w : T }",
        "let y = \"s\"; module N = { type U = String; let z = 1.; let w = 2. }",
      ),
      Errors([
        "\"s\": Expecting type Int but got inconsistent type String",
        "1.0: Expecting type Int but got inconsistent type Float",
        "2.0: Expecting type Int but got inconsistent type Float",
        differs("Int"),
        differs(~at="String", ~name="U", "Int"),
      ]),
    ),
    (
      "a nested pair that fits neither once the outer type is known",
      {|let m : { type T = Int; module M : { type U = Bool; let y : (T, U); let z : Bool } } =
  { type T = String; module M = { type U = Float; let y = (true, 1.5); let (_, z) = y } } in m|},
      Errors([
        "1.5: Expecting type Bool but got inconsistent type Float",
        differs(~at="Float", ~name="U", "Bool"),
        differs(~at="String", "Int"),
        "true: Expecting type Int but got inconsistent type Bool",
      ]),
    ),
    (
      "another type by its name",
      m(~signature="type U = [T]; let y : U", "type U = [T]; let y = [true]"),
      Errors([differs("Int")]),
    ),
    /* By the module's `T`, `T(Int)` is no type, so there is nothing more to say
       about y. */
    (
      "a value of neither, where one takes an argument",
      "module M : { type T(a) = Bool; let y : T(Int) } =\n{ type T = Int; let y : T = 1 } in\nM",
      Errors([
        "Int: Type member T is defined as Int but its signature declares abs a -> Bool",
      ]),
    ),
    (
      "another type that is of neither",
      m(~signature="type U = [T]", "type U = String"),
      Errors([differs("Int"), differs(~at="String", ~name="U", "[Int]")]),
    ),
  ]
  |> List.map(~f=((name, program, expected)) =>
       line("a type member that differs, and " ++ name, program, expected)
     );
};

/* A module that is written out may have members that the signature does not
   list, wherever it is checked against one. */
let wide_literals =
  [
    (
      "an argument",
      "let greet = fun (m : { let x : Int }) -> m.x in\ngreet({ let x = 1; let y = 2 })",
      Runs("1"),
    ),
    (
      "a call where an inserted `typfun` goes around",
      "type S(a) = { let x : [a] } in\nlet f = fun n : Int -> { let x = []; let y = n } in\nlet m : S(a) = f(let z : [a] = [] in 0) in\nlet n = m@<Int> in n.x",
      Runs("[]"),
    ),
    (
      "an element of a list",
      "let l : [{ let x : Int }] = [{ let x = 1; let y = 2 }] in l",
      Runs("[{ let x = 1 }]"),
    ),
    (
      "an entry of a tuple",
      "let (a : { let x : Int }, b) = ({ let h = 1; let x = h }, 2) in (a, b)",
      Runs("({ let x = 1 }, 2)"),
    ),
    (
      "a branch",
      "let f = fun (b : Bool) -> ((if b then { let x = 1; let y = 2 } else { let z = 3; let x = 4 }) : { let x : Int }) in (f(true), f(false))",
      Runs("({ let x = 1 }, { let x = 4 })"),
    ),
    (
      "a function's result",
      "let f : Int -> { let x : Int } = fun n -> { let h = n + 1; let x = h } in f(1)",
      Runs("{ let x = 2 }"),
    ),
    (
      "a constructor's argument",
      "type Box = + Box({ let x : Int }) in let b : Box = Box({ let x = 1; let y = 2 }) in case b | Box(m) => m end",
      Runs("{ let x = 1 }"),
    ),
    (
      "a labeled entry",
      "let f = fun (t : (m={ let x : Int })) -> t.m in f((m={ let x = 1; let y = 2 }))",
      Runs("{ let x = 1 }"),
    ),
    (
      "in parentheses",
      "let a : { let x : Int } = (({ let h = 1; let x = h })) in a",
      Runs("{ let x = 1 }"),
    ),
    (
      "a use of a member left out",
      "let a : { let x : Int } = { let h = 1; let x = h } in a.h",
      Errors(["h: Module has no member h; its members are x"]),
    ),
    (
      "an error in a member left out",
      "let a : { let x : Int } = { let h = 1 + true; let x = 1 } in a.x",
      Errors(["true: Expecting type Int but got inconsistent type Bool"]),
    ),
    (
      "a member typed by a type left out",
      "let a : { let x : Int } = { type T = Int; let x : T = 1 } in a",
      Runs("{ let x = 1 }"),
    ),
    (
      "a member typed by a type of a module left out",
      "let a : { let x : Int } = { module I = { type T = Int }; let x : I.T = 1 } in a.x + 1",
      Runs("2"),
    ),
    (
      "a signature that names a type it does not list",
      "let a : { let x : T } = { type T = Int; let x : T = 1 } in 1",
      Errors(["T: Type variable T is not bound"]),
    ),
    (
      "two items of a name, the last is the member",
      "let a : { let x : Int } = { let x = true; let h = x; let x = 1 } in a",
      Runs("{ let x = 1 }"),
    ),
    (
      "two items of a name, the last has the wrong type",
      "let a : { let x : Int } = { let x = 1; let h = x; let x = true } in 1",
      Errors(["true: Expecting type Int but got inconsistent type Bool"]),
    ),
    (
      "a value and a type of one name",
      "module A : { let t : Int } = { type t = Bool; let t = 1 } in A",
      Runs("{ let t = 1 }"),
    ),
    (
      "a module in it",
      "module A : { module I : { let x : Int } } = { module I = { let h = 1; let x = h }; let y = 2 } in A",
      Runs("{ module I = { let x = 1 } }"),
    ),
  ]
  |> List.map(~f=((name, program, expected)) =>
       line("more members than listed, " ++ name, program, expected)
     );

/* Any other module may have more members only where the signature is written at
   it. */
let wide_modules = {
  let w = "let w = { type T = Int; let h = 1; let x : T = 2 } in ";
  let p = "module P = { module I = { let h = 1; let x = 2 }; let y = 3 } in ";
  let help = "; to leave out its other members, write the signature at the module, e.g. (m : S)";
  let wide = "{ type T = Int; let h:Int; let x:T }";
  let refused = (~found=wide, at) => [
    at
    ++ ": Expecting type { let x:Int } but got inconsistent type "
    ++ found
    ++ help,
  ];
  [
    /* Written */
    ("let", w ++ "let a : { let x : Int } = w in a", Runs("{ let x = 2 }")),
    (
      "let, by name",
      "type S = { let x : Int } in " ++ w ++ "let a : S = w in a",
      Runs("{ let x = 2 }"),
    ),
    (
      "module",
      w ++ "module A : { let x : Int } = w in A",
      Runs("{ let x = 2 }"),
    ),
    ("an ascription", w ++ "(w : { let x : Int }).x", Runs("2")),
    (
      "in parentheses",
      w ++ "let a : { let x : Int } = ((w)) in a",
      Runs("{ let x = 2 }"),
    ),
    (
      "the first keeps its own",
      w ++ "let a : { let x : Int } = w in (a, w.h, w.x)",
      Runs("({ let x = 2 }, 1, 2)"),
    ),
    (
      "a use of a member left out",
      w ++ "let a : { let x : Int } = w in a.h",
      Errors(["h: Module has no member h; its members are x"]),
    ),
    (
      "a use of a type left out",
      w ++ "let a : { let x : Int } = w in let y : a.T = 1 in y",
      Errors(["T: Module has no type member T"]),
    ),
    (
      "a path",
      p ++ "let a : { let x : Int } = P.I in a",
      Runs("{ let x = 2 }"),
    ),
    (
      "a call",
      "let f = fun n -> { let h = n; let x = n + 1 } in let a : { let x : Int } = f(1) in a",
      Runs("{ let x = 2 }"),
    ),
    (
      "a module of another written signature",
      w ++ "let a : { let x : Int } = (w : { let h : Int; let x : Int }) in a",
      Runs("{ let x = 2 }"),
    ),
    (
      "an item",
      w ++ "{ module A : { let x : Int } = w; let b : { let x : Int } = w }",
      Runs("{ module A = { let x = 2 }; let b = { let x = 2 } }"),
    ),
    (
      "an argument with it",
      w
      ++ "let f = fun (m : { let x : Int }) -> m.x in f((w : { let x : Int }))",
      Runs("2"),
    ),
    (
      "a function's result with it",
      w ++ "let f(n : Int) : { let x : Int } = w in f(1)",
      Runs("{ let x = 2 }"),
    ),
    (
      "the modules inside",
      p ++ "let a : { module I : { let x : Int } } = P in a",
      Runs("{ module I = { let x = 2 } }"),
    ),
    (
      "a variable inside a module that is written out",
      w ++ "module A : { module I : { let x : Int } } = { module I = w } in A",
      Runs("{ module I = { let x = 2 } }"),
    ),
    (
      "a module inside, with a wider signature",
      "module A : { module I : { let x : Int }; let y : Int } = { module I : { let h : Int; let x : Int } = { let g = 1; let h = g; let x = 2 }; let y = I.h } in A",
      Runs("{ module I = { let x = 2 }; let y = 1 }"),
    ),
    (
      "a use in the body of what a module inside leaves out",
      "module A : { module I : { let x : Int }; let y : Int } = { module I = { let h = 1; let x = 2 }; let y = I.h } in A",
      Errors(["h: Module has no member h; its members are x"]),
    ),
    (
      "a signature that names itself",
      "type S = { let x : Int; let next : S -> Int } in type W = { let x : Int; let h : Int; let next : S -> Int } in let f = fun w : W -> (w : S).x in f({ let x = 1; let h = 2; let next = fun s -> s.x })",
      Runs("1"),
    ),
    (
      "a member of the wrong type",
      "let w = { let h = 1; let x = true } in let a : { let x : Int } = w in 1",
      Errors([
        "w: Expecting type { let x:Int } but got inconsistent type { let h:Int; let x:Bool }",
      ]),
    ),
    (
      "a member that is missing",
      "let w = { let h = 1 } in let a : { let x : Int } = w in 1",
      Errors([
        "w: Expecting type { let x:Int } but got inconsistent type { let h:Int }",
      ]),
    ),
    /* A hole item may be any member. */
    (
      "a hole item in the module",
      "let m = { let h = 1; ?; let x = 2 } in let a : { let x : Int } = m in a.x",
      Runs("2"),
    ),
    (
      "a hole item in a module that is written out",
      "let a : { let x : Int; let y : Int } = { let h = 1; let x = 2; ? } in a",
      Runs("{ let x = 2; let y = ?:Int }"),
    ),
    (
      "a hole item with a missing member typed by an incomplete type member",
      "module M : { module N : { type T = Int; let y : T }; let z : ? } = { module N = { let h = 1; type T = ?; ? }; let z = N.y } in M.z",
      Runs("?:Int"),
    ),
    /* A second signature cannot assume that the first one's hole
       supplied y. Filling the module hole with z would make it fail. */
    (
      "a hole item in the module's signature",
      "let m : { let h : Int; let x : Int; ? } = { let h = 1; let x = 2; ? } in (m : { let x : Int; let y : Int })",
      Runs_around_a_hole(
        "{ let h = 1; let x = 2; ? }:{ let h:Int; let x:Int; ? }:{ let x:Int; let y:Int }",
      ),
    ),
    (
      "a hole item in the module's signature, at a let",
      "let m : { let h : Int; let x : Int; ? } = { let h = 1; let x = 2; ? } in let a : { let x : Int; let y : Int } = m in a",
      Runs_around_a_hole(
        "{ let h = 1; let x = 2; ? }:{ let h:Int; let x:Int; ? }:{ let x:Int; let y:Int }",
      ),
    ),
    (
      "a hole item in a nested module's signature",
      "let m : { module N : { let h : Int; let x : Int; ? } } = { module N = { let h = 1; let x = 2; ? } } in (m : { module N : { let x : Int; let y : Int } })",
      Runs_around_a_hole(
        "{ module N = { let h = 1; let x = 2; ? }:{ let h:Int; let x:Int; ? }:{ let x:Int; let y:Int } }",
      ),
    ),
    (
      "a name that is a hole",
      "let a : { let x : Int } = { let h = 1; let ? = 2 } in a.x",
      Runs("({ let h = 1; let ? = 2 }:{ let x:Int }).x"),
    ),
    (
      "a name that is a hole, and nothing left out",
      "let a : { let x : Int } = { let ? = 2 } in a.x",
      Runs("({ let ? = 2 }:{ let x:Int }).x"),
    ),
    (
      "a module bound in a tuple, beside an independent error",
      {|module A : { let i : { let x : Int }; let y : Int } = { let (i : { let h : Int; let x : Int }, y) = ({ let h = 1; let x = 2 }, 3); let bad : Bool = y } in A|},
      Errors(["y: Expecting type Bool but got inconsistent type Int"]),
    ),
    (
      "a tuple binder keeps its wider signature until the surrounding module is sealed",
      {|module A : { let i : { let x : Int }; let y : Int } =
{ let (i : { let h : Int; let x : Int }, n) = ({ let h = 1; let x = 2 }, 3); let y = i.h + n } in A|},
      Runs("{ let i = { let x = 2 }; let y = 4 }"),
    ),
    (
      "a module inside with a wider signature, in an argument",
      "let f = fun (a : { module I : { let x : Int }; let y : Int }) -> a in f({ module I : { let h : Int; let x : Int } = { let g = 1; let h = g; let x = 2 }; let y = I.h })",
      Runs("{ module I = { let x = 2 }; let y = 1 }"),
    ),
    (
      "a module inside with a wider signature, in an element of a list",
      "let l : [{ module I : { let x : Int } }] = [{ module I : { let h : Int; let x : Int } = { let h = 1; let x = 2 } }] in l",
      Runs("[{ module I = { let x = 2 } }]"),
    ),
    (
      "a variable inside at a wider signature, in an argument",
      w
      ++ "let f = fun (m : { module I : { let x : Int } }) -> m.I in f({ module I : { let h : Int; let x : Int } = w })",
      Runs("{ let x = 2 }"),
    ),
    (
      "a wider signature on the definition of a module inside an argument",
      {|type Wider = { let h : Int; let x : Int } in
let m = { let h = 1; let x = 2 } in
let f = fun (a : { module I : { let x : Int }; let y : Int }) -> a in
f({ module I = (m : Wider); let y = I.h })|},
      Runs("{ module I = { let x = 2 }; let y = 1 }"),
    ),
    (
      "a recursive signature inside, with a wider one written",
      "type S = { let x : Int; let self : S -> Int } in type W = { let x : Int; let h : Int; let self : S -> Int } in let w : W = { let h = 1; let x = 2; let self = fun s -> s.x } in module M : { module P : S } = { module P : W = w } in M",
      Runs(
        "{ module P = { let x = 2; let self = fun s:(rec S -> { let x:Int; let self:S -> Int }):(rec S -> { let x:Int; let self:S -> Int }) -> s.x:Int } }",
      ),
    ),
    /* A type member that stays keeps its name. */
    (
      "the name of a type member, beside a member left out",
      "module Outer : { module M : { type T = Bool; let x : ? } } = { module M = { type T = Bool; let h = 1; let x : T = true }; let y : Int = M.x } in Outer",
      Errors(["M.x: Expecting type Int but got inconsistent type M.T"]),
    ),
    (
      "the name of a type member that is defined by one left out",
      "module Outer : { module M : { type U = ?; let x : U } } = { module M = { type T = Bool; type U = T; let x : U = true }; let y : Int = M.x } in Outer",
      Errors(["M.x: Expecting type Int but got inconsistent type M.U"]),
    ),
    (
      "the name of a type member of a variable",
      "let m = { type T = Bool; let h = 1; let x : T = true } in module Outer : { module M : { type T = Bool; let x : ? } } = { module M = m; let y : Int = M.x } in Outer",
      Errors(["M.x: Expecting type Int but got inconsistent type M.T"]),
    ),
    (
      "a type that mentions one left out is written out as a whole",
      "module Outer : { module M : { type Box(a) = (a, a); let x : ? } } = { module M = { type H = Int; type Box(a) = (a, a); let x : Box(H) = (1, 2) }; let y : Bool = M.x } in Outer",
      Errors([
        "M.x: Expecting type Bool but got inconsistent type (Int, Int)",
      ]),
    ),
    (
      "a type of a module inside that leaves it out",
      "let m = { module P = { type H = Bool; let a : H = true }; let y : P.H = P.a } in module Outer : { module M : { module P : { let a : Bool }; let y : ? } } = { module M = m; let z : Int = M.y } in Outer",
      Errors(["M.y: Expecting type Int but got inconsistent type Bool"]),
    ),
    /* Not written */
    (
      "an argument",
      w ++ "let f = fun (m : { let x : Int }) -> m.x in f(w)",
      Errors(refused("w")),
    ),
    (
      "a path as an argument",
      p ++ "let f = fun (m : { let x : Int }) -> m.x in f(P.I)",
      Errors(refused(~found="{ let h:Int; let x:Int }", "P.I")),
    ),
    (
      "an element of a list",
      w ++ "let l : [{ let x : Int }] = [w] in 1",
      Errors(refused("w")),
    ),
    (
      "a branch",
      w ++ "let a : { let x : Int } = if true then w else { let x = 1 } in 1",
      Errors(refused("w")),
    ),
    (
      "a function's result",
      w ++ "let f : Int -> { let x : Int } = fun n -> w in 1",
      Errors(refused("w")),
    ),
    (
      "the body of a let",
      w ++ "let a : { let x : Int } = (let n = w in n) in 1",
      Errors(refused("n")),
    ),
    (
      "an entry of a tuple",
      w ++ "let (a : { let x : Int }, b) = (w, 1) in 1",
      Errors(refused("w")),
    ),
    (
      "a variable inside a module that is an argument",
      w
      ++ "let f = fun (m : { module I : { let x : Int } }) -> m.I.x in f({ module I = w })",
      Errors(refused("w")),
    ),
    (
      "a function of a module with fewer members",
      "let f = fun (m : { let x : Int }) -> m.x in let g : { let h : Int; let x : Int } -> Int = f in 1",
      Errors([
        "f: Expecting type { let h:Int; let x:Int } -> Int but got inconsistent type { let x:Int } -> Int",
      ]),
    ),
  ]
  |> List.map(~f=((name, program, expected)) =>
       line("a signature at a wider module, " ++ name, program, expected)
     );
};

/* A module with a hole in it, beside a member `$` that is left out, gives what it
   gives without that: the cast that leaves it out does not say that the module has
   no other members than those known, so what waits for the hole still waits. */
let beside_left_out =
  Alcotest.test_case("a hole beside a member that is left out", `Quick, () =>
    List.iter(
      [
        "let m = { module P = { let h = 1; let x = 2; ? }$ } in let a : { module P : ? } = m in (a.P : { let x : Int }).x",
        "let m = { module P = { let h = 1; let x = 2; ? }$ } in ((m : { module P : ? }).P : { let x : Int }).x",
        "let a : { module P : { let x : Int; ? } } = { module P = { let h = 1; let x = 2; ? }$ } in a.P.h",
        "let m = { module P = { let h = 1; let x = 2; ? }$ } in let a : { module P : { let x : Int; ? } } = m in a.P.h",
        "(fun (a : { module P : { let x : Int; ? } }) -> a.P.h)({ module P = { let h = 1; let x = 2; ? }$ })",
        "module M = { module P = { let h = 1; let x = 2; ? }$ } in module N : { module P : { let x : Int; ? } } = M in module K = N.P in K.h",
        "module M : { module J : { let x : Int; ? } } = { module I = { let h = 1; let x = 2; ? }$; module J = I } in module K = M in K.J.h",
        "let m = { let f = fun n : Int -> { let x = n; ? }$ } in let a : { let f : Int -> ? } = m in (a.f(1) : { let x : Int }).x",
        "let m = { let xs = [{ let x = 1; ? }]$ } in let a : { let xs : [?] } = m in case a.xs | [p] => (p : { let x : Int }).x | _ => 0 end",
        "let m = { let p = ({ let x = 1; ? }, 1)$ } in let a : { let p : (?, Int) } = m in let (q, _) = a.p in (q : { let x : Int }).x",
        "let a : { module Q : { let z : Int }; module P : { let x : Int; ? } } = { module Q = { let z = 1$ }; module P = { let h = 1; let x = 2; ? } } in a.P.h",
      ],
      ~f=program => {
        let value = beside =>
          value_of(
            Test_Statics_Prelude.parse_exp(
              String.substr_replace_all(program, ~pattern="$", ~with_=beside),
            ),
          );
        let without = value("");
        Alcotest.(
          check(bool, "waits: " ++ without, true, String.mem(without, '?'))
        );
        Alcotest.(check(string, program, without, value("; let k = 3")));
      },
    )
  );

/* Livelits of Matthew Hammer (#3443), as plain modules at the signature that a
   livelit has: each has helpers that this does not list. A command is only its
   answer, `Pure(x)`, and a use of a livelit is its `expand`. */
let livelits = {
  let prelude = {hz|type SpliceRef = + SpliceRef(String, ?) in
type Exp = + Quoted(?) in
type LivelitShape = + Inline(Int) + Block(Int, Int) + Tab(Int, Int) in
type UpdateCmd(a) = + Pure(a) in
type ViewCmd(a) = + Pure(a) in
module Attr = {
  type T = + Of(String, String) + Style([(String, String)]) + OnInput(String -> ?) + At((Int, Int) -> ?);
  let create : (String, String) -> T = Of;
  let type_ = fun s -> create("type", s);
  let min = fun s -> create("min", s);
  let max = fun s -> create("max", s);
  let value = fun s -> create("value", s);
  let width = fun s -> create("width", s);
  let height = fun s -> create("height", s);
  let style : [(String, String)] -> T = Style;
  let on_input : (String -> ?) -> T = OnInput;
  let on_mouse_down_at : ((Int, Int) -> ?) -> T = At;
  let on_mouse_move_at : ((Int, Int) -> ?) -> T = At;
  let on_mouse_up_at : ((Int, Int) -> ?) -> T = At
} in
module Html = {
  type T = + Text(String) + Node(String, [Attr.T], [T]);
  let text : String -> T = Text;
  let node : (String, [Attr.T], [T]) -> T = Node;
  let div : ([Attr.T], [T]) -> T = fun (attrs, children) -> node("div", attrs, children);
  let input : [Attr.T] -> T = fun attrs -> node("input", attrs, [])
} in
|hz};
  [
    (
      "a slider",
      {hz|let pct : {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure(50);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
              ("align-items", "center"),
              ("font-family", "var(--code-font)"),
              ("font-size", "0.8em")])],
      [
        Html.input([
          Attr.type_("range"), Attr.min("0"), Attr.max("100"),
          Attr.value(string_of_int(m)),
          Attr.on_input(fun s -> int_of_string(s))
        ]),
        Html.text(string_of_int(m) ++ "%")
      ]
    ));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(20)
} in
(let u_ = pct in case u_.expand | Functional(f_) => f_(25) | Macro(_) => (? : u_.Expansion) end) + (let u_ = pct in case u_.expand | Functional(f_) => f_(75) | Macro(_) => (? : u_.Expansion) end)|hz},
      "100",
    ),
    (
      "a function to a slider",
      {hz|let slider : (? -> {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))}) =
  fun (lo, hi) : (Int, Int) -> {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure((lo + hi) / 2);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
              ("align-items", "center"),
              ("font-family", "var(--code-font)"),
              ("font-size", "0.8em")])],
      [
        Html.text(string_of_int(lo)),
        Html.input([
          Attr.type_("range"),
          Attr.min(string_of_int(lo)), Attr.max(string_of_int(hi)),
          Attr.value(string_of_int(m)),
          Attr.on_input(fun s -> int_of_string(s))
        ]),
        Html.text(string_of_int(hi) ++ ": " ++ string_of_int(m))
      ]
    ));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(28)
} in
let percent = slider(0, 100) in
let die = slider(1, 6) in
(let u_ = percent in case u_.expand | Functional(f_) => f_(25) | Macro(_) => (? : u_.Expansion) end) + (let u_ = die in case u_.expand | Functional(f_) => f_(3) | Macro(_) => (? : u_.Expansion) end)|hz},
      "28",
    ),
    (
      "a mood",
      {hz|type Drag = + Idle + Held(Int, Int) in
type MoodIntensity = + Somewhat + Very in
type Mood = + Happy(MoodIntensity) + Sad(MoodIntensity) + Neutral in
type Params = Int in
let mood : {type Model = (Int, Drag); type Action = + Down(Int) + MoveTo(Int) + Up; type Expansion = Mood; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))} =
  {
  type Model = (Int, Drag);
  type Action = + Down(Int) + MoveTo(Int) + Up;
  type Expansion = Mood;
  let init = Pure((50, Idle));
  let clamp = fun n -> if n < 0 then 0 else if n > 100 then 100 else n;
  type Params = Int;
  let params_from_model = fun (v, _drag) : Model -> v;
  let init_from_params = fun (p, _old) : (Params, Model) -> (clamp(p), Idle);
  let update = fun (v, drag) : Model -> fun a : Action -> Pure(
    case a
    | Down(y) => (v, Held(v, y))
    | MoveTo(y) =>
      case drag
      | Idle => (v, drag)
      | Held(v0, y0) => (clamp(v0 + 2 * (y - y0)), drag)
      end
    | Up => (v, Idle)
    end);
  let mood = fun (v, _drag) : Model ->
    if v < 20 then Sad(Very)
    else if v < 40 then Sad(Somewhat)
    else if v < 60 then Neutral
    else if v < 80 then Happy(Somewhat)
    else Happy(Very);
  let mouth = fun v ->
    "M60 130 Q100 " ++ string_of_int(90 + 4 * v / 5) ++ " 140 130";
  let view = fun (v, _drag) : Model -> Pure(
    Html.div(
      [Attr.create("data-hint", "drag up/down"),
       Attr.style([("cursor", "ns-resize")])],
      [
        Html.node("svg",
          [Attr.create("viewBox", "0 0 200 200"),
           Attr.width("92"), Attr.height("92"),
           Attr.on_mouse_down_at(fun (_x, y) -> Down(y)),
           Attr.on_mouse_move_at(fun (_x, y) -> MoveTo(y)),
           Attr.on_mouse_up_at(fun _p -> Up)],
          [
            Html.node("circle",
              [Attr.create("cx", "100"), Attr.create("cy", "100"), Attr.create("r", "90"),
               Attr.create("fill", "gold"), Attr.create("stroke", "black")], []),
            Html.node("circle",
              [Attr.create("cx", "65"), Attr.create("cy", "80"), Attr.create("r", "10")], []),
            Html.node("circle",
              [Attr.create("cx", "135"), Attr.create("cy", "80"), Attr.create("r", "10")], []),
            Html.node("path",
              [Attr.create("d", mouth(v)), Attr.create("stroke", "black"),
               Attr.create("fill", "transparent"), Attr.create("stroke-width", "5")], [])
          ])
      ]
    ));
  let expand = Functional(fun m : Model -> mood(m));
  let shape = Tab(10, 4)
} in
let greeting = fun m : Mood ->
  case m
  | Happy(Very) => "What a day!"
  | Happy(Somewhat) => "Not bad at all."
  | Neutral => "Steady on."
  | Sad(Somewhat) => "Hang in there."
  | Sad(Very) => "Sorry it's rough."
  end in
greeting(let (mood) = (let u_ = mood in case u_.expand | Functional(f_) => f_(85, Idle) | Macro(_) => (? : u_.Expansion) end) in mood)|hz},
      "\"What a day!\"",
    ),
  ]
  |> List.map(~f=((name, program, value)) =>
       Alcotest.test_case("a livelit with helpers, " ++ name, `Quick, () =>
         Alcotest.(check(list(string)))(
           program,
           ["no error", value],
           show_outcome(gives(~expected=Runs(value), prelude ++ program)),
         )
       )
     );
};

/* The type of the member is known where the module is checked: the error is to
   say that an Int is expected, at `true`. */
let hidden_member =
  line(
    "a member of the wrong type, at a type that the signature hides",
    "module B : { type M; let y : M } = { type M = (Int, Int); let y = (true, 2) } in 1",
    Errors(["true: Expecting type Int but got inconsistent type Bool"]),
  );

/* A signature S, what is taken of a module of it, and modules given S. */
type at_signature = {
  signature: string,
  /* As an error shows it written out, where it shows it. */
  shown: string,
  takes: string,
  modules: list((string, string, outcome)),
};

let at_signatures = [
  {
    signature: "{ let x : Int }",
    shown: "{ let x:Int }",
    takes: ".x",
    modules: [
      (
        "a member of the wrong type",
        "{ let x = true }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a member bound again, at last with the wrong type",
        "{ let x = 1; let x = true }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a tuple pattern takes the signature field from an earlier binding",
        "{ let x = true; let (x, _) = (2, 3) }",
        Runs("2"),
      ),
      (
        "a missing member",
        "{ let z = 1 }",
        Errors([
          "{ let z = 1 }: Module is missing members required by its signature: x",
        ]),
      ),
      (
        "no member",
        "{}",
        Errors([
          "{}: Module is missing members required by its signature: x",
        ]),
      ),
      ("a member too many", "{ let x = 1; let y = 2 }", Runs("1")),
      (
        "a function too many, and a member of the wrong type",
        "{ let g(n) = n; let x = true }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a member ascribed with the wrong type",
        "{ let x : Bool = true }",
        Errors(["Bool: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a member too many in a branch",
        "(if true then { let x = 1 } else { let x = 2; let y = 3 })",
        Runs("1"),
      ),
      (
        "a type for a value",
        "{ type x = Int }",
        Errors([
          "{ type x = Int }: Module is missing members required by its signature: x",
        ]),
      ),
      (
        "a value for a module",
        "1",
        Errors(["1: Expecting type S but got inconsistent type Int"]),
      ),
      (
        "a value of the wrong type for a module",
        "true",
        Errors(["true: Expecting type S but got inconsistent type Bool"]),
      ),
    ],
  },
  {
    /* The error of a function is at its body. */

    signature: "{ let f : Int -> Int }",
    shown: "{ let f:Int -> Int }",
    takes: ".f(1)",
    modules: [
      ("right", "{ let f = fun m -> m + 1 }", Runs("2")),
      (
        "a function with a body of the wrong type",
        "{ let f = fun m -> \"x\" }",
        Errors([
          "\"x\": Expecting type Int but got inconsistent type String",
        ]),
      ),
      (
        "a function by its parameters, with a body of the wrong type",
        "{ let f(m) = \"x\" }",
        Errors([
          "\"x\": Expecting type Int but got inconsistent type String",
        ]),
      ),
    ],
  },
  {
    signature: "{ let x : Int; let y : Bool }",
    shown: "{ let x:Int; let y:Bool }",
    takes: ".x",
    modules: [
      ("right", "{ let x = 1; let y = true }", Runs("1")),
      ("in the other order", "{ let y = true; let x = 1 }", Runs("1")),
      (
        "in the other order, as a name is bound again",
        "{ let x = \"\"; let y = true; let x = 1 }",
        Runs("1"),
      ),
      (
        "in the other order, by one pattern",
        "{ let (y, x) = (true, 1) }",
        Runs("1"),
      ),
      (
        "a member of the wrong type, in the other order",
        "{ let y = true; let x = true }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a member of the wrong type, by one pattern",
        "{ let (y, x) = (1, 1) }",
        Errors(["1: Expecting type Bool but got inconsistent type Int"]),
      ),
      (
        "a member too many, in the other order",
        "{ let z = 2; let y = true; let x = 1 }",
        Runs("1"),
      ),
      (
        "a member too many for one that is missing",
        "{ let y = true; let z = 1 }",
        Errors([
          "{ let y = true; let z = 1 }: Module is missing members required by its signature: x",
        ]),
      ),
      (
        "a member of the wrong type",
        "{ let x = true; let y = true }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a missing member",
        "{ let x = 1 }",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        "a type for a value",
        "{ type x = Int; let y = true }",
        Errors([
          "{ type x = Int; let y = true }: Module is missing members required by its signature: x",
        ]),
      ),
      (
        "a value for a module",
        "1",
        Errors(["1: Expecting type S but got inconsistent type Int"]),
      ),
    ],
  },
  {
    signature: "{ let n : { let x : Int; let y : Bool }; let z : Int }",
    shown: "{ let n:{ let x:Int; let y:Bool }; let z:Int }",
    takes: ".n.x",
    modules: [
      (
        "right",
        "{ let n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
      (
        "in other orders",
        "{ let z = 2; let n = { let y = true; let x = 1 } }",
        Runs("1"),
      ),
      (
        "a member too many in it, and one beside it",
        "{ let w = 1; let z = 2; let n = { let x = 1; let v = 1; let y = true } }",
        Runs("1"),
      ),
      (
        "a member of the wrong type",
        "{ let n = { let x = true; let y = true }; let z = 2 }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a missing member",
        "{ let n = { let x = 1 }; let z = 2 }",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        "a value for a module",
        "{ let n = 1; let z = 2 }",
        Errors([
          "1: Expecting type { let x:Int; let y:Bool } but got inconsistent type Int",
        ]),
      ),
    ],
  },
  {
    signature: "{ module n : { let x : Int; let y : Bool }; let z : Int }",
    shown: "{ module n:{ let x:Int; let y:Bool }; let z:Int }",
    takes: ".n.x",
    modules: [
      (
        "right",
        "{ module n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
      (
        "in other orders",
        "{ let z = 2; module n = { let y = true; let x = 1 } }",
        Runs("1"),
      ),
      (
        "a member too many in it, and one beside it",
        "{ let w = 1; let z = 2; module n = { let x = 1; let v = 1; let y = true } }",
        Runs("1"),
      ),
      (
        "a member of the wrong type",
        "{ module n = { let x = true; let y = true }; let z = 2 }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        "a missing member",
        "{ module n = { let x = 1 }; let z = 2 }",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        "a value for a module",
        "{ module n = 1; let z = 2 }",
        Errors([
          "1: Expecting type { let x:Int; let y:Bool } but got inconsistent type Int",
        ]),
      ),
      (
        "a value of its name",
        "{ let n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
      (
        "a type of its name",
        "{ type n = Int; let z = 2 }",
        Errors([
          "{ type n = Int; let z = 2 }: Module is missing members required by its signature: n",
        ]),
      ),
      (
        "another module of its name before it",
        "{ module n = { let x = true }; module n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
    ],
  },
  {
    signature: "{ module n : { let x : Int; let y : Int } }",
    shown: "(n=(x=Int, y=Int))",
    takes: ".n.x",
    modules: [
      ("right", "{ module n = { let y = 2; let x = 1 } }", Runs("1")),
      (
        "the members of its module by themselves",
        "{ let x = 1; let y = 2 }",
        Errors([
          "{ let x = 1; let y = 2 }: Module is missing members required by its signature: n",
        ]),
      ),
      (
        "a member too many",
        "{ module n = { let x = 1; let z = 3; let y = 2 } }",
        Runs("1"),
      ),
      (
        "a module too many",
        "{ module o = { let x = 1 }; module n = { let x = 1; let y = 2 } }",
        Runs("1"),
      ),
    ],
  },
  {
    signature: "{ module n : { let x : Int } }",
    shown: "(n=(x=Int))",
    takes: ".n.x",
    modules: [
      ("right", "{ module n = { let x = 1 } }", Runs("1")),
      (
        "the member of its module by itself",
        "{ let x = 1 }",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: n",
        ]),
      ),
      (
        "a member too many",
        "{ module n = { let x = 1; let y = 2 } }",
        Runs("1"),
      ),
    ],
  },
  {
    /* A name twice: the error is in the signature, at the second. The first is
       what a module is checked at. */

    signature: "{ let x : Int; let x : Bool }",
    shown: "{ let x:Int; let x:Bool }",
    takes: ".x",
    modules: [
      (
        "a module",
        "{ let x = true }",
        Errors([
          "let x:Bool: Member x is declared more than once in this signature",
          "true: Expecting type Int but got inconsistent type Bool",
        ]),
      ),
    ],
  },
  {
    signature: "{ let x : Int; module x : { let a : Bool } }",
    shown: "{ let x:Int; module x:{ let a:Bool } }",
    takes: ".x",
    modules: [
      (
        "a module",
        "{ let x = true }",
        Errors([
          "module x:{ let a:Bool }: Member x is declared more than once in this signature",
          "true: Expecting type Int but got inconsistent type Bool",
        ]),
      ),
    ],
  },
  {
    signature: "{ module x : { let a : Bool }; let x : Int; let y : Int }",
    shown: "{ module x:{ let a:Bool }; let x:Int; let y:Int }",
    takes: ".y",
    modules: [
      (
        "a module",
        "{ let y = 1; let x = true }",
        Errors([
          "let x:Int: Member x is declared more than once in this signature",
          "true: Expecting type { let a:Bool } but got inconsistent type Bool",
        ]),
      ),
      (
        "nothing",
        "{}",
        Errors([
          "let x:Int: Member x is declared more than once in this signature",
          "{}: Module is missing members required by its signature: x, y",
        ]),
      ),
    ],
  },
  {
    signature: "{ module x : { let a : Int }; module x : { let a : Bool } }",
    shown: "{ module x:{ let a:Int }; module x:{ let a:Bool } }",
    takes: ".x.a",
    modules: [
      (
        "a module",
        "{ module x = { let a = true } }",
        Errors([
          "module x:{ let a:Bool }: Member x is declared more than once in this signature",
          "true: Expecting type Int but got inconsistent type Bool",
        ]),
      ),
      (
        "nothing",
        "{}",
        Errors([
          "module x:{ let a:Bool }: Member x is declared more than once in this signature",
          "{}: Module is missing members required by its signature: x",
        ]),
      ),
    ],
  },
  {
    signature: "{ type T = Int; let x : T; let y : T -> Bool }",
    shown: "{ type T = Int; let x:T; let y:T -> Bool }",
    takes: ".x",
    modules: [
      ("right", "{ type T = Int; let x = 1; let y(n) = n < 1 }", Runs("1")),
      (
        "in another order",
        "{ let y(n) = n < 1; type T = Int; let x = 1 }",
        Runs("1"),
      ),
      (
        "a member of the wrong type",
        "{ type T = Int; let x = true; let y(n) = n < 1 }",
        Errors(["true: Expecting type T but got inconsistent type Bool"]),
      ),
      (
        "a missing member",
        "{ type T = Int; let x = 1 }",
        Errors([
          "{ type T = Int; let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        "a value for a module",
        "1",
        Errors(["1: Expecting type S but got inconsistent type Int"]),
      ),
      (
        "another type for T",
        "{ type T = Bool; let x = 1; let y(n) = n < 1 }",
        Errors([
          "Bool: Type member T is defined as Bool but its signature declares Int",
        ]),
      ),
      (
        "a type function for T",
        "{ type T(a) = a; let x = 1; let y(n) = n < 1 }",
        Errors([
          "a: Type member T is defined as abs a -> a but its signature declares Int",
        ]),
      ),
      (
        "no T",
        "{ let x = 1; let y(n) = n < 1 }",
        Errors([
          "{ let x = 1; let y(n) = n < 1 }: Module is missing members required by its signature: T",
        ]),
      ),
    ],
  },
];

/* A module bound at a signature, in what [use] says of its name. */
let binders = [
  (
    "module M",
    (signature, m, use) =>
      "module M : " ++ signature ++ " = " ++ m ++ " in " ++ use("M"),
  ),
  (
    "let m",
    (signature, m, use) =>
      "let m : " ++ signature ++ " = " ++ m ++ " in " ++ use("m"),
  ),
  (
    "fun (m)",
    (signature, m, use) =>
      "(fun (m : " ++ signature ++ ") -> " ++ use("m") ++ ")(" ++ m ++ ")",
  ),
];

let ways =
  List.map(binders, ~f=((way, program)) =>
    (
      way,
      (signature, takes, m) => program(signature, m, name => name ++ takes),
    )
  );

let checked_at =
  List.concat_map(at_signatures, ~f=({ signature, shown, takes, modules }) =>
    List.concat_map(modules, ~f=((name, m, expected)) =>
      List.concat_map(
        ways,
        ~f=((way, program)) => {
          let name = way ++ " : " ++ signature ++ ", " ++ name;
          [
            line(
              name ++ ", by name",
              "type S = " ++ signature ++ " in " ++ program("S", takes, m),
              expected,
            ),
            line(
              name,
              program(signature, takes, m),
              switch (expected) {
              | Errors(errors) =>
                Errors(
                  List.map(
                    errors,
                    ~f=
                      String.substr_replace_all(
                        ~pattern="type S ",
                        ~with_="type " ++ shown ++ " ",
                      ),
                  ),
                )
              | Runs(_)
              | Unread(_)
              | Runs_around_a_hole(_) => expected
              },
            ),
          ];
        },
      )
    )
  );

let one_value =
  [
    ("module", "module M : S = { let x = 1 } in M.x"),
    ("let", "let m : S = { let x = 1 } in m.x"),
    ("argument", "(fun (m : S) -> m.x)({ let x = 1 })"),
  ]
  |> List.concat_map(~f=((name, program)) =>
       [
         line(
           "a module of one value, " ++ name ++ ", by name",
           "type S = { let x : Int } in " ++ program,
           Runs("1"),
         ),
         line(
           "a module of one value, " ++ name,
           String.substr_replace_all(
             program,
             ~pattern="S",
             ~with_="{ let x : Int }",
           ),
           Runs("1"),
         ),
       ]
     );

let module_for_a_value =
  [
    (
      "let",
      "let n : Int = { let x = 1; let y = true } in n",
      [
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type { let x:Int; let y:Bool }",
      ],
    ),
    (
      "module",
      "module M : Int = { let x = 1; let y = true } in M",
      [
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type { let x:Int; let y:Bool }",
      ],
    ),
    (
      "argument",
      "(fun (n : Int) -> n)({ let x = 1; let y = true })",
      [
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type { let x:Int; let y:Bool }",
      ],
    ),
    (
      "operand",
      "{ let x = 1; let y = true } + 1",
      [
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type { let x:Int; let y:Bool }",
      ],
    ),
    /* As with any value, the field label is inferred. The module
       must have the field's type, including all its required members. */
    (
      "for a labeled tuple",
      "let t : (m=Int) = { let n = 1 } in t",
      [
        "{ let n = 1 }: Expecting type Int but got inconsistent type { let n:Int }",
      ],
    ),
    (
      "for a labeled tuple of a module",
      "let t : (m={ let a : Int }) = { let b = 1 } in t",
      [
        "{ let b = 1 }: Module is missing members required by its signature: a",
      ],
    ),
    (
      "of another member",
      "let t : { let m : Int } = { let n = 1 } in t",
      [
        "{ let n = 1 }: Module is missing members required by its signature: m",
      ],
    ),
  ]
  |> List.map(~f=((name, program, errors)) =>
       line("a module for a value, " ++ name, program, Errors(errors))
     );

/* `_` names no module, declared or defined. */
let nameless_module =
  [
    ("declared", "type S = { module _ : Int } in ()"),
    ("defined", "module M = { module _ = { let x = 1 } } in ()"),
  ]
  |> List.map(~f=((name, program)) =>
       line(
         "a module without a name, " ++ name,
         program,
         Errors(["_: \"_\" isn't a valid token"]),
       )
     )
  |> List.append([
       line(
         "a number for a declared module's name",
         "type S = { module 3 : Int; let y : Int } in let m : S = { let y = 1 } in m.y",
         Unread(["Broken expression"]),
       ),
     ])
  |> List.append([
       line(
         "two names for a declared module",
         "type S = { module A B : {} } in 1",
         Unread(["Broken expression"]),
       ),
       line(
         "a type beside a declared module",
         "type B = Int in type S = { module A : Int B } in 1",
         Unread(["Parse failure"]),
       ),
       line(
         "a hole for a declared module's name",
         "type S = { module ? : Int } in ()",
         Runs("()"),
       ),
       line(
         "a signature comes back through an unnamed module",
         "type S = { module ? : S } in ()",
         Runs("()"),
       ),
     ]);

/* The inner type is held to the outer one, which is the member's. */
let two_types =
  List.map(["let x", "module x"], ~f=item =>
    line(
      "a signature's item with two types, " ++ item,
      "type S = { "
      ++ item
      ++ " : Bool : Int } in let m : S = { let x = true } in m.x",
      Errors([
        "Bool: Expecting type Int but got inconsistent type Bool",
        "true: Expecting type Int but got inconsistent type Bool",
      ]),
    )
  );

let name_is_in_its_ascription =
  Alcotest.test_case(
    "A declared module's name is in its ascription, as its type is",
    `Quick,
    () => {
      let infos =
        Test_Statics_Prelude.statics(
          read("type S = { module M : Int } in 1"),
        )
        |> Id.Map.data;
      let ancestors_at = term =>
        List.find_exn(infos, ~f=info =>
          String.equal(Haz3lcore.ErrorPrint.term_string_of(info), term)
        )
        |> Info.ancestors_of
        |> List.map(~f=Id.to_string);
      Alcotest.(check(list(string)))(
        "ancestors",
        ancestors_at("Int"),
        ancestors_at("M"),
      );
    },
  );

let two_wrong_members =
  line(
    "two members ascribed with the wrong type",
    "let m : { let x : Int; let y : Int } = { let x : Bool = true; let y : String = \"s\" } in m.x",
    Errors([
      "Bool: Expecting type Int but got inconsistent type Bool",
      "String: Expecting type Int but got inconsistent type String",
    ]),
  );

let missing_of_two_types =
  line(
    "a missing member, declared with two types",
    "let m : { let x : Int : Int; let y : Int } = { let y = 2 } in m.y",
    Errors([
      "{ let y = 2 }: Module is missing members required by its signature: x",
    ]),
  );

/* A signature and a module for it, drawn member by member: the module's is the
   right one or has a fault. */
type member =
  | Value(line, ty, fault)
  | Type(string, ty, fault)
  | Module(line, list(member), fault)
/* `let x` or `module X`, in the signature with its type or without. */
and line = {
  keyword: string,
  name: string,
  typed: bool,
}
and ty =
  | Unit
  | Int
  | Bool
  | List(ty)
  /* A type declared above, or one of a module above: `x0.T`. */
  | Named(string)
  /* `a -> a`, for every `a`; a `module`, which quantifies nothing, writes the
     `poly`. */
  | Implicit
and fault =
  | Right
  | Missing
  | Wrong_type
  | Wrong_kind
  /* Only in the module. */
  | Too_many;

let rec ty_text =
  fun
  | Unit => "()"
  | Int => "Int"
  | Bool => "Bool"
  | List(ty) => "[" ++ ty_text(ty) ++ "]"
  | Named(name) => name
  | Implicit => "a -> a";

/* With a space inside the braces the editor reads a hole. */
let braced = items =>
  switch (List.filter_opt(items)) {
  | [] => "{}"
  | items => "{ " ++ String.concat(~sep="; ", items) ++ " }"
  };

let rec signature_text = (members: list(member)): string => {
  let line = ({ keyword, name, typed }, ty) =>
    Some(keyword ++ " " ++ name ++ (typed ? " : " ++ ty : ""));
  braced(
    List.map(
      members,
      ~f=
        fun
        | Value(_, _, Too_many)
        | Module(_, _, Too_many) => None
        /* A `module` line quantifies nothing. */
        | Value({ keyword: "module", _ } as l, Implicit, _) =>
          line(l, "poly a -> " ++ ty_text(Implicit))
        | Value(l, ty, _) => line(l, ty_text(ty))
        | Type(name, ty, _) => Some("type " ++ name ++ " = " ++ ty_text(ty))
        | Module(l, members, _) => line(l, signature_text(members)),
    ),
  );
};

/* What a type of a signature is where [types] are those declared above it. */
let rec meant = (types, ty) =>
  switch (ty) {
  | Unit => Unit
  | Int => Int
  | Bool => Bool
  | List(ty) => List(meant(types, ty))
  | Named(name) => List.Assoc.find_exn(types, name, ~equal=String.equal)
  | Implicit => Implicit
  };

/* The types that a member declares for those after it: its own, or, if it is a
   module, the last of each name in it, by the path. */
let rec declares = (~read, types, member) =>
  switch (member) {
  | Value(_) => []
  | Type(name, ty, fault) => [(name, read(types, ty, fault))]
  | Module({ name: x, _ }, members, _) =>
    List.fold(
      members,
      ~init=([], types),
      ~f=((own, types), member) => {
        let declared = declares(~read, types, member);
        (declared @ own, declared @ types);
      },
    )
    |> fst
    |> List.map(~f=((name, ty)) => (x ++ "." ++ name, ty))
  };

/* The items in another order, drawn by the numbers: but the types and modules
   stay in theirs, as one may name a type of another. A module's values name
   none. */
let reorder = (order: list(int), items: list((member, 'a))): list('a) => {
  let is_type = ((member, _)) =>
    switch (member) {
    | Type(_)
    | Module(_) => true
    | Value(_) => false
    };
  let key = i => List.nth(order, i) |> Option.value(~default=i);
  let drawn =
    List.mapi(items, ~f=(i, item) => (key(i), item))
    |> List.stable_sort(~compare=((i, _), (j, _)) => Int.compare(i, j))
    |> List.map(~f=snd);
  List.folding_map(
    drawn, ~init=List.filter(items, ~f=is_type), ~f=(types, item) =>
    switch (types) {
    | [first, ...rest] when is_type(item) => (rest, snd(first))
    | _ => (types, snd(item))
    }
  );
};

let rec module_text = (~order=[], types, members: list(member)): string => {
  let rec value = (types, ty) =>
    switch (ty) {
    | Unit => "()"
    | Int => "1"
    | Bool => "true"
    | List(ty) => "[" ++ value(types, ty) ++ "]"
    | Named(name) =>
      value(types, List.Assoc.find_exn(types, name, ~equal=String.equal))
    | Implicit => "fun y -> y"
    };
  let item = ({ keyword, name, _ }, def) =>
    Some(keyword ++ " " ++ name ++ " = " ++ def);
  let (_, items) =
    List.fold_map(
      members,
      ~init=types,
      ~f=(types, member) => {
        let item =
          switch (member) {
          | Value(_, _, Missing)
          | Module(_, _, Missing)
          | Type(_, _, Missing) => None
          | Value({ name, _ }, _, Wrong_kind)
          | Module({ name, _ }, _, Wrong_kind) =>
            Some("type " ++ name ++ " = Int")
          | Value(l, _, Too_many) => item(l, "1")
          | Value(l, ty, Right) => item(l, value(types, ty))
          | Value(l, _, Wrong_type)
          | Module(l, _, Wrong_type) => item(l, "\"\"")
          | Module(l, members, Right | Too_many) =>
            item(l, module_text(~order, types, members))
          | Type(name, ty, Right | Too_many) =>
            Some("type " ++ name ++ " = " ++ ty_text(ty))
          | Type(name, _, Wrong_type) => Some("type " ++ name ++ " = String")
          | Type(name, _, Wrong_kind) => Some("type " ++ name ++ "(a) = a")
          };
        let read = (types, ty, _) => meant(types, ty);
        (declares(~read, types, member) @ types, item);
      },
    );
  let items = reorder(order, List.zip_exn(members, items));
  braced(items);
};

/* The names that a member declares types by for those after it. */
let type_names = (member: member): list(string) =>
  switch (member) {
  | Value(_) => []
  | Type(name, _, _) => [name]
  | Module({ name: x, _ }, members, _) =>
    List.filter_map(
      members,
      ~f=
        fun
        | Type(name, _, _) => Some(x ++ "." ++ name)
        | Value(_)
        /* Its types are used no deeper than this. */
        | Module(_) => None,
    )
  };

let (gen_members, gen_siblings) = {
  open QCheck.Gen;
  let fault =
    oneof_weighted([
      (6, return(Right)),
      (1, return(Missing)),
      (1, return(Wrong_type)),
      (1, return(Wrong_kind)),
      (1, return(Too_many)),
    ]);
  let ty = types =>
    oneof([
      oneof_list([Unit, Int, Bool, List(Int)]),
      List.is_empty(types)
        ? return(Int)
        : map2(
            (name, listed) => listed ? List(Named(name)) : Named(name),
            oneof_list(types),
            bool,
          ),
    ]);
  /* A module's name may be capitalized or not. */
  let line = (~depth, i) => {
    let+ (keyword, case) =
      oneof_list([
        ("let", Fn.id),
        ("module", Fn.id),
        ("module", String.uppercase),
      ])
    and+ typed = oneof_weighted([(4, return(true)), (1, return(false))]);
    {
      keyword,
      name: case(depth == 0 ? "y" : "x") ++ Int.to_string(i),
      typed,
    };
  };
  /* A type may be declared again: the names below then mean the last. The names
     of a module's members are not those around it, which its types may use. */
  let rec members = (~depth, ~types, ~i, n) =>
    n == 0
      ? return([])
      : {
        let* line = line(~depth, i);
        let* fault = fault;
        let* member =
          oneof_weighted([
            (
              3,
              map(
                ty => Value(line, ty, fault),
                oneof_weighted([(4, ty(types)), (1, return(Implicit))]),
              ),
            ),
            (
              2,
              map2(
                (name, ty) =>
                  Type(
                    name,
                    ty,
                    switch (fault) {
                    /* The signature's own types may name it. */
                    | Too_many => Right
                    | Right
                    | Missing
                    | Wrong_type
                    | Wrong_kind => fault
                    },
                  ),
                oneof_list(["T", "U"]),
                ty(types),
              ),
            ),
            (
              depth == 0 ? 0 : 2,
              map(
                members => Module(line, members, fault),
                int_range(1, 3) >>= members(~depth=depth - 1, ~types, ~i=0),
              ),
            ),
          ]);
        let types = type_names(member) @ types;
        let+ rest = members(~depth, ~types, ~i=i + 1, n - 1);
        [member, ...rest];
      };
  /* Choose the type once, so a second member of that type is common
     even for (). Either implementation can have a fault of its own. */
  let siblings = {
    let+ t = oneof([return(Unit), ty([])])
    and+ first = fault
    and+ second = fault;
    let value = (name, fault) =>
      Value(
        {
          keyword: "let",
          name,
          typed: true,
        },
        t,
        fault,
      );
    [value("a", first), value("b", second)];
  };
  let all =
    oneof_weighted([
      (9, int_range(1, 4) >>= members(~depth=1, ~types=[], ~i=0)),
      (1, siblings),
      /* Repeat the names in a fresh scope. Choose its type and faults
         independently, so looking up a member one level out can matter. */
      (
        1,
        {
          let+ outer = siblings
          and+ inner = siblings;
          /* module_lines compares upper-case X and Y names with
             their lower-case let bindings. This is the third outer item. */
          let nested = {
            keyword: "module",
            name: "X2",
            typed: true,
          };
          outer @ [Module(nested, inner, Right)];
        },
      ),
    ]);
  (all, siblings);
};

/* The value of a program, and its errors, each as its term and its kind: a
   message shows a signature by its name where it has one. Without [by_term], the
   kinds alone. */
let value_and_errors =
    (~by_term=true, ~quantifiers=false, program: string): list(string) => {
  let exp = read(program);
  let errors =
    Id.Map.fold(
      Test_Statics_Prelude.statics(exp),
      ~init=[],
      ~f=(~key as _, ~data as info: Info.t, acc) =>
      List.map(Info.marks_of(info), ~f=mark =>
        (
          by_term
            ? on_one_line(Haz3lcore.ErrorPrint.term_string_of(info)) ++ ": "
            : ""
        )
        ++ Mark.Variants.to_name(mark)
      )
      @ acc
    )
    |> List.sort(~compare=String.compare);
  [value_of(~quantifiers, exp), ...errors];
};

let rec declares_types_once = (members: list(member)): bool =>
  List.for_all(
    members,
    ~f=
      fun
      | Module(_, members, _) => declares_types_once(members)
      | Value(_)
      | Type(_) => true,
  )
  && !
       List.contains_dup(
         List.concat_map(
           members,
           ~f=
             fun
             | Type(name, _, _) => [name]
             | Value(_)
             | Module(_) => [],
         ),
         ~compare=String.compare,
       );

/* Whether the module is the signature's, and that declares each type once. */
let is_right = (members: list(member)): bool => {
  let rec has_no_fault = members =>
    List.for_all(
      members,
      ~f=
        fun
        | Value(_, _, fault)
        | Type(_, _, fault) => Poly.equal(fault, Right)
        | Module(_, members, fault) =>
          Poly.equal(fault, Right) && has_no_fault(members),
    );
  has_no_fault(members) && declares_types_once(members);
};

/* A module's name, or a value of it at a type of it, both through its path. */
let gen_use = (members: list(member)): QCheck.Gen.t(string => string) => {
  open QCheck.Gen;
  let types = List.concat_map(members, ~f=type_names);
  let values =
    List.concat_map(
      members,
      ~f=
        fun
        | Value({ name, _ }, _, _) => [name]
        | Type(_) => []
        | Module({ name: x, _ }, members, _) =>
          List.filter_map(
            members,
            ~f=
              fun
              | Value({ name, _ }, _, _) => Some(x ++ "." ++ name)
              | Type(_)
              | Module(_) => None,
          ),
    );
  List.is_empty(types) || List.is_empty(values)
    ? return(Fn.id)
    : oneof([
        return(Fn.id),
        map2(
          (ty, x, name) =>
            Printf.sprintf("(let z : %s.%s = %s.%s in z)", name, ty, name, x),
          oneof_list(types),
          oneof_list(values),
        ),
      ]);
};

/* A value [x] of the module [value] at the type [ty] of the module [at], in
   each place a type is checked. */
let used_at = (~signature, ~ty, ~x) => [
  (~at, ~value) => Printf.sprintf("(%s.%s : %s.%s)", value, x, at, ty),
  (~at, ~value) =>
    Printf.sprintf("(let z : %s.%s = %s.%s in z)", at, ty, value, x),
  (~at, ~value) =>
    Printf.sprintf("(fun (z : %s.%s) -> z)(%s.%s)", at, ty, value, x),
  (~at, ~value) =>
    Printf.sprintf(
      "(module Q : { let z : %s.%s } = { let z = %s.%s } in Q.z)",
      at,
      ty,
      value,
      x,
    ),
  (~at, ~value) =>
    Printf.sprintf(
      "(fun (q : %s) -> (q.%s : %s.%s))(%s)",
      signature,
      x,
      at,
      ty,
      value,
    ),
];

let gen_order: QCheck.Gen.t(list(int)) =
  QCheck.Gen.(list_size(return(4), int_range(0, 9)));

/* A type that names itself is recursive, and no module here is of one. */
let rec names_no_type_in_itself = (members: list(member)): bool =>
  List.for_all(members, ~f=member =>
    switch (member) {
    | Type(name, ty, _) =>
      let rec free = (
        fun
        | Unit
        | Int
        | Bool
        | Implicit => true
        | List(ty) => free(ty)
        | Named(other) => !String.equal(name, other)
      );
      free(ty);
    | Module(_, members, _) => names_no_type_in_itself(members)
    | Value(_) => true
    }
  );

/* By its name, by a name for that, by its path from a module, and as the
   signature of a member. The right module has no error. */
let named_signature =
  QuickAndSlow.law(
    ~quick=1,
    ~count=1000,
    ~parts=48,
    "A module checked at a signature and at a name for it is the same",
    QCheck.make(
      QCheck.Gen.(
        let* members = gen_members;
        let* use = gen_use(members);
        let* order = gen_order;
        let+ (binder, nested) = pair(oneof_list(binders), bool);
        ((members, order), use, binder, nested)
      ),
      ~print=(((members, order), use, (way, _), nested)) =>
      String.concat(
        ~sep="\n",
        [
          way ++ (nested ? ", nested" : ""),
          signature_text(members),
          module_text(~order, [], members),
          use("M"),
        ],
      )
    ),
    (((members, order), use, (_, program), nested)) => {
      QCheck.assume(names_no_type_in_itself(members));
      let signature = signature_text(members);
      let m = module_text(~order, [], members);
      let at = signature =>
        nested
          ? program(
              "{ module I : " ++ signature ++ " }",
              "{ module I = " ++ m ++ " }",
              name =>
              use(name ++ ".I")
            )
          : program(signature, m, use);
      let written = value_and_errors(at(signature));
      let name = "type S = " ++ signature ++ " in ";
      switch (value_and_errors(program(signature, m, Fn.id))) {
      | [_value, _, ..._] as found when is_right(members) =>
        QCheck.Test.fail_report(String.concat(~sep="\n", found))
      | _ => ()
      };
      List.for_all(
        [
          name ++ at("S"),
          name ++ "type R = S in " ++ at("R"),
          "module P = { type S = " ++ signature ++ " } in " ++ at("P.S"),
          name
          ++ "module P = { module Q = { type R = S } } in "
          ++ at("P.Q.R"),
        ],
        ~f=program => {
          let named = value_and_errors(program);
          List.equal(String.equal, written, named)
          || QCheck.Test.fail_report(
               String.concat(
                 ~sep="\n",
                 [program, "written out:"] @ written @ ["by name:"] @ named,
               ),
             );
        },
      );
    },
  );

let rec without_faults = (members: list(member)): list(member) =>
  List.map(
    members,
    ~f=
      fun
      | Value(x, ty, _) => Value(x, ty, Right)
      | Type(name, ty, _) => Type(name, ty, Right)
      | Module(l, members, _) => Module(l, without_faults(members), Right),
  );

/* A right module, and a value of it at a type of it: as often as not its own. */
type alias_route =
  | Direct
  | Projected
  | Together;
type second_names = {
  members: list(member),
  ty: string,
  x: string,
  bind: (string, string, string => string) => string,
  place: int,
  route: alias_route,
  binders: (string, string),
};
let second_names_for = members => {
  open QCheck.Gen;
  let+ members = map(without_faults, members)
  and+ own = bool
  and+ ty = int_range(0, 9)
  and+ x = int_range(0, 9)
  and+ (_, bind) = oneof_list(binders)
  and+ place = int_range(0, 4)
  and+ route = oneof_list([Direct, Projected, Together])
  and+ first = oneof_list(["module B", "let b"])
  and+ second = oneof_list(["module C", "let c"]);
  let members = [
    Type("S", List(Int), Right),
    Value(
      {
        keyword: "let",
        name: "s",
        typed: true,
      },
      Named("S"),
      Right,
    ),
    ...members,
  ];
  let nth = (xs, i) => List.nth_exn(xs, i mod List.length(xs));
  let values =
    List.filter_map(
      members,
      ~f=
        fun
        | Value({ name, _ }, _, _) => Some(name)
        | Type(_)
        | Module(_) => None,
    );
  {
    members,
    ty: own ? "S" : nth(List.concat_map(members, ~f=type_names), ty),
    x: own ? "s" : nth(values, x),
    bind,
    place,
    route,
    binders: (first, second),
  };
};

let gen_second_names = second_names_for(gen_members);

let with_alias = (binder, name, body) => {
  let alias = List.last_exn(String.split(binder, ~on=' '));
  binder ++ " = " ++ name ++ " in " ++ body(alias);
};

/* Two names may leave the original name's scope together. The module
   that carries them has no signature of its own. */
let with_names = (drawn: second_names, signature, body, use) => {
  let (first, _) = drawn.binders;
  switch (drawn.route) {
  | Together =>
    "module P = (module Local : "
    ++ signature
    ++ " = "
    ++ body
    ++ " in { module I = Local; module J = Local }) in "
    ++ with_alias(first, "P.J", use("P.I", _))
  | Direct
  | Projected =>
    drawn.bind(signature, body, name =>
      switch (drawn.route) {
      | Projected =>
        "module P = { module Inner = "
        ++ name
        ++ " } in "
        ++ with_alias(first, "P.Inner", use(name, _))
      | Direct
      | Together => with_alias(first, name, use(name, _))
      }
    )
  };
};

/* The module, a second name for it and a third for that; and in their scope the
   value by the [value]th name at the type by the [at]th. */
let by_names =
    (
      { members, ty, x, place, binders: (_, second), _ } as drawn,
      ~at: int,
      ~value: int,
    )
    : string => {
  let signature = signature_text(members);
  with_names(drawn, signature, module_text([], members), (name, b) =>
    with_alias(
      second,
      b,
      c => {
        let names = [name, b, c];
        List.nth_exn(
          used_at(~signature, ~ty, ~x),
          place,
          ~at=List.nth_exn(names, at),
          ~value=List.nth_exn(names, value),
        );
      },
    )
  );
};

/* What is said of the member [x], taken by the second name or by the first, where
   the second name is hidden. */
let type_shown =
    ({ members, x, binders: (second, _), _ } as drawn, ~by_second): outcome =>
  with_names(
    drawn, signature_text(members), module_text([], members), (name, bound) =>
    Printf.sprintf(
      "let r = %s.%s in %s = { let z = 1 } in (r : { let q : Int })",
      by_second ? bound : name,
      x,
      second,
    )
  )
  |> read
  |> outcome_of(~around_a_hole=false);

/* `module B = A` and `let b = A` make no new module, nor does a third name: a
   value by one name is of a type by another as it is by one name for both. That
   the types are known would do for this; that the name is one for `A`
   (Ctx.var_entry's known) shows where it is hidden, as its types go by `A`
   then. */
let second_names = {
  let cases = gen => QCheck.make(gen, ~print=by_names(~at=0, ~value=0));
  QuickAndSlow.law(
    ~slow_cases=cases(gen_second_names),
    ~quick=1,
    ~count=1000,
    ~parts=40,
    "A module by a second name is the same module",
    cases(second_names_for(gen_siblings)),
    drawn => {
      QCheck.assume(names_no_type_in_itself(drawn.members));
      QCheck.assume(declares_types_once(drawn.members));
      let by_first = type_shown(drawn, ~by_second=false);
      let by_second = type_shown(drawn, ~by_second=true);
      Alcotest.(check(list(string)))(
        "hidden, " ++ by_names(drawn, ~at=0, ~value=1),
        show_outcome(by_first),
        show_outcome(by_second),
      );
      let expected =
        value_and_errors(~by_term=false, by_names(drawn, ~at=0, ~value=0));
      List.for_all(
        QuickAndSlow.share(
          ~quick=2,
          ~key=by_names(drawn, ~at=0, ~value=0),
          List.cartesian_product([0, 1, 2], [0, 1, 2]),
        ),
        ~f=((at, value)) => {
          let program = by_names(drawn, ~at, ~value);
          let found = value_and_errors(~by_term=false, program);
          List.equal(String.equal, expected, found)
          || QCheck.Test.fail_report(
               String.concat(
                 ~sep="\n",
                 [program, "by one name:"]
                 @ expected
                 @ ["by two names:"]
                 @ found,
               ),
             );
        },
      );
    },
  );
};

/* Present a generated signature and its implementation in different
   orders and binding forms. */
let module_cases = members =>
  QCheck.make(
    QCheck.Gen.(pair(pair(members, gen_order), oneof_list(ways))),
    ~print=(((members, order), (_, program))) =>
    program(signature_text(members), "", module_text(~order, [], members))
  );

/* A name that a `let` can bind is said of a module as of a value, but for what a
   `let` line quantifies. */
let module_lines =
  QuickAndSlow.law(
    ~quick=3,
    ~count=1000,
    ~parts=10,
    "A `module` line is read as the `let` line of its name and type",
    module_cases(gen_members),
    (((members, order), (_, program))) => {
      let rec as_let = (members: list(member)): list(member) =>
        List.map(
          members,
          ~f=
            fun
            | Value(l, ty, fault) => Value(let_line(l), let_ty(ty), fault)
            | Module(l, members, fault) =>
              Module(let_line(l), as_let(members), fault)
            | Type(name, ty, fault) => Type(name, let_ty(ty), fault),
        )
      and let_line = l => {
        ...l,
        keyword: "let",
        name: String.lowercase(l.name),
      }
      /* A path starts at the name of a module. */
      and let_ty = ty =>
        switch (ty) {
        | List(ty) => List(let_ty(ty))
        | Named(path) => Named(in_lower_case(path))
        | Unit
        | Int
        | Bool
        | Implicit => ty
        }
      and in_lower_case = text =>
        text
        |> String.substr_replace_all(~pattern="X", ~with_="x")
        |> String.substr_replace_all(~pattern="Y", ~with_="y");
      /* A module line has to keep the typfun that a let line can
         infer from the header. Compare their full abstractions. */
      let read = members =>
        value_and_errors(
          ~quantifiers=true,
          program(
            signature_text(members),
            "",
            module_text(~order, [], members),
          ),
        );
      /* Values and terms show the names, and which `poly`s are written. */
      let as_let_shows = text =>
        text
        |> String.substr_replace_all(~pattern="module ", ~with_="let ")
        |> in_lower_case
        |> String.substr_replace_all(
             ~pattern="(poly a -> a -> a)",
             ~with_="a -> a",
           )
        |> String.substr_replace_all(
             ~pattern="poly a -> a -> a",
             ~with_="a -> a",
           );
      let expected = read(as_let(members)) |> List.map(~f=as_let_shows);
      let found =
        read(members)
        |> List.map(~f=as_let_shows)
        |> (
          fun
          | [] => []
          | [value, ...errors] => [
              value,
              ...List.sort(errors, ~compare=String.compare),
            ]
        );
      List.equal(String.equal, expected, found)
      || QCheck.Test.fail_report(
           String.concat(
             ~sep="\n",
             ["with let:"] @ expected @ ["with module:"] @ found,
           ),
         );
    },
  );

/* A generated type can have two readings. A signature never asks
   for String or a type function, but an earlier definition can give
   it that meaning in the module. Follow aliases, including paths such
   as B.U when B declares U = A.T. The nearest member comes first. */
type reading =
  | Declared
  | Unspecified
  | Text
  | Type_function;

let rec reading = (scope: list(member), ty: ty): reading =>
  switch (ty) {
  | Unit
  | Int
  | Bool
  | Implicit
  | List(_) => Declared
  | Named(path) => reading_at(scope, String.split(path, ~on='.'))
  }
and reading_at = (scope, path) =>
  switch (scope, path) {
  | ([], _)
  | (_, []) => Declared
  | ([Type(name, ty, fault), ...before], [t]) when String.equal(name, t) =>
    switch (reading(before, ty), fault) {
    | (Unspecified, _)
    | (_, Too_many) => Unspecified
    | (_, Wrong_type) => Text
    | (_, Wrong_kind) => Type_function
    | (meaning, Right | Missing) => meaning
    }
  | (
      [Module({ name, typed, _ }, members, fault), ...before],
      [m, ...[_, ..._] as rest],
    )
      when String.equal(name, m) =>
    if (!typed || Poly.equal(fault, Too_many)) {
      Unspecified;
    } else {
      /* A missing or non-module value supplies no definitions, but
         its signature can still refer to an earlier disputed type. */
      let members =
        Poly.equal(fault, Right) ? members : without_faults(members);
      reading_at(List.rev(members) @ before, rest);
    }
  | ([Value(_) | Type(_) | Module(_), ...before], _) =>
    reading_at(before, path)
  };

/* Whether [ty] is of a missing type by whose name the module has another one, further
   out: in `{ type T = [Int]; module X = { type U = T } }` a T that X lacks is [Int]
   for U. That is an error too where the signature says something else of U. */
let rec takes_another = (scope: list(member), ty: ty): bool =>
  switch (ty) {
  | Unit
  | Int
  | Bool
  | Implicit => false
  | List(ty) => takes_another(scope, ty)
  | Named(path) => takes_another_at(scope, String.split(path, ~on='.'))
  }
and takes_another_at = (scope, path) =>
  switch (scope, path) {
  | ([], _)
  | (_, []) => false
  | ([Type(name, ty, fault), ...before], [t]) when String.equal(name, t) =>
    switch (fault) {
    | Missing =>
      List.exists(
        before,
        ~f=
          fun
          | Type(name, _, _) => String.equal(name, t)
          | Value(_)
          | Module(_) => false,
      )
    | Right => takes_another(before, ty)
    | Too_many
    | Wrong_type
    | Wrong_kind => false
    }
  | (
      [Module({ name, _ }, members, _), ...before],
      [m, ...[_, ..._] as rest],
    )
      when String.equal(name, m) =>
    takes_another_at(List.rev(members) @ before, rest)
  | ([Value(_) | Type(_) | Module(_), ...before], _) =>
    takes_another_at(before, path)
  };

/* The original dispute must be marked. A dependent member may
   fit the local reading, or have to fit the declared one, e.g. when
   another field forces that reading of the whole submodule. Only
   these further mismatches are optional. */
type errors_of_faults = {
  certain: list(string),
  possible: list(string),
};
let errors_of_faults = (members: list(member)): errors_of_faults => {
  let is_missing =
    fun
    | Value(_, _, Missing | Wrong_kind)
    | Module(_, _, Missing | Wrong_kind)
    | Type(_, _, Missing) => true
    | Value(_)
    | Module(_)
    | Type(_) => false;
  let wrong = "\"\": ExpectationMismatch";
  let mismatch = (name, term) =>
    term ++ ": ModuleTypeMemberMismatch " ++ name;
  let none = {
    certain: [],
    possible: [],
  };
  let error = (~possible=false, mark) =>
    possible
      ? {
        ...none,
        possible: [mark],
      }
      : {
        ...none,
        certain: [mark],
      };
  let rec of_members = (~around, members) => {
    let (_, errors) =
      List.fold_map(
        members,
        ~init=around,
        ~f=(scope, member) => {
          let meaning = reading(scope);
          let errors =
            switch (member) {
            /* One that the signature does not list is left out, as is one of a
               wrong kind, a type of its name. */
            | Value(_, _, Too_many | Wrong_kind)
            | Module(_, _, Too_many | Wrong_kind) => none
            /* Nothing is asked of its type. */
            | Value({ typed: false, _ }, _, _)
            | Module({ typed: false, _ }, _, _) => none
            | Type(_, ty, Wrong_type | Wrong_kind)
            | Value(_, ty, Wrong_type)
                when Poly.equal(meaning(ty), Unspecified) => none
            | Type(name, ty, Wrong_type) =>
              error(
                ~possible=Poly.equal(meaning(ty), Text),
                mismatch(name, "String"),
              )
            | Type(name, ty, Wrong_kind) =>
              error(
                ~possible=Poly.equal(meaning(ty), Type_function),
                mismatch(name, "a"),
              )
            /* An unapplied type function cannot fill a slot for a type. */
            | Type(name, ty, Right)
                when Poly.equal(meaning(ty), Type_function) =>
              error(~possible=true, mismatch(name, ty_text(ty)))
            | Type(name, ty, Right) when takes_another(scope, ty) =>
              error(~possible=true, mismatch(name, ty_text(ty)))
            | Value(_, ty, Wrong_type) =>
              error(~possible=Poly.equal(meaning(ty), Text), wrong)
            | Module(_, _, Wrong_type) => error(wrong)
            | Module(_, members, Right) => of_members(~around=scope, members)
            | Value(_)
            | Module(_)
            | Type(_) => none
            };
          ([member, ...scope], errors);
        },
      );
    {
      certain:
        (
          List.exists(members, ~f=is_missing)
            ? ["module: ModuleMissingMembers"] : []
        )
        @ List.concat_map(errors, ~f=errors => errors.certain),
      possible: List.concat_map(errors, ~f=errors => errors.possible),
    };
  };
  of_members(~around=[], members);
};

/* Count faults against a signature on the definitions themselves,
   including a disagreement on a manifest type. Uses of a missing
   member can have further lookup or kind errors. */
let errors_by_term = (program: string): list(string) => {
  let seen = Hash_set.create((module Id));
  Id.Map.fold(
    Test_Statics_Prelude.statics(read(program)),
    ~init=[],
    ~f=(~key as _, ~data as info: Info.t, acc) => {
      let marks = Info.marks_of(info);
      let id = Info.id_of(info);
      if (List.is_empty(marks) || Hash_set.mem(seen, id)) {
        acc;
      } else {
        Hash_set.add(seen, id);
        let term = on_one_line(Haz3lcore.ErrorPrint.term_string_of(info));
        let term = String.is_prefix(term, ~prefix="{") ? "module" : term;
        List.filter_map(
          marks,
          ~f=
            fun
            | Mark.ModuleTypeMemberMismatch({ name, _ }) =>
              Some(term ++ ": ModuleTypeMemberMismatch " ++ name)
            | _ when Poly.equal(Info.sort_of(info), Typ) => None
            /* On the label in a type's path, `T` in `M.T`. */
            | Mark.ModuleTypeMemberNotFound(_) => None
            | mark => Some(term ++ ": " ++ Mark.Variants.to_name(mark)),
        )
        @ acc;
      };
    },
  );
};

let faults_are_errors =
  QuickAndSlow.law(
    ~quick=12,
    ~count=1000,
    ~parts=10,
    "Each fault of a module is one error, at the member, in any order",
    module_cases(gen_members),
    (((members, order), (_, program))) => {
      QCheck.assume(names_no_type_in_itself(members));
      /* A type declared twice is an error of the signature. */
      QCheck.assume(declares_types_once(members));
      let { certain, possible } = errors_of_faults(members);
      let found =
        errors_by_term(
          program(
            signature_text(members),
            "",
            module_text(~order, [], members),
          ),
        );
      let sorted = List.sort(~compare=String.compare);
      let found = sorted(found);
      /* Each dependent field can take the local or the declared
         reading independently, including inside a submodule. Check
         multiplicities, since two fields can report the same mark. */
      let rec includes = (marks, required) =>
        switch (marks, required) {
        | (_, []) => true
        | ([], _) => false
        | ([m, ...ms], [r, ...rs]) =>
          includes(ms, String.equal(m, r) ? rs : required)
        };
      includes(found, sorted(certain))
      && includes(sorted(certain @ possible), found)
      || QCheck.Test.fail_report(
           String.concat(
             ~sep="\n",
             ["expected:"]
             @ sorted(certain)
             @ ["or also:"]
             @ sorted(possible)
             @ ["found:"]
             @ found,
           ),
         );
    },
  );

let faults_apart =
  List.map(
    [
      (
        "What a module lacks does not change what is said of a member after it",
        "{ module X : { let y : Int }; let m; let v : [m.T] }",
        "{ let more = 1; module X = { let z = 1 }; let m = { type T = String }; let v = [1] }",
        ["module: ModuleMissingMembers"],
      ),
      (
        "A type that a module lacks can be another around it",
        "{ type T = [Int]; module X : { type T = Bool; type U = T } }",
        "{ type T = [Int]; module X = { type U = T } }",
        ["T: ModuleTypeMemberMismatch U", "module: ModuleMissingMembers"],
      ),
    ],
    ~f=((name, signature, body, expected)) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        let program =
          Printf.sprintf("(fun (m : %s) -> m)(%s)", signature, body);
        Alcotest.(check(list(string)))(
          program,
          expected,
          List.sort(errors_by_term(program), ~compare=String.compare),
        );
      },
    )
  );

/* A function that calls itself is analyzed more than once, at first for its type
   alone (only_type in Statics). */
let in_a_recursive_function =
  QuickAndSlow.law(
    ~quick=1,
    ~count=1000,
    ~parts=29,
    ~slow_cases=module_cases(gen_members),
    "A module in a recursive function has the type and errors it has alone",
    module_cases(gen_siblings),
    (((members, order), (_, program))) => {
      let alone =
        program(
          signature_text(members),
          "",
          module_text(~order, [], members),
        );
      let inside =
        "let k = fun n : Int -> if n < 1 then ("
        ++ alone
        ++ ") else k(n - 1) in k(1)";
      let type_and_errors = program => {
        let exp = read(program);
        let ty =
          Test_Statics_Prelude.(synthesized_type(statics(exp), exp))
          |> Option.value_map(~default="no type", ~f=Typ.pretty_print)
          |> on_one_line;
        [
          ty,
          ...List.sort(errors_by_term(program), ~compare=String.compare),
        ];
      };
      let expected = type_and_errors(alone);
      let found = type_and_errors(inside);
      List.equal(String.equal, expected, found)
      || QCheck.Test.fail_report(
           String.concat(
             ~sep="\n",
             ["alone:"] @ expected @ ["in a recursive function:"] @ found,
           ),
         );
    },
  );

/* A module's definition is checked once, whatever it is in: twice would double the
   work at each level. */
let work_at_levels = (name, ~innermost, level: (int, string) => string) =>
  Alcotest.test_case(
    "the work for nested " ++ name,
    `Quick,
    () => {
      let rec program = n => n == 0 ? innermost : level(n, program(n - 1));
      let work = levels => {
        let exp = read("let x = 1 in " ++ program(levels));
        let before = IdTagged.built^;
        let (map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let work = IdTagged.built^ - before;
        Alcotest.(check(int))(
          "errors",
          0,
          List.length(Test_Statics_Prelude.errors(map)),
        );
        work;
      };
      let (at_5, at_10) = (work(5), work(10));
      Alcotest.(check(bool))(
        Printf.sprintf("5 levels take %d, and 10 take %d", at_5, at_10),
        true,
        at_10 < 6 * at_5,
      );
    },
  );
/* Functions that call themselves, each in a member of a module in the one
   before. Such a function is analyzed more than once. */
let nested_in_modules = (name, module_) =>
  work_at_levels(
    "recursive functions in " ++ name, ~innermost="x", (level, inner) =>
    Printf.sprintf(
      "let f%d = fun x : Int -> let m : %s in m.v + f%d(x - 1) in f%d(1)",
      level,
      module_(inner),
      level,
      level,
    )
  );
let nested_definitions =
  List.map(
    [
      (
        "`module`s",
        (n, inner) =>
          Printf.sprintf("(module M%d = %s in M%d)", n, inner, n),
      ),
      (
        "`module`s with a signature",
        (n, inner) =>
          Printf.sprintf(
            "(module M%d : { let x : Int } = %s in M%d)",
            n,
            inner,
            n,
          ),
      ),
      (
        "`module`s and a module of their members",
        (n, inner) =>
          Printf.sprintf(
            "(module M%d = %s in { let x = M%d.x })",
            n,
            inner,
            n,
          ),
      ),
      (
        "`module`s among the items of a module",
        (n, inner) =>
          Printf.sprintf("{ module M%d = %s; let x = M%d.x }", n, inner, n),
      ),
      (
        "`module`s in a module's member",
        (n, inner) =>
          Printf.sprintf(
            "(module M%d = { let x = %s.x } in M%d)",
            n,
            inner,
            n,
          ),
      ),
      (
        "`let`s",
        (n, inner) => Printf.sprintf("(let m%d = %s in m%d)", n, inner, n),
      ),
      (
        "`let`s at `?`",
        (n, inner) =>
          Printf.sprintf(
            "(let m%d : { let x : ? } = (%s : ?) in m%d)",
            n,
            inner,
            n,
          ),
      ),
      (
        "modules in modules at `?`",
        (n, inner) =>
          Printf.sprintf("{ let m%d : ? = %s; let x = 1 }", n, inner),
      ),
    ],
    ~f=((name, level)) =>
    work_at_levels(name, ~innermost="{ let x = 1 }", level)
  );

let paired_entries = {
  let decl = "type T = (a = + X + Y(T..b), b = + Z(T..a))";
  let def = "let v : T..a = Y(Z(X))";
  List.concat_map(
    [
      (decl ++ " in " ++ def ++ " in ", "v"),
      ("module M = { " ++ decl ++ "; " ++ def ++ " } in ", "M.v"),
    ],
    ~f=((before, v)) => {
      let match_ = "case " ++ v ++ " | X => 0";
      [
        line(
          "mutually recursive entries in " ++ v,
          before ++ match_ ++ " | Y(Z(_)) => 1 end",
          Runs("1"),
        ),
        line(
          "coverage of both constructors of " ++ v,
          before ++ match_ ++ " end",
          Errors([match_ ++ " end: Match is not exhaustive"]),
        ),
      ];
    },
  );
};
let explicit_recursion = [
  line(
    "one module bound by fix",
    "type S = { let f : Int -> Int } in let m : S = fix (m : S) -> { let f = fun n -> if n < 1 then 0 else m.f(n - 1) } in m.f(3)",
    Runs("0"),
  ),
  line(
    "two modules bound by fix",
    "type A = { let f : Int -> Int } in type B = { let g : Int -> Int } in let (a : A, b : B) = fix (a : A, b : B) -> ({ let f = fun n -> if n < 1 then 0 else b.g(n - 1) }, { let g = fun n -> if n < 1 then 1 else a.f(n - 1) }) in (a.f(3), b.g(3))",
    Runs("(1, 0)"),
  ),
];
/* A submodule by its path, and a family at a type of a submodule. */
let paths_of_submodules = {
  let a = "module A : { module N : { type T; let x : T } } = { module N = { type T = Int; let x = 1 } } in ";
  let s = "{ type T = A.N.T; let x : T }";
  let r = "type R(t) = { type T = t; let back : [R(t)] } in module A : { module N : { type T; let back : [R(T)] } } = { module N = { type T = Int; let back = [] } } in ";
  let e = "type R(t) = { let x : t; let back : [R(t)] } in module A : { module E : { type T } } = { module E = { type T = Int } } in ";
  [
    line(
      "a submodule as an argument",
      a ++ "let f : " ++ s ++ " -> Int = fun _ -> 0 in f(A.N)",
      Runs("0"),
    ),
    line(
      "a submodule at an annotation",
      a ++ "let y : " ++ s ++ " = A.N in 1",
      Runs("1"),
    ),
    line(
      "a submodule as a module",
      a ++ "module B : " ++ s ++ " = A.N in 1",
      Runs("1"),
    ),
    line(
      "a submodule of a submodule at an annotation",
      "module A : { module K : { module N : { type T; let x : T } } } = { module K = { module N = { type T = Int; let x = 1 } } } in let y : { type T = A.K.N.T; let x : T } = A.K.N in 1",
      Runs("1"),
    ),
    line(
      "a submodule whose type is not known to be Int",
      a ++ "let f : { type T = Int; let x : T } -> Int = fun _ -> 0 in f(A.N)",
      Errors([
        "A.N: Expecting type { type T = Int; let x:T } but got inconsistent type { type T = A.N.T; let x:T }",
      ]),
    ),
    line(
      "a recursive signature and the same written out",
      e
      ++ "let f : (R(A.E.T) -> Int) -> { let x : A.E.T; let back : [R(A.E.T)] } -> Int = fun g -> g in 1",
      Runs("1"),
    ),
    line(
      "a recursive signature and the one of another type written out",
      e
      ++ "let f : (R(A.E.T) -> Int) -> { let x : Int; let back : [R(A.E.T)] } -> Int = fun g -> g in 1",
      Errors([
        "g: Expecting type { let x:Int; let back:[R(A.E.T)] } -> Int but got inconsistent type R(A.E.T) -> Int",
      ]),
    ),
    line(
      "a recursive signature expected of a submodule",
      r ++ "let f : { module N : R(A.N.T) } -> Int = fun _ -> 0 in f(A)",
      Runs("0"),
    ),
    line(
      "a recursive signature of another type expected of a submodule",
      r
      ++ "module Z : { type T } = { type T = Int } in let f : { module N : R(Z.T) } -> Int = fun _ -> 0 in f(A)",
      Errors([
        "A: Expecting type { module N:R(Z.T) } but got inconsistent type { module N:{ type T = A.N.T; let back:[R(T)] } }",
      ]),
    ),
  ];
};

let tests = (
  "Statics.ModuleDesign",
  design
  @ [
    Alcotest.test_case(
      "the recursive constructors of a module name it only in its scope (#2243)",
      `Quick,
      () => {
        let exp =
          read(
            {|module M={type List= + Nil+Cons(Int,List)} in let y=M.Cons(0,M.Nil) in y|},
          );
        let map = Test_Statics_Prelude.statics(exp);
        let ctx = Haz3lcore.ExpToSegment.result_context(exp, map);
        Alcotest.(check(string))(
          "in M's scope",
          "M.Cons(0, M.Nil)",
          value_of(~ctx, exp),
        );
        let result = value_of(exp);
        let client =
          "let xs : rec L -> + Nil + Cons(Int,L) = "
          ++ result
          ++ " in case xs | Cons(n,_) => n | Nil => 1 end";
        Alcotest.(check(list(string)))(
          client,
          ["no error", "0"],
          show_outcome(gives(~expected=Runs("0"), client)),
        );
      },
    ),
    Alcotest.test_case(
      "a cast checks the declared type of a twice annotated member",
      `Quick,
      () => {
        let cast = (first, second) =>
          value_of(
            read(
              "type S1 = + Other + A({ let x : "
              ++ first
              ++ " }) in type S2 = + Other + A({ let "
              ++ second
              ++ " }) in let v : ? = (Other : S1) in (v : S2)",
            ),
          );
        List.iter(
          ["x : Int : Bool", "(x : Int) : Bool"],
          ~f=decl => {
            let failed = cast("Int", decl);
            Alcotest.(check(bool))(
              failed,
              true,
              String.is_substring(failed, ~substring=":Bool"),
            );
            Alcotest.(check(string))(decl, "Other", cast("Bool", decl));
          },
        );
      },
    ),
  ]
  @ paired_entries
  @ explicit_recursion
  @ paths
  @ names_for_showing
  @ second_names_shown
  @ names_left_out
  @ second_names_left_out
  @ values_that_differ
  @ nested_disagreements
  @ type_members_that_differ
  @ wide_literals
  @ wide_modules
  @ livelits
  @ [hidden_member, beside_left_out]
  @ checked_at
  @ one_value
  @ module_for_a_value
  @ nameless_module
  @ [
    line(
      "a second module hides the first module’s types",
      "module Outer = { module M = { type T = Int }; module M = { let x = 1 } } in let y : Outer.M.T = 1 in y",
      Errors(["T: Module has no type member T"]),
    ),
    line(
      "a repeated name within a module pattern",
      {|let m = { let (x, x) = (1, "hi") } in m.x + 1|},
      Errors([
        "m.x: Expecting type Int but got inconsistent type String",
        "x: Duplicate variable",
      ]),
    ),
    line(
      "a repeated annotated binding exports the last type",
      "module M = { let (x: Int, x: Bool) = (1, true) } in M.x + 1",
      Errors([
        "M.x: Expecting type Int but got inconsistent type Bool",
        "x: Duplicate variable",
      ]),
    ),
    Alcotest.test_case(
      "both bindings are marked and the last value is exported",
      `Quick,
      () => {
        let program = "module M = { let (x: Int, x: Bool) = (1, true) } in M.x";
        Alcotest.(check(list(string)))(
          program,
          ["true", "x: DuplicateVar", "x: DuplicateVar"],
          value_and_errors(program),
        );
      },
    ),
    line(
      "a module at an unlabeled pair type",
      "let m : (Int, Bool) = { let x = 1 } in m",
      Errors([
        "{ let x = 1 }: Expecting type (Int, Bool) but got inconsistent type { let x:Int }",
      ]),
    ),
  ]
  @ paths_of_submodules
  @ two_types
  @ [name_is_in_its_ascription, two_wrong_members, missing_of_two_types]
  @ [
    nested_in_modules("a module with a type", inner =>
      "{ type T = Int; let v : T; let w : T } = { type T = Int; let v = "
      ++ inner
      ++ "; let w = 1 }"
    ),
    nested_in_modules("a module of a module, checked at a signature", inner =>
      "{ let v : Int; module N : { let v : Int } } = { module N = { let v = "
      ++ inner
      ++ " }; let v = N.v }"
    ),
  ]
  @ nested_definitions
  @ named_signature
  @ second_names
  @ module_lines
  @ faults_are_errors
  @ faults_apart
  @ in_a_recursive_function,
);
