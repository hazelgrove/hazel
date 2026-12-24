open Language;

/* Programs with modules and signatures, and what each gives. A signature is
   given both by its name and written out, and to a module in each of the ways
   there are: at `module M`, at `let m` and at a function's parameter. */

type outcome =
  /* No error, and the value. */
  | Runs(string)
  /* The errors, each once: the term, and what is said of it. */
  | Errors(list(string))
  /* A program that uses a form that is not in the language yet, so that it has
     a hole there and is read around it: no error, and the value. */
  | Runs_around_a_hole(string);

/* A line that is to give something else one day says what it gives now, and
   what changes it. */
type change =
  /* `type T` in a signature hides what T is, and a module may have more members
     than its signature. */
  | Hidden_types;

let change_name =
  fun
  | Hidden_types => "hidden types";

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

let value_of = (exp: Exp.t): string =>
  Test_Evaluator_Prelude.(evaluate(elaborate(exp)))
  |> Haz3lcore.ExpToSegment.exp_to_segment(
       ~settings={
         ...
           Haz3lcore.ExpToSegment.Settings.of_core(
             ~inline=true,
             CoreSettings.on,
           ),
         show_ascriptions: true,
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
      |> on_one_line
      |> without_tags,
    )
  | _ => Alcotest.fail("Not an error as printed: " ++ error)
  };

/* Many times faster than typing the program into an editor, which only a form
   that is not in the language needs. */
let read = (program: string): Exp.t =>
  MenhirParser.Interface.parse_program(program)
  |> MenhirParser.Conversion.Exp.of_menhir_ast
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());

let gives = (~around_a_hole: bool, program: string): outcome => {
  let exp =
    around_a_hole ? Test_Statics_Prelude.parse_exp(program) : read(program);
  let errors =
    Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(exp))
    |> List.map(~f=split_error);
  switch (errors) {
  | [] when around_a_hole => Runs_around_a_hole(value_of(exp))
  | [] => Runs(value_of(exp))
  | [_, ..._] =>
    Errors(
      List.map(errors, ~f=((term, said)) => term ++ ": " ++ said)
      |> List.dedup_and_sort(~compare=String.compare),
    )
  };
};

let show_outcome =
  fun
  | Runs(value)
  | Runs_around_a_hole(value) => ["no error", value]
  | Errors(errors) => errors;

let line = (~until: option(change)=?, name, program, expected: outcome) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let around_a_hole =
        switch (expected) {
        | Runs_around_a_hole(_) => true
        | Runs(_)
        | Errors(_) => false
        };
      Alcotest.(check(list(string)))(
        program
        ++ Option.value_map(until, ~default="", ~f=change =>
             "\n(to change with " ++ change_name(change) ++ ")"
           ),
        show_outcome(expected),
        show_outcome(gives(~around_a_hole, program)),
      );
    },
  );

/* `Counter` in a program, by its name and written out. */
let by_name = (~signature, program) =>
  "type Counter = " ++ signature ++ " in\n" ++ program;
let written_out = (~signature, program) =>
  String.substr_replace_all(program, ~pattern="Counter", ~with_=signature);

let hidden = "{ type T; let start : T; let next : T -> T; let read : T -> Int }";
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
let counter_value = "{ type T = Int; let start = 0; let next = fun n:((Int)):(Int) -> (n + 1):Int; let read = fun n:((Int)):(Int) -> n:Int }";
/* The same where the signature is a hole at `type T`. */
let counter_value_around_a_hole = "{ type T = ?; let start = 0; let next = fun n:(?) -> n + 1; let read = fun n:(?) -> n }";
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
    ~f=((name, program, value, value_around_a_hole)) =>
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
        ~until=Hidden_types,
        name ++ ", T hidden",
        by_name(~signature=hidden, program),
        Runs_around_a_hole(value_around_a_hole),
      ),
      line(
        ~until=Hidden_types,
        name ++ ", T hidden, written out",
        written_out(~signature=hidden, program),
        Runs_around_a_hole(value_around_a_hole),
      ),
    ]
  );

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
    ("the signature", a ++ "let x : Counter.T = A.start in\nx", Runs("0")),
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
      Errors(["x: Expecting type A.T but got inconsistent type A~.T"]),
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
      Errors(["B: Module or type B is not bound"]),
    ),
    (
      "a value that is no module",
      a ++ "let n = A.start in\nlet x : n.T = 1 in\nx",
      Errors(["n: n is a value of type A.T, not a module"]),
    ),
    (
      "a module's name for a type",
      a ++ "let x : A = A in\nx",
      Errors(["A: Type variable A is not bound"]),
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

let wide =
  [
    (
      "wide var",
      "let greet = fun (m : { let x : Int }) -> m.x in\nlet w = { let x = 1; let y = 2 } in\ngreet(w)",
      [
        "w: Expecting type { let x:Int } but got inconsistent type { let x:Int; let y:Int }",
      ],
    ),
    (
      "wide literal",
      "let greet = fun (m : { let x : Int }) -> m.x in\ngreet({ let x = 1; let y = 2 })",
      [
        "{ let x = 1; let y = 2 }: Module has members its signature does not declare: y",
      ],
    ),
    (
      "wide list",
      "let l : [{ let x : Int }] = [{ let x = 1; let y = 2 }] in l",
      [
        "{ let x = 1; let y = 2 }: Module has members its signature does not declare: y",
      ],
    ),
  ]
  |> List.map(~f=((name, program, errors)) =>
       line(~until=Hidden_types, name, program, Errors(errors))
     );

/* The type of the member is known where the module is checked: the error is to
   say that an Int is expected, at `true`. */
let hidden_member =
  line(
    ~until=Hidden_types,
    "a member of the wrong type, at a type that the signature hides",
    "module B : { type M; let y : M } = { type M = (Int, Int); let y = (true, 2) } in 1",
    Runs_around_a_hole("1"),
  );

/* A signature S, what is taken of a module of it, and modules given S. */
type at_signature = {
  signature: string,
  /* As an error shows it written out, where it shows it. */
  shown: string,
  takes: string,
  modules: list((option(change), string, string, outcome)),
};

let at_signatures = [
  {
    signature: "{ let x : Int }",
    shown: "{ let x:Int }",
    takes: ".x",
    modules: [
      (
        None,
        "a member of the wrong type",
        "{ let x = true }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        None,
        "a missing member",
        "{ let z = 1 }",
        Errors([
          "{ let z = 1 }: Module is missing members required by its signature: x; Module has members its signature does not declare: z",
        ]),
      ),
      (
        None,
        "no member",
        "{}",
        Errors([
          "{}: Module is missing members required by its signature: x",
        ]),
      ),
      (
        None,
        "a type for a value",
        "{ type x = Int }",
        Errors([
          "{ type x = Int }: Module is missing members required by its signature: x; Module has members its signature does not declare: x",
        ]),
      ),
      (
        None,
        "a value for a module",
        "1",
        Errors(["1: Expecting type S but got inconsistent type Int"]),
      ),
      (
        None,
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
      (None, "right", "{ let f = fun m -> m + 1 }", Runs("2")),
      (
        None,
        "a function with a body of the wrong type",
        "{ let f = fun m -> \"x\" }",
        Errors([
          "\"x\": Expecting type Int but got inconsistent type String",
        ]),
      ),
      (
        None,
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
      (None, "right", "{ let x = 1; let y = true }", Runs("1")),
      (
        None,
        "a member of the wrong type",
        "{ let x = true; let y = true }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        None,
        "a missing member",
        "{ let x = 1 }",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        None,
        "a type for a value",
        "{ type x = Int; let y = true }",
        Errors([
          "{ type x = Int; let y = true }: Module is missing members required by its signature: x; Module has members its signature does not declare: x",
        ]),
      ),
      (
        None,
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
        None,
        "right",
        "{ let n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
      (
        None,
        "a member of the wrong type",
        "{ let n = { let x = true; let y = true }; let z = 2 }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        None,
        "a missing member",
        "{ let n = { let x = 1 }; let z = 2 }",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        None,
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
        None,
        "right",
        "{ module n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
      (
        None,
        "a member of the wrong type",
        "{ module n = { let x = true; let y = true }; let z = 2 }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        None,
        "a missing member",
        "{ module n = { let x = 1 }; let z = 2 }",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        None,
        "a value for a module",
        "{ module n = 1; let z = 2 }",
        Errors([
          "1: Expecting type { let x:Int; let y:Bool } but got inconsistent type Int",
        ]),
      ),
      (
        None,
        "a value of its name",
        "{ let n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
      (
        None,
        "a type of its name",
        "{ type n = Int; let z = 2 }",
        Errors([
          "{ type n = Int; let z = 2 }: Module is missing members required by its signature: n; Module has members its signature does not declare: n",
        ]),
      ),
      (
        None,
        "another module of its name before it",
        "{ module n = { let x = true }; module n = { let x = 1; let y = true }; let z = 2 }",
        Runs("1"),
      ),
    ],
  },
  {
    signature: "{ type T = Int; let x : T; let y : T -> Bool }",
    shown: "{ type T = Int; let x:T; let y:T -> Bool }",
    takes: ".x",
    modules: [
      (
        None,
        "right",
        "{ type T = Int; let x = 1; let y(n) = n < 1 }",
        Runs("1"),
      ),
      (
        None,
        "a member of the wrong type",
        "{ type T = Int; let x = true; let y(n) = n < 1 }",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      (
        None,
        "a missing member",
        "{ type T = Int; let x = 1 }",
        Errors([
          "{ type T = Int; let x = 1 }: Module is missing members required by its signature: y",
        ]),
      ),
      (
        None,
        "a value for a module",
        "1",
        Errors(["1: Expecting type S but got inconsistent type Int"]),
      ),
      (
        None,
        "another type for T",
        "{ type T = Bool; let x = 1; let y(n) = n < 1 }",
        Errors([
          "Bool: Type member T is defined as Bool but its signature declares Int",
        ]),
      ),
      (
        None,
        "a type function for T",
        "{ type T(a) = a; let x = 1; let y(n) = n < 1 }",
        Errors([
          "a: Type member T is defined as a but its signature declares Int",
        ]),
      ),
      (
        None,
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
    List.concat_map(modules, ~f=((until, name, m, expected)) =>
      List.concat_map(
        ways,
        ~f=((way, program)) => {
          let name = way ++ " : " ++ signature ++ ", " ++ name;
          [
            line(
              ~until?,
              name ++ ", by name",
              "type S = " ++ signature ++ " in " ++ program("S", takes, m),
              expected,
            ),
            line(
              ~until?,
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
  ]
  |> List.map(~f=((name, program, errors)) =>
       line("a module for a value, " ++ name, program, Errors(errors))
     );

/* A signature and a module for it, drawn member by member: the module's is the
   right one or has a fault. */
type member =
  | Value(string, ty, fault)
  | Type(string, ty, fault)
  /* After `let` or `module`. */
  | Module(string, string, list(member), fault)
and ty =
  | Int
  | Bool
  | List(ty)
  /* A type declared above, or one of a module above: `x0.T`. */
  | Named(string)
and fault =
  | Right
  | Missing
  | Wrong_type
  | Wrong_kind;

let rec ty_text =
  fun
  | Int => "Int"
  | Bool => "Bool"
  | List(ty) => "[" ++ ty_text(ty) ++ "]"
  | Named(name) => name;

let rec signature_text = (members: list(member)): string =>
  "{ "
  ++ String.concat(
       ~sep="; ",
       List.map(
         members,
         ~f=
           fun
           | Value(x, ty, _) => "let " ++ x ++ " : " ++ ty_text(ty)
           | Type(name, ty, _) => "type " ++ name ++ " = " ++ ty_text(ty)
           | Module(keyword, x, members, _) =>
             keyword ++ " " ++ x ++ " : " ++ signature_text(members),
       ),
     )
  ++ " }";

/* What a type of a signature is where [types] are those declared above it. */
let rec meant = (types, ty) =>
  switch (ty) {
  | Int => Int
  | Bool => Bool
  | List(ty) => List(meant(types, ty))
  | Named(name) => List.Assoc.find_exn(types, name, ~equal=String.equal)
  };

/* The types that a member declares for those after it: its own, or, if it is a
   module, the last of each name in it, by the path. */
let rec declares = (types, member) =>
  switch (member) {
  | Value(_) => []
  | Type(name, ty, _) => [(name, meant(types, ty))]
  | Module(_, x, members, _) =>
    List.fold(
      members,
      ~init=([], types),
      ~f=((own, types), member) => {
        let declared = declares(types, member);
        (declared @ own, declared @ types);
      },
    )
    |> fst
    |> List.map(~f=((name, ty)) => (x ++ "." ++ name, ty))
  };

let rec module_text = (types, members: list(member)): string => {
  let rec value = (types, ty) =>
    switch (ty) {
    | Int => "1"
    | Bool => "true"
    | List(ty) => "[" ++ value(types, ty) ++ "]"
    | Named(name) =>
      value(types, List.Assoc.find_exn(types, name, ~equal=String.equal))
    };
  let (_, items) =
    List.fold_map(
      members,
      ~init=types,
      ~f=(types, member) => {
        let item =
          switch (member) {
          | Value(_, _, Missing)
          | Module(_, _, _, Missing)
          | Type(_, _, Missing) => None
          | Value(x, _, Wrong_kind)
          | Module(_, x, _, Wrong_kind) => Some("type " ++ x ++ " = Int")
          | Value(x, ty, Right) =>
            Some("let " ++ x ++ " = " ++ value(types, ty))
          | Value(x, _, Wrong_type)
          | Module(_, x, _, Wrong_type) => Some("let " ++ x ++ " = \"\"")
          | Module(keyword, x, members, Right) =>
            Some(keyword ++ " " ++ x ++ " = " ++ module_text(types, members))
          | Type(name, ty, Right) =>
            Some("type " ++ name ++ " = " ++ ty_text(ty))
          | Type(name, _, Wrong_type) => Some("type " ++ name ++ " = String")
          | Type(name, _, Wrong_kind) => Some("type " ++ name ++ "(a) = a")
          };
        (declares(types, member) @ types, item);
      },
    );
  "{ " ++ String.concat(~sep="; ", List.filter_opt(items)) ++ " }";
};

/* The names that a member declares types by for those after it. */
let type_names = (member: member): list(string) =>
  switch (member) {
  | Value(_) => []
  | Type(name, _, _) => [name]
  | Module(_, x, members, _) =>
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

let gen_members: QCheck.Gen.t(list(member)) = {
  open QCheck.Gen;
  let fault =
    oneof_weighted([
      (6, return(Right)),
      (1, return(Missing)),
      (1, return(Wrong_type)),
      (1, return(Wrong_kind)),
    ]);
  let ty = types =>
    oneof([
      oneof_list([Int, Bool, List(Int)]),
      List.is_empty(types)
        ? return(Int)
        : map2(
            (name, listed) => listed ? List(Named(name)) : Named(name),
            oneof_list(types),
            bool,
          ),
    ]);
  /* A type may be declared again: the names below then mean the last. The names
     of a module's members are not those around it, which its types may use. */
  let rec members = (~depth, ~types, ~i, n) =>
    n == 0
      ? return([])
      : {
        let x = (depth == 0 ? "y" : "x") ++ Int.to_string(i);
        let* fault = fault;
        let* member =
          oneof_weighted([
            (3, map(ty => Value(x, ty, fault), ty(types))),
            (
              2,
              map2(
                (name, ty) => Type(name, ty, fault),
                oneof_list(["T", "U"]),
                ty(types),
              ),
            ),
            (
              depth == 0 ? 0 : 2,
              map2(
                (keyword, members) => Module(keyword, x, members, fault),
                oneof_list(["let", "module"]),
                int_range(1, 3) >>= members(~depth=depth - 1, ~types, ~i=0),
              ),
            ),
          ]);
        let types = type_names(member) @ types;
        let+ rest = members(~depth, ~types, ~i=i + 1, n - 1);
        [member, ...rest];
      };
  int_range(1, 4) >>= members(~depth=1, ~types=[], ~i=0);
};

/* The value of a program, and its errors, each as its term and its kind: a
   message shows a signature by its name where it has one. */
let value_and_errors = (program: string): list(string) => {
  let exp = read(program);
  let errors =
    Id.Map.fold(
      Test_Statics_Prelude.statics(exp),
      ~init=[],
      ~f=(~key as _, ~data as info: Info.t, acc) =>
      List.map(Info.marks_of(info), ~f=mark =>
        on_one_line(Haz3lcore.ErrorPrint.term_string_of(info))
        ++ ": "
        ++ Mark.Variants.to_name(mark)
      )
      @ acc
    )
    |> List.dedup_and_sort(~compare=String.compare);
  [value_of(exp), ...errors];
};

/* Whether the module is the signature's, and that declares each type once. */
let rec is_right = (members: list(member)): bool =>
  List.for_all(
    members,
    ~f=
      fun
      | Value(_, _, fault)
      | Type(_, _, fault) => Poly.equal(fault, Right)
      | Module(_, _, members, fault) =>
        Poly.equal(fault, Right) && is_right(members),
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

/* A module's name, or a value of it at a type of it, both through its path. */
let gen_use = (members: list(member)): QCheck.Gen.t(string => string) => {
  open QCheck.Gen;
  let types = List.concat_map(members, ~f=type_names);
  let values =
    List.concat_map(
      members,
      ~f=
        fun
        | Value(x, _, _) => [x]
        | Type(_) => []
        | Module(_, x, members, _) =>
          List.filter_map(
            members,
            ~f=
              fun
              | Value(y, _, _) => Some(x ++ "." ++ y)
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

/* By its name, by a name for that, by its path from a module, and as the
   signature of a member. The right module has no error. */
let named_signature =
  QCheck.Test.make(
    ~name="A module checked at a signature and at a name for it is the same",
    ~count=100,
    QCheck.make(
      QCheck.Gen.(
        let* members = gen_members;
        let* use = gen_use(members);
        let+ (binder, nested) = pair(oneof_list(binders), bool);
        (members, use, binder, nested)
      ),
      ~print=((members, use, (way, _), nested)) =>
      String.concat(
        ~sep="\n",
        [
          way ++ (nested ? ", nested" : ""),
          signature_text(members),
          module_text([], members),
          use("M"),
        ],
      )
    ),
    ((members, use, (_, program), nested)) => {
      let signature = signature_text(members);
      let m = module_text([], members);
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

let tests = (
  "Statics.ModuleDesign",
  design
  @ paths
  @ wide
  @ [hidden_member]
  @ checked_at
  @ one_value
  @ module_for_a_value
  @ [QCheck_alcotest.to_alcotest(~speed_level=`Quick, named_signature)],
);
