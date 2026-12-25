open Language;

/* Programs with modules and signatures, and what each gives. A signature is
   given both by its name and written out, and to a module in each of the ways
   there are: at `module M`, at `let m` and at a function's parameter. */

type outcome =
  /* No error, and the value. */
  | Runs(string)
  /* The errors, each once: the term, and what is said of it. */
  | Errors(list(string))
  /* What is said of a program that uses a form that is not in the language
     yet, wherever it is said. */
  | Unread(list(string))
  /* The same, where what is said is known from another program: only that the
     form is not in the language yet. Asking the editor's parser takes long. */
  | Not_read;

/* A line that is to give something else one day says what it gives now, and
   what changes it. */
type change =
  /* A signature's `type T = ...` is checked against the module's. */
  | Types_of_a_module
  /* `type T` in a signature hides what T is, and a module may have more members
     than its signature. */
  | Hidden_types;

let change_name =
  fun
  | Types_of_a_module => "types of a module"
  | Hidden_types => "hidden types";

let on_one_line = (text: string): string =>
  String.split_on_chars(text, ~on=[' ', '\n'])
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");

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
      |> on_one_line,
    )
  | _ => Alcotest.fail("Not an error as printed: " ++ error)
  };

/* Many times faster than typing the program into an editor, which only a form
   that is not in the language needs. */
let read = (program: string): Exp.t =>
  MenhirParser.Interface.parse_program(program)
  |> MenhirParser.Conversion.Exp.of_menhir_ast
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());

let outcome_of = (~unread: bool, exp: Exp.t): outcome => {
  let errors =
    Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(exp))
    |> List.map(~f=split_error);
  let once = List.dedup_and_sort(~compare=String.compare);
  switch (errors) {
  | [] => Runs(value_of(exp))
  | [_, ..._] when unread => Unread(once(List.map(errors, ~f=snd)))
  | [_, ..._] =>
    Errors(
      once(List.map(errors, ~f=((term, said)) => term ++ ": " ++ said)),
    )
  };
};

/* What a program gives, asked in the way that the outcome expected of it is
   known. */
let gives = (~expected: outcome, program: string): outcome =>
  switch (expected) {
  | Unread(_) =>
    outcome_of(~unread=true, Test_Statics_Prelude.parse_exp(program))
  | Runs(_)
  | Errors(_) => outcome_of(~unread=false, read(program))
  | Not_read =>
    switch (read(program)) {
    | exp => outcome_of(~unread=false, exp)
    | exception _ => Not_read
    }
  };

let show_outcome =
  fun
  | Runs(value) => ["no error", value]
  | Errors(errors)
  | Unread(errors) => errors
  | Not_read => ["not in the language yet"];

let line = (~until: option(change)=?, name, program, expected: outcome) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(list(string)))(
      program
      ++ Option.value_map(until, ~default="", ~f=change =>
           "\n(to change with " ++ change_name(change) ++ ")"
         ),
      show_outcome(expected),
      show_outcome(gives(~expected, program)),
    )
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
  (
    "list",
    two ++ "[A, Other]",
    "[(start=0, next=fun n:((Int)):(Int) -> n + 1, read=fun n:((Int)):(Int) -> n), (start=0, next=fun n:((Int)):(Int) -> n + 1, read=fun n:((Int)):(Int) -> n)]",
  ),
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

/* What is said today of a signature with `type T`. */
let unread_signature = (~selects: bool, ~written: string) =>
  Unread(
    [
      "Broken expression",
      "Can't shadow type Int",
      "Expecting type "
      ++ written
      ++ " but got inconsistent type (start=Int, next=? -> Int, read=? -> ?)",
    ]
    @ (selects ? ["Label not found"] : [])
    @ [
      "Parse failure",
      "Variable next is not bound",
      "Variable read is not bound",
      "Variable start is not bound",
    ],
  );

/* The same of every program but for whether a member is selected, so two of
   them are asked. */
let hidden_gives = (name, ~written) =>
  switch (name) {
  | "module B = A" => unread_signature(~selects=true, ~written)
  | "list" => unread_signature(~selects=false, ~written)
  /* Every other program of the table. */
  | _ => Not_read
  };

let design =
  List.concat_map(programs, ~f=((name, program, value)) =>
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
        hidden_gives(name, ~written="Counter"),
      ),
      line(
        ~until=Hidden_types,
        name ++ ", T hidden, written out",
        written_out(~signature=hidden, program),
        hidden_gives(name, ~written="()"),
      ),
    ]
  );

let wide =
  [
    (
      "wide var",
      "let greet = fun (m : { let x : Int }) -> m.x in\nlet w = { let x = 1; let y = 2 } in\ngreet(w)",
      ["w: Expecting type Int but got inconsistent type (x=Int, y=Int)"],
    ),
    (
      "wide literal",
      "let greet = fun (m : { let x : Int }) -> m.x in\ngreet({ let x = 1; let y = 2 })",
      [
        "{ let x = 1; let y = 2 }: Expecting type Int but got inconsistent type (x=Int, y=Int)",
      ],
    ),
    (
      "wide list",
      "let l : [{ let x : Int }] = [{ let x = 1; let y = 2 }] in l",
      [
        "{ let x = 1; let y = 2 }: Expecting type Int but got inconsistent type (x=Int, y=Int)",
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
    Unread([
      "Broken expression",
      "Expecting type () but got inconsistent type (y=(Bool, Int))",
      "Variable y is not bound",
    ]),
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
    shown: "(x=Int)",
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
        Errors(["{ let z = 1 }: Missing label x; expecting label x"]),
      ),
      (
        None,
        "no member",
        "{}",
        Errors(["{}: Expecting type Int but got inconsistent type ()"]),
      ),
      (
        None,
        "a type for a value",
        "{ type x = Int }",
        Errors([
          "{ type x = Int }: Expecting type Int but got inconsistent type ()",
        ]),
      ),
      /* A value is a tuple of one label, wherever one is asked for. */
      (None, "a value for a module", "1", Runs("1")),
      (
        None,
        "a value of the wrong type for a module",
        "true",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
    ],
  },
  {
    /* The error of a function is at its body. */

    signature: "{ let f : Int -> Int }",
    shown: "(f=Int -> Int)",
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
    shown: "(x=Int, y=Bool)",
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
          "{ let x = 1 }: Expecting a tuple of 2 elements but got 1 element; missing label y",
        ]),
      ),
      (
        None,
        "a type for a value",
        "{ type x = Int; let y = true }",
        Errors([
          "{ type x = Int; let y = true }: Expecting a tuple of 2 elements but got 1 element; missing label x",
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
    shown: "(n=(x=Int, y=Bool), z=Int)",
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
          "{ let x = 1 }: Expecting a tuple of 2 elements but got 1 element; missing label y",
        ]),
      ),
      (
        None,
        "a value for a module",
        "{ let n = 1; let z = 2 }",
        Errors([
          "1: Expecting type (x=Int, y=Bool) but got inconsistent type Int",
        ]),
      ),
    ],
  },
  {
    signature: "{ type T = Int; let x : T; let y : T -> Bool }",
    shown: "(x=Int, y=Int -> Bool)",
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
          "{ type T = Int; let x = 1 }: Expecting a tuple of 2 elements but got 1 element; missing label y",
        ]),
      ),
      (
        None,
        "a value for a module",
        "1",
        Errors(["1: Expecting type S but got inconsistent type Int"]),
      ),
      (
        Some(Types_of_a_module),
        "another type for T",
        "{ type T = Bool; let x = 1; let y(n) = n < 1 }",
        Runs("1"),
      ),
      (
        Some(Types_of_a_module),
        "a type function for T",
        "{ type T(a) = a; let x = 1; let y(n) = n < 1 }",
        Runs("1"),
      ),
      (
        Some(Types_of_a_module),
        "no T",
        "{ let x = 1; let y(n) = n < 1 }",
        Runs("1"),
      ),
    ],
  },
];

let ways = [
  (
    "module M",
    (signature, takes, m) =>
      "module M : " ++ signature ++ " = " ++ m ++ " in M" ++ takes,
  ),
  (
    "let m",
    (signature, takes, m) =>
      "let m : " ++ signature ++ " = " ++ m ++ " in m" ++ takes,
  ),
  (
    "fun (m)",
    (signature, takes, m) =>
      "(fun (m : " ++ signature ++ ") -> m" ++ takes ++ ")(" ++ m ++ ")",
  ),
];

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
              | Unread(_)
              | Not_read => expected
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
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type (x=Int, y=Bool)",
      ],
    ),
    (
      "module",
      "module M : Int = { let x = 1; let y = true } in M",
      [
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type (x=Int, y=Bool)",
      ],
    ),
    (
      "argument",
      "(fun (n : Int) -> n)({ let x = 1; let y = true })",
      [
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type (x=Int, y=Bool)",
      ],
    ),
    (
      "operand",
      "{ let x = 1; let y = true } + 1",
      [
        "{ let x = 1; let y = true }: Expecting type Int but got inconsistent type (x=Int, y=Bool)",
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
  | Module(string, list(member), fault)
and ty =
  | Int
  | Bool
  | List(ty)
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
           | Module(x, members, _) =>
             "let " ++ x ++ " : " ++ signature_text(members),
       ),
     )
  ++ " }";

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
    List.fold_map(members, ~init=types, ~f=(types, member) =>
      switch (member) {
      | Value(_, _, Missing)
      | Module(_, _, Missing) => (types, None)
      | Value(x, _, Wrong_kind)
      | Module(x, _, Wrong_kind) => (types, Some("type " ++ x ++ " = Int"))
      | Value(x, ty, Right) => (
          types,
          Some("let " ++ x ++ " = " ++ value(types, ty)),
        )
      | Value(x, _, Wrong_type)
      | Module(x, _, Wrong_type) => (types, Some("let " ++ x ++ " = \"\""))
      | Module(x, members, Right) => (
          types,
          Some("let " ++ x ++ " = " ++ module_text(types, members)),
        )
      | Type(name, ty, fault) =>
        /* What the signature's type is, read where it is declared. */
        let rec meant = (
          fun
          | Int => Int
          | Bool => Bool
          | List(ty) => List(meant(ty))
          | Named(name) =>
            List.Assoc.find_exn(types, name, ~equal=String.equal)
        );
        (
          [(name, meant(ty)), ...types],
          switch (fault) {
          | Right => Some("type " ++ name ++ " = " ++ ty_text(ty))
          | Missing => None
          | Wrong_type => Some("type " ++ name ++ " = String")
          | Wrong_kind => Some("type " ++ name ++ "(a) = a")
          },
        );
      }
    );
  "{ " ++ String.concat(~sep="; ", List.filter_opt(items)) ++ " }";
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
  /* A type may be declared again: the names below then mean the last. */
  let rec members = (~depth, ~types, ~i, n) =>
    n == 0
      ? return([])
      : {
        let x = "x" ++ Int.to_string(i);
        let* fault = fault;
        let* (member, types) =
          oneof_weighted([
            (3, map(ty => (Value(x, ty, fault), types), ty(types))),
            (
              2,
              map2(
                (name, ty) => (Type(name, ty, fault), [name, ...types]),
                oneof_list(["T", "U"]),
                ty(types),
              ),
            ),
            (
              depth == 0 ? 0 : 1,
              map(
                members => (Module(x, members, fault), types),
                int_range(1, 3) >>= members(~depth=depth - 1, ~types, ~i=0),
              ),
            ),
          ]);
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

/* By its name, by a name for that, and as the signature of a member. */
let named_signature = (~name, ~count) =>
  QCheck.Test.make(
    ~name,
    ~count,
    QCheck.make(
      QCheck.Gen.(triple(gen_members, oneof_list(ways), bool)),
      ~print=((members, (way, _), nested)) =>
      String.concat(
        ~sep="\n",
        [
          way ++ (nested ? ", nested" : ""),
          signature_text(members),
          module_text([], members),
        ],
      )
    ),
    ((members, (_, program), nested)) => {
      let signature = signature_text(members);
      let m = module_text([], members);
      let at = signature =>
        nested
          ? program(
              "{ let inner : " ++ signature ++ " }",
              "",
              "{ let inner = " ++ m ++ " }",
            )
          : program(signature, "", m);
      let written = value_and_errors(at(signature));
      let name = "type S = " ++ signature ++ " in ";
      List.for_all(
        [name ++ at("S"), name ++ "type R = S in " ++ at("R")],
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

/* Functions that call themselves, each in a member of a module in the one
   before. Such a function is analyzed more than once, so a module's definition
   that is always analyzed in full would double the work at each level. */
let nested_in_modules = {
  let rec program = (~module_, levels) =>
    levels == 0
      ? "x"
      : Printf.sprintf(
          "let f%d = fun x : Int -> let m : %s in m.v + f%d(x - 1) in f%d(1)",
          levels,
          module_(program(~module_, levels - 1)),
          levels,
          levels,
        );
  let work = (~module_, levels) => {
    let exp = read("let x = 1 in " ++ program(~module_, levels));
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
  (name, module_) =>
    Alcotest.test_case(
      "the work for nested recursive functions in " ++ name,
      `Quick,
      () => {
        let (at_5, at_10) = (work(~module_, 5), work(~module_, 10));
        Alcotest.(check(bool))(
          Printf.sprintf("5 levels take %d, and 10 take %d", at_5, at_10),
          true,
          at_10 < 6 * at_5,
        );
      },
    );
};

/* Few programs in the quick run, and many in the slow one. */
let laws =
  List.concat_map(
    [
      (
        "A module checked at a signature and at a name for it is the same",
        named_signature,
      ),
    ],
    ~f=((name, law)) =>
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Quick, law(~name, ~count=20)),
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Slow,
        law(~name=name ++ ", more", ~count=1000),
      ),
    ]
  );

let tests = (
  "Statics.ModuleDesign",
  design
  @ wide
  @ [hidden_member]
  @ checked_at
  @ one_value
  @ module_for_a_value
  @ [
    nested_in_modules("a module with a type", inner =>
      "{ type T = Int; let v : T; let w : T } = { type T = Int; let v = "
      ++ inner
      ++ "; let w = 1 }"
    ),
  ]
  @ laws,
);
