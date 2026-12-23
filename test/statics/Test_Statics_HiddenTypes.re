open Alcotest;
open Language;
open Haz3lcore;
open Test_Statics_Prelude;
open Test_Evaluator_Prelude;

/* Types a signature hides (`type T`): what the checker makes of them, and what
   becomes of them when the program runs. */

type outcome =
  /* No marks, and it evaluates to this. */
  | Value(string)
  /* No marks, whatever its value. */
  | Accepted
  /* No marks, and a value of unknown type turns out to be of the wrong one. */
  | FailedCast
  /* The type two things have and the one they should have, both as printed. */
  | Mismatch(string, string)
  /* Some other mark. */
  | Marked;

/* A program is written once and tried four ways. `$A` is a module, bound by
   `module A` or by `let a`; `def $A` binds it. `%Counter` is a signature, written
   where it is used or by its name. */
type variant = {
  named: bool,
  by_let: bool,
};

let variants =
  List.concat_map([false, true], ~f=named =>
    List.map([false, true], ~f=by_let =>
      {
        named,
        by_let,
      }
    )
  );

let show_variant = ({ named, by_let }) =>
  (named ? "a named signature" : "a signature in place")
  ++ (by_let ? ", let" : ", module");

let counter = "{ type T; let start : T; let next : T -> T; let read : T -> Int }";

let modules = ["A", "O", "B", "C", "P", "Q"];

let instantiate = ({ named, by_let }, source: string): string => {
  let replace = (pattern, with_, s) =>
    String.substr_replace_all(s, ~pattern, ~with_);
  let source =
    List.fold(
      modules,
      ~init=source,
      ~f=(source, name) => {
        let bound = by_let ? String.lowercase(name) : name;
        source
        |> replace("def $" ++ name, (by_let ? "let " : "module ") ++ bound)
        |> replace("$" ++ name, bound);
      },
    );
  named
    ? "type Counter = "
      ++ counter
      ++ " in "
      ++ replace("%Counter", "Counter", source)
    : replace("%Counter", counter, source);
};

/* A counter that hides Int, and one that hides Bool. */
let int_counter = "{ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n }";
let bool_counter = "{ type T = Bool; let start = true; let next(b) = !b; let read(b) = 5 }";
let a = "def $A : %Counter = " ++ int_counter ++ " in ";
let o = "def $O : %Counter = " ++ bool_counter ++ " in ";

let marks = (map: Statics.Map.t): list(Mark.t) =>
  errors(map) |> List.concat_map(~f=snd);

let show_marks = (marks: list(Mark.t)): string =>
  List.map(
    marks,
    ~f=
      fun
      | Mark.ExpectationMismatch({ ana, syn, _ }) =>
        "expected "
        ++ Typ.pretty_print(ana)
        ++ ", found "
        ++ Typ.pretty_print(syn)
      /* The rest are short. */
      | mark => Mark.show(mark),
  )
  |> String.concat(~sep="\n");

/* Typing a program in, as the other tests do, takes longer than all the rest. */
let fast_parse = (source: string): option(Exp.t) =>
  FastParse.of_text(
    ~materialize=Triggers.invoked_projector,
    ~collect_refractors=true,
    ~root=Sort.Exp,
    source,
  )
  |> Option.map(~f=seg => MakeTerm.go(seg).term);

/* [e], a step of a program of type [ty], printed and read again. The fast parser
   does not take a function whose parameter is cast twice (`fun n : Int : ? ->`),
   and typing it in takes too long for every step: the term is checked again as it
   is. */
let check_step = (~program, ~ty: Typ.t, e: Exp.t): unit => {
  let printed = QCheck_Util.show_core_exp(e);
  let read = Option.value(fast_parse(printed), ~default=e);
  let map = statics(read);
  /* What is left of a module when it runs shows its hidden types by name, also
     where no module is around it that has them. Such a name is no mistake. */
  let hidden_name =
    fun
    | Mark.TypFreeTypeVariable(name) =>
      Str.string_match(
        Str.regexp(".*type " ++ name ++ " *[;(}]"),
        program,
        0,
      )
    /* Only that mark is about a name of a type. */
    | _ => false;
  switch (List.filter(marks(map), ~f=mark => !hidden_name(mark))) {
  | [] => ()
  | marks =>
    fail(
      "A step has marks\nof: "
      ++ program
      ++ "\nstep: "
      ++ printed
      ++ "\nmarks: "
      ++ show_marks(marks),
    )
  };
  switch (Statics.Map.lookup_exp(Exp.rep_id(read), map)) {
  | Some({ ctx, elab_syn_ty, _ }) =>
    if (!Typ.is_consistent(ctx, Typ.erase_hidden(ctx, elab_syn_ty), ty)) {
      fail(
        "A step has another type\nof: "
        ++ program
        ++ "\nstep: "
        ++ printed
        ++ "\ntype: "
        ++ Typ.pretty_print(elab_syn_ty)
        ++ "\nbefore: "
        ++ Typ.pretty_print(ty),
      );
    }
  | None => fail("No info for " ++ printed)
  };
};

/* Each step of the elaborated program [e], read again, and its value. */
let run = (~reread, ~program, ~ty: Typ.t, e: Exp.t): Exp.t => {
  let rec steps = (fuel, e) => {
    check_step(~program, ~ty, e);
    switch (single_step(e)) {
    | None => ()
    | Some(_) when fuel == 0 => fail("Stepping did not finish: " ++ program)
    | Some(e) => steps(fuel - 1, e)
    };
  };
  if (reread) {
    steps(200, e);
  };
  evaluate(e);
};

let check_program = (~reread, program: string, outcome: outcome): unit => {
  let exp =
    switch (fast_parse(program)) {
    | Some(exp) => exp
    | None => parse_exp(program)
    };
  let (map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  let run = () => {
    switch (marks(map)) {
    | [] => ()
    | marks => fail(program ++ "\nhas marks:\n" ++ show_marks(marks))
    };
    switch (Statics.Map.lookup_exp(Exp.rep_id(exp), map)) {
    | Some({ ctx, elab_syn_ty, _ }) =>
      run(~reread, ~program, ~ty=Typ.erase_hidden(ctx, elab_syn_ty), elab)
    | None => fail("No info for " ++ program)
    };
  };
  switch (outcome) {
  | Accepted => ignore(run(): Exp.t)
  | Value(value) => check(dhexp_typ, program, parse_exp(value), run())
  | FailedCast =>
    let value = run();
    check(
      bool,
      program
      ++ "\nends in a failed cast: "
      ++ QCheck_Util.show_core_exp(value),
      true,
      has_failed_cast(value),
    );
  | Marked =>
    check(bool, program ++ "\nhas a mark", false, List.is_empty(marks(map)))
  | Mismatch(have, want) =>
    let mismatches =
      List.filter_map(
        marks(map),
        ~f=
          fun
          | Mark.ExpectationMismatch({ ana, syn, _ }) =>
            Some((Typ.pretty_print(syn), Typ.pretty_print(ana)))
          /* Only that mark is sought. */
          | _ => None,
      )
      |> List.dedup_and_sort(~compare=Poly.compare);
    check(
      list(pair(string, string)),
      program,
      [(have, want)],
      mismatches,
    );
  };
};

/* [reread]: whether each step is printed and read again. A value cast to `?`
   leaves no trace of it, with hidden types as without, so a step of a program
   that puts it where another type is expected has a mark. A constructor of a
   type declared in the program is printed without its declaration, which is gone
   once elaborated. */
let program = (~reread=true, name, source, outcome: variant => outcome) =>
  test_case(name, `Quick, () =>
    List.iter(variants, ~f=variant
      /* A signature is written out in the elaboration, named or not. */
      =>
        try(
          check_program(
            ~reread=reread && !variant.named,
            instantiate(variant, source),
            outcome(variant),
          )
        ) {
        | e =>
          Stdio.print_endline("With " ++ show_variant(variant));
          raise(e);
        }
      )
  );

let always = (outcome, _) => outcome;

/* `A.T`, as the module is named. */
let mismatch = (have, want, { by_let, _ }) => {
  let named = ty =>
    String.chop_prefix(ty, ~prefix="$")
    |> Option.value_map(~default=ty, ~f=path =>
         by_let
           ? String.lowercase(String.prefix(path, 1))
             ++ String.drop_prefix(path, 1)
           : path
       );
  Mismatch(named(have), named(want));
};

let same_module = [
  program(
    "module B = A is the same module",
    a ++ "module B = $A in B.read($A.next(B.start))",
    always(Value("1")),
  ),
  program(
    "let b = A is the same module",
    a ++ "let b = $A in b.read($A.next(b.start))",
    always(Value("1")),
  ),
  program(
    "A name for a name",
    a ++ "def $B = $A in def $C = $B in $A.read($C.start)",
    always(Value("0")),
  ),
  program(
    "In parentheses",
    a ++ "def $B = ($A) in $A.read($B.start)",
    always(Value("0")),
  ),
  program(
    "The result of a block",
    a ++ "def $B = (let c = $A in c) in $A.read($B.start)",
    always(Value("0")),
  ),
  program(
    "A part of a tuple",
    a ++ "let (b, n) = ($A, 1) in $A.read(b.start) + n",
    always(Value("1")),
  ),
  program(
    "A part of a part of a tuple",
    a ++ "let ((b, c), n) = (($A, 2), 1) in $A.read(b.start) + c + n",
    always(Value("3")),
  ),
  program(
    "A part of a tuple by its label",
    a ++ "let (n=k, m=b) = (m=$A, n=1) in $A.read(b.start) + k",
    always(Value("1")),
  ),
  program(
    "A part of a tuple in parentheses",
    a ++ "let ((b), n) = (($A), 1) in $A.read(b.start) + n",
    always(Value("1")),
  ),
  program(
    "A part of a tuple beside one with an annotation",
    a ++ "let (b, n : Int) = ($A, 1) in $A.read(b.start) + n",
    always(Value("1")),
  ),
  program(
    "A part of a tuple at a type that says what the hidden type is",
    a
    ++ "let (b : { type T = $A.T; let start : T }, n) = ($A, 1) in $A.read(b.start) + n",
    always(Value("1")),
  ),
  program(
    "A part of a tuple in a case",
    a ++ "case ($A, 1) | (b, 0) => 7 | (b, n) => $A.read(b.start) + n end",
    always(Value("1")),
  ),
  program(
    "A part of a part of a tuple in a case",
    a
    ++ o
    ++ "case (($A, $O), 1) | ((b, c), n) => $A.read(b.start) + $O.read(c.start) + n end",
    always(Value("6")),
  ),
  program(
    "A module in a case",
    a ++ "case $A | b => $A.read(b.start) end",
    always(Value("0")),
  ),
  program(
    "A sub-module",
    a ++ "def $P = { module Inner = $A } in $A.read($P.Inner.start)",
    always(Value("0")),
  ),
  program(
    "A sub-module bound by let",
    a ++ "def $P = { let inner = $A } in $A.read($P.inner.start)",
    always(Value("0")),
  ),
  program(
    "Beside a sub-module",
    a
    ++ "def $P = { module Inner = $A; let x = $A.start } in $P.Inner.read($P.x)",
    always(Value("0")),
  ),
  program(
    "A sub-module that a later one shadows",
    "def $P = { module A : %Counter = "
    ++ int_counter
    ++ "; module B = A; let x = A.start; module A = { let q = 1 } } in $P.B.read($P.x)",
    always(Value("0")),
  ),
  program(
    "A type of a module written",
    a ++ "let x : $A.T = $A.start in $A.read(x)",
    always(Value("0")),
  ),
  program(
    "A name that goes out of scope",
    a ++ "let x = (module B = $A in B.start) in $A.read(x)",
    always(Value("0")),
  ),
  program(
    "Two modules with one sub-module agree",
    a
    ++ "def $P = { module Inner = $A } in def $Q = { module Inner = $A } in [$P, $Q]",
    always(Accepted),
  ),
];

let hidden = [
  program(
    "A hidden type is not its definition",
    a ++ "$A.start + 1",
    mismatch("$A.T", "Int"),
  ),
  program(
    "The definition is not the hidden type",
    a ++ "let x : $A.T = 1 in $A.read(x)",
    mismatch("Int", "$A.T"),
  ),
  program(
    "Two modules hide two types",
    a ++ o ++ "$A.read($O.start)",
    mismatch("$O.T", "$A.T"),
  ),
  program(
    "A part of a tuple is that part",
    a ++ o ++ "let (b, n) = ($O, $A) in $A.read(b.start)",
    mismatch("b.T", "$A.T"),
  ),
  program(
    "A part of a tuple in a case is that part",
    a ++ o ++ "case ($O, $A) | (b, n) => $A.read(b.start) end",
    mismatch("b.T", "$A.T"),
  ),
  program(
    "An annotation in a tuple hides again",
    a ++ "let (b : %Counter, n) = ($A, 1) in $A.read(b.start)",
    always(Marked),
  ),
  program(
    "An annotation hides again",
    a ++ "def $B : %Counter = $A in $A.read($B.start)",
    mismatch("$B.T", "$A.T"),
  ),
  program(
    "Two modules with different sub-modules do not agree",
    a
    ++ o
    ++ "def $P = { module Inner = $A } in def $Q = { module Inner = $O } in [$P, $Q]",
    always(Marked),
  ),
  program(
    "A signature that hides more is not another signature",
    a ++ "let f = fun (m : { let start : ? }) -> m.start in f($A)",
    always(Marked),
  ),
  program(
    "A hidden type with a parameter",
    "def $A : { type T(a); let one : T(Int); let all : T(Int) -> [Int] } = { type T(a) = [a]; let one = [1]; let all(l) = 0 :: l } in $A.all($A.one)",
    always(Value("[0, 1]")),
  ),
  program(
    "A hidden type with a parameter is not at another argument",
    "def $A : { type T(a); let one : T(Int); let all : T(Bool) -> Int } = { type T(a) = [a]; let one = [1]; let all(l) = 0 } in $A.all($A.one)",
    mismatch("$A.T(Int)", "$A.T(Bool)"),
  ),
  /* `T` and `abs a -> T(a)` are one type. */
  program(
    "A hidden type with a parameter, applied to one's own",
    "def $A : { type T(a); let one : T(Int) } = { type T(a) = [a]; let one = [1] } in type E(e) = $A.T(e) in def $B : { type T(e) = E(e); let x : Int } = { type T = $A.T; let x = 1 } in $B.x",
    always(Value("1")),
  ),
  program(
    "A type of a hidden type and of a type function that it is",
    "def $A : { type T(a); let one : T(Int) } = { type T(a) = [a]; let one = [1] } in def $B : { type T = $A.T; let x : T(Int) } = { type T(b) = $A.T(b); let x = $A.one } in def $C : { type T(c) = $A.T(c); let x : T(Int) } = $B in 1",
    always(Value("1")),
  ),
  program(
    "A hidden type with a parameter where nothing is said of the definition",
    "def $A : { type T(a); let one : T(Int) } = { type T(a) = [a]; let one = [1] } in let f = fun (m : { type T = abs a -> ?; let one : ? }) -> 1 in f($A)",
    always(Value("1")),
  ),
  program(
    "A hidden type with its parameters the other way round",
    "def $A : { type T(a, b); let one : T(Int, Bool) } = { type T(a, b) = (a, b); let one = (1, true) } in def $B : { type T(p, q) = $A.T(q, p); let x : Int } = { type T = $A.T; let x = 1 } in $B.x",
    always(Marked),
  ),
  program(
    "A hidden type is not a function of more parameters",
    "def $A : { type T(a); let one : T(Int) } = { type T(a) = [a]; let one = [1] } in let f = fun (m : { type T = abs a, b -> ?; let one : ? }) -> 1 in f($A)",
    always(Marked),
  ),
  program(
    "A definition with other parameters does not fit",
    "def $A : { type T(a); let x : T(Int) } = { type T = [Int]; let x = [1] } in $A.x",
    always(Marked),
  ),
  program(
    "A module without the type does not fit",
    "def $A : { type T; let x : Int } = { let x = 1 } in $A.x",
    always(Marked),
  ),
  program(
    "A member that does not fit the hidden type's definition",
    "def $A : { type T; let x : T } = { type T = Int; let x = true } in $A.x",
    mismatch("Bool", "T"),
  ),
];

/* A module without a name has no path, so what it hides is unknown. */
let nameless = [
  program(
    "A call's hidden type",
    a ++ "let id : %Counter -> %Counter = fun m -> m in id($A).start + 1",
    always(Value("1")),
  ),
  program(
    "A call's result, named",
    a
    ++ "let id : %Counter -> %Counter = fun m -> m in def $B = id($A) in def $C = $B in $B.read($C.start)",
    always(Value("0")),
  ),
  program(
    "A call's result is not its argument",
    a
    ++ "let id : %Counter -> %Counter = fun m -> m in def $B = id($A) in $A.read($B.start)",
    mismatch("$B.T", "$A.T"),
  ),
  program(
    "A function of a module",
    a ++ "let f = fun (m : %Counter) -> m.read(m.next(m.start)) in f($A)",
    always(Value("1")),
  ),
  program(
    "A name for a parameter",
    a ++ "let f = fun (m : %Counter) -> let n = m in m.read(n.start) in f($A)",
    always(Value("0")),
  ),
  program(
    "The branches of an if",
    a ++ o ++ "def $B = if true then $A else $O in $B.read($B.start)",
    always(Value("0")),
  ),
  program(
    "The branches of an if are neither module",
    a ++ o ++ "def $B = if true then $A else $O in $A.read($B.start)",
    mismatch("$B.T", "$A.T"),
  ),
  program("A list", a ++ o ++ "[$A, $O]", always(Accepted)),
  program(
    "A module goes out of scope with its type",
    "let x = (" ++ a ++ "$A.start) in x",
    always(Value("0")),
  ),
  program(
    "What is left of a module out of scope has its type",
    "def $P = ("
    ++ a
    ++ "{ module X = $A; module Y = $A; let z = $A.start }) in $P.X.read($P.Y.next($P.z))",
    always(Value("1")),
  ),
  program(
    "Names of a module out of scope are one module",
    "let (b, c) = (" ++ a ++ "($A, $A)) in b.read(c.start)",
    always(Value("0")),
  ),
];

/* A value of unknown type is checked where a module is sealed. */
let start = "let start = fun (m : %Counter) -> m.start in ";
let sealing = [
  program(
    ~reread=false,
    "A value of another module does no harm unread",
    "def $A : %Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = 7 } in "
    ++ o
    ++ start
    ++ "$A.read(start($O))",
    always(Value("7")),
  ),
  program(
    ~reread=false,
    "A value of another module fails where it is read",
    a ++ o ++ start ++ "$A.next(start($O))",
    always(FailedCast),
  ),
  program(
    ~reread=false,
    "A value of another module fails through a second name",
    a ++ o ++ start ++ "def $B : %Counter = $A in $B.next(start($O))",
    always(FailedCast),
  ),
  program(
    "A module's own value passes",
    a ++ start ++ "$A.read($A.next(start($A)))",
    always(Value("1")),
  ),
  program(
    "A member is cut to the hidden definition",
    "def $A : { type T; let start : T } = { type T = { let x : Int }; let start = { let x = 1; let y = 2 } } in $A.start",
    always(Value("{ let x = 1 }")),
  ),
];

let narrowing = [
  program(
    "An annotation drops a member",
    "def $B = { let x = 1; let y = 2 } in def $A : { let x : Int } = $B in $A",
    always(Value("{ let x = 1 }")),
  ),
  program(
    "An ascription drops a member",
    "def $B = { let x = 1; let y = 2 } in ($B : { let x : Int })",
    always(Value("{ let x = 1 }")),
  ),
  program(
    "An annotation drops a member of a sub-module",
    "def $B = { module I = { let x = 1; let y = 2 } } in def $A : { module I : { let x : Int } } = $B in $A.I",
    always(Value("{ let x = 1 }")),
  ),
  program(
    "An annotation drops members of the parts of a tuple",
    "def $B = { let x = 1; let y = 2 } in let t = ($B, 3) in let (m, n) : ({ let x : Int }, Int) = t in (m, n)",
    always(Value("({ let x = 1 }, 3)")),
  ),
  program(
    "An annotation drops members of either branch",
    "def $B = { let x = 1; let y = 2 } in def $A : { let x : Int } = if true then $B else { let x = 2 } in $A",
    always(Value("{ let x = 1 }")),
  ),
  program(
    "A literal argument is checked against the signature expected",
    "let f = fun (m : { let x : Int }) -> m.x in f({ let x = 1; let y = 2 })",
    always(Value("1")),
  ),
  program(
    "A literal argument is sealed",
    "let f = fun (m : %Counter) -> m.read(m.next(m.start)) in f("
    ++ int_counter
    ++ ")",
    always(Value("1")),
  ),
  program(
    "An argument with another member does not agree",
    "def $B = { let x = 1; let y = 2 } in let f = fun (m : { let x : Int }) -> m.x in f($B)",
    mismatch("{ let x : Int; let y : Int }", "{ let x : Int }"),
  ),
  program(
    "A member of a list does not agree",
    "def $B = { let x = 1; let y = 2 } in let l : [{ let x : Int }] = [$B] in l",
    mismatch("{ let x : Int; let y : Int }", "{ let x : Int }"),
  ),
  program(
    "A dropped member is not there",
    "def $B = { let x = 1; let y = 2 } in def $A : { let x : Int } = $B in $A.y",
    always(Marked),
  ),
  program(
    "A sub-module that is another module keeps its types in a literal",
    a
    ++ "def $P : { module I : %Counter; let x : I.T } = { module I = $A; let x = $A.start } in $P.I.read($P.x)",
    always(Value("0")),
  ),
];

/* Parameterized types, module paths and hidden types together. */
let boxes = "type Box(a, b) = + E + K(a, Box(a, b))";
let together = [
  program(
    ~reread=false,
    "A parameter that does not matter, at a hidden type by two names",
    a
    ++ o
    ++ "def $P = { module Inner = $A; "
    ++ boxes
    ++ " } in let b : $P.Box($A.T, Int) = K($P.Inner.start, E) in (b : $P.Box($P.Inner.T, Bool))",
    always(Accepted),
  ),
  program(
    "A parameter that matters, at two hidden types",
    a
    ++ o
    ++ "def $P = { module Inner = $A; "
    ++ boxes
    ++ " } in let b : $P.Box($A.T, Int) = K($P.Inner.start, E) in (b : $P.Box($O.T, Int))",
    always(Marked),
  ),
];

/* From the reviews of the design. */
let reviews = [
  program(
    "Two hidden types that correspond are one type to both signatures",
    "type S1 = { type T; type U = T; let x : U } in type S2 = { type U = Int; type T; let x : U } in def $O : S1 = { type T = Bool; type U = Bool; let x = true } in (fun (m : S1) -> (fun (n : S2) -> n.x + 1)(m))($O)",
    always(Marked),
  ),
  program(
    "Two hidden types that correspond, the other way round",
    "type S1 = { type T; type U = T; let x : U } in type S2 = { type U = Int; type T; let x : U } in def $O : S2 = { type T = Bool; type U = Int; let x = 1 } in (fun (m : S2) -> (fun (n : S1) -> n.x)(m))($O)",
    always(Marked),
  ),
  program(
    "A sub-module of a module out of scope takes no other type",
    "def $P = ("
    ++ a
    ++ "{ module I1 = $A; module I2 = $A }) in $P.I1.read(true)",
    mismatch("Bool", "$P.I1.T"),
  ),
  program(
    "The sub-modules of a module out of scope are one module",
    "def $P = ("
    ++ a
    ++ "{ module I1 = $A; module I2 = $A }) in "
    ++ o
    ++ "let (b, a) = ($P.I1, $O) in $P.I2.read(b.start)",
    always(Value("0")),
  ),
  program(
    "A name bound beside another module of its name",
    "def $P = ("
    ++ a
    ++ "{ module I1 = $A; module I2 = $A }) in "
    ++ o
    ++ "let (b, a) = ($P.I1, $O) in a.read(b.start)",
    always(Marked),
  ),
  program(
    "A member type through a type function",
    "type MakeS(a) = { module I : { type T = a; let x : T }; let y : (Bool, I.T) } in let id : MakeS(Int) -> MakeS(Int) = fun m -> m in fun (p : MakeS(Int)) -> ((p.y : (Bool, Int)), id(p).y)",
    always(Accepted),
  ),
  program(
    "A member type through a type function is known",
    "type MakeS(a) = { module I : { type T = a; let x : T }; let y : (Bool, I.T) } in fun (p : MakeS(Int)) -> (p.y : (Bool, String))",
    always(Marked),
  ),
  program(
    ~reread=false,
    "A type of a module that another shadows",
    "type Box(a, b) = + E + K(a, Box(a, b)) in "
    ++ a
    ++ "let x : Box(Int, $A.T) = E in def $A : %Counter = "
    ++ bool_counter
    ++ " in let y : Box(Int, $A.T) = x in 1",
    always(Value("1")),
  ),
  program(
    "A type of a module that another shadows is not the other's",
    a
    ++ "let x = $A.start in def $A : %Counter = "
    ++ bool_counter
    ++ " in $A.read(x)",
    always(Marked),
  ),
  program(
    "A type of a module in parentheses",
    a ++ "let x : ($A).T = $A.start in $A.read(x)",
    always(Value("0")),
  ),
  program(
    "A function that uses two modules' types",
    a
    ++ o
    ++ "let f = fun (m : %Counter) -> fun (z : ?) -> m.next(z) in (f($A)(1), f($O)(true))",
    always(Value("(2, false)")),
  ),
];

/* A program that is about no way to write a module or a signature. */
let once = (name, source, outcome) =>
  test_case(name, `Quick, () =>
    check_program(~reread=false, source, outcome)
  );

/* The missing members are the only thing wrong. */
let only_missing = (name, source, names) =>
  test_case(name, `Quick, () =>
    check(
      string,
      name,
      show_marks([ModuleMissingMembers(names)]),
      show_marks(marks(statics(parse_exp(source)))),
    )
  );

let sealed_m = "module M : { type T; let x : T } = { type T = Int; let x = 1 } in ";

let one_way = [
  once(
    "A signature may declare a hidden type member",
    {|type S = { type T; let x : T } in 1|},
    Accepted,
  ),
  once(
    "A sealed module names its hidden member by the path M.T",
    sealed_m ++ {|M|},
    Accepted,
  ),
  once(
    "Sealing hides the representation",
    sealed_m ++ {|M.x + 1|},
    Mismatch("M.T", "Int"),
  ),
  once(
    "Values of hidden type flow through the module's own functions",
    {|module C : { type T; let zero : T; let get : T -> Int } = { type T = Int; let zero = 0; let get = fun t -> t } in C.get(C.zero)|},
    Accepted,
  ),
  once(
    "A hidden path annotates a binding; it does not leave M's scope",
    sealed_m ++ {|let q : M.T = M.x in q|},
    Accepted,
  ),
  once(
    "Separately sealed modules have distinct hidden types",
    sealed_m
    ++ {|module N : { type T; let x : T } = { type T = Int; let x = 1 } in let y : N.T = M.x in y|},
    Mismatch("M.T", "N.T"),
  ),
  once(
    "Two modules sealed by the same signature alias are distinct",
    {|type S = { type T; let x : T } in module M : S = { type T = Int; let x = 1 } in module N : S = { type T = Int; let x = 1 } in let y : N.T = M.x in y|},
    Mismatch("M.T", "N.T"),
  ),
  once(
    "module N = M shares M's hidden type",
    sealed_m ++ {|module N = M in let y : N.T = M.x in y|},
    Accepted,
  ),
  once(
    "let m = M shares M's hidden type",
    sealed_m ++ {|let m = M in let z : m.T = m.x in z|},
    Accepted,
  ),
  once(
    "A hidden member is not an outer alias of its name",
    {|type T = Int in fun (f : { type T; let x : T } -> Int) -> (f : { type T; let x : Int } -> Int)|},
    Mismatch(
      "{ type T; let x : T } -> Int",
      "{ type T; let x : Int } -> Int",
    ),
  ),
  once(
    "A member of a module parameter is not the outer module's of its name",
    {|type SHOW = { type T; let show : T -> String } in module s = { type T = Bool; let show = fun b -> "b" } in let g = fun (s : SHOW) -> fun (x : s.T) -> s.show(x) in "ok"|},
    Accepted,
  ),
  once(
    "A member of a sealed module is not the older module's of its name",
    {|type SHOW = { type T; let show : T -> String } in module S = { type T = Bool; let show = fun b -> "b" } in module S : SHOW = { type T = Int; let show = string_of_int } in let f = fun (x : S.T) -> S.show(x) in "ok"|},
    Accepted,
  ),
  once(
    "A sealed body's hidden member is its own, not an outer alias of its name",
    {|type T = Bool in module M : { type T; type U = T; let x : U; let f : T -> Int } = { type T = Int; type U = T; let x : U = 1; let f = fun (y : T) -> y + 1 } in M.f(M.x)|},
    Accepted,
  ),
  once(
    "A sealed member named like an outer alias is not that alias",
    {|type T = Bool in module M : { type T; let x : T } = { type T = Int; let x : T = 1 } in (M.x : Bool)|},
    Mismatch("M.T", "Bool"),
  ),
  once(
    "A manifest type member is transparent",
    {|module M : { type T = Int; let x : T } = { type T = Int; let x = 1 } in M.x + 1|},
    Accepted,
  ),
  once(
    "An unsealed module's type members are transparent",
    {|module M = { type T = Int; let x = 1 : T } in M.x + 1|},
    Accepted,
  ),
  once(
    "A sealed `type U = T` is as hidden as T",
    {|module M : { type T; type U = T; let x : U } = { type T = Int; type U = T; let x = 1 } in let b : Bool = M.x in b|},
    Mismatch("M.U", "Bool"),
  ),
  once(
    "let t = s shares s's hidden type",
    {|type S = { type T; let x : T; let f : T -> Int } in let s : S = { type T = Int; let x = 1; let f = fun y -> y } in let t = s in s.f(t.x)|},
    Accepted,
  ),
  once(
    "A module variable fits a signature naming its own hidden type",
    {|type S = { type T; let x : T; let f : T -> Int } in let s : S = { type T = Int; let x = 1; let f = fun y -> y } in let u : { type T = s.T; let x : T } = s in s.f(u.x)|},
    Accepted,
  ),
  once(
    "A signature member may be typed by a sibling module member's type",
    {|type S = { module Inner : { type T }; let y : Inner.T } in 1|},
    Accepted,
  ),
  once(
    "A signature member may be typed by a sibling value member's type",
    {|type S = { let inner : { type T = Int }; let y : inner.T } in 1|},
    Accepted,
  ),
  once(
    "A module matches a signature whose member is typed through a sibling",
    {|module M : { module Inner : { type T; let x : T }; let y : Inner.T } = { module Inner = { type T = Int; let x = 1 }; let y = Inner.x } in 1|},
    Accepted,
  ),
  once(
    "A value member does not satisfy a type member of the same name",
    {|module M : { type x } = { let x = 1 } in M|},
    Marked,
  ),
  once(
    "Signature members cannot mention a later type member",
    {|type S = { let x : T; type T } in 1|},
    Marked,
  ),
  once(
    "A member typed by a hidden member is checked against the body's definition",
    {|let m : { type T; let x : T } = { type T = Int; let x = true } in m|},
    Mismatch("Bool", "T"),
  ),
  once(
    "A module may realize its hidden type by another module's path",
    sealed_m
    ++ {|module N : { type U; let y : U } = { type U = M.T; let y = M.x } in N.y|},
    Accepted,
  ),
  once(
    "A hidden member cannot be named through a signature alias",
    {|type S = { type T; let x : T } in let y : S.T = 1 in y|},
    Marked,
  ),
  once(
    "The alias error is reported even when a module of that signature exists",
    {|type S = { type T; let x : T } in module M : S = { type T = Int; let x = 1 } in let y : S.T = M.x in 1|},
    Marked,
  ),
  once(
    "A manifest member is named through a signature alias",
    {|type S = { type T = Int; let x : T } in let y : S.T = 1 in y + 0|},
    Accepted,
  ),
  once(
    "A hidden member is named through a module of the alias's signature",
    {|type S = { type T; let x : T } in module M : S = { type T = Int; let x = 1 } in let y : M.T = M.x in 1|},
    Accepted,
  ),
  once(
    "A missing type member through an alias is still a missing member",
    {|type S = { type T; let x : T } in let y : S.Fake = 1 in y|},
    Marked,
  ),
  once(
    "A hidden member projected from a non-path is unknown",
    sealed_m ++ {|(M : { type T; let x : T }).x|},
    Accepted,
  ),
  once(
    "A member absent from the sealing signature is not accessible",
    sealed_m ++ {|M.y|},
    Marked,
  ),
  once(
    "Matching on a member of hidden type is checked for coverage",
    {|fun (m : { type T; let x : T }) -> case m.x | y => 1 end|},
    Accepted,
  ),
  once(
    "Matching on a list of a hidden type is checked for coverage",
    {|fun (m : { type T; let xs : [T] }) -> case m.xs | [] => 0 | y::rest => 1 end|},
    Accepted,
  ),
  /* From the reviews of the design. */
  once(
    "A recursive type that hides a type at each level",
    {|type P1(a) = + E + S({ type T; let f : a -> T; let r : P1(T) }) in let x : P1(Int) = E in (x : P1(Int))|},
    Accepted,
  ),
  once(
    "Hidden types of two levels are two types",
    {|type P1(a) = + E + S({ type T; let f : a -> T; let r : P1(T) }) in type P2(a) = + E + S({ type T; let f : T -> T; let r : P2(T) }) in let x : P1(Int) = E in (x : P2(Int))|},
    Marked,
  ),
  once(
    "A path into a sub-module beside another",
    {|type Q = { module I : { type T }; module Sub : { let y : I.T } } in fun (p : Q) -> (p.Sub.y : Int)|},
    Mismatch("p.I.T", "Int"),
  ),
  once(
    "A sub-module's function takes what the sub-module beside it has",
    {|type Q = { module I : { type T; let f : T -> Int }; module Sub : { let y : I.T } } in fun (p : Q) -> p.I.f(p.Sub.y)|},
    Accepted,
  ),
  once(
    "A parameter's member of a sub-module's type",
    {|type R = { module I : { type T; let x : T }; let y : I.T } in fun (p : R) -> p.y + 1|},
    Mismatch("p.I.T", "Int"),
  ),
  once(
    "Modules with two sub-modules are not of one type",
    {|type S = { type T; let start : T } in module A : S = { type T = Int; let start = 1 } in module Other : S = { type T = Bool; let start = true } in module P = { module Inner = A } in module Q = { module Inner = Other } in [P,Q]|},
    Marked,
  ),
  once(
    "Two modules of a signature are",
    {|type S = { type T; let start : T } in module A : S = { type T = Int; let start = 1 } in module Other : S = { type T = Bool; let start = true } in [A, Other]|},
    Accepted,
  ),
  once(
    "Modules sealed with a signature that hides the sub-module's type are",
    {|type S = { type T; let start : T } in module A : S = { type T = Int; let start = 1 } in module Other : S = { type T = Bool; let start = true } in type R = { module Inner : S } in module P : R = { module Inner = A } in module Q : R = { module Inner = Other } in [P,Q]|},
    Accepted,
  ),
  once(
    "What a module without a name hides is unknown, and a cast to a hidden type does nothing",
    {|type S = { type T; let start : T } in module A : S = { type T = { let x : Int }; let start = { let x = 1 } } in module B : S = { type T = { let x : Int; let y : Int }; let start = { let x = 2; let y = 3 } } in let id : S -> S = fun m -> m in (id(B).start : A.T)|},
    Value("{ let x = 2; let y = 3 }"),
  ),
  once(
    "A family that does not use its parameter, at two hidden types",
    {|type S = { type T; let start : T } in module A : S = { type T = Int; let start = 1 } in module Other : S = { type T = Bool; let start = true } in type F(a) = Int in module M = { module N = { type L(a) = + Z + C(F(a),L(a)) } } in let x : M.N.L(A.T) = Z in (x : M.N.L(Other.T))|},
    Accepted,
  ),
  once(
    "A family that uses it",
    {|type S = { type T; let start : T } in module A : S = { type T = Int; let start = 1 } in module Other : S = { type T = Bool; let start = true } in type F(a) = a in module M = { module N = { type L(a) = + Z + C(F(a),L(a)) } } in let x : M.N.L(A.T) = Z in (x : M.N.L(Other.T))|},
    Marked,
  ),
  once(
    "A family at two names of a module",
    {|type S = { type T; let start : T } in module A : S = { type T = Int; let start = 1 } in module Other : S = { type T = Bool; let start = true } in type F(a) = a in module M = { module N = { type L(a) = + Z + C(F(a),L(a)) } } in module B = A in let x : M.N.L(B.T) = Z in (x : M.N.L(A.T))|},
    Accepted,
  ),
  once(
    "A family at the name of another module",
    {|type S = { type T; let start : T } in module A : S = { type T = Int; let start = 1 } in module Other : S = { type T = Bool; let start = true } in type F(a) = a in module M = { module N = { type L(a) = + Z + C(F(a),L(a)) } } in module B = Other in let x : M.N.L(B.T) = Z in (x : M.N.L(A.T))|},
    Marked,
  ),
  once(
    "An unknown value at a hiding signature",
    {|let h : ? = { let x = 1 } in let m : { type T; let x : T } = h in m.x|},
    Value("1"),
  ),
  once(
    "A value of a module without a name fails in another module's function",
    {|type Counter = { type T; let start : T; let next : T -> T; let read : T -> Int } in module A : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in module O : Counter = { type T = Bool; let start = true; let next(b) = !b; let read(b) = 5 } in let start = fun (m : Counter) -> m.start in let id : Counter -> Counter = fun m -> m in A.next(start(O))|},
    FailedCast,
  ),
  once(
    "A function that casts to its argument's hidden type",
    {|type S = { type T; let x : T; let get : T -> Int } in module A : S = { type T = Int; let x = 0; let get(n) = n } in let f = fun (m : S) -> fun (z : ?) -> (z : m.T) in let g = f(A) in g(1)|},
    Value("1"),
  ),
  once(
    "A module made by a function has the types of the module in it",
    {|type Counter = { type T; let start : T; let read : T -> Int } in module A : Counter = { type T = Int; let start = 0; let read(n) = n } in let get = fun (_ : Int) -> { module Inner = A } in let p = get(0) in A.read(p.Inner.start)|},
    Value("0"),
  ),
  once(
    "A recursive family of a module at a hidden type",
    {|module P0 = { let x = 1 } in type Counter = { type T; let start : T; let next : T -> T; let read : T -> Int } in module A : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in module O : Counter = { type T = Bool; let start = true; let next(b) = !b; let read(b) = 5 } in module P = { module Inner = A; type Box(a, b) = + E + K(a, Box(a, b)) } in let b : P.Box(A.T, Int) = K(P.Inner.start, E) in (b : P.Box(P.Inner.T, Bool))|},
    Accepted,
  ),
  once(
    "A recursive family of a module at another module's hidden type",
    {|type Counter = { type T; let start : T; let next : T -> T; let read : T -> Int } in module A : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in module O : Counter = { type T = Bool; let start = true; let next(b) = !b; let read(b) = 5 } in module P = { module Inner = A; type Box(a, b) = + E + K(a, Box(a, b)) } in let b : P.Box(A.T, Int) = K(P.Inner.start, E) in (b : P.Box(O.T, Int))|},
    Marked,
  ),
  only_missing(
    "A missing hidden type is the module's only error",
    {|module M : { type T; let x : T } = { let x = 1 } in M|},
    ["T"],
  ),
  only_missing(
    "A missing hidden type with a parameter is the module's only error",
    {|module M : { type T(a); let x : T(Int) } = { let x = 1 } in M|},
    ["T"],
  ),
  only_missing(
    "A missing member of a recursive signature is the only error",
    {|type A = { let x : A } in module M : { let x : A } = { let y = 1 } in M|},
    ["x"],
  ),
  only_missing(
    "A missing member of a recursive signature that hides a type is the only error",
    {|type A = { type T; module Inner : A } in module M : A = { type T = Int } in M|},
    ["Inner"],
  ),
  only_missing(
    "A missing sub-module that hides a type is the only error",
    {|module M : { module Inner : { type T }; let y : Inner.T } = { let y = 1 } in M|},
    ["Inner"],
  ),
];

/* The order of the members of a signature says nothing. */
let any_order = [
  once(
    "A type found after a member that is of it",
    {|module A : { type T; let y : T; let z : Int } = { type T = Int; let y = 1; let z = 2 } in let b = if true then (A : { type T; let y : T; let z : ? }) else (A : { let y : ?; let z : Int; type T }) in let c : { type T; let y : Bool; let z : Int } = b in c.y && true|},
    Mismatch(
      "{ type T = b.T; let y : T; let z : Int }",
      "{ type T; let y : Bool; let z : Int }",
    ),
  ),
  once(
    "A type found before a member that is of it",
    {|module A : { type T; let y : T; let z : Int } = { type T = Int; let y = 1; let z = 2 } in let b = if true then (A : { let y : ?; let z : Int; type T }) else (A : { type T; let y : T; let z : ? }) in let c : { type T; let y : Bool; let z : Int } = b in c.y && true|},
    Mismatch(
      "{ type T = b.T; let y : T; let z : Int }",
      "{ type T; let y : Bool; let z : Int }",
    ),
  ),
  once(
    "A member read whose type comes after it",
    {|module A : { type T; let y : T; let z : Int } = { type T = Int; let y = 1; let z = 2 } in let b = if true then (A : { type T; let y : T; let z : ? }) else (A : { let y : ?; let z : Int; type T }) in (b.y : b.T)|},
    Value("1"),
  ),
];

/* A type and a module of one name in one signature: a path means the one that was
   before it, wherever the module is among the members. */
let type_and_module = [
  once(
    "A path from a type, before a module of its name",
    {|let f = fun (m : { type M = { type T = Int }; let a : M.T; module M : { type T = Bool } }) -> m.a + 1 in 1|},
    Value("1"),
  ),
  once(
    "A path from a type, before a module of its name, is not the module's",
    {|let f = fun (m : { type M = { type T = Int }; let a : M.T; module M : { type T = Bool } }) -> m.a && true in 1|},
    Mismatch("Int", "Bool"),
  ),
  once(
    "A path from a module, after a type of its name",
    {|let f = fun (m : { type M = { type T = Int }; module M : { type T = Bool }; let a : M.T }) -> m.a && true in 1|},
    Value("1"),
  ),
  once(
    "A path from a type, in a module that is sealed",
    {|module A : { type U; type M = { type T = U }; let a : M.T; module M : { type T = Bool }; let read : U -> Int } = { type U = Int; type M = { type T = U }; let a = 1; module M = { type T = Bool }; let read(n) = n + 1 } in A.read(A.a)|},
    Value("2"),
  ),
  once(
    "A path from a type, where the module comes from the other branch",
    {|let f = fun (a : { type M = { type T = Int }; let x : M.T; ? }, b : { module M : { type T = Bool }; ? }) -> (let m = if true then a else b in m.x && true) in 1|},
    Mismatch("Int", "Bool"),
  ),
];

/* A signature that hands on a type it hides to itself, against one that is written
   once unrolled: each unrolling hides another type. */
let handed_on = {
  let s = "type S(a) = { let v : a; type T; module N : S(T) } in ";
  let r = v =>
    "type R(a) = { let v : a; type T; module N : { let v : "
    ++ v
    ++ "; type T; module N : R(T) } } in ";
  [
    once(
      "A signature that hands on its hidden type, unrolled",
      s ++ r("T") ++ "let f = fun (m : S(Int)) -> (m : R(Int)) in 1",
      Value("1"),
    ),
    once(
      "The unrolled one first",
      s ++ r("T") ++ "let f = fun (m : R(Int)) -> (m : S(Int)) in 1",
      Value("1"),
    ),
    once(
      "A signature that hands on its hidden type, unrolled to another",
      s ++ r("a") ++ "let f = fun (m : S(Int)) -> (m : R(Int)) in 1",
      Marked,
    ),
  ];
};

/* A constructor is a function of its own type, and is cast where it is sealed. */
let sealed_constructors = {
  let a = "module A : { type T; let mk : Int -> T; let read : T -> Int } = { type T = + C(Int); let mk = C; let read(x) = case x | C(n) => n end } in ";
  [
    once("A sealed constructor, applied", a ++ "A.read(A.mk(1))", Value("1")),
    once(
      "A sealed constructor, of another value",
      a ++ "A.mk(true)",
      Mismatch("Bool", "Int"),
    ),
    once(
      "A sealed constructor, of an unknown value",
      a ++ "let u : ? = true in A.read(A.mk(u)) + 1",
      FailedCast,
    ),
    once(
      "A sealed constructor of a type function",
      "module A : { type T(a); let mk : poly a -> a -> T(a); let read : T(Int) -> Int } = { type T(a) = + C(a); let mk = C; let read(x) = case x | C(n) => n end } in A.read(A.mk@<Int>(1))",
      Value("1"),
    ),
    once(
      "A constructor of a hidden type",
      "module A : { type T; let mk : T -> Option(T); let x : T } = { type T = Int; let mk = Some; let x = 1 } in case A.mk(A.x) | Some(_) => 1 | None => 0 end",
      Value("1"),
    ),
  ];
};

/* A module goes out of scope, and its hidden type with what is left of it. */
let leaving = [
  once(
    "A member before the module it is of",
    {|module P = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in { let a = A.start; module J = A }) in P.a && true|},
    Mismatch("P.J.T", "Bool"),
  ),
  once(
    "A member before the module it is of, read by it",
    {|module P = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in { let a = A.start; module J = A }) in P.J.read(P.a)|},
    Value("1"),
  ),
  once(
    "Two modules, each before a member of the other",
    {|module R = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in module B : { type T; let start : T; let read : T -> Int } = { type T = Bool; let start = true; let read(b) = if b then 1 else 0 } in { module P = { let b = B.start; module K = A }; module Q = { let a = A.start; module J = B } }) in R.P.b + 1|},
    Mismatch("R.Q.J.T", "Int"),
  ),
  once(
    "Two modules, each read by the other",
    {|module R = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in module B : { type T; let start : T; let read : T -> Int } = { type T = Bool; let start = true; let read(b) = if b then 1 else 0 } in { module P = { let b = B.start; module K = A }; module Q = { let a = A.start; module J = B } }) in (R.P.K.read(R.Q.a), R.Q.J.read(R.P.b))|},
    Value("(1, 1)"),
  ),
  once(
    "In an option, another value",
    {|let opt = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in let o : Option({ module I1 : { type T = A.T; let start : T; let read : T -> Int }; module I2 : { type T = A.T; let start : T; let read : T -> Int } }) = Some({ module I1 = A; module I2 = A }) in o) in case opt | None => 0 | Some(m) => m.I1.read(true) end|},
    Mismatch("Bool", "m.I1.T"),
  ),
  once(
    "In an option, its own value",
    {|let opt = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in let o : Option({ module I1 : { type T = A.T; let start : T; let read : T -> Int }; module I2 : { type T = A.T; let start : T; let read : T -> Int } }) = Some({ module I1 = A; module I2 = A }) in o) in case opt | None => 0 | Some(m) => m.I1.read(m.I2.start) end|},
    Value("1"),
  ),
  once(
    "In a type function, another value",
    {|let g = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in typfun a -> { module I1 = A; module I2 = A }) in let m = g@<Int> in m.I1.read(true)|},
    Mismatch("Bool", "m.I1.T"),
  ),
  once(
    "In a type function, its own value",
    {|let g = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in typfun a -> { module I1 = A; module I2 = A }) in let m = g@<Int> in m.I1.read(m.I2.start)|},
    Value("1"),
  ),
  once(
    "In a sum",
    {|let s = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in type R = + C({ module I1 : { type T = A.T; let start : T; let read : T -> Int }; module I2 : { type T = A.T; let start : T; let read : T -> Int } }) + D in let c : R = C({ module I1 = A; module I2 = A }) in c) in case s | C(m) => m.I1.read(true) | D => 0 end|},
    Mismatch("Bool", "m.I1.T"),
  ),
  once(
    "In a recursive sum",
    {|let s = (module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in type R = + C({ module I1 : { type T = A.T; let start : T; let read : T -> Int }; module I2 : { type T = A.T; let start : T; let read : T -> Int } }, R) + D in let c : R = C({ module I1 = A; module I2 = A }, D) in c) in case s | C(m, _) => m.I1.read(true) | D => 0 end|},
    Mismatch("Bool", "m.I1.T"),
  ),
];

/* A hole in a signature stands for members a value may have. */
let holes = [
  once(
    "A value with more members where the other branch has none",
    {|let m : { let x : Int; ? } = { let x = 1; let y = 2 } in let n = if true then m else { let x = 1 } in (n, n == { let x = 1 })|},
    Value("({ let x = 1 }, true)"),
  ),
];

/* `type T(a) = ?` meets a hidden `type T(a)`, as `type T = ?` does `type T`. */
let unknown_with_parameters = [
  once(
    "Unknown with a parameter",
    {|let f = fun (m : { type T(a); let x : T(Int) }) -> 1 in let g = fun (m : { type T(a) = ?; let x : ? }) -> f(m) in 1|},
    Value("1"),
  ),
  once(
    "Unknown with a parameter too many",
    {|let f = fun (m : { type T(a); let x : T(Int) }) -> 1 in let g = fun (m : { type T(a, b) = ?; let x : ? }) -> f(m) in 1|},
    Marked,
  ),
];

/* A sub-module of a recursive signature. Its hidden types are its own, and there is no end of modules in modules. */
let recursive = [
  once(
    "A recursive sub-module sealed",
    {|type Inner = { type T; let x : T; let read : T -> Int; let next : () -> Inner } in let mk : () -> Inner = fun () -> { type T = Int; let x = 0; let read(n) = n + 1; let next = mk } in module P : { module I : Inner } = { module I = { type T = Int; let x = 0; let read(n) = n + 1; let next = mk } } in P.I.read(P.I.x)|},
    Value("1"),
  ),
  once(
    "A recursive sub-module by another name",
    {|type Inner = { type T; let x : T; let read : T -> Int; let next : () -> Inner } in let mk : () -> Inner = fun () -> { type T = Int; let x = 0; let read(n) = n + 1; let next = mk } in module P : { module I : Inner } = { module I = mk() } in module Q = { module Sub = P } in P.I.read(Q.Sub.I.x)|},
    Value("1"),
  ),
  once(
    "A recursive sub-module with another member",
    {|type Inner = { type T; let x : T; let read : T -> Int; let next : () -> Inner } in let mk : () -> Inner = fun () -> { type T = Int; let x = 0; let read(n) = n + 1; let next = mk } in module P : { module I : Inner; let y : I.T } = { module I = { type T = Bool; let x = true; let read(b) = 5; let next = mk; let extra = 1 }; let y = false } in P.I.read(P.y)|},
    Value("5"),
  ),
  once(
    "A module in a module of its own signature",
    {|type S = { type T; let x : T; module N : S } in let f = fun (n : S) -> (module P : { let k : Int; module N : S } = { let k = 1; let j = 2; module N = n } in P.k) in 1|},
    Value("1"),
  ),
  once(
    "Two signatures, each with a module of the other",
    {|type A = { type T; let x : T; module B : { type U; let y : U; let z : T; module A : A } } in let f = fun (n : A) -> (module P : { module I : A } = { module I = n } in module Q = { module J = P.I } in (P.I.x : Q.J.T)) in 1|},
    Value("1"),
  ),
  once(
    "Two signatures, each with a module of the other, and two types",
    {|type A = { type T; let x : T; module B : { type U; let y : U; let z : T; module A : A } } in let f = fun (n : A) -> (module P : { module I : A } = { module I = n } in (P.I.B.y : P.I.T)) in 1|},
    Mismatch("P.I.B.U", "P.I.T"),
  ),
  once(
    "A signature whose argument grows",
    {|type S(a) = { type T; let x : T; let v : a; module N : S((a, a)) } in let f = fun (n : S(Int)) -> (module P : { module I : S(Int) } = { module I = n } in module Q = { module J = P } in (P.I.x : Q.J.I.T)) in 1|},
    Value("1"),
  ),
  once(
    "Two modules of one recursive signature",
    {|type A = { type T; let x : T; let b : () -> { type U; let y : U; let a : () -> A } } in let a : () -> A = fun () -> { type T = Int; let x = 1; let b = fun () -> { type U = Bool; let y = true; let a = a } } in module P : { module I : A; module J : A } = { module I = a(); module J = a(); let extra = 1 } in module Q = { module K = P } in ((P.I.x : Q.K.I.T), (P.J.x : P.I.T))|},
    Mismatch("P.J.T", "P.I.T"),
  ),
  once(
    "A sealed member of another type than the hidden one",
    {|module M = { type T = Int; let x = true; let e = 1 } in module P : { type T; let x : T } = M in 1|},
    Mismatch(
      "{ type T = Int; let x : Bool; let e : Int }",
      "{ type T; let x : T }",
    ),
  ),
  once(
    "A sealed type with a parameter too many",
    {|module M = { type T(a) = a; let e = 1 } in module P : { type T } = M in 1|},
    Mismatch("{ type T = abs a -> a; let e : Int }", "{ type T }"),
  ),
];

/* A module gets its signature also under a label. */
let labels = [
  once(
    "A labeled part of a tuple",
    {|module M = { let x = 1; let y = 2 } in let p : (a={ let x : Int }, b=Int) = (a=M, b=3) in p.a|},
    Value("{ let x = 1 }"),
  ),
];

/* A type in a pattern that names a module bound before it there. Outside, it is unknown, however the function takes its arguments. */
let patterns = [
  once(
    "A constructor of a type of the module bound before",
    {|let f = fun (m : { type T = + A + B }, A : m.T) -> 1 in f|},
    Marked,
  ),
  once(
    "The only constructor of a type of the module bound before",
    {|let f = fun (m : { type T = + A }, A : m.T) -> 1 in let m : { type T = + A } = { type T = + A } in let a : m.T = A in f(m, a)|},
    Value("1"),
  ),
  once(
    "A constructor of a type of the module bound before, in a let",
    {|let g = fun (q : ?) -> let (n : { type T = + A + B }, A : n.T) = q in 1 in g|},
    Marked,
  ),
  once(
    "A value of the module, both at once",
    {|let f = fun (m : { type T; let start : T; let read : T -> Int }, y : m.T) -> m.read(y) in module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in f(A, A.start)|},
    Value("1"),
  ),
  once(
    "A value of the module, one by one",
    {|let f = fun (m : { type T; let start : T; let read : T -> Int }) -> fun (y : m.T) -> m.read(y) in module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in f(A)(A.start)|},
    Value("1"),
  ),
  once(
    "Another value, both at once",
    {|let f = fun (m : { type T; let start : T; let read : T -> Int }, y : m.T) -> m.read(y) in module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in f(A, true)|},
    FailedCast,
  ),
  once(
    "Another value, one by one",
    {|let f = fun (m : { type T; let start : T; let read : T -> Int }) -> fun (y : m.T) -> m.read(y) in module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in f(A)(true)|},
    FailedCast,
  ),
];

/* A module and one in it go out of scope together, in either order. */
let members_first = [
  once(
    "The one in it first",
    {|let (c, b) = (module P = { module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } } in (P.A, P)) in c.read(b.A.start)|},
    Value("1"),
  ),
  once(
    "The one in it last",
    {|let (b, c) = (module P = { module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } } in (P, P.A)) in c.read(b.A.start)|},
    Value("1"),
  ),
];

/* A member written before the type it is to have is checked once that is known. */
let awaited = [
  once(
    "Another value before the type",
    {|module A : { type T; let y : T; let read : T -> Int } = { let y = true; type T = Int; let read(n : T) = n + 1 } in A.read(A.y)|},
    Mismatch(
      "{ let y : Bool; type T = Int; let read : T -> Int }",
      "{ type T; let y : T; let read : T -> Int }",
    ),
  ),
  once(
    "Another value before the last type of the name",
    {|module A : { type T; let y : T; let read : T -> Int } = { type T = Bool; let y = true; type T = Int; let read(n : T) = n + 1 } in A.read(A.y)|},
    Marked,
  ),
  once(
    "A value of the type before it",
    {|module A : { type T; let y : T; let read : T -> Int } = { let y = 1; type T = Int; let read(n : T) = n + 1 } in A.read(A.y)|},
    Value("2"),
  ),
  once(
    "Another value before the module the type is in",
    {|module A : { module I : { type T; let read : T -> Int }; let y : I.T } = { let y = true; module I = { type T = Int; let read(n) = n + 1 } } in A.I.read(A.y)|},
    Marked,
  ),
];

/* Each step on the way to the value is without marks too: a function is of the
   type it was cast to last. */
let steps = [
  test_case(
    "The steps of a function cast to a type of another domain", `Quick, () =>
    List.iter(
      [
        "let f = fun (x : Int) -> x + 1 in let g : ? -> Int = f in let h : Bool -> Int = g in 1",
        "let id = fun (m : { type T; let f : T -> Int }) -> m in module A : { type T; let f : T -> Int } = { type T = Int; let f(n : T) = n + 1 } in let h : Bool -> Int = id(A).f in 1",
      ],
      ~f=source =>
      check_program(~reread=true, source, Value("1"))
    )
  ),
];

/* Of the names that a signature has for one hidden type, any can be the one that hides it. */
let either_hides = [
  once(
    "The other name hides it in the signature expected",
    {|let x : { type T; type U = T; let t : T; let u : U } = { type T = Int; type U = T; let t = 1; let u = 2 } in let f = fun (m : { type U; type T = U; let t : T; let u : U }) -> 1 in f((x : { type T; type U = T; let t : T; let u : U }))|},
    Value("1"),
  ),
  once(
    "Another module hides it in the signature expected",
    {|module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in let f = fun (m : { module J : { type T; let start : T }; module I : { type T = J.T; let start : T } }) -> 1 in f(({ module I = A; module J = A } : { module I : { type T; let start : T }; module J : { type T = I.T; let start : T } }))|},
    Value("1"),
  ),
  once(
    "Another module hides it in the other branch",
    {|module A : { type T; let start : T; let read : T -> Int } = { type T = Int; let start = 0; let read(n) = n + 1 } in module P = { module I = A; module J = A } in let b = if true then (P : { module I : { type T; let start : T }; module J : { type T = I.T; let start : T } }) else (P : { module J : { type T; let start : T }; module I : { type T = J.T; let start : T } }) in (b.I.start : b.J.T)|},
    Value("0"),
  ),
  once(
    "A module in a module hides it in the other branch",
    {|module P = { module K = { type U = Int; let u = 1 }; module L = { module M = { type T = Int; let read = fun (x : (Int, Int)) -> 2 }; let v = 3 } } in let b = if true then (P : { module K : { type U; let u : U }; module L : { module M : { type T = K.U; let read : (T, K.U) -> Int }; let v : M.T } }) else (P : { module L : { module M : { type T; let read : (T, T) -> Int }; let v : M.T }; module K : { type U = L.M.T; let u : L.M.T } }) in b.L.M.read(b.K.u, b.L.v)|},
    Value("2"),
  ),
  once(
    "Two hidden types, where the signature expected has one",
    {|let f = fun (m : { type U; type T = U }) -> 1 in f(({ type T = Int; type U = Int } : { type T; type U }))|},
    Marked,
  ),
  once(
    "A hidden type, where the signature expected has two",
    {|let f = fun (m : { type T; type U }) -> 1 in f(({ type T = Int; type U = T } : { type T; type U = T }))|},
    Marked,
  ),
];

/* A signature can have a type and a module of one name. What it hides is the
   type. */
let beside_a_module = [
  program(
    "A module of a hidden type's name is reached through a signature",
    "type S = { type T; module T : { type U = Int } } in let x : S.T.U = 1 in x",
    always(Value("1")),
  ),
];

let tests = (
  "Statics.HiddenTypes",
  List.concat([
    same_module,
    hidden,
    nameless,
    sealing,
    narrowing,
    together,
    reviews,
    one_way,
    any_order,
    type_and_module,
    handed_on,
    sealed_constructors,
    leaving,
    holes,
    unknown_with_parameters,
    recursive,
    labels,
    patterns,
    members_first,
    awaited,
    steps,
    either_hides,
    beside_a_module,
  ]),
);
