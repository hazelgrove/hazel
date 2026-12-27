open Language;
open Test_ModuleDesign;

/* Each example checks both the type and the value, or all its errors. */

type gives =
  | Gives({
      ty: string,
      value: string,
    })
  /* As in Test_ModuleDesign: each error once, the term and what is said. */
  | Errors(list(string));

type row = {
  name: string,
  program: string,
  gives,
  /* What it gives once a function's result can have a type of its parameter,
     and a call of a module's maker is a path: `makeSet(Up).S`. */
  later: option(gives),
  /* An equivalent spelling with an explicit signature. */
  stands_for: option(string),
  /* Another answer that is reasonable too, not the one proposed. */
  instead: option(gives),
};

let row = (~later=?, ~instead=?, ~stands_for=?, name, program, gives) => {
  name,
  program,
  gives,
  later,
  stands_for,
  instead,
};

let int = value =>
  Gives({
    ty: "Int",
    value,
  });

let counter = "type Counter = { type T; let start : T; let next : T -> T; let read : T -> Int } in\n";
let a =
  counter
  ++ "module A : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in\n";
let two =
  a
  ++ "module O : Counter = { type T = Bool; let start = true; let next(b) = !b; let read(b) = if b then 1 else 0 } in\n";
let same =
  a
  ++ "module B : Counter = { type T = Int; let start = 5; let next(n) = n + 1; let read(n) = n } in\n";
let make =
  counter
  ++ "let make = fun (n : Int) -> ({ type T = Int; let start = n; let next(k) = k + 1; let read(k) = k } : Counter) in\n";
let local = "module M : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in ";
let ordering = "type Ord = { type T; let less : (T, T) -> Bool; let one : T } in\nmodule Up : Ord = { type T = Int; let less(x, y) = x < y; let one = 1 } in\nlet makeSet = fun (o : Ord) ->\n  module S : { type S; let empty : S; let add : (o.T, S) -> S; let size : S -> Int } =\n    { type S = [o.T]; let empty = []; let add(x, s) = x :: s; let size(s) = case s | [] => 0 | _ :: _ => 1 end } in\n  S in\n";
let ids = "type Id = { type T; let of_int : Int -> T; let show : T -> Int } in\nmodule Plain = { type T = Int; let of_int = fun (n : Int) -> (n : T); let show = fun (n : T) -> (n : Int) } in\n";
let stack = "module Stack : { type T(a); let empty : poly a -> T(a); let push : poly a -> (a, T(a)) -> T(a) } =\n  { type T(a) = [a]; let empty = typfun a -> ([] : [a]); let push = typfun a -> fun (x : a, s : [a]) -> x :: s } in\n";
let bag = "module Bag : { type Elem = Int; type T; let empty : T; let add : (Elem, T) -> T; let sum : T -> Elem } =\n  { type Elem = Int; type T = [Int]; let empty = []; let add(x, b) = x :: b; let sum(b) = case b | [] => 0 | x :: _ => x end } in\n";
let set = "module Set : { type T; let empty : T; let add : (Int, T) -> T } =\n  { type T = [Int]; let empty = []; let add(x, s) = x :: s } in\n";

let db = "module Db : { type T; let get : T -> Int; let put : Int -> T } = { type T = Int; let get(n) = n; let put(n) = n } in\n";
let views =
  db
  ++ "type Reader(t) = { let get : t -> Int } in type Writer(t) = { let put : Int -> t } in module Read : Reader(Db.T) = Db in module Write : Writer(Db.T) = Db in ";
let programs: list((string, list(row))) = [
  (
    "hiding at all",
    [
      row(
        "a hidden type is not its definition",
        a ++ "A.start + 1",
        Errors(["A.start: Expecting type Int but got inconsistent type A.T"]),
      ),
      row(
        "the module lacks the type",
        "module M : { type T; let x : T } = { let x = 1 } in\nM.x",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: T",
        ]),
      ),
      row(
        "a member that does not fit the definition",
        "module M : { type T; let x : T } = { type T = Int; let x = true } in\n1",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      row(
        "a member that the signature leaves out",
        "module M : { let x : Int } = { let x = 1; let y = 2 } in\nM.y",
        Errors(["y: Module has no member y; its members are x"]),
      ),
      row(
        "a hole hides nothing",
        "module M : { type T = ?; let x : T } = { type T = Int; let x = 1 } in\nM.x + 1",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
    ],
  ),
  (
    "the module's own functions",
    [
      row(
        "its own functions",
        a ++ "A.read(A.next(A.start))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a function of the user",
        a
        ++ "let twice = fun (x : A.T) -> A.next(A.next(x)) in\nA.read(twice(A.start))",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
    ],
  ),
  (
    "what an outsider may not do",
    [
      row(
        "a constant for a hidden type",
        a ++ "let x : A.T = 1 in\nA.read(x)",
        Errors(["1: Expecting type A.T but got inconsistent type Int"]),
      ),
      row(
        "a constructor of the hidden type",
        "module M : { type Tree; let x : Tree } = { type Tree = + Leaf + Node(Int); let x = Leaf } in\ncase M.x | Leaf => 0 | Node(n) => n end",
        Errors([
          "Leaf: Constructor is not defined",
          "Node: Constructor is not defined",
        ]),
      ),
      row(
        "the type by the signature's name",
        a ++ "let x : Counter.T = A.start in\nA.read(x)",
        Errors([
          "T: The signature hides T, so only a module has it; name it through a module of that signature, as M.T",
        ]),
      ),
    ],
  ),
  (
    "two modules with one signature",
    [
      row(
        "with one definition",
        same ++ "A.read(B.start)",
        Errors(["B.start: Expecting type A.T but got inconsistent type B.T"]),
      ),
      row(
        "in a list",
        "type S = { type T; let x : T } in\nmodule A : S = { type T = Int; let x = 1 } in\nmodule O : S = { type T = Bool; let x = true } in\n[A, O]",
        Gives({
          ty: "[{ type T; let x : T }]",
          value: "[{ type T = ?; let x = 1:? }, { type T = ?; let x = true:? }]",
        }),
      ),
    ],
  ),
  (
    "second names",
    [
      row(
        "module B = A",
        a ++ "module B = A in\nB.read(A.next(B.start))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a second name for a sealed sibling",
        a
        ++ "module P = { module I : Counter = A; module J = I } in P.I.read(P.J.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "two exports of one local module",
        counter
        ++ "module P = ("
        ++ local
        ++ "{ module I = M; module J = M }) in P.I.read(P.J.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "in a module",
        a ++ "module P = { module Inner = A } in\nA.read(P.Inner.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a signature hides anew",
        a ++ "module B : Counter = A in\nA.read(B.start)",
        Errors(["B.start: Expecting type A.T but got inconsistent type B.T"]),
      ),
    ],
  ),
  (
    "made in a function, an if, a list",
    [
      row(
        "an if",
        two ++ "let m = if true then A else O in\nm.read(m.next(m.start))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an if is neither module",
        two ++ "let m = if true then A else O in\nA.read(m.start)",
        Errors(["m.start: Expecting type A.T but got inconsistent type m.T"]),
      ),
      row(
        "two of a list",
        two ++ "case [A, O] | [m, n] => m.read(n.start) | _ => 0 end",
        Errors(["n.start: Expecting type m.T but got inconsistent type n.T"]),
      ),
      row(
        "made by a function",
        make ++ "let a = make(1) in\na.read(a.next(a.start))",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "made twice by one call",
        make ++ "let a = make(1) in\nlet b = make(1) in\na.read(b.start)",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "made, and used without a name",
        make ++ "make(1).start + 1",
        Errors([
          "make(1).start: Expecting type Int but got inconsistent type make(1).T",
        ]),
      ),
    ],
  ),
  (
    "a module as an argument and as a result",
    [
      row(
        "an argument",
        a ++ "let f = fun (m : Counter) -> m.read(m.next(m.start)) in\nf(A)",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an argument with another member",
        "let f = fun (m : { let x : Int }) -> m.x in\nmodule W = { let x = 1; let y = 2 } in\nf(W)",
        Errors([
          "W: Expecting type { let x:Int } but got inconsistent type { let x:Int; let y:Int }; to leave out its other members, write the signature at the module, e.g. (m : S)",
        ]),
      ),
      row(
        "a result is not the argument",
        a
        ++ "let id : Counter -> Counter = fun m -> m in\nlet a = id(A) in\nA.read(a.start)",
        Errors(["a.start: Expecting type A.T but got inconsistent type a.T"]),
      ),
      row(
        "a result of the argument's type",
        a ++ "let first = fun (m : Counter) -> m.start in\nA.read(first(A))",
        Errors([
          "m.start: Type m.T is hidden, and m is not in scope outside; return it in a module together with m",
        ]),
      ),
      row(
        "a set of an ordering's type",
        ordering ++ "let s = makeSet(Up) in\ns.size(s.add(Up.one, s.empty))",
        Errors([
          "S: Type o.T is hidden, and o is not in scope outside; return it in a module together with o",
        ]),
      ),
      row(
        "arguments of the argument's type",
        "type Ord = { type T; let less : (T, T) -> Bool; let one : T } in\nmodule Up : Ord = { type T = Int; let less(x, y) = x < y; let one = 1 } in\nlet larger = fun (o : Ord, x : o.T, y : o.T) -> if o.less(x, y) then y else x in\nlarger(Up, Up.one, Up.one)",
        Errors(["o.T: Type o.T is hidden, and o is not in scope outside"]),
      ),
    ],
  ),
  (
    "a hidden type that leaves its scope",
    [
      row(
        ~instead=
          Gives({
            ty: "Int",
            value: "1",
          }),
        "a value",
        counter ++ "let x = (" ++ local ++ "M.start) in\n1",
        Errors([
          "M.start: Type M.T is hidden, and M is not in scope outside; return it in a module together with M",
        ]),
      ),
      row(
        ~instead=
          Gives({
            ty: "Int",
            value: "0",
          }),
        "a value and the function for it",
        counter ++ "let (s, r) = (" ++ local ++ "(M.start, M.read)) in\nr(s)",
        Errors([
          "(M.start, M.read): Type M.T is hidden, and M is not in scope outside; return it in a module together with M",
        ]),
      ),
      row(
        "with its module",
        counter
        ++ "module P = ("
        ++ local
        ++ "{ module I = M; let z = M.start }) in\nP.I.read(P.z)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "another name is left",
        a ++ "let x = (module B = A in B.start) in\nA.read(x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        ~instead=
          Errors([
            "A.next(A.start): Type A.T is hidden, and A is not in scope outside; return it in a module together with A",
          ]),
        "the result of the program",
        a ++ "A.next(A.start)",
        Gives({
          ty: "A.T",
          value: "1",
        }),
      ),
    ],
  ),
  (
    "inside other types",
    [
      row(
        "a tuple with labels",
        a ++ "let t : (c=Int, n=Int) = (c=A.start, n=1) in\nt.c",
        Errors(["A.start: Expecting type Int but got inconsistent type A.T"]),
      ),
      row(
        "a list",
        a
        ++ "case [A.start, A.next(A.start)] | _ :: x :: _ => A.read(x) | _ => 9 end",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a hidden type with a parameter",
        stack
        ++ "let s : Stack.T(Bool) = Stack.push@<Int>(3, Stack.empty@<Int>) in\n1",
        Errors([
          "Stack.push @< Int > (3, Stack.empty @< Int >): Expecting type Stack.T(Bool) but got inconsistent type Stack.T(Int)",
        ]),
      ),
    ],
  ),
  (
    "one type shown and one hidden",
    [
      row(
        "the shown one",
        bag ++ "Bag.sum(Bag.add(3, Bag.empty)) + 1",
        Gives({
          ty: "Int",
          value: "4",
        }),
      ),
      row(
        "the hidden one",
        bag ++ "3 :: Bag.empty",
        Errors([
          "Bag.empty: Expecting type [Int] but got inconsistent type Bag.T",
        ]),
      ),
    ],
  ),
  (
    "printing, equality, ?",
    [
      row(
        "a module",
        "module A : { type T; let start : T } = { type T = Int; let start = 0 } in\nA",
        Gives({
          ty: "{ type T; let start : T }",
          value: "{ type T = ?; let start = 0:? }",
        }),
      ),
      row(
        ~instead=
          Gives({
            ty: "Bool",
            value: "false",
          }),
        "equality",
        set
        ++ "Set.add(1, Set.add(2, Set.empty)) == Set.add(2, Set.add(1, Set.empty))",
        Errors([
          "Set.add(1, Set.add(2, Set.empty)) == Set.add(2, Set.add(1, Set.empty)): Values of type Set.T cannot be compared: Set hides what the type is",
        ]),
      ),
      row(
        "through ?",
        a ++ "(A.start : ?) + 1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
    ],
  ),
  (
    "sharing a type between views",
    [
      row(
        "views hiding the same member independently",
        db
        ++ "module Read : { type T; let get : T -> Int } = Db in module Write : { type T; let put : Int -> T } = Db in Read.get(Write.put(3))",
        Errors([
          "Write.put(3): These signatures hide T separately; write type T = Db.T or make the type a parameter of the signature",
        ]),
      ),
      row(
        "sets made with different orders after the maker leaves",
        "type Order = { let before : (Int,Int) -> Bool } in type Set = { type T; let empty : T; let add : (Int,T) -> T } in let (up, down) = (let make = fun (o : Order) -> ({type T = [Int]; let empty = []; let add(x,s) = if o.before(x,0) then x :: s else s} : Set) in (make({let before(x,y) = x < y}), make({let before(x,y) = y < x}))) in up.add(1,down.empty)",
        Errors([
          "down.empty: Expecting type up.T but got inconsistent type down.T",
        ]),
      ),
      row(
        "read what the other view wrote",
        views ++ "Read.get(Write.put(3))",
        Gives({
          ty: "Int",
          value: "3",
        }),
      ),
      row(
        "the parameter is still hidden",
        views ++ "Read.get(3)",
        Errors(["3: Expecting type Db.T but got inconsistent type Int"]),
      ),
      row(
        "read and write with a manifest member",
        db
        ++ "module Read : { type T = Db.T; let get : T -> Int } = Db in module Write : { type T = Db.T; let put : Int -> T } = Db in Read.get(Write.put(4))",
        Gives({
          ty: "Int",
          value: "4",
        }),
      ),
    ],
  ),
  (
    "to tell two answers apart",
    [
      row(
        "a value of one call and the function of another",
        counter
        ++ "let f = fun (n : Int) -> (module M : Counter = { type T = Int; let start = n; let next(k) = k + 1; let read(k) = k } in (M.start, M.read)) in\nlet (s, _) = f(1) in\nlet (_, r) = f(2) in\nr(s)",
        Errors([
          "(M.start, M.read): Type M.T is hidden, and M is not in scope outside; return it in a module together with M",
        ]),
      ),
      row(
        "a result of another argument's type",
        two ++ "let first = fun (m : Counter) -> m.start in\nA.read(first(O))",
        Errors([
          "m.start: Type m.T is hidden, and m is not in scope outside; return it in a module together with m",
        ]),
      ),
      row(
        "a set of an ordering's type, a wrong element",
        ordering ++ "let s = makeSet(Up) in\ns.size(s.add(true, s.empty))",
        Errors([
          "S: Type o.T is hidden, and o is not in scope outside; return it in a module together with o",
        ]),
      ),
      row(
        ~instead=
          Gives({
            ty: "Int",
            value: "2",
          }),
        "made twice by calls that say the same, of no name or constant",
        make
        ++ "let a = make(1 + 1) in\nlet b = make(1 + 1) in\na.read(b.start)",
        Errors(["b.start: Expecting type a.T but got inconsistent type b.T"]),
      ),
      row(
        "made by two calls",
        make ++ "let a = make(1) in\nlet b = make(2) in\na.read(b.start)",
        Errors(["b.start: Expecting type a.T but got inconsistent type b.T"]),
      ),
      row(
        ~instead=
          Gives({
            ty: "Int",
            value: "7",
          }),
        "one module by one signature, twice",
        ids
        ++ "module UserId : Id = Plain in\nmodule OrderId : Id = Plain in\nOrderId.show(UserId.of_int(7))",
        Errors([
          "UserId.of_int(7): Expecting type OrderId.T but got inconsistent type UserId.T",
        ]),
      ),
      row(
        "equality of a hidden type that is a function's",
        "module M : { type T; let x : T } = { type T = Int -> Int; let x = fun n -> n } in\nM.x == M.x",
        Errors([
          "M.x == M.x: Values of type M.T cannot be compared: M hides what the type is",
        ]),
      ),
      row(
        "a module written out as an argument, with another member",
        "let f = fun (m : { let x : Int }) -> m.x in\nf({ let x = 1; let y = 2 })",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "helper beside a hidden type",
        "let f = fun (m : { type T; let x : T }) -> 1 in f({ type T = Int; let helper = 1; let x = helper })",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "helper beside a nested hidden type",
        "let f = fun (m : { module I : { type T; let x : T } }) -> 1 in f({ module I = { type T = Int; let helper = 1; let x = helper } })",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an existing module needs an explicit signature",
        "let f = fun (m : { type T; let x : T }) -> 1 in module W = { type T = Int; let helper = 1; let x = helper } in f(W)",
        Errors([
          "W: Expecting type { type T; let x:T } but got inconsistent type { type T = Int; let helper:Int; let x:Int }; to leave out its other members, write the signature at the module, e.g. (m : S)",
        ]),
      ),
      row(
        "a value of unknown type at a hidden type",
        a ++ "let h : ? = true in\nlet x : A.T = h in\n1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a value of unknown type, given to the module",
        a ++ "let h : ? = true in\nA.read(h)",
        Gives({
          ty: "Int",
          value: "true:T",
        }),
      ),
      row(
        ~instead=
          Gives({
            ty: "Int",
            value: "0",
          }),
        "in a tuple with its module",
        counter ++ "let (m, s) = (" ++ local ++ "(M, M.start)) in\nm.read(s)",
        Errors([
          "(M, M.start): Type M.T is hidden, and M is not in scope outside; return it in a module together with M",
        ]),
      ),
      row(
        "arguments of the argument's type, a wrong one",
        "type Ord = { type T; let less : (T, T) -> Bool; let one : T } in\nmodule Up : Ord = { type T = Int; let less(x, y) = x < y; let one = 1 } in\nlet larger = fun (o : Ord, x : o.T, y : o.T) -> if o.less(x, y) then y else x in\nlarger(Up, Up.one, true)",
        Errors(["o.T: Type o.T is hidden, and o is not in scope outside"]),
      ),
    ],
  ),
];

let show =
  fun
  | Gives({ ty, value }) => [ty, value]
  | Errors(errors) => errors;

let given = (program: string): gives => {
  let exp = read(program);
  switch (outcome_of(~around_a_hole=false, exp)) {
  | Unread(errors)
  | Errors(errors) => Errors(errors)
  | Runs(value)
  | Runs_around_a_hole(value) =>
    Gives({
      ty:
        Test_Statics_Prelude.(synthesized_type(statics(exp), exp))
        |> Option.value_map(~default="no type", ~f=Typ.pretty_print)
        |> on_one_line,
      value,
    })
  };
};

/* What the stepper shows with the settings a user starts with, which leave out
   casts and the steps that only cast. */
let shown_steps = (program: string): list(string) => {
  let settings = CoreSettings.on;
  let show = exp =>
    Haz3lcore.ExpToSegment.exp_to_segment(
      ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
      ~settings=
        Haz3lcore.ExpToSegment.Settings.of_core(~inline=true, settings),
      exp,
    )
    |> Haz3lcore.Printer.of_segment(~holes="?")
    |> on_one_line;
  let rec go = (fuel, exp) =>
    switch (EvaluatorStep.get_status(~settings, exp, Environment.empty)) {
    | AvailableSteps([]) => [show(exp)]
    | AutoStep(_)
    | AvailableSteps(_) when fuel == 0 =>
      Alcotest.fail("Stepping did not finish: " ++ program)
    | AutoStep(step)
    | AvailableSteps([step, ..._]) =>
      let hidden =
        Transition.should_hide_step_kind(
          ~settings=settings.evaluation,
          EvaluatorStep.get_step_kind(step),
        );
      let rest =
        EvaluatorStep.take_step(step)
        |> Option.value_map(~default=[], ~f=go(fuel - 1));
      hidden ? rest : [show(exp), ...rest];
    };
  go(100, Test_Evaluator_Prelude.elaborate(read(program)));
};

/* The stepper takes the same steps where a type is hidden as where the signature
   gives it: a module that is given its signature shows `type T = ?` then. */
let steps_where_hidden =
  Alcotest.test_case(
    "the steps where a type is hidden",
    `Quick,
    () => {
      let program = a ++ "A.read(A.next(A.start))";
      let with_t = (t, s) =>
        String.substr_replace_all(s, ~pattern="type T;", ~with_=t);
      let without_definitions =
        String.substr_replace_all(
          ~pattern="type T = Int;",
          ~with_="type T = ?;",
        );
      Alcotest.(check(list(string)))(
        program,
        shown_steps(with_t("type T = Int;", program))
        |> List.map(~f=without_definitions),
        shown_steps(program) |> List.map(~f=without_definitions),
      );
    },
  );

let named_rows = groups =>
  List.concat_map(groups, ~f=((group, rows)) =>
    List.map(rows, ~f=row => (group ++ ": " ++ row.name, row))
  );

/* A written signature knows only that the label is absent. An inferred
   one also knows why. Keep checking the precise diagnostic in the row. */
let observation =
  fun
  | Gives({ value, _ }) => [("value", value)]
  | Errors(errors) =>
    List.map(errors, ~f=error =>
      switch (String.lsplit2(error, ~on=':')) {
      | Some((site, message))
          when
            String.is_substring(message, ~substring=" is private to ")
            || String.is_substring(
                 message,
                 ~substring="Module has no member ",
               ) => (
          site,
          "missing member",
        )
      | _ => ("error", error)
      }
    );

let case = ((name, { program, gives, later, instead, stands_for, _ })) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let actual = given(program);
      Option.iter(stands_for, ~f=source =>
        Alcotest.(check(list(pair(string, string))))(
          source,
          observation(given(source)),
          observation(actual),
        )
      );
      let or_else = (what, gives) =>
        Option.value_map(gives, ~default="", ~f=gives =>
          Printf.sprintf(
            "\n(%s: %s)",
            what,
            String.concat(~sep="; ", show(gives)),
          )
        );
      Alcotest.(check(list(string)))(
        program
        ++ or_else("with functions that depend on modules", later)
        ++ or_else("the other answer", instead),
        show(gives),
        show(actual),
      );
    },
  );

let cases =
  List.map(named_rows(programs), ~f=case)
  @ [
    steps_where_hidden,
    Alcotest.test_case("a second module of the same name", `Quick, () =>
      Alcotest.(check(list(string)))(
        "shadow",
        ["z: Expecting type A.T but got the type of another A"],
        show(given(a ++ "let z = A.start in " ++ a ++ "A.read(z)")),
      )
    ),
    Alcotest.test_case(
      "a named implementation of a dependent signature", `Quick, () =>
      Alcotest.(check(list(string)))(
        "seal",
        ["Int", "2"],
        show(
          given(
            "let m = { type T = Int; type P = (T, Int); let n = 2 } in module M : { type T; type P = (T, Int); let n : Int } = m in M.n",
          ),
        ),
      )
    ),
    Alcotest.test_case(
      "a module cannot expose equality on its hidden values",
      `Quick,
      () => {
        let m = "module A : { type T; let x : T } = { type T = Int -> Int; let x = fun n -> n } in ";
        List.iter(["A == A", "(A, 1) == (A, 1)"], ~f=e =>
          Alcotest.(check(list(string)))(
            e,
            [
              e
              ++ ": Values of type T cannot be compared: the signature hides what the type is",
            ],
            show(given(m ++ e)),
          )
        );
      },
    ),
    Alcotest.test_case(
      "the last expression supplies the program result", `Quick, () =>
      List.iter(["test true end; ", "hide 1 in ", "use Float in "], ~f=prefix =>
        Alcotest.(check(list(string)))(
          prefix,
          ["A.T", "0"],
          show(
            given(
              prefix
              ++ "module A : { type T; let x : T } = { type T = Int; let x = 0 } in A.x",
            ),
          ),
        )
      )
    ),
    Alcotest.test_case("an unnamed projection has one error", `Quick, () =>
      Alcotest.(check(list(string)))(
        "read",
        [
          "hd([A, O]).read: Type T is hidden, and its module has no name; name the module with let first",
        ],
        show(
          given(
            two
            ++ "let hd = fun (xs : [Counter]) -> case xs | h :: _ => h | [] => A end in hd([A, O]).read(A.start)",
          ),
        ),
      )
    ),
    Alcotest.test_case(
      "an escaping value still runs",
      `Quick,
      () => {
        let program =
          counter ++ "let (s, r) = (" ++ local ++ "(M.start, M.read)) in r(s)";
        Alcotest.(check(string))(
          program,
          "0",
          value_of(Test_Evaluator_Prelude.elaborate(read(program))),
        );
      },
    ),
  ];
let tests = ("Statics.HiddenTypesDesign", cases);

/* Use the module design generator's bindings, second names and ways of
   checking a value. Generate the interface and its two implementations
   together so changing a representation cannot invalidate a
   body. The observation is an Int even when the private value is a Bool. */
let draw = {
  open QCheck.Gen;
  let+ names = gen_second_names
  and+ seed = int_range(0, 9)
  and+ count = int_range(0, 3)
  and+ boxed = bool
  and+ dependent = bool;
  (names, seed, count, boxed, dependent);
};

let program =
    (
      ~shown=false,
      ~alias=true,
      ~other=false,
      ~misuse=false,
      ~rebind=false,
      ~reseal=false,
      (names: second_names, seed, count, boxed, dependent),
    ) => {
  let base = other ? "Bool" : "Int";
  let typ = boxed ? "[" ++ base ++ "]" : base;
  let initial = other ? "true" : Int.to_string(seed);
  let initial = boxed ? "[" ++ initial ++ "]" : initial;
  let extra = dependent ? "; type U = [T]" : "";
  let signature =
    "{ type T"
    ++ (shown ? " = " ++ typ : "")
    ++ extra
    ++ "; let x : T; let next : T -> T; let read : T -> Int }";
  let body =
    "{ type T = "
    ++ typ
    ++ extra
    ++ "; let x = "
    ++ initial
    ++ "; let next(t) = t; let read(t) = "
    ++ (
      boxed
        ? "case t | [] => 0 | _ :: _ => 1 end"
        : other ? "if t then 1 else 0" : "t"
    )
    ++ " }";
  if (reseal) {
    let (binder, _) = names.binders;
    let alias = List.last_exn(String.split(binder, ~on=' '));
    "type S = "
    ++ signature
    ++ " in module P = { module I : S = "
    ++ body
    ++ " } in "
    ++ binder
    ++ " : { module I : S } = P in P.I.read("
    ++ alias
    ++ ".I.x)";
  } else if (rebind) {
    let item = "module I : " ++ signature ++ " = " ++ body;
    "module P = { "
    ++ item
    ++ "; let z = I.x; "
    ++ item
    ++ " } in P.I.read(P.z)";
  } else {
    with_names(
      names,
      signature,
      body,
      (name, b) => {
        let path = alias ? b : name;
        let rec apply = (i, x) =>
          i == 0 ? x : name ++ ".next(" ++ apply(i - 1, x) ++ ")";
        let value = path ++ ".x";
        misuse
          ? value ++ " + 1"
          /* The last place in used_at takes a fresh module parameter. Its
             private type is different. Use the original module directly here. */
          : {
            let typed =
              names.place == 4
                ? value
                : List.nth_exn(
                    used_at(~signature, ~ty="T", ~x="x"),
                    names.place,
                    ~at=name,
                    ~value=path,
                  );
            name ++ ".read(" ++ apply(count, typed) ++ ")";
          };
      },
    );
  };
};

let laws = {
  let law = (~quick=2, name, holds) =>
    QuickAndSlow.law(
      ~quick,
      ~count=100,
      name,
      QCheck.make(draw, ~print=d => program(d)),
      holds,
    );
  let accepted = source =>
    switch (given(source)) {
    | Gives({ ty, value }) => (ty, value)
    | Errors(errors) =>
      QCheck.Test.fail_report(
        source ++ "\n" ++ String.concat(~sep="\n", errors),
      )
    };
  law(
    ~quick=1,
    "Changing a private representation preserves outside errors",
    d => {
      let errors = (reseal, other) =>
        switch (given(program(~other, ~reseal, ~misuse=true, d))) {
        | Errors(es) => es
        | Gives(_) => []
        };
      List.for_all(
        [true, false],
        ~f=reseal => {
          let a = errors(reseal, false);
          let b = errors(reseal, true);
          !List.is_empty(a)
          && List.equal(String.equal, a, b)
          || QCheck.Test.fail_report(
               program(~reseal, ~misuse=true, d)
               ++ "\n"
               ++ String.concat(~sep="\n", ["Int", ...a] @ ["Bool", ...b]),
             );
        },
      );
    },
  )
  @ law("Every use of a module without holes has a known type", d => {
      /* Rebinding removes the only path to the first private type.
         Report that escape, even when both representations coincide. */
      let shadowed = program(~rebind=true, d);
      switch (given(shadowed)) {
      | Errors([message])
          when
            String.is_substring(
              message,
              ~substring="I is not in scope outside",
            ) =>
        ()
      | Errors(_)
      | Gives(_) => QCheck.Test.fail_report(shadowed)
      };
      let source = program(d);
      let m = Test_Statics_Prelude.statics(read(source));
      let errors = Haz3lcore.ErrorPrint.all(m);
      if (!List.is_empty(errors)) {
        QCheck.Test.fail_report(String.concat(~sep="\n", errors));
      };
      Id.Map.for_all(
        m,
        ~f=
          fun
          | Info.InfoExp({
              user_term: { term: Var(_) | Constructor(_) | Dot(_), _ },
              syn_ty,
              elab_syn_ty,
              _,
            }) =>
            !Typ.has_unknown(syn_ty) && !Typ.has_unknown(elab_syn_ty)
          | _ => true,
      );
    })
  @ law("Showing a hidden definition preserves the result", d => {
      let (_, hidden) = accepted(program(d));
      let (_, shown) = accepted(program(~shown=true, d));
      String.equal(hidden, shown)
      || QCheck.Test.fail_report(hidden ++ " / " ++ shown);
    })
  @ law("Replacing a module alias preserves the type and value", d => {
      let (t, v) = accepted(program(d));
      let (t2, v2) = accepted(program(~alias=false, d));
      String.equal(t, t2)
      && String.equal(v, v2)
      || QCheck.Test.fail_report(String.concat(~sep=" / ", [t, v, t2, v2]));
    });
};

/* A declaration promises its arity even when no later item uses the
   type. A value before its definition is checked once the definition
   becomes available. Vary the ordering as for other module programs. */
let shape_laws = {
  open QCheck.Gen;
  let law = (name, draw, holds) =>
    QuickAndSlow.law(
      ~quick=6,
      ~count=100,
      name,
      QCheck.make(draw, ~print=Fn.id),
      holds,
    );
  let head = n => List.nth_exn(["T", "T(a)", "T(a, b)"], n);
  let arity = {
    let+ arity = int_range(0, 2)
    and+ delta = int_range(1, 2)
    and+ bound = bool;
    let body = "{ type " ++ head((arity + delta) mod 3) ++ " = Int }";
    (bound ? "module N = " ++ body ++ " in " : "")
    ++ "module M : { type "
    ++ head(arity)
    ++ " } = "
    ++ (bound ? "N" : body)
    ++ " in 0";
  };
  let wrong_value = {
    let+ order = gen_order
    and+ t = bool;
    let items = [
      "type T = " ++ (t ? "Int" : "Bool"),
      "let x = " ++ (t ? "true" : "1"),
    ];
    let items = List.hd_exn(order) mod 2 == 0 ? items : List.rev(items);
    "module M : { type T; let x : T } = { "
    ++ String.concat(~sep="; ", items)
    ++ " } in 0";
  };
  let rejected = program =>
    List.length(
      Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(read(program))),
    )
    == 1;
  law(
    "A hidden type requires the declared number of parameters",
    arity,
    rejected,
  )
  @ law(
      "A hidden member is checked in either declaration order",
      wrong_value,
      rejected,
    );
};

let law_tests = ("Statics.HiddenTypeLaws", laws @ shape_laws);
