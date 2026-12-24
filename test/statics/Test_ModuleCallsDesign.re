open Test_ModuleDesign;
open Test_HiddenTypesDesign;

/* A call of a function that makes a module is a path, `box(A).T`, and a
   function's type can name its parameter, `(m : Counter) -> m.T`: programs, and
   what each is to give. The language has neither yet, nor the hidden types of
   Test_HiddenTypesDesign that both are about, so [cases] is in no suite: the
   pull request that adds them adds it to [tests] below. Until then [tests] only
   checks which of the programs can be read. */

type row = {
  name: string,
  program: string,
  gives,
  /* Another answer that is reasonable too, not the one proposed. */
  instead: option(gives),
  /* It writes a type that has no syntax yet: a function type that names its
     parameter, or a constant or a type application in a path. */
  unread: bool,
};

let row = (~instead=?, ~unread=false, name, program, gives) => {
  name,
  program,
  gives,
  instead,
  unread,
};

let int = value =>
  Gives({
    ty: "Int",
    value,
  });

let two = Test_HiddenTypesDesign.two;
let make = Test_HiddenTypesDesign.make;

/* A module that hides what it is given, and a counter that starts one later. */
let box_of = name =>
  "let "
  ++ name
  ++ " = fun (m : Counter) -> ({ type T = m.T; let wrap = fun (x : m.T) -> x; let unwrap = fun (x : T) -> x } : { type T; let wrap : m.T -> T; let unwrap : T -> m.T }) in\n";
let box = two ++ box_of("box");
let shift_def = "let shift = fun (m : Counter) -> ({ type T = m.T; let start = m.next(m.start); let next = m.next; let read = m.read } : Counter) in\n";
let shift = two ++ shift_def;
let shown = "module I = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n } in\n";
let first_def = "let first = fun (m : Counter) -> m.start in\n";
let first = two ++ first_def;
let up = "type Ord = { type T; let less : (T, T) -> Bool; let one : T } in\nmodule Up : Ord = { type T = Int; let less(x, y) = x < y; let one = 1 } in\n";
let larger =
  up
  ++ "let larger = fun (o : Ord, x : o.T, y : o.T) -> if o.less(x, y) then y else x in\n";
let maker = "type Id = { type T; let of_int : Int -> T; let show : T -> Int } in\nlet makeId = typfun a -> fun (zero : a) -> ({ type T = (Int, a); let of_int = fun (n : Int) -> (n, zero); let show = fun ((n, _) : (Int, a)) -> n } : Id) in\n";

let want = (term, ana, syn) =>
  Errors([
    term ++ ": Expecting type " ++ ana ++ " but got inconsistent type " ++ syn,
  ]);
let no_name = (term, member) =>
  Errors([
    term
    ++ ": Type "
    ++ member
    ++ " is hidden, and its module has no name; name the module with let first",
  ]);
/* The result's type names the parameter, and the argument is no path. */
let argument_needs_name = (term, parameter) =>
  Errors([
    term
    ++ ": The type of the result depends on "
    ++ parameter
    ++ ", and this argument has no name; name it with let first",
  ]);

let use_twice = "A.read(a.unwrap(b.wrap(A.start)))";

let programs: list((string, list(row))) = [
  (
    "a call twice",
    [
      row(
        "with one argument",
        box ++ "let a = box(A) in\nlet b = box(A) in\n" ++ use_twice,
        int("0"),
      ),
      row(
        "with two arguments",
        box
        ++ "let a = box(A) in\nlet b = box(O) in\na.unwrap(b.wrap(O.start))",
        want("b.wrap(O.start)", "a.T", "b.T"),
      ),
      row(
        "with a second name for the argument",
        box
        ++ "module B = A in\nlet a = box(A) in\nlet b = box(B) in\n"
        ++ use_twice,
        int("0"),
      ),
      row(
        "with an argument that is hidden anew",
        box
        ++ "module B : Counter = A in\nlet a = box(A) in\nlet b = box(B) in\na.unwrap(b.wrap(B.start))",
        want("b.wrap(B.start)", "a.T", "b.T"),
      ),
      row(
        "with a second name for the function",
        box
        ++ "let pack = box in\nlet a = box(A) in\nlet b = pack(A) in\n"
        ++ use_twice,
        int("0"),
      ),
      row(
        "of another function that does the same",
        box
        ++ box_of("box2")
        ++ "let a = box(A) in\nlet b = box2(A) in\n"
        ++ use_twice,
        want("b.wrap(A.start)", "a.T", "b.T"),
      ),
      row(
        ~instead=want("b.wrap(A.start)", "a.T", "b.T"),
        "of a function that only calls the other",
        box
        ++ "let pack = fun (m : Counter) -> box(m) in\nlet a = box(A) in\nlet b = pack(A) in\n"
        ++ use_twice,
        int("0"),
      ),
      row(
        "of another function of the same name",
        box
        ++ "let a = box(A) in\n"
        ++ box_of("box")
        ++ "let b = box(A) in\n"
        ++ use_twice,
        want("b.wrap(A.start)", "a.T", "b.T"),
      ),
      row(
        "without a name, and in a type",
        box
        ++ "let x : box(A).T = box(A).wrap(A.start) in\nA.read(box(A).unwrap(x))",
        int("0"),
      ),
    ],
  ),
  (
    "what the argument is",
    [
      row(
        "a constant",
        make ++ "let a = make(1) in\nlet b = make(1) in\na.read(b.start)",
        int("1"),
      ),
      row(
        "two constants, which decide what is hidden",
        two
        ++ "let pick = fun (b : Bool) -> if b then A else O in\nlet a = pick(true) in\nlet b = pick(false) in\na.read(b.start)",
        want("b.start", "a.T", "b.T"),
      ),
      row(
        ~instead=want("b.start", "a.T", "b.T"),
        "a constant and a name for it",
        make
        ++ "let one = 1 in\nlet a = make(1) in\nlet b = make(one) in\na.read(b.start)",
        int("1"),
      ),
      row(
        "a call",
        shift
        ++ "let a = shift(shift(A)) in\nlet b = shift(shift(A)) in\na.read(b.start)",
        int("2"),
      ),
      row(
        ~instead=int("2"),
        "something else",
        make ++ "make(1 + 1).read(make(1 + 1).start)",
        Errors([
          "make(1 + 1).read: Type T is hidden, and its module has no name; name the module with let first",
          "make(1 + 1).start: Type T is hidden, and its module has no name; name the module with let first",
        ]),
      ),
      row(
        "something else, where the result's type does not depend on it",
        make
        ++ "let f = fun (m : Counter) -> m.read(m.next(m.start)) in\nf(make(1 + 1))",
        int("3"),
      ),
      row(
        "a type",
        maker
        ++ "let a = makeId@<Bool>(true) in\nlet b = makeId@<Bool>(true) in\na.show(b.of_int(7))",
        int("7"),
      ),
      row(
        "two types",
        maker
        ++ "let a = makeId@<Bool>(true) in\nlet b = makeId@<Int>(1) in\na.show(b.of_int(7))",
        want("b.of_int(7)", "a.T", "b.T"),
      ),
      row(
        ~instead=
          want(
            "I",
            "Counter",
            "{ type T = Int; let start:Int; let next:Int -> Int; let read:Int -> Int }",
          ),
        "a module that shows the type",
        counter ++ shown ++ first_def ++ "first(I) + 1",
        int("1"),
      ),
      row(
        ~instead=
          argument_needs_name(
            "{ type T = Int; let start = 3; let next = fun (n : Int) -> n; let read = fun (n : Int) -> n }",
            "m",
          ),
        "a module written out, which shows the type",
        counter
        ++ first_def
        ++ "first({ type T = Int; let start = 3; let next = fun (n : Int) -> n; let read = fun (n : Int) -> n }) + 1",
        int("4"),
      ),
    ],
  ),
  (
    "a signature at the binding",
    [
      row(
        "one call, two names with a signature",
        maker
        ++ "module UserId : Id = makeId@<Bool>(true) in\nmodule OrderId : Id = makeId@<Bool>(true) in\nOrderId.show(UserId.of_int(7))",
        want("UserId.of_int(7)", "OrderId.T", "UserId.T"),
      ),
      row(
        "a name with a signature, and the call",
        shift
        ++ "module S : Counter = shift(A) in\nlet s = shift(A) in\ns.read(S.start)",
        want("S.start", "s.T", "S.T"),
      ),
    ],
  ),
  (
    "function types that name their parameter",
    [
      row(
        ~unread=true,
        "written, with another name than the function's",
        two
        ++ "let first : (c : Counter) -> c.T = fun m -> m.start in\nA.read(first(A))",
        int("0"),
      ),
      row(
        "two of them in a list",
        two
        ++ "case [fun (m : Counter) -> m.start, fun (c : Counter) -> c.next(c.start)] | _ :: f :: _ => A.read(f(A)) | _ => 9 end",
        int("1"),
      ),
      row(
        "a result of another module's type",
        first ++ "A.read(first(O))",
        want("first(O)", "A.T", "O.T"),
      ),
      row(
        "a later parameter of the first one's type",
        larger ++ "larger(Up, Up.one, Up.one)",
        Gives({
          ty: "Up.T",
          value: "1",
        }),
      ),
      row(
        "curried",
        up
        ++ "let larger = fun (o : Ord) -> fun (x : o.T, y : o.T) -> if o.less(x, y) then y else x in\nlarger(Up)(Up.one, true)",
        want("true", "Up.T", "Bool"),
      ),
      row(
        "some arguments left for later",
        larger ++ "let l = larger(Up, _, _) in\nl(Up.one, Up.one)",
        Gives({
          ty: "Up.T",
          value: "1",
        }),
      ),
      row(
        ~unread=true,
        "returned from a function",
        first
        ++ "let pick : Bool -> (m : Counter) -> m.T = fun b -> if b then first else fun m -> m.next(m.start) in\nA.read(pick(false)(A))",
        int("1"),
      ),
      row(
        ~unread=true,
        "in a signature",
        two
        ++ "module M : { let first : (m : Counter) -> m.T } = { let first = fun (m : Counter) -> m.start } in\nA.read(M.first(A))",
        int("0"),
      ),
      row(
        ~unread=true,
        "given to a function",
        first
        ++ "let both = fun (f : (m : Counter) -> m.T) -> A.read(f(A)) + O.read(f(O)) in\nboth(first)",
        int("1"),
      ),
      row(
        ~unread=true,
        "a function given that returns one module's type",
        two
        ++ "let both = fun (f : (m : Counter) -> m.T) -> A.read(f(A)) + O.read(f(O)) in\nboth(fun m -> A.start)",
        want("A.start", "m.T", "A.T"),
      ),
      row(
        ~unread=true,
        "a name that the type does not use",
        "let f : (n : Int) -> Int = fun n -> n + 1 in\nlet g : Int -> Int = f in\ng(1)",
        int("2"),
      ),
      row(
        "where the type names no parameter",
        first ++ "let f : Counter -> Int = first in\nf(A)",
        want("first", "Counter -> Int", "(m : Counter) -> m.T"),
      ),
      row(
        "a parameter of a later one's type",
        up ++ "let f = fun (x : o.T, o : Ord) -> x in\n1",
        Errors(["o: Module or type o is not bound"]),
      ),
      row(
        ~instead=
          Gives({
            ty: "Up.T",
            value: "1",
          }),
        "the arguments as one tuple with a name",
        larger ++ "let t = (Up, Up.one, Up.one) in\nlarger(t)",
        argument_needs_name("t", "o"),
      ),
    ],
  ),
  (
    "if and case between modules",
    [
      row(
        "an if as the argument",
        first ++ "first(if true then A else O)",
        argument_needs_name("if true then A else O", "m"),
      ),
      row(
        "an if with a name",
        first ++ "let m = if true then A else O in\nm.read(first(m))",
        int("0"),
      ),
      row(
        ~instead=int("0"),
        "an if between a call and the same call",
        box
        ++ "let a = box(A) in\nlet b = if true then box(A) else box(A) in\n"
        ++ use_twice,
        want("b.wrap(A.start)", "a.T", "b.T"),
      ),
      row(
        "a case that names a call",
        box ++ "let a = box(A) in\ncase box(A) | b => " ++ use_twice ++ " end",
        int("0"),
      ),
    ],
  ),
  (
    "recursion through a module argument",
    [
      row(
        ~unread=true,
        "with the same module",
        two
        ++ "let count : (m : Counter, n : Int, x : m.T) -> m.T = fun (m, n, x) -> if n == 0 then x else count(m, n - 1, m.next(x)) in\nA.read(count(A, 3, A.start))",
        int("3"),
      ),
      row(
        "with a call of itself for a module",
        shift
        ++ "let up : (Counter, Int) -> Int = fun (m, n) -> if n == 0 then m.read(m.start) else up(shift(m), n - 1) in\nup(A, 3)",
        int("3"),
      ),
      row(
        "a module made by recursion",
        shift
        ++ "let nest : (Counter, Int) -> Counter = fun (m, n) -> if n == 0 then m else nest(shift(m), n - 1) in\nlet a = nest(A, 3) in\nlet b = nest(A, 3) in\na.read(b.start)",
        int("3"),
      ),
      row(
        ~unread=true,
        "a call in a type that does not end",
        counter
        ++ "let forever : Int -> Counter = fun n -> forever(n) in\nlet f = fun (x : forever(1).T) -> x in\n1",
        int("1"),
      ),
    ],
  ),
  (
    "what a reader sees",
    [
      row(
        "a call's type as the result",
        box ++ "box(A).wrap(A.start)",
        Gives({
          ty: "box(A).T",
          value: "0",
        }),
      ),
      row(
        "a call's type in a message",
        box ++ "box(A).wrap(A.start) + 1",
        want("box(A).wrap(A.start)", "Int", "box(A).T"),
      ),
    ],
  ),
];

/* Implicit arguments, as the editor would insert them: the choice stands in the
   program, so each is a call as above, and no program here needs a search. */

let showing = "type Show = { type T; let show : T -> String } in\nmodule IntShow = { type T = Int; let show = fun (n : Int) -> string_of_int(n) } in\nmodule BoolShow = { type T = Bool; let show = fun (b : Bool) -> if b then \"yes\" else \"no\" } in\nmodule PairShow = fun (a : Show, b : Show) -> { type T = (a.T, b.T); let show = fun ((x, y) : (a.T, b.T)) -> a.show(x) ++ \"&\" ++ b.show(y) } in\nmodule ListShow = fun (a : Show) -> { type T = [a.T]; let show : [a.T] -> String = fun xs -> case xs | [] => \".\" | x :: rest => a.show(x) ++ \",\" ++ show(rest) end } in\nmodule OptionShow = fun (a : Show) -> { type T = Option(a.T); let show = fun (o : Option(a.T)) -> case o | None => \"none\" | Some(x) => \"some \" ++ a.show(x) end } in\nlet show = fun (s : Show) -> s.show in\n";
let equal = "type Eq = { type T; let equal : (T, T) -> Bool } in\nmodule IntEq = { type T = Int; let equal = fun (x : Int, y : Int) -> x == y } in\nmodule PairEq = fun (a : Eq, b : Eq) -> { type T = (a.T, b.T); let equal = fun ((x, y) : (a.T, b.T), (z, w) : (a.T, b.T)) -> a.equal(x, z) && b.equal(y, w) } in\nmodule ListEq = fun (a : Eq) -> { type T = [a.T]; let equal : ([a.T], [a.T]) -> Bool = fun (xs, ys) -> case (xs, ys) | ([], []) => true | (x :: xs, y :: ys) => a.equal(x, y) && equal(xs, ys) | _ => false end } in\nmodule OptionEq = fun (a : Eq) -> { type T = Option(a.T); let equal = fun (o : Option(a.T), p : Option(a.T)) -> case (o, p) | (None, None) => true | (Some(x), Some(y)) => a.equal(x, y) | _ => false end } in\nlet eq = fun (e : Eq) -> e.equal in\n";
let orders = "type Ord = { type T; let less : (T, T) -> Bool } in\nmodule IntOrd = { type T = Int; let less = fun (x : Int, y : Int) -> x < y } in\nmodule Down = { type T = Int; let less = fun (x : Int, y : Int) -> y < x } in\nmodule ListOrd = fun (o : Ord) -> { type T = [o.T]; let less : ([o.T], [o.T]) -> Bool = fun (xs, ys) -> case (xs, ys) | (_, []) => false | ([], _) => true | (x :: xs, y :: ys) => if o.less(x, y) then true else if o.less(y, x) then false else less(xs, ys) end } in\n";
let sorting =
  orders
  ++ "let sort = fun (o : Ord) ->\n  let insert : (o.T, [o.T]) -> [o.T] = fun (x, ys) -> case ys | [] => [x] | y :: rest => if o.less(x, y) then x :: ys else y :: insert(x, rest) end in\n  let go : [o.T] -> [o.T] = fun xs -> case xs | [] => [] | x :: rest => insert(x, go(rest)) end in\n  go in\n";
let sets =
  orders
  ++ "module Set = fun (o : Ord) -> ({ type S = [o.T]; let empty = []; let add = fun (x : o.T, s : S) -> x :: s; let size : S -> Int = fun s -> case s | [] => 0 | _ :: rest => 1 + size(rest) end } : { type S; let empty : S; let add : (o.T, S) -> S; let size : S -> Int }) in\n";
let monads = "type Monad = { type T(a); let return : poly a -> a -> T(a); let bind : poly a -> poly b -> (T(a), a -> T(b)) -> T(b) } in\nmodule OptionMonad = { type T(a) = Option(a); let return = typfun a -> fun (x : a) -> Some(x) : Option(a); let bind = typfun a -> typfun b -> fun (o : Option(a), f : a -> Option(b)) -> case o | None => None : Option(b) | Some(x) => f(x) end } in\n";

let string = value =>
  Gives({
    ty: "String",
    value: "\"" ++ value ++ "\"",
  });

let implicits: list((string, list(row))) = [
  (
    "sorting",
    [
      row(
        ~instead=
          Gives({
            ty: "[Int]",
            value: "[1, 2, 3]",
          }),
        "a list of numbers",
        sorting ++ "sort(IntOrd)([3, 1, 2])",
        Gives({
          ty: "[IntOrd.T]",
          value: "[1, 2, 3]",
        }),
      ),
      row(
        "a list of lists",
        sorting ++ "sort(ListOrd(IntOrd))([[2], [1, 3], [1]])",
        Gives({
          ty: "[ListOrd(IntOrd).T]",
          value: "[[1], [1, 3], [2]]",
        }),
      ),
      row(
        "with the other ordering in scope",
        sorting ++ "sort(Down)([3, 1, 2])",
        Gives({
          ty: "[Down.T]",
          value: "[3, 2, 1]",
        }),
      ),
      row(
        "with an ordering of another type",
        sorting ++ "sort(ListOrd(IntOrd))([3])",
        want("3", "ListOrd(IntOrd).T", "Int"),
      ),
      row(
        "with an ordering made of the parameter",
        sorting
        ++ "let sortAll = fun (o : Ord) -> fun (xs : [[o.T]]) -> sort(ListOrd(o))(xs) in\nsortAll(Down)([[1], [2]])",
        Gives({
          ty: "[ListOrd(Down).T]",
          value: "[[2], [1]]",
        }),
      ),
      row(
        "with an ordering of the user's own",
        sorting
        ++ "module Mod3 = { type T = Int; let less = fun (x : Int, y : Int) -> x - x / 3 * 3 < y - y / 3 * 3 } in\nsort(Mod3)([2, 4, 3])",
        Gives({
          ty: "[Mod3.T]",
          value: "[3, 4, 2]",
        }),
      ),
    ],
  ),
  (
    "sets",
    [
      row(
        "made in two places",
        sets
        ++ "let s = (let t = Set(ListOrd(IntOrd)) in t.add([1], t.empty)) in\nlet u = Set(ListOrd(IntOrd)) in\nu.size(u.add([2], s))",
        int("2"),
      ),
      row(
        "of two orderings",
        sets
        ++ "let s = Set(IntOrd) in\nlet t = Set(Down) in\nt.size(s.add(1, s.empty))",
        want("s.add(1, s.empty)", "t.S", "s.S"),
      ),
      row(
        "a choice changed in one of two places",
        sets
        ++ "let s = Set(ListOrd(IntOrd)) in\nlet t = Set(ListOrd(Down)) in\nt.size(t.add([1], s.empty))",
        want("s.empty", "t.S", "s.S"),
      ),
    ],
  ),
  (
    "show and equality",
    [
      row(
        "show a pair",
        showing ++ "show(PairShow(IntShow, BoolShow))((1, true))",
        string("1&yes"),
      ),
      row(
        "show a list of Options",
        showing ++ "show(ListShow(OptionShow(IntShow)))([Some(1), None])",
        string("some 1,none,."),
      ),
      row(
        "compare pairs",
        equal ++ "eq(PairEq(IntEq, ListEq(IntEq)))((1, [2]), (1, [2]))",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "compare Options",
        equal ++ "eq(OptionEq(IntEq))(Some(1), None)",
        Gives({
          ty: "Bool",
          value: "false",
        }),
      ),
      row(
        "compare a hidden type by its own module",
        equal
        ++ "module M : { type T; let one : T; let equal : (T, T) -> Bool } = { type T = Int; let one = 1; let equal = fun (x : Int, y : Int) -> x == y } in\nmodule MEq = { type T = M.T; let equal = M.equal } in\neq(ListEq(MEq))([M.one], [M.one])",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
    ],
  ),
  (
    "in a function's own signature",
    [
      row(
        ~unread=true,
        "one parameter",
        showing
        ++ "let twice : (s : Show) -> s.T -> String = fun s -> fun x -> show(s)(x) ++ show(s)(x) in\ntwice(IntShow)(3)",
        string("33"),
      ),
      row(
        "a second one on the first one's type",
        showing
        ++ "let both = fun (s : Show, e : { type T = s.T; let equal : (T, T) -> Bool }, x : s.T) -> if e.equal(x, x) then s.show(x) else \"\" in\nmodule IntEq = { type T = Int; let equal = fun (x : Int, y : Int) -> x == y } in\nboth(IntShow, IntEq, 3)",
        string("3"),
      ),
      row(
        "a second one on another type",
        showing
        ++ "let both = fun (s : Show, e : { type T = s.T; let equal : (T, T) -> Bool }, x : s.T) -> if e.equal(x, x) then s.show(x) else \"\" in\nmodule IntEq = { type T = Int; let equal = fun (x : Int, y : Int) -> x == y } in\nboth(BoolShow, IntEq, true)",
        want(
          "IntEq",
          "{ type T = BoolShow.T; let equal:(T, T) -> Bool }",
          "{ type T = Int; let equal:(Int, Int) -> Bool }",
        ),
      ),
      row(
        "of a type with a parameter",
        monads
        ++ "let pair = fun (m : Monad) -> fun (x : m.T(Int)) -> m.bind@<Int>@<(Int, Int)>(x, fun (n : Int) -> m.return@<(Int, Int)>((n, n))) in\npair(OptionMonad)(Some(2))",
        Gives({
          ty: "OptionMonad.T((Int, Int))",
          value: "Some(2, 2)",
        }),
      ),
    ],
  ),
];

/* The stepper takes the same steps where a type is hidden as where the signature
   gives it, also where the module is a call. */
let steps_of_calls =
  Alcotest.test_case(
    "the steps of a program with calls in types",
    `Quick,
    () => {
      let program =
        a
        ++ shift_def
        ++ "let x : shift(A).T = shift(A).next(shift(A).start) in\nshift(A).read(x)";
      let replace = (pattern, with_) =>
        String.substr_replace_all(~pattern, ~with_);
      let steps = program =>
        shown_steps(program)
        |> List.map(~f=replace("type T = Int;", "type T = ?;"));
      Alcotest.(check(list(string)))(
        program,
        steps(replace("type T;", "type T = Int;", program)),
        steps(program),
      );
    },
  );

let cases =
  List.concat_map(programs @ implicits, ~f=((group, rows)) =>
    List.map(rows, ~f=({ name, program, gives, instead, _ }) =>
      Alcotest.test_case(group ++ ": " ++ name, `Quick, () =>
        Alcotest.(check(list(string)))(
          program
          ++ Option.value_map(instead, ~default="", ~f=instead =>
               "\n(the other answer: "
               ++ String.concat(~sep="; ", show(instead))
               ++ ")"
             ),
          show(gives),
          show(given(program)),
        )
      )
    )
  )
  @ [steps_of_calls];

let can_be_read = (program: string): bool =>
  switch (read(with_holes(program))) {
  | _ => true
  | exception _ => false
  };

let tests = (
  "Statics.ModuleCallsDesign",
  [
    Alcotest.test_case(
      "the programs that can be read are those without a new form of type",
      `Quick,
      () => {
        let rows = List.concat_map(programs @ implicits, ~f=snd);
        List.iter(rows, ~f=({ name, program, unread, _ }) =>
          Alcotest.(check(bool))(
            name ++ "\n" ++ program,
            !unread,
            can_be_read(program),
          )
        );
        Alcotest.(check(option(string)))(
          "a name twice",
          None,
          List.find_a_dup(
            List.map(rows, ~f=({ name, _ }) => name),
            ~compare=String.compare,
          ),
        );
      },
    ),
  ],
);
