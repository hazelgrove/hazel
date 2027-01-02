open Test_ModuleDesign;
open Test_HiddenTypesDesign;

/* The type that a module is about is a parameter of its signature, `Ord(Int)`,
   and only what a module makes and hides is a type member. A call of a function
   that makes a module is then a path, `make_set@<Int>(IntOrd).T`: programs, and
   what each is to give. */

type row = {
  name: string,
  program: string,
  gives,
};

let row = (name, program, gives) => {
  name,
  program,
  gives,
};

let int = value =>
  Gives({
    ty: "Int",
    value,
  });

let counter = "type Counter = { type T; let start : T; let next : T -> T; let read : T -> Int } in\n";
let first_alone = "type CounterOf(t) = { type T = t; let start : T; let next : T -> T; let read : T -> Int } in\nlet first : poly t -> CounterOf(t) -> t = typfun t -> fun m -> m.start in\n";
let ids = "type Id = { type T; let of_int : Int -> T; let show : T -> Int } in\nmodule Plain = { type T = Int; let of_int = fun (n : Int) -> n; let show = fun (n : Int) -> n } in\n";
let orders = "type Ord(a) = { let compare : (a, a) -> Int } in\nmodule IntOrd : Ord(Int) = { let compare = fun (x, y) -> x - y } in\nmodule Down : Ord(Int) = { let compare = fun (x, y) -> y - x } in\n";
let makes =
  counter
  ++ "let make = fun (n : Int) -> ({ type T = Int; let start = n; let next(k) = k + 1; let read(k) = k } : Counter) in\n";
let make_ids = "type Id = { type T; let of_int : Int -> T; let show : T -> Int } in\nlet make_id : poly a -> a -> Id = typfun a -> fun zero -> { type T = (Int, a); let of_int = fun (n : Int) -> (n, zero); let show = fun ((n, _) : (Int, a)) -> n } in\n";
let two =
  counter
  ++ "module A : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in\nmodule O : Counter = { type T = Bool; let start = true; let next(b) = !b; let read(b) = if b then 1 else 0 } in\n";
let larger =
  orders
  ++ "let larger : poly a -> (Ord(a), a, a) -> a = typfun a -> fun (o, x, y) -> if o.compare(x, y) <= 0 then y else x in\n";
let modules_of_monad = "type Monad = { type T(a); let return : poly a -> a -> T(a); let bind : poly a, b -> (T(a), a -> T(b)) -> T(b) } in\nmodule M = { type T(a) = Option(a); let return = typfun a -> fun (x : a) -> Some(x) : Option(a); let bind = typfun a, b -> fun (o : Option(a), f : a -> Option(b)) -> case o | None => None : Option(b) | Some(x) => f(x) end } in\n";
let counters_of =
  two
  ++ "type CounterOf(t) = { type T = t; let start : T; let next : T -> T; let read : T -> Int } in\n";
let shift_hiding =
  counter
  ++ "module A : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in\nmodule I = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n } in\nlet shift : Counter -> Counter = fun m -> { type T = m.T; let start = m.next(m.start); let next = m.next; let read = m.read } in\n";
let firsts =
  counters_of
  ++ "let first : poly t -> CounterOf(t) -> t = typfun t -> fun m -> m.start in\n";
let shifts =
  counters_of
  ++ "let shift : poly t -> CounterOf(t) -> CounterOf(t) = typfun t -> fun m -> { type T = t; let start = m.next(m.start); let next = m.next; let read = m.read } in\n";
let boxes =
  counters_of
  ++ "type Box(a) = { type T; let wrap : a -> T; let unwrap : T -> a } in\nlet box : poly t -> CounterOf(t) -> Box(t) = typfun t -> fun m -> { type T = t; let wrap = fun x -> x; let unwrap = fun x -> x } in\n";
let passes = "module F(m : Counter) : Counter = { type T = m.T; let start = m.start; let next = m.next; let read = m.read } in\n";
let equal = "type Eq(a) = { let equal : (a, a) -> Bool } in\nmodule IntEq : Eq(Int) = { let equal = fun (x, y) -> x == y } in\nlet pair_eq : poly a, b -> (Eq(a), Eq(b)) -> Eq((a, b)) = typfun a, b -> fun (e, f) -> { let equal = fun ((x, y), (z, w)) -> e.equal(x, z) && f.equal(y, w) } in\nlet list_eq : poly a -> Eq(a) -> Eq([a]) = typfun a -> fun e -> { let equal : ([a], [a]) -> Bool = fun (xs, ys) -> case (xs, ys) | ([], []) => true | (x :: xs, y :: ys) => e.equal(x, y) && equal(xs, ys) | _ => false end } in\nlet option_eq : poly a -> Eq(a) -> Eq(Option(a)) = typfun a -> fun e -> { let equal = fun (o, p) -> case (o, p) | (None, None) => true | (Some(x), Some(y)) => e.equal(x, y) | _ => false end } in\nlet eq : poly a -> Eq(a) -> (a, a) -> Bool = typfun a -> fun e -> e.equal in\n";
let showing = "type Show(a) = { let show : a -> String } in\nmodule IntShow : Show(Int) = { let show = fun n -> string_of_int(n) } in\nmodule BoolShow : Show(Bool) = { let show = fun b -> if b then \"yes\" else \"no\" } in\nlet pair_show : poly a, b -> (Show(a), Show(b)) -> Show((a, b)) = typfun a, b -> fun (s, t) -> { let show = fun (x, y) -> s.show(x) ++ \"&\" ++ t.show(y) } in\nlet list_show : poly a -> Show(a) -> Show([a]) = typfun a -> fun s -> { let show : [a] -> String = fun l -> case l | [] => \".\" | x :: rest => s.show(x) ++ \",\" ++ show(rest) end } in\nlet option_show : poly a -> Show(a) -> Show(Option(a)) = typfun a -> fun s -> { let show = fun o -> case o | None => \"none\" | Some(x) => \"some \" ++ s.show(x) end } in\nlet show : poly a -> Show(a) -> a -> String = typfun a -> fun s -> s.show in\n";
let sorting =
  orders
  ++ "let insert : poly a -> Ord(a) -> a -> [a] -> [a] = typfun a -> fun o -> fun x -> fun l -> case l | [] => [x] | h :: t => if o.compare(x, h) <= 0 then x :: l else h :: insert@<a>(o)(x)(t) end in\nlet sort : poly a -> Ord(a) -> [a] -> [a] = typfun a -> fun o -> fun l -> case l | [] => [] | h :: t => insert@<a>(o)(h)(sort@<a>(o)(t)) end in\nlet list_ord : poly a -> Ord(a) -> Ord([a]) = typfun a -> fun o -> { let compare : ([a], [a]) -> Int = fun (x, y) -> case (x, y) | ([], []) => 0 | ([], _) => -1 | (_, []) => 1 | (h :: t, g :: s) => let c = o.compare(h, g) in if c == 0 then compare(t, s) else c end } in\n";
let sets =
  orders
  ++ "let insert : poly a -> Ord(a) -> a -> [a] -> [a] = typfun a -> fun o -> fun x -> fun l -> case l | [] => [x] | h :: t => if o.compare(x, h) <= 0 then x :: l else h :: insert@<a>(o)(x)(t) end in\nlet list_ord : poly a -> Ord(a) -> Ord([a]) = typfun a -> fun o -> { let compare : ([a], [a]) -> Int = fun (x, y) -> case (x, y) | ([], []) => 0 | ([], _) => -1 | (_, []) => 1 | (h :: t, g :: s) => let c = o.compare(h, g) in if c == 0 then compare(t, s) else c end } in\ntype SetOf(a) = { type T; let empty : T; let add : (a, T) -> T; let list : T -> [a] } in\nlet make_set : poly a -> Ord(a) -> SetOf(a) = typfun a -> fun o -> { type T = [a]; let empty = []; let add = fun (x, s) -> insert@<a>(o)(x)(s); let list = fun s -> s } in\n";
let sorting_with_num =
  sorting
  ++ "module Num = { let zero = 0; let compare = fun (x : Int, y : Int) -> x - y; let plus = fun (x : Int, y : Int) -> x + y } in\n";
let sets_with =
  sets
  ++ "type SetWith(a, t) = { type T = t; let empty : T; let add : (a, T) -> T; let list : T -> [a] } in\n";
let sets_of_num =
  sets
  ++ "module Num = { let zero = 0; let compare = fun (x : Int, y : Int) -> x - y; let plus = fun (x : Int, y : Int) -> x + y } in\n";
let showing_and_equal =
  showing
  ++ "type Eq(a) = { let equal : (a, a) -> Bool } in\nmodule IntEq : Eq(Int) = { let equal = fun (x, y) -> x == y } in\nlet pair_eq : poly a, b -> (Eq(a), Eq(b)) -> Eq((a, b)) = typfun a, b -> fun (e, f) -> { let equal = fun ((x, y), (z, w)) -> e.equal(x, z) && f.equal(y, w) } in\nlet list_eq : poly a -> Eq(a) -> Eq([a]) = typfun a -> fun e -> { let equal : ([a], [a]) -> Bool = fun (xs, ys) -> case (xs, ys) | ([], []) => true | (x :: xs, y :: ys) => e.equal(x, y) && equal(xs, ys) | _ => false end } in\nlet option_eq : poly a -> Eq(a) -> Eq(Option(a)) = typfun a -> fun e -> { let equal = fun (o, p) -> case (o, p) | (None, None) => true | (Some(x), Some(y)) => e.equal(x, y) | _ => false end } in\nlet eq : poly a -> Eq(a) -> (a, a) -> Bool = typfun a -> fun e -> e.equal in\n";

let programs: list((string, list(row))) = [
  (
    "a type parameter for what a module is about",
    [
      row(
        "a module that shows the type",
        first_alone
        ++ "module I = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n } in\nfirst@<Int>(I) + 1",
        int("1"),
      ),
      row(
        "a module written out",
        first_alone
        ++ "first@<Int>({ type T = Int; let start = 3; let next = fun (n : Int) -> n; let read = fun (n : Int) -> n }) + 1",
        int("4"),
      ),
      row(
        "which module a call gives depends on a hole in its type argument",
        {|type S = { type T; let v : T } in
let f : poly a -> Int -> S = fun _ -> { type T = Bool; let v = true } in
f@<{ type T; ? }>(1).v + 1|},
        Gives({
          ty: "Int",
          value: "true + 1",
        }),
      ),
      row(
        "a hidden type as the argument",
        firsts ++ "A.read(first@<A.T>(A))",
        int("0"),
      ),
      row(
        "two of the functions in a list",
        counters_of
        ++ "let second : poly t -> CounterOf(t) -> t = typfun t -> fun c -> c.next(c.start) in\nlet first : poly t -> CounterOf(t) -> t = typfun t -> fun m -> m.start in\ncase [first, second] | _ :: f :: _ => A.read(f@<A.T>(A)) | _ => 9 end",
        int("1"),
      ),
      row(
        "a result of another module's type",
        firsts ++ "A.read(first@<O.T>(O))",
        Errors([
          "first @< O.T > (O): Expecting type A.T but got inconsistent type O.T",
        ]),
      ),
      row(
        "a type argument that is another module's",
        firsts ++ "A.read(first@<A.T>(O))",
        Errors([
          "O: Expecting type CounterOf(A.T) but got inconsistent type { type T = O.T; let start:T; let next:T -> T; let read:T -> Int }",
        ]),
      ),
      row(
        "a later parameter of the same type",
        larger ++ "larger@<Int>(IntOrd, 1, 2)",
        int("2"),
      ),
      row(
        "a later parameter of a hidden type",
        larger
        ++ "module M : { type T; let one : T; let two : T; let compare : (T, T) -> Int } = { type T = Int; let one = 1; let two = 2; let compare = fun (x : Int, y : Int) -> x - y } in\nmodule MOrd : Ord(M.T) = { let compare = M.compare } in\nlarger@<M.T>(MOrd, M.one, M.two)",
        Gives({
          ty: "M.T",
          value: "2",
        }),
      ),
      row(
        "curried, with a wrong argument",
        orders
        ++ "let larger : poly a -> Ord(a) -> (a, a) -> a = typfun a -> fun o -> fun (x, y) -> if o.compare(x, y) <= 0 then y else x in\nlarger@<Int>(IntOrd)(1, true)",
        Errors(["true: Expecting type Int but got inconsistent type Bool"]),
      ),
      row(
        "some arguments left for later",
        larger ++ "let l = larger@<Int>(IntOrd, _, _) in\nl(1, 2)",
        int("2"),
      ),
      row(
        "returned from a function",
        firsts
        ++ "let pick : Bool -> poly t -> CounterOf(t) -> t = fun b -> if b then first else typfun t -> fun m -> m.next(m.start) in\nA.read(pick(false)@<A.T>(A))",
        int("1"),
      ),
      row(
        "in a signature",
        counters_of
        ++ "module M : { let first : poly t -> CounterOf(t) -> t } = { let first = typfun t -> fun (m : CounterOf(t)) -> m.start } in\nA.read(M.first@<A.T>(A))",
        int("0"),
      ),
      row(
        "given to a function",
        firsts
        ++ "let both : (poly t -> CounterOf(t) -> t) -> Int = fun f -> A.read(f@<A.T>(A)) + O.read(f@<O.T>(O)) in\nboth(first)",
        int("1"),
      ),
      row(
        "a function given that returns one module's type",
        counters_of
        ++ "let both : (poly t -> CounterOf(t) -> t) -> Int = fun f -> A.read(f@<A.T>(A)) + O.read(f@<O.T>(O)) in\nboth(typfun t -> fun m -> A.start)",
        Errors(["A.start: Expecting type t but got inconsistent type A.T"]),
      ),
      row(
        "where no type parameter is expected",
        firsts ++ "let f : Counter -> Int = first in\nf(A)",
        Errors([
          "first: Expecting type Counter -> Int but got inconsistent type poly t -> CounterOf(t) -> t",
        ]),
      ),
      row(
        "the module after what has its type",
        orders
        ++ "let f : poly a -> (a, Ord(a)) -> Int = typfun a -> fun (x, o) -> o.compare(x, x) in\nf@<Int>(1, IntOrd)",
        int("0"),
      ),
      row(
        "the arguments as one tuple with a name",
        larger ++ "let t = (IntOrd, 1, 2) in\nlarger@<Int>(t)",
        int("2"),
      ),
      row(
        "an if with a name",
        firsts ++ "let m = if true then A else O in\nm.read(first@<m.T>(m))",
        int("0"),
      ),
      row(
        "a module made of a module, twice",
        shifts
        ++ "let a = shift@<A.T>(shift@<A.T>(A)) in\nlet b = shift@<A.T>(shift@<A.T>(A)) in\na.read(b.start)",
        int("2"),
      ),
      row(
        "recursion with the same module",
        counters_of
        ++ "let count : poly t -> (CounterOf(t), Int, t) -> t = typfun t -> fun (m, n, x) -> if n == 0 then x else count@<t>(m, n - 1, m.next(x)) in\nA.read(count@<A.T>(A, 3, A.start))",
        int("3"),
      ),
      row(
        "recursion with a new module each time",
        shifts
        ++ "let up : poly t -> (CounterOf(t), Int) -> Int = typfun t -> fun (m, n) -> if n == 0 then m.read(m.start) else up@<t>(shift@<t>(m), n - 1) in\nup@<A.T>(A, 3)",
        int("3"),
      ),
      row(
        "a module made by recursion",
        shifts
        ++ "let nest : poly t -> (CounterOf(t), Int) -> CounterOf(t) = typfun t -> fun (m, n) -> if n == 0 then m else nest@<t>(shift@<t>(m), n - 1) in\nlet a = nest@<A.T>(A, 3) in\nlet b = nest@<A.T>(A, 3) in\na.read(b.start)",
        int("3"),
      ),
    ],
  ),
  (
    "modules of different types in one list",
    [
      row(
        "used by what the signature shows",
        two
        ++ "let total : [Counter] -> Int = fun ms -> case ms | [] => 0 | m :: rest => m.read(m.next(m.start)) + total(rest) end in\ntotal([A, O])",
        int("1"),
      ),
      row(
        "each given to a function with a type parameter",
        firsts
        ++ "let total : [Counter] -> Int = fun ms -> case ms | [] => 0 | m :: rest => m.read(first@<m.T>(m)) + total(rest) end in\ntotal([A, O])",
        int("1"),
      ),
      row(
        "one of them shows its type",
        two
        ++ "module I = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n } in\nlet total : [Counter] -> Int = fun ms -> case ms | [] => 0 | m :: rest => m.read(m.next(m.start)) + total(rest) end in\ntotal([A, (I : Counter)])",
        int("2"),
      ),
    ],
  ),
  (
    "a module that shows a type, where it is to be hidden",
    [
      row(
        "not written",
        counter
        ++ "module I = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n } in\nlet f = fun (m : Counter) -> m.read(m.next(m.start)) in\nf(I)",
        Errors([
          "I: Expecting type Counter but got inconsistent type { type T = Int; let start:Int; let next:Int -> Int; let read:Int -> Int }. To hide a type, write the signature on the argument, as in f(A : { ... }). If f takes S, you can also write module B : S = A and call f(B)",
        ]),
      ),
      row(
        "written",
        counter
        ++ "module I = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n } in\nlet f = fun (m : Counter) -> m.read(m.next(m.start)) in\nf(I : Counter)",
        int("1"),
      ),
      row(
        "with a type parameter instead",
        "type CounterOf(t) = { type T = t; let start : T; let next : T -> T; let read : T -> Int } in\nmodule I = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n } in\nlet f : poly t -> CounterOf(t) -> Int = typfun t -> fun m -> m.read(m.next(m.start)) in\nf@<Int>(I)",
        int("1"),
      ),
    ],
  ),
  (
    "a call twice",
    [
      row(
        "with one argument",
        boxes
        ++ "let a = box@<A.T>(A) in\nlet b = box@<A.T>(A) in\nA.read(a.unwrap(b.wrap(A.start)))",
        int("0"),
      ),
      row(
        "once, with a second name",
        boxes
        ++ "let a = box@<A.T>(A) in\nlet b = a in\nA.read(a.unwrap(b.wrap(A.start)))",
        int("0"),
      ),
      row(
        "with two arguments",
        boxes
        ++ "let a = box@<A.T>(A) in\nlet b = box@<O.T>(O) in\na.unwrap(b.wrap(O.start))",
        Errors([
          "b.wrap(O.start): Expecting type a.T but got inconsistent type b.T",
        ]),
      ),
      row(
        "with a second name for the argument",
        boxes
        ++ "module B = A in\nlet a = box@<A.T>(A) in\nlet b = box@<B.T>(B) in\nA.read(a.unwrap(b.wrap(A.start)))",
        int("0"),
      ),
      row(
        "with an argument that is hidden anew",
        boxes
        ++ "module B : Counter = A in\nlet a = box@<A.T>(A) in\nlet b = box@<B.T>(B) in\na.unwrap(b.wrap(B.start))",
        Errors([
          "b.wrap(B.start): Expecting type a.T but got inconsistent type b.T",
        ]),
      ),
      row(
        "with a second name for the function",
        boxes
        ++ "let pack = box in\nlet a = box@<A.T>(A) in\nlet b = pack@<A.T>(A) in\nA.read(a.unwrap(b.wrap(A.start)))",
        int("0"),
      ),
      row(
        "of another function that does the same",
        boxes
        ++ "let box2 : poly t -> CounterOf(t) -> Box(t) = typfun t -> fun m -> { type T = t; let wrap = fun x -> x; let unwrap = fun x -> x } in\nlet a = box@<A.T>(A) in\nlet b = box2@<A.T>(A) in\nA.read(a.unwrap(b.wrap(A.start)))",
        Errors([
          "b.wrap(A.start): Expecting type a.T but got inconsistent type b.T",
        ]),
      ),
      row(
        "of a function that only calls the other",
        boxes
        ++ "let pack : poly t -> CounterOf(t) -> Box(t) = typfun t -> fun m -> box@<t>(m) in\nlet a = box@<A.T>(A) in\nlet b = pack@<A.T>(A) in\nA.read(a.unwrap(b.wrap(A.start)))",
        Errors([
          "b.wrap(A.start): Expecting type a.T but got inconsistent type b.T",
        ]),
      ),
      row(
        "of another function of the same name",
        boxes
        ++ "let a = box@<A.T>(A) in\nlet box : poly t -> CounterOf(t) -> Box(t) = typfun t -> fun m -> { type T = t; let wrap = fun x -> x; let unwrap = fun x -> x } in\nlet b = box@<A.T>(A) in\nA.read(a.unwrap(b.wrap(A.start)))",
        Errors([
          "b.wrap(A.start): Expecting type a.T but got inconsistent type b.T",
        ]),
      ),
      row(
        "without a name, and in a type",
        boxes
        ++ "let x : box@<A.T>(A).T = box@<A.T>(A).wrap(A.start) in\nA.read(box@<A.T>(A).unwrap(x))",
        int("0"),
      ),
      row(
        "in an if",
        boxes
        ++ "let a = box@<A.T>(A) in\nlet b = if true then box@<A.T>(A) else box@<A.T>(A) in\nA.read(a.unwrap(b.wrap(A.start)))",
        int("0"),
      ),
      row(
        "in an if, with another module in the other branch",
        boxes
        ++ "let a = box@<A.T>(A) in\nlet b = if true then box@<A.T>(A) else box@<A.T>({ type T = A.T; let start = A.start; let next = A.next; let read = A.read }) in\nA.read(a.unwrap(b.wrap(A.start)))",
        Errors([
          "b.wrap(A.start): Expecting type a.T but got inconsistent type b.T",
        ]),
      ),
      row(
        "named by a case",
        boxes
        ++ "let a = box@<A.T>(A) in\ncase box@<A.T>(A) | b => A.read(a.unwrap(b.wrap(A.start))) end",
        int("0"),
      ),
    ],
  ),
  /* What counts is what is known of the function and the argument, not how they
     are written. */
  (
    "how the call is written",
    {
      let accepted = (name, call) =>
        row(name, two ++ passes ++ call, int("1"));
      let argument = (name, e) =>
        accepted(
          "the argument: " ++ name,
          Printf.sprintf("F(O).read(F(%s).start)", e),
        );
      let fn = (name, e) =>
        accepted(
          "the function: " ++ name,
          Printf.sprintf("%s(O).read(F(O).start)", e),
        );
      [
        argument("its name", "O"),
        argument("in a let", "let x = O in x"),
        argument("in all branches", "if true then O else O"),
        argument("in a case", "case 1 | _ => O end"),
        argument("a name that ends", "module N = O in N"),
        argument("in a module", "{ module I = O }.I"),
        argument("by a pattern", "let (x, y) = (O, 1) in x"),
        fn("in a let", "(let g = F in g)"),
        fn("in all branches", "(if true then F else F)"),
        row(
          "another module in one branch",
          two ++ passes ++ "F(O).read(F(if true then O else A).start)",
          Errors([
            "F(if true then O else A).start: Expecting type F(O).T but got inconsistent type it~.T",
          ]),
        ),
        row(
          "sealed again",
          two ++ passes ++ "F(O).read(F((O : Counter)).start)",
          Errors([
            "F((O:Counter)).start: Expecting type F(O).T but got inconsistent type it~.T",
          ]),
        ),
      ];
    },
  ),
  /* A module fits by its parts, and so does a tuple with a module in it. */
  (
    "what fits by its parts",
    {
      let wide = "module B = { let x = 1; let y = 2 } in\nlet p = (B, 5) in\n";
      let of_a = "{ type T = A.T; let start : T; let next : T -> T; let read : T -> Int }";
      [
        row(
          "a tuple with a module in it, by the module's own type",
          two
          ++ Printf.sprintf(
               "let f = fun ((m, n) : (%s, Int)) -> m.read(A.next(m.start)) + n in\nlet p = (A, 5) in f(p)",
               of_a,
             ),
          int("6"),
        ),
        row(
          "the same with another module",
          two
          ++ Printf.sprintf(
               "let f = fun ((m, n) : (%s, Int)) -> n in\nlet p = (O, 5) in f(p)",
               of_a,
             ),
          Errors([
            "p: Expecting type ({ type T = A.T; let start:T; let next:T -> T; let read:T -> Int }, Int) but got inconsistent type ({ type T; let start:T; let next:T -> T; let read:T -> Int }, Int)",
          ]),
        ),
        row(
          "a tuple where fewer members are written",
          wide ++ "let (m, n) = (p : ({ let x : Int }, Int)) in m.x + n",
          int("6"),
        ),
        row(
          "but not as an argument",
          wide
          ++ "let f = fun ((m, n) : ({ let x : Int }, Int)) -> m.x + n in f(p)",
          Errors([
            "p: Expecting type ({ let x:Int }, Int) but got inconsistent type ({ let x:Int; let y:Int }, Int); to leave out its other members, write the signature at the module, e.g. (m : S)",
          ]),
        ),
        /* That U is T is known of A. Passing A on does not hide it. */
        row(
          "a type that the module says is another of its own",
          "module A : { type T; type U = T; let x : U; let read : T -> Int } = { type T = Int; type U = T; let x = 3; let read(n) = n } in\nlet f = fun (m : { type T; type U; let x : U; let read : T -> Int }) -> 1 in f(A)",
          Errors([
            "A: Expecting type { type T; type U; let x:U; let read:T -> Int } but got inconsistent type { type T; type U = T; let x:U; let read:T -> Int }. To hide a type, write the signature on the argument, as in f(A : { ... }). If f takes S, you can also write module B : S = A and call f(B)",
          ]),
        ),
        row(
          "a module that goes on inside, of one type all along",
          "type SameAs(a) = { type T = a; module Next : SameAs(a) } in\ntype R = { type T; module Next : R } in\nlet f : R -> Int = fun _ -> 0 in\nmodule A : R = ? in fun (b : SameAs(A.T)) -> f(b.Next.Next)",
          Errors([
            "b.Next.Next: Expecting type R but got inconsistent type SameAs(A.T)",
          ]),
        ),
        row(
          "a member more at each step inside",
          "type E = { let x : Int; let y : Int; module Next : E } in\ntype S = { let x : Int; module Next : S } in\nfun (m : E) -> (m : S)",
          Errors([
            "m: These two types may be equal. Hazel stopped comparing them. Use one definition for both.",
          ]),
        ),
        row(
          "a module that shows another's type",
          two
          ++ Printf.sprintf(
               "module B : %s = A in\nlet f = fun (m : Counter) -> m.read(m.next(m.start)) in f(B)",
               of_a,
             ),
          int("1"),
        ),
      ];
    },
  ),
  (
    "what the argument is",
    [
      row(
        "a constant",
        makes ++ "let a = make(1) in\nlet b = make(1) in\na.read(b.start)",
        int("1"),
      ),
      row(
        "two constants, which decide what is hidden",
        two
        ++ "let pick = fun (b : Bool) -> if b then A else O in\nlet a = pick(true) in\nlet b = pick(false) in\na.read(b.start)",
        Errors(["b.start: Expecting type a.T but got inconsistent type b.T"]),
      ),
      row(
        "a constant and a name for it",
        makes
        ++ "let one = 1 in\nlet a = make(1) in\nlet b = make(one) in\na.read(b.start)",
        int("1"),
      ),
      row(
        "something else",
        makes ++ "make(1 + 1).read(make(1 + 1).start)",
        Errors([
          "make(1 + 1).start: Expecting type it~.T but got inconsistent type it~.T",
        ]),
      ),
      row(
        "something else, where the result's type does not depend on it",
        makes
        ++ "let f = fun (m : Counter) -> m.read(m.next(m.start)) in\nf(make(1 + 1))",
        int("3"),
      ),
      row(
        "a type",
        make_ids
        ++ "let a = make_id@<Bool>(true) in\nlet b = make_id@<Bool>(true) in\na.show(b.of_int(7))",
        int("7"),
      ),
      row(
        "a list column used in a type path",
        "fun (q:[a=Int],f:[Int] -> {type T}) -> type X=f(q.a).T in 0",
        Errors([
          "q.a: A call in a type needs a stable path. Give this argument a name with let first",
        ]),
      ),
      row(
        "a named column and a tuple field containing a list",
        "let f(xs:[Int]):{type T}={type T=Int} in let q=[(a=1)] in let r=q.a in type X=f(r).T in let p=(a=r) in type Y=f(p.a).T in 0",
        int("0"),
      ),
      row(
        "an annotated name for the argument in a type path",
        make_ids
        ++ "type Key = { let n : Int } in module A = { let n = 1 } in module B : Key = A in "
        ++ "let m = make_id@<Key>(A) in let t : make_id@<Key>(B).T = m.of_int(7) in make_id@<Key>(A).show(t)",
        int("7"),
      ),
      row(
        "two types",
        make_ids
        ++ "let a = make_id@<Bool>(true) in\nlet b = make_id@<Int>(1) in\na.show(b.of_int(7))",
        Errors([
          "b.of_int(7): Expecting type a.T but got inconsistent type b.T",
        ]),
      ),
      row(
        "a type and another name for it",
        sets
        ++ "type N = Int in\nlet s = make_set@<Int>(IntOrd) in\nlet t = make_set@<N>(IntOrd) in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[Int]",
          value: "[1]",
        }),
      ),
      row(
        "a type and ?",
        sets
        ++ "let s = make_set@<Int>(IntOrd) in\nlet t = make_set@<?>(IntOrd) in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[?]",
          value: "[1]",
        }),
      ),
      row(
        "a call in a type that does not end",
        counter
        ++ "let forever : Int -> Counter = fun n -> forever(n) in\nlet f = fun (x : forever(1).T) -> x in\n1",
        int("1"),
      ),
    ],
  ),
  (
    "a signature at the binding",
    [
      row(
        "one call, two names with a signature",
        make_ids
        ++ "module UserId : Id = make_id@<Bool>(true) in\nmodule OrderId : Id = make_id@<Bool>(true) in\nOrderId.show(UserId.of_int(7))",
        Errors([
          "UserId.of_int(7): Expecting type OrderId.T but got inconsistent type UserId.T",
        ]),
      ),
      row(
        "one module, two names with a signature",
        ids
        ++ "module UserId : Id = Plain in\nmodule OrderId : Id = Plain in\nOrderId.show(UserId.of_int(7))",
        Errors([
          "UserId.of_int(7): Expecting type OrderId.T but got inconsistent type UserId.T",
        ]),
      ),
      row(
        "a name with a signature, and the call",
        sets
        ++ "let s = make_set@<Int>(IntOrd) in\nlet t : SetOf(Int) = s in\nt.list(s.add(1, s.empty))",
        Errors([
          "s.add(1, s.empty): Expecting type t.T but got inconsistent type s.T",
        ]),
      ),
      row(
        "a name with a signature that says what the type is",
        sets_with
        ++ "let s = make_set@<Int>(IntOrd) in\nlet t : SetWith(Int, s.T) = s in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[Int]",
          value: "[1]",
        }),
      ),
    ],
  ),
  (
    "what a reader sees",
    [
      row(
        "a call's type as the result",
        sets ++ "make_set@<Int>(IntOrd).empty",
        Gives({
          ty: "make_set@<Int>(IntOrd).T",
          value: "[]",
        }),
      ),
      row(
        "a module argument keeps its path after the maker leaves",
        "type S = { type T; let x : T } in module A : { module B : S } = { module B = { type T = Int; let x = 1 } } in let make : S -> S = fun s -> { type T = Int; let x = 1 } in module N = make(A.B) in N.x",
        Gives({
          ty: "make(A.B).T",
          value: "1",
        }),
      ),
      row(
        "a call's type in a message",
        sets ++ "make_set@<Int>(IntOrd).empty + 1",
        Errors([
          "make_set @< Int > (IntOrd).empty: Expecting type Int but got inconsistent type make_set@<Int>(IntOrd).T",
        ]),
      ),
    ],
  ),
  (
    "what is left for a function type that names its parameter",
    [
      row(
        "a value of the hidden type of a set that the function makes",
        sets
        ++ "let singleton = typfun a -> fun (o : Ord(a)) -> fun (x : a) -> let s = make_set@<a>(o) in s.add(x, s.empty) in\nlet s = make_set@<Int>(IntOrd) in\ns.list(singleton@<Int>(IntOrd)(3))",
        Errors([
          /* The local name s can leave. The argument o of the call
             it names must still be available at the returned function. */
          "fun (x:a) -> let s = make_set @< a > (o) in s.add(x, s.empty): Type make_set@<a>(o).T is hidden and o goes out of scope here. Return it in a module together with o",
        ]),
      ),
      row(
        "the same, given the set",
        sets_with
        ++ "let singleton : poly a, t -> SetWith(a, t) -> a -> t = typfun a, t -> fun s -> fun x -> s.add(x, s.empty) in\nlet s = make_set@<Int>(IntOrd) in\ns.list(singleton@<Int, s.T>(s)(3))",
        Gives({
          ty: "[Int]",
          value: "[3]",
        }),
      ),
      row(
        "the same, where the type does not leave",
        sets
        ++ "let dedupe : poly a -> Ord(a) -> [a] -> [a] = typfun a -> fun o -> fun l -> let s = make_set@<a>(o) in case l | [] => [] | x :: _ => s.list(s.add(x, s.empty)) end in\ndedupe@<Int>(IntOrd)([3, 4])",
        Gives({
          ty: "[Int]",
          value: "[3]",
        }),
      ),
      row(
        "the same, returned with its set",
        sets
        ++ "let singleton : poly a -> Ord(a) -> a -> { module S : SetOf(a); let it : S.T } = typfun a -> fun o -> fun x -> let s = make_set@<a>(o) in { module S = s; let it = s.add(x, s.empty) } in\nlet r = singleton@<Int>(IntOrd)(3) in\nr.S.list(r.it)",
        Gives({
          ty: "[Int]",
          value: "[3]",
        }),
      ),
      row(
        "a monad, at the types it is used at",
        modules_of_monad
        ++ "type MonadAt(a, b, ma, mb) = { let return : b -> mb; let bind : (ma, a -> mb) -> mb } in\nlet pair : poly ma, mb -> MonadAt(Int, (Int, Int), ma, mb) -> ma -> mb = typfun ma, mb -> fun m -> fun x -> m.bind(x, fun n -> m.return((n, n))) in\npair@<Option(Int), Option((Int, Int))>({ let return = M.return@<(Int, Int)>; let bind = M.bind@<Int, (Int, Int)> })(Some(2))",
        Gives({
          ty: "Option((Int, Int))",
          value: "Some(2, 2)",
        }),
      ),
    ],
  ),
];

/* Implicit arguments, as the editor would insert them: the choice stands in the
   program, so each is a call as above, and no program here needs a search. A
   module with more members than are asked for is inserted narrowed,
   `(Num : Ord(Int))`. */

let implicits: list((string, list(row))) = [
  (
    "sorting",
    [
      row(
        "a list of numbers",
        sorting ++ "sort@<Int>(IntOrd)([3, 1, 2])",
        Gives({
          ty: "[Int]",
          value: "[1, 2, 3]",
        }),
      ),
      row(
        "a list of lists",
        sorting ++ "sort@<[Int]>(list_ord@<Int>(IntOrd))([[2], [1, 3], [1]])",
        Gives({
          ty: "[[Int]]",
          value: "[[1], [1, 3], [2]]",
        }),
      ),
      row(
        "the other ordering, chosen by hand",
        sorting ++ "sort@<Int>(Down)([3, 1, 2])",
        Gives({
          ty: "[Int]",
          value: "[3, 2, 1]",
        }),
      ),
      row(
        "an ordering of another type",
        sorting ++ "sort@<[Int]>(list_ord@<Int>(IntOrd))([3])",
        Errors(["3: Expecting type [Int] but got inconsistent type Int"]),
      ),
      row(
        "an ordering made of the parameter",
        sorting
        ++ "let sort_all : poly a -> Ord(a) -> [[a]] -> [[a]] = typfun a -> fun o -> sort@<[a]>(list_ord@<a>(o)) in\nsort_all@<Int>(Down)([[1], [2]])",
        Gives({
          ty: "[[Int]]",
          value: "[[2], [1]]",
        }),
      ),
      row(
        "an ordering of the user's own",
        sorting
        ++ "module Mod3 : Ord(Int) = { let compare = fun (x, y) -> (x - x / 3 * 3) - (y - y / 3 * 3) } in\nsort@<Int>(Mod3)([2, 4, 3])",
        Gives({
          ty: "[Int]",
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
        ++ "let s = (let t = make_set@<[Int]>(list_ord@<Int>(IntOrd)) in t.add([1], t.empty)) in\nlet u = make_set@<[Int]>(list_ord@<Int>(IntOrd)) in\nu.list(u.add([2], s))",
        Gives({
          ty: "[[Int]]",
          value: "[[1], [2]]",
        }),
      ),
      row(
        "made in two places, of two orderings",
        sets
        ++ "let s = (let t = make_set@<Int>(Down) in t.add(1, t.empty)) in\nlet u = make_set@<Int>(IntOrd) in\nu.list(u.add(2, s))",
        Errors([
          "s: Expecting type u.T but got inconsistent type make_set@<Int>(Down).T",
        ]),
      ),
      row(
        "the same call twice",
        sets
        ++ "let s = make_set@<Int>(IntOrd) in\nlet t = make_set@<Int>(IntOrd) in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[Int]",
          value: "[1]",
        }),
      ),
      row(
        "of two orderings",
        sets
        ++ "let s = make_set@<Int>(IntOrd) in\nlet t = make_set@<Int>(Down) in\nt.list(s.add(1, s.empty))",
        Errors([
          "s.add(1, s.empty): Expecting type t.T but got inconsistent type s.T",
        ]),
      ),
      row(
        "a choice changed in one of two places",
        sets
        ++ "let s = make_set@<[Int]>(list_ord@<Int>(IntOrd)) in\nlet t = make_set@<[Int]>(list_ord@<Int>(Down)) in\nt.list(t.add([1], s.empty))",
        Errors(["s.empty: Expecting type t.T but got inconsistent type s.T"]),
      ),
    ],
  ),
  (
    "show and equality",
    [
      row(
        "show a pair",
        showing
        ++ "show@<(Int, Bool)>(pair_show@<Int, Bool>(IntShow, BoolShow))((1, true))",
        Gives({
          ty: "String",
          value: "\"1&yes\"",
        }),
      ),
      row(
        "show a list of Options",
        showing
        ++ "show@<[Option(Int)]>(list_show@<Option(Int)>(option_show@<Int>(IntShow)))([Some(1), None])",
        Gives({
          ty: "String",
          value: "\"some 1,none,.\"",
        }),
      ),
      row(
        "compare pairs",
        equal
        ++ "eq@<(Int, [Int])>(pair_eq@<Int, [Int]>(IntEq, list_eq@<Int>(IntEq)))((1, [2]), (1, [2]))",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "compare Options",
        equal ++ "eq@<Option(Int)>(option_eq@<Int>(IntEq))(Some(1), None)",
        Gives({
          ty: "Bool",
          value: "false",
        }),
      ),
      row(
        "compare a hidden type by its own module",
        equal
        ++ "module M : { type T; let one : T; let equal : (T, T) -> Bool } = { type T = Int; let one = 1; let equal = fun (x : Int, y : Int) -> x == y } in\nmodule MEq : Eq(M.T) = { let equal = M.equal } in\neq@<[M.T]>(list_eq@<M.T>(MEq))([M.one], [M.one])",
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
        "one parameter",
        showing
        ++ "let twice : poly a -> Show(a) -> a -> String = typfun a -> fun s -> fun x -> show@<a>(s)(x) ++ show@<a>(s)(x) in\ntwice@<Int>(IntShow)(3)",
        Gives({
          ty: "String",
          value: "\"33\"",
        }),
      ),
      row(
        "two parameters on one type",
        showing_and_equal
        ++ "let both : poly a -> (Show(a), Eq(a), a) -> String = typfun a -> fun (s, e, x) -> if e.equal(x, x) then s.show(x) else \"\" in\nboth@<Int>(IntShow, IntEq, 3)",
        Gives({
          ty: "String",
          value: "\"3\"",
        }),
      ),
      row(
        "two parameters on two types",
        showing_and_equal
        ++ "let both : poly a -> (Show(a), Eq(a), a) -> String = typfun a -> fun (s, e, x) -> if e.equal(x, x) then s.show(x) else \"\" in\nboth@<Bool>(BoolShow, IntEq, true)",
        Errors([
          "IntEq: Expecting type Eq(Bool) but got inconsistent type Eq(Int)",
        ]),
      ),
    ],
  ),
  (
    "a module with more members",
    [
      row(
        "narrowed for a call",
        sorting_with_num ++ "sort@<Int>((Num : Ord(Int)))([3, 1, 2])",
        Gives({
          ty: "[Int]",
          value: "[1, 2, 3]",
        }),
      ),
      row(
        "narrowed inside a call",
        sorting_with_num
        ++ "sort@<[Int]>(list_ord@<Int>((Num : Ord(Int))))([[2], [1, 3], [1]])",
        Gives({
          ty: "[[Int]]",
          value: "[[1], [1, 3], [2]]",
        }),
      ),
      row(
        "narrowed twice alike",
        sets_of_num
        ++ "let s = make_set@<Int>((Num : Ord(Int))) in\nlet t = make_set@<Int>((Num : Ord(Int))) in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[Int]",
          value: "[1]",
        }),
      ),
      row(
        "narrowed to what it is, beside itself",
        sets
        ++ "let s = make_set@<Int>(IntOrd) in\nlet t = make_set@<Int>((IntOrd : Ord(Int))) in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[Int]",
          value: "[1]",
        }),
      ),
      row(
        "narrowed at a name, beside narrowed at a call",
        sets_of_num
        ++ "module N : Ord(Int) = Num in\nlet s = make_set@<Int>(N) in\nlet t = make_set@<Int>((Num : Ord(Int))) in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[Int]",
          value: "[1]",
        }),
      ),
      row(
        "narrowed in two steps",
        sets_of_num
        ++ "let s = make_set@<Int>(((Num : { let zero : Int; let compare : (Int, Int) -> Int }) : Ord(Int))) in\nlet t = make_set@<Int>((Num : Ord(Int))) in\nt.list(s.add(1, s.empty))",
        Gives({
          ty: "[Int]",
          value: "[1]",
        }),
      ),
      row(
        "another module that does the same",
        sets_of_num
        ++ "let s = make_set@<Int>(IntOrd) in\nlet t = make_set@<Int>((Num : Ord(Int))) in\nt.list(s.add(1, s.empty))",
        Errors([
          "s.add(1, s.empty): Expecting type t.T but got inconsistent type s.T",
        ]),
      ),
      row(
        "narrowed so that a type is hidden, twice",
        shift_hiding
        ++ "let a = shift((I : Counter)) in\nlet b = shift((I : Counter)) in\na.read(b.start)",
        Errors(["b.start: Expecting type a.T but got inconsistent type b.T"]),
      ),
      row(
        "narrowed so that a type is hidden, with a name",
        shift_hiding
        ++ "module J : Counter = I in\nlet a = shift(J) in\nlet b = shift(J) in\na.read(b.start)",
        int("1"),
      ),
      row(
        "narrowed so that its hidden type keeps its name",
        "type CounterOf(t) = { type T = t; let start : T; let next : T -> T; let read : T -> Int } in\nmodule Wide : { type T; let start : T; let next : T -> T; let read : T -> Int; let name : String } = { type T = Int; let start = 0; let next = fun (n : Int) -> n + 1; let read = fun (n : Int) -> n; let name = \"w\" } in\nlet first : poly t -> CounterOf(t) -> t = typfun t -> fun m -> m.start in\nWide.read(first@<Wide.T>((Wide : CounterOf(Wide.T))))",
        int("0"),
      ),
    ],
  ),
];

/* The stepper takes the same steps where a type is hidden as where the signature
   gives it, also where the module is a call. */
let steps_of_calls =
  Alcotest.test_case(
    "the steps of a program with calls in types",
    `Slow,
    () => {
      let program =
        a
        ++ "let shift = fun (m : Counter) -> ({ type T = m.T; let start = m.next(m.start); let next = m.next; let read = m.read } : Counter) in\nlet x : shift(A).T = shift(A).next(shift(A).start) in\nshift(A).read(x)";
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

/* A result can be both exported under a signature and used by
   a sibling, on either side of that sibling. */
let members = {
  let setup =
    "type Id={type T;let x:T;let read:T -> Int} in "
    ++ "module A:Id={type T=Int;let x=1;let read=fun z -> z} in module N=A in "
    ++ "let make:Id -> Id=fun m -> {type T=m.T;let x=m.x;let read=m.read} in ";
  let returns = (name, source) => row(name, setup ++ source, int("1"));
  let ids = "module R:{module S:Id;let x:S.T}=";
  let read = " in R.S.read(R.x)";
  let test = "type Test={ module S:Id;let x:make(S).T } in ";
  [
    (
      "calls through siblings",
      [
        returns(
          "name the call twice",
          ids ++ "{module S=make(A);let x=make(N).x}" ++ read,
        ),
        returns(
          "name the argument twice",
          ids ++ "{module S=N;let x=A.x}" ++ read,
        ),
        returns(
          "a value before its owner",
          ids ++ "{let x=make(A).x;module S=make(N)}" ++ read,
        ),
        returns(
          "argument in a signature",
          test
          ++ "module Q:Test={module S=A;let x=make(S).x} in make(Q.S).read(Q.x)",
        ),
        returns(
          "maker and argument in a signature",
          "type Pair={let f:Id -> Id;module S:Id;let x:f(S).T} in module Q:Pair={let f=make;module S=A;let x=f(S).x} in Q.f(Q.S).read(Q.x)",
        ),
        returns(
          "inferred maker and argument",
          "let p={let f=make;module S=A;let x=f(S).x} in p.f(p.S).read(p.x)",
        ),
        returns(
          "a temporary name for the maker",
          "let p=(let h=make in {let f=h;module S=A;let x=h(A).x}) in p.f(p.S).read(p.x)",
        ),
      ],
    ),
  ];
};

let rows =
  List.concat_map(programs @ implicits @ members, ~f=((group, rows)) =>
    List.map(rows, ~f=row => (group ++ ": " ++ row.name, row))
  );

let case = ((name, { program, gives, _ })) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(list(string)))(
      program,
      show(gives),
      show(given(program)),
    )
  );

let cases = List.map(rows, ~f=case) @ [steps_of_calls];

let can_be_read = (program: string): bool =>
  switch (read(program)) {
  | _ => true
  | exception _ => false
  };

let printed_paths = {
  open Language;
  let cases =
    QCheck_Util.core_typs(QCheck.make(MenhirParser.AST.gen_module_path));
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "printed paths read back in both parsers",
    cases,
    ty => {
      List.iter(
        [Typ.pretty_print(ty), QCheck_Util.show_core_typ(ty)],
        ~f=text => {
          let program = "x : " ++ text;
          let expected = Test_Statics_Prelude.parse_typ(text);
          Alcotest.(check(string))(
            text,
            Typ.pretty_print(ty),
            Typ.pretty_print(expected),
          );
          Alcotest.(check(bool))(
            program,
            true,
            Typ.fast_equal(ty, expected),
          );
          Alcotest.(check(bool))(
            program,
            true,
            Exp.equal(
              read(program),
              Test_Statics_Prelude.parse_exp(program),
            ),
          );
        },
      );
      true;
    },
  );
};

/* The parameter a is deliberately absent from the body. Its identity still
   matters, including when the argument is a hole. */
let call_paths = {
  let setup =
    "type S = { type T; let v : T; let read : T -> Int } in "
    ++ "type Arg = { let n : Int } in "
    ++ "module A = { let n = 1 } in module B = { let n = 1 } in "
    ++ "let f : poly a -> Arg -> S = typfun a -> fun m -> { type T = Int; let v = m.n; let read = fun x -> x } in ";
  let check = (~reader=read, name, body, accepted) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        let errors =
          Test_Statics_Prelude.statics(reader(setup ++ body))
          |> Haz3lcore.ErrorPrint.all;
        if (accepted) {
          Alcotest.(check(list(string)))(body, [], errors);
        } else {
          Alcotest.(check(bool))(body, false, List.is_empty(errors));
        };
      },
    );
  [
    check(
      "the empty tuple has one path",
      "fun (g:() -> S,u:()) -> let _:g(u).T=g(()).v in let _:g(()).T=g(u).v in 0",
      true,
    ),
    check(
      "a hole of empty tuple type still leaves the path open",
      "fun (g:((),Int) -> S) -> let u:()=? in let _:g((),1).T=g(u,2).v in 0",
      true,
    ),
    check(
      ~reader=Test_Statics_Prelude.parse_exp,
      "a folded literal names the same argument",
      "fun (g:Int -> S) -> let _:g(^^fold(3)).T=g(3).v in 0",
      true,
    ),
    Alcotest.test_case("a non-path is marked at the argument", `Quick, () => {
      Language.(
        List.iter(
          [
            "if true then A else B",
            "{let n=1}",
            "1+1",
            "(A,1+1)",
            "(A:{type T})",
          ],
          ~f=arg => {
            let source =
              setup
              ++ "let r=(key=A,n=1) in let x:f@<Int>("
              ++ arg
              ++ ").T=? in 0";
            let m =
              Test_Statics_Prelude.statics(
                Test_Statics_Prelude.parse_exp(source),
              );
            let rejected =
              List.filter_map(
                Id.Map.data(m),
                ~f=
                  fun
                  | Info.InfoTyp({ marks: [TypWantPath], user_term, _ }) =>
                    Some(user_term)
                  | _ => None,
              );
            Alcotest.(check(bool))(
              source,
              true,
              List.exists(rejected, ~f=t =>
                switch (Typ.term_of(t)) {
                | Path(Call(_)) => false
                | _ => true
                }
              ),
            );
          },
        )
      )
    }),
    Alcotest.test_case(
      "the argument goes out of scope",
      `Quick,
      () => {
        let program =
          setup ++ "let v = (module C = { let n = 2 } in f@<Int>(C).v) in 0";
        Alcotest.(check(list(string)))(
          program,
          ["Int", "0"],
          show(given(program)),
        );
      },
    ),
    check(
      "an argument returned beside the result of calling on it",
      "let (s,q) = (module C = { let n = 1 } in (f@<Int>(C),C)) in f@<Int>(q).read(s.v)",
      true,
    ),
    check(
      "a local maker with two spellings of a type argument",
      "type Age = Int in let (s,t) = (let local : poly a -> Arg -> S = typfun a -> fun m -> f@<a>(m) in (local@<Age>(A),local@<Int>(A))) in s.read(t.v)",
      true,
    ),
    Alcotest.test_case(
      "different arguments after the maker has gone",
      `Quick,
      () => {
        let program =
          setup
          ++ "let (s,t) = (let local = fun (m : Arg) -> f@<Int>(m) in (local(A),local(B))) in s.read(t.v)";
        Alcotest.(check(list(string)))(
          program,
          ["t.v: Expecting type s.T but got inconsistent type t.T"],
          show(given(program)),
        );
      },
    ),
    check(
      "an exported result cannot supply the type of a call on a different argument",
      "module R:{module S:S;let x:S.T}={module S=f@<Int>(A);let x=f@<Int>(B).v} in R.S.read(R.x)",
      false,
    ),
    check(
      "a call returning a value with no type members",
      "let g = fun (i:Int) -> i in let x : g(1).T = ? in 0",
      false,
    ),
    check(
      "a function member beside a type function",
      "module M = { type Box(a) = [a]; let make = f } in let x : M.Box(Int) = [] in let y : M.make@<Int>(A).T = f@<Int>(A).v in x",
      true,
    ),
    check(
      "a literal in a path gets the one field written on the parameter",
      "module G(a=x:Int):S=f@<Int>(A) in let t:G(1).T=G(a=1).v in G(1).read(t)",
      true,
    ),
    check(
      "a module name in a path needs its own field",
      "module G(a=x:Arg):S=f@<Int>(x) in let t:G(A).T=G(a=A).v in 0",
      false,
    ),
    check(
      "a partially labeled tuple argument does not infer a missing field",
      "module B2={let n=1} in module G(x:Arg):S=f@<Int>(x) in let _:G(A).T=G(((b=B2,A):(a=Arg,b=Arg)).a).v in 0",
      false,
    ),
    check(
      "the labeled entries of a tuple parameter are that argument",
      "module G(a=x:Arg,b=y:Arg):S=f@<Int>(x) in fun (p:(a=Arg,b=Arg)) -> let t:G(p.a,p.b).T=G(p).v in G(b=p.b,a=p.a).read(t)",
      true,
    ),
    check(
      "a call on a pair inside a pair, including a module function",
      "module G(p:(Arg,Int),g:Arg -> S):S=g(A) in let h=f@<Int> in let p=(A,1) in let t:G((A,1),h).T=G(p,f@<Int>).v in G(p,h).read(t)",
      true,
    ),
    check(
      "a hole in either position leaves the result open",
      "module G(x:Arg,y:Arg):S=f@<Int>(x) in let u:G(A,?).T=1 in let v:Int=G(?,B).v in 0",
      true,
    ),
    check(
      "an entry sealed at each call gives two results",
      "module G(x:S,y:Arg):S=x in G((f@<Int>(A):S),B).read(G((f@<Int>(A):S),B).v)",
      false,
    ),
    check(
      "a lowercase value in a path",
      "let a = A in let x : f@<Int>(a).T = f@<Int>(A).v in 0",
      true,
    ),
    check(
      "a lowercase value in a path is not a type parameter",
      "let a = B in let x : f@<Int>(a).T = f@<Int>(A).v in 0",
      false,
    ),
    check(
      "a type argument alias leaving the path",
      "let x = (type Age = Int in f@<Age>(A).v) in f@<Int>(A).read(x)",
      true,
    ),
    check(
      "call in a written path",
      "let x : f@<Int>(A).T = f@<Int>(A).v in f@<Int>(A).read(x)",
      true,
    ),
    check(
      "a module and its second name",
      "module C : Arg = A in let g = f in type N = Int in let x : f@<Int>(A).T = g@<N>(C).v in 0",
      true,
    ),
    check(
      "a written narrowing",
      "let x : f@<Int>((A : Arg)).T = f@<Int>(A).v in 0",
      true,
    ),
    check(
      "equal signatures and different arguments",
      "let x : f@<Int>(A).T = f@<Int>(B).v in 0",
      false,
    ),
    check(
      "different instantiations",
      "let x : f@<Int>(A).T = f@<Bool>(A).v in 0",
      false,
    ),
    check(
      "the hidden result stays usable through the call",
      "let m = f@<{type T; ?}>(A) in m.read(m.v)",
      true,
    ),
    check("holes agree", "let x : f@<?>(A).T = f@<?>(A).v in 0", true),
    check(
      "a hole can be any type",
      "let x : f@<?>(A).T = f@<Int>(A).v in 0",
      true,
    ),
    check(
      "call argument checked in a path",
      "let x : f@<Int>(true).T = ? in 0",
      false,
    ),
    check(
      "polymorphic module",
      "let m : poly a -> S = typfun a -> { type T = Int; let v = 1; let read = fun x -> x } in type N = Int in let x : m@<N>.T = m@<Int>.v in 0",
      true,
    ),
  ];
};

/* A bad projection can have errors of its own and a separate mismatch
   on the result. Check both, including the label of each marked dot. */
let call_errors = source => {
  open Language;
  let infos = Test_Statics_Prelude.statics(read(source));
  Id.Map.data(infos)
  |> List.concat_map(~f=info =>
       List.map(Info.marks_of(info), ~f=mark =>
         switch (info, mark) {
         | (_, Mark.DuplicateLabel(l, _)) => "duplicate " ++ l
         | (_, LabelNotFound(l, _)) => "missing " ++ l
         | (
             InfoExp({
               user_term: { term: Dot(_, { term: Label(l), _ }), _ },
               _,
             }),
             ExpectationMismatch(_),
           ) =>
           "mismatch at " ++ l
         /* Reject every unclassified mark, even one both programs share.
            Otherwise the comparison could pass for unrelated errors. */
         | _ =>
           Alcotest.fail(
             String.concat(
               ~sep="\n",
               [source, ...Haz3lcore.ErrorPrint.all(infos)],
             ),
           )
         }
       )
     )
  |> List.sort(~compare=String.compare);
};

let call_mismatch = source =>
  switch (call_errors(source)) {
  | [] => false
  | ["mismatch at x" | "mismatch at v"] => true
  /* Any other error, or a second one, would make the example fail for
     a reason other than the intended mismatch. */
  | errors =>
    Alcotest.fail(source ++ "\n" ++ String.concat(~sep="\n", errors))
  };

let use_arguments = (x, y) =>
  Printf.sprintf("let _:f(%s).T=f(%s).v in 0", x, y);
let repeated = ["duplicate a", "duplicate a", "missing a"];
let wrong_pair = ["mismatch at a"];

let projected_arguments = {
  let pre = "type S={type T; let v:T} in ";
  let modules =
    pre
    ++ "type Arg={let n:Int} in module A={let n=1} in module B2={let n=1} in fun (f:Arg -> S) -> ";
  let pair = pre ++ "fun (f:(x=Int,y=Int) -> S,p:Int,q:Int) -> ";
  List.map(
    [
      (modules, "A", "(a=A,a=B2).a", repeated),
      (pair, "x=p,y=q", "(a=(p,q),b=p).a", wrong_pair),
      (pair, "x=p,y=q", "(a=(y=q,x=p),b=p).a", wrong_pair),
      (pair, "x=p,y=q", "(a=(x=p,y=q),b=p).a", []),
      (modules, "A", "((a=A,b=B2):(a=Arg,b=Arg)).a", []),
      (modules, "A", "((A,B2):(a=Arg,b=Arg)).a", []),
      (modules, "A", "((b=B2,a=A):(a=Arg,b=Arg)).a", []),
      (modules, "A", "(((a=A,b=B2):(a=Arg,b=Arg)):(a=Arg,b=Arg)).a", []),
    ],
    ~f=((setup, x, e, errors)) =>
    Alcotest.test_case(
      "selected argument " ++ e,
      `Quick,
      () => {
        let check = (a, b, errors) => {
          let source = setup ++ use_arguments(a, b);
          let expected =
            List.is_empty(errors) ? [] : errors @ ["mismatch at v"];
          Alcotest.(check(list(string)))(
            source,
            List.sort(expected, ~compare=String.compare),
            call_errors(source),
          );
        };
        check(x, e, errors);
        check(e, x, errors);
        check(e, e, errors @ errors);
      },
    )
  );
};

/* The argument can always be an expression. Only paths can occur in a type. */
let argument_identities = {
  let setup =
    "type S={type T; let v:T} in type Arg={let n:Int} in "
    ++ "module A={let n=1} in module B=A in module B2={let n=1} in "
    ++ "let p=(a=A,b=A) in module W={module M=A} in "
    ++ "let id=fun (m:Arg) -> m in fun (f:Arg -> S) -> ";
  List.map(
    [
      ("B", true, true),
      ("p.a", true, true),
      ("(a=A,b=A).a", true, true),
      ("(a=B2,b=A).b", true, true),
      ("(a=B2,b=A).a", true, false),
      ("W.M", true, true),
      ("{module M=A}.M", false, true),
      ("let q=A in q", false, true),
      ("if true then A else A", false, true),
      ("if true then A else B2", false, false),
      ("(fun m -> m)(A)", false, false),
      ("id(A)", true, false),
    ],
    ~f=((e, path, same)) =>
    Alcotest.test_case(
      "argument " ++ e,
      `Quick,
      () => {
        let check = (x, y) => {
          let body = use_arguments(x, y);
          Alcotest.(check(bool))(body, !same, call_mismatch(setup ++ body));
        };
        check("A", e);
        if (path) {
          check(e, "A");
        };
      },
    )
  );
};

/* Give the module alias generator a client that calls a maker. Its
   result's representation contains the number supplied by the argument. */
let gen_call = {
  open QCheck.Gen;
  let* (names, n, count, boxed) = Test_HiddenTypesDesign.draw;
  let* poly = bool;
  let* narrowed = bool;
  let* fn = oneof_list(["f", "g"]);
  let* local = bool;
  let* project = bool;
  let* selected =
    oneof_list([`Repeated, `Positional, `Swapped, `Labeled, `Ascribed]);
  let arg = "{ let n = " ++ Int.to_string(n) ++ " }";
  let signature = "{ let n : Int }";
  let ty = boxed ? "[Int]" : "Int";
  let v = boxed ? "[m.n]" : "m.n";
  let read = boxed ? "case x | [] => 0 | k :: _ => k end" : "x";
  let pre = "type Arg = " ++ signature ++ " in module D = " ++ arg ++ " in ";
  let program = (~shown, which) =>
    pre
    ++ "type N = Int in "
    ++ Test_ModuleDesign.with_names(
         names,
         "Arg",
         arg,
         (a, b) => {
           let x =
             switch (which) {
             | `Self => a
             | `Alias => b
             | `Other => "D"
             };
           let b = project ? "(a=D,b=" ++ b ++ ").b" : b;
           let x = narrowed ? "(" ++ x ++ " : Arg)" : x;
           let rec more = (i, x) =>
             i == 0 ? x : "s.next(" ++ more(i - 1, x) ++ ")";
           let first = (poly ? "f@<Int>" : "f") ++ "(" ++ a ++ ")";
           let second = fn ++ (poly ? "@<N>" : "") ++ "(" ++ x ++ ")";
           let maker =
             "let f : "
             ++ (poly ? "poly a -> " : "")
             ++ "Arg -> S = "
             ++ (poly ? "typfun a -> " : "")
             ++ "fun m -> { type T = "
             ++ ty
             ++ "; let v = "
             ++ v
             ++ "; let read = fun x -> "
             ++ read
             ++ "; let next = fun x -> x } in let g = f in ";
           "type S = { type T"
           ++ (shown ? " = " ++ ty : "")
           ++ "; let v : T; let read : T -> Int; let next : T -> T } in "
           ++ (
             local
               ? "let (s,t) = ("
                 ++ maker
                 ++ "("
                 ++ first
                 ++ ","
                 ++ second
                 ++ ")) in "
               : maker
                 ++ "let s = "
                 ++ first
                 ++ " in let t = "
                 ++ second
                 ++ " in let v : "
                 ++ fn
                 ++ (poly ? "@<N>" : "")
                 ++ "("
                 ++ b
                 ++ ").T = s.v in "
           )
           ++ "s.read("
           ++ more(count, "t.v")
           ++ ")";
         },
       );
  let projection = use =>
    pre
    ++ "type S={type T;let v:T} in "
    ++ Test_ModuleDesign.with_names(
         names,
         "Arg",
         arg,
         (a, b) => {
           let field = e => "fun (f:Arg -> S) -> " ++ use(a, e);
           let pair = e =>
             "fun (f:(x=Arg,y=Arg) -> S) -> "
             ++ use("x=" ++ a ++ ",y=D", "(a=(" ++ e ++ "),b=D).a");
           switch (selected) {
           | `Repeated => field("(a=" ++ b ++ ",a=D).a")
           | `Ascribed => field("((a=" ++ b ++ ",b=D):(a=Arg,b=Arg)).a")
           | `Positional => pair(b ++ ",D")
           | `Swapped => pair("y=D,x=" ++ b)
           | `Labeled => pair("x=" ++ b ++ ",y=D")
           };
         },
       );
  return((program, Int.to_string(n), projection));
};

/* Selecting a second name in a type or in a call gives the same errors. */
let selection_preserves_errors = projection => {
  let left = projection(use_arguments);
  let right = projection((a, b) => use_arguments(b, a));
  Alcotest.(check(list(string)))(
    right,
    call_errors(left),
    call_errors(right),
  );
};

let call_laws = {
  let cases =
    QCheck.make(
      ~print=
        ((p, _, projection)) =>
          p(~shown=false, `Alias) ++ "\n" ++ projection(use_arguments),
      gen_call,
    );
  let law = (name, holds) =>
    QuickAndSlow.law(~quick=1, ~count=40, name, cases, holds);
  let run = program => show(given(program));
  let gives = (program, expected) =>
    Alcotest.(check(list(string)))(
      program,
      ["Int", expected],
      run(program),
    );
  law(
    "A second name inside a call preserves the type, result and projection errors",
    ((p, n, projection)) => {
    selection_preserves_errors(projection);
    gives(p(~shown=false, `Self), n);
    gives(p(~shown=false, `Alias), n);
    true;
  })
  @ law("Different argument modules give distinct hidden types", ((p, n, _)) => {
      gives(p(~shown=false, `Self), n);
      let program = p(~shown=false, `Other);
      Alcotest.(check(list(string)))(
        program,
        ["t.v: Expecting type s.T but got inconsistent type t.T"],
        run(program),
      );
      true;
    })
  @ law(
      "Exposing the representation preserves an accepted call", ((p, n, _)) => {
      gives(p(~shown=false, `Alias), n);
      gives(p(~shown=true, `Alias), n);
      true;
    });
};

let tests = (
  "Statics.ModuleCallsDesign",
  [
    Alcotest.test_case(
      "type instantiation before a dot and float comparison", `Quick, () =>
      List.iter(
        [
          "M@<Int>.push",
          "1.0 >. 0.0",
          "x : M@<Int>.Inner.T",
          "x : Make@<Int>(A).T",
          "x : f((A : S)).T",
          "x : f(1).T",
          "x : f((1)).T",
          "x : f(((1))).T",
          "x@<Make@<Int>(A).T>.value >. 0.0",
          "x@<Make@<Int>(A).T>.value > 0",
        ],
        ~f=s =>
        Alcotest.(check(bool))(
          s,
          true,
          Language.Exp.equal(read(s), Test_Statics_Prelude.parse_exp(s)),
        )
      )
    ),
    Alcotest.test_case(
      "all programs can be read",
      `Quick,
      () => {
        List.iter(rows, ~f=((name, { program, _ })) =>
          Alcotest.(check(bool))(
            name ++ "\n" ++ program,
            true,
            can_be_read(program),
          )
        );
        Alcotest.(check(option(string)))(
          "a name twice",
          None,
          List.find_a_dup(List.map(rows, ~f=fst), ~compare=String.compare),
        );
      },
    ),
  ]
  @ [
    Alcotest.test_case(
      "names on both sides of an error",
      `Quick,
      () => {
        let program =
          sets ++ "make_set@<Int>(IntOrd).list(make_set@<Int>(Down).empty)";
        Alcotest.(check(list(string)))(
          program,
          [
            "make_set @< Int > (Down).empty: Expecting type make_set@<Int>(IntOrd).T but got inconsistent type make_set@<Int>(Down).T",
          ],
          show(given(program)),
        );
      },
    ),
  ]
  @ printed_paths
  @ cases
  @ call_paths
  @ projected_arguments
  @ argument_identities
  @ call_laws,
);
