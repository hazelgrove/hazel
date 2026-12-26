open Test_ModuleDesign;
open Test_HiddenTypesDesign;

/* The program without what makes a type member readonly, and with every
   member of a module in its signature. */
let shown = (program: string): string =>
  List.fold(["private ", "readonly "], ~init=program, ~f=(program, word) =>
    String.substr_replace_all(program, ~pattern=word, ~with_="")
  );

/* Words before the items of a module say what the signature that it synthesizes
   says of them: `private` leaves the item out, and a `readonly type` is one there. [around] is the program around the
   module, which stands for the module without the words at that signature. */
let qualified = (~instead=?, name, items, signature, around, gives) =>
  row(
    ~instead?,
    ~stands_for=around("(" ++ shown(items) ++ " : " ++ signature ++ ")"),
    name,
    around(items),
    gives,
  );

let bool = value =>
  Gives({
    ty: "Bool",
    value,
  });

let counts = "type T = + Count(Int); let zero = Count(0); let make(n : Int) = Count(if n < 0 then 0 else n); let read(c : T) = case c | Count(n) => n end";
let count_of = name =>
  "module "
  ++ name
  ++ " : { readonly type T = + Count(Int); let zero : T; let make : Int -> T; let read : T -> Int } =\n  { "
  ++ counts
  ++ " } in\n";
let count = count_of("M");
let own = count ++ "type U = + Count(Bool) in\n";
let tree = "module Tree : { readonly type T = + Leaf + Node(T, Int, T); let empty : T; let add : (Int, T) -> T; let size : T -> Int } =\n  { type T = + Leaf + Node(T, Int, T); let empty = Leaf; let add : (Int, T) -> T = fun (x, t) -> case t | Leaf => Node(Leaf, x, Leaf) | Node(l, y, r) => if x < y then Node(add(x, l), y, r) else if x > y then Node(l, y, add(x, r)) else t end; let size : T -> Int = fun t -> case t | Leaf => 0 | Node(l, _, r) => size(l) + 1 + size(r) end } in\n";
let box = "module Box : { readonly type T(a) = + Box(a, Int); let make : poly a -> a -> T(a) } =\n  { type T(a) = + Box(a, Int); let make = typfun a -> fun (x : a) -> Box(x, 0) : T(a) } in\n";
let short = "module Count = { readonly type T = + Count(Int); let make(n : Int) = Count(if n < 0 then 0 else n) } in\n";

/* The message at a constructor in an expression. The function is named where the
   module has one that gives the type and takes none of it. */
let only_in_patterns = "Count: Constructor Count of M.T can only be used in patterns outside of M; M.make makes one";
let only_in_patterns_of_tree = name =>
  name
  ++ ": Constructor "
  ++ name
  ++ " of Tree.T can only be used in patterns outside of Tree";
let not_defined = "Count: Constructor is not defined";

let programs: list((string, list(row))) = [
  (
    "matching from outside",
    [
      row("a case", count ++ "case M.make(3) | Count(n) => n end", int("3")),
      row(
        "in a tuple",
        count ++ "case (M.make(3), 1) | (Count(n), k) => n + k end",
        int("4"),
      ),
      row(
        "in another constructor",
        count
        ++ "let o : Option(M.T) = Some(M.make(3)) in\ncase o | Some(Count(n)) => n | None => 0 end",
        int("3"),
      ),
      row(
        ~instead=int("3"),
        "in another constructor, its type not written",
        count ++ "case Some(M.make(3)) | Some(Count(n)) => n | None => 0 end",
        Errors([not_defined]),
      ),
      row("a let", count ++ "let Count(n) = M.make(3) in\nn", int("3")),
      row(
        "a function's argument",
        count ++ "let f = fun (Count(n) : M.T) -> n + 1 in\nf(M.make(3))",
        int("4"),
      ),
      row(
        "a function's argument, its type not written",
        count ++ "let f = fun Count(n) -> n + 1 in\nf(M.make(3))",
        Errors([not_defined]),
      ),
      row(
        "plus, written outside",
        count
        ++ "let plus : (M.T, M.T) -> M.T = fun (Count(a), Count(b)) -> M.make(a + b) in\nM.read(plus(M.make(3), M.make(4)))",
        int("7"),
      ),
      row(
        "no step to Int",
        count ++ "M.make(3) + 1",
        Errors([
          "M.make(3): Expecting type Int but got inconsistent type M.T",
        ]),
      ),
      row(
        "a case is missing",
        tree ++ "case Tree.empty | Leaf => 0 end",
        Errors(["case Tree.empty | Leaf => 0 end: Match is not exhaustive"]),
      ),
      row(
        "a case inside is missing",
        tree ++ "case Tree.empty | Leaf => 0 | Node(Leaf, _, _) => 1 end",
        Errors([
          "case Tree.empty | Leaf => 0 | Node(Leaf, _, _) => 1 end: Match is not exhaustive",
        ]),
      ),
    ],
  ),
  (
    "constructing from outside",
    [
      row(
        "where its type is expected",
        count ++ "M.read(Count(-1))",
        Errors([only_in_patterns]),
      ),
      row(
        "at an annotation",
        count ++ "let c : M.T = Count(-1) in\nM.read(c)",
        Errors([only_in_patterns]),
      ),
      row(
        "where nothing is expected",
        count ++ "Count(-1)",
        Errors([only_in_patterns]),
      ),
      row(
        "a tree from the parts of one",
        tree
        ++ "case Tree.add(1, Tree.empty) | Node(l, x, r) => Tree.size(Node(r, x, l)) | Leaf => 9 end",
        Errors([only_in_patterns_of_tree("Node")]),
      ),
    ],
  ),
  (
    "which type it is",
    [
      row(
        "a second name of the module",
        count
        ++ "module N = M in\ncase N.make(4) | Count(n) => M.read(N.make(n)) end",
        int("4"),
      ),
      row(
        "a second name of the type",
        count
        ++ "type C = M.T in\nlet c : C = M.make(4) in\ncase c | Count(n) => n + M.read(c) end",
        int("8"),
      ),
      row(
        "a second name of the type, constructing",
        count ++ "type C = M.T in\nM.read(Count(-5))",
        Errors([only_in_patterns]),
      ),
      row(
        "another module with the same definition",
        count ++ count_of("N") ++ "M.read(N.make(1))",
        Errors([
          "N.make(1): Expecting type M.T but got inconsistent type N.T",
        ]),
      ),
      row(
        "the module given such a signature again",
        count
        ++ "module N : { readonly type T = + Count(Int); let zero : T; let make : Int -> T; let read : T -> Int } = M in\nM.read(N.make(1))",
        Errors([
          "N.make(1): Expecting type M.T but got inconsistent type N.T",
        ]),
      ),
      row(
        "at a signature that hides it",
        count
        ++ "module N : { type T; let zero : T; let make : Int -> T; let read : T -> Int } = M in\ncase N.make(1) | Count(n) => n end",
        Errors([not_defined]),
      ),
      row(
        "at a signature that shows it",
        count
        ++ "module N : { type T = + Count(Int); let zero : T; let make : Int -> T; let read : T -> Int } = M in\n1",
        Errors(["M: Type member T is readonly but its signature shows it"]),
      ),
      row(
        "leaving its module's scope",
        "let c = (" ++ count ++ "M.make(3)) in\n1",
        Errors([
          "M.make(3): Type M.T is hidden, and M is not in scope outside; return it in a module together with M",
        ]),
      ),
      row(
        "matched before it leaves",
        "let n = (" ++ count ++ "case M.make(3) | Count(n) => n end) in\nn",
        int("3"),
      ),
    ],
  ),
  (
    "a constructor of the same name",
    [
      row(
        "one's own, in an expression",
        own ++ "case Count(true) | Count(b) => b end",
        bool("true"),
      ),
      row(
        "the module's, in a pattern",
        own ++ "case M.make(5) | Count(n) => n end",
        int("5"),
      ),
      row(
        "both in one pattern",
        own
        ++ "case (Count(true), M.make(3)) | (Count(b), Count(n)) => if b then n else 0 end",
        int("3"),
      ),
      row(
        ~instead=Errors([only_in_patterns]),
        "one's own where the module's type is expected",
        own ++ "M.read(Count(true))",
        Errors([
          "Count(true): Expecting type M.T but got inconsistent type U",
        ]),
      ),
      row(
        "a later second name of the type does not take one's own away",
        own ++ "type C = M.T in\ncase Count(true) | Count(b) => b end",
        bool("true"),
      ),
    ],
  ),
  (
    "a definition that is no sum",
    [
      row(
        ~instead=int("1"),
        "an Int",
        "module M : { readonly type T = Int; let make : Int -> T } = { type T = Int; let make(n : Int) = n } in\ncase M.make(3) | 3 => 1 | _ => 0 end",
        Errors([
          "Int: Expected a sum type after readonly; type T without a definition hides it",
        ]),
      ),
      row(
        ~instead=int("3"),
        "a tuple",
        "module M : { readonly type T = (Int, Int); let make : Int -> T } = { type T = (Int, Int); let make(n : Int) = (n, n) } in\nlet (a, _) = M.make(3) in\na",
        Errors([
          "(Int, Int): Expected a sum type after readonly; type T without a definition hides it",
        ]),
      ),
      row(
        "a labeled tuple in a constructor",
        "module M : { readonly type T = + Point((x=Int, y=Int)); let make : Int -> T } = { type T = + Point((x=Int, y=Int)); let make(n : Int) = Point((x=n, y=n)) } in\nlet Point(p) = M.make(3) in\np.x",
        int("3"),
      ),
    ],
  ),
  (
    "parameters and recursion",
    [
      row(
        "a parameter",
        box
        ++ "case Box.make@<Bool>(true) | Box(b, n) => if b then n else 1 end",
        int("0"),
      ),
      row(
        "a parameter, used as another type",
        box ++ "case Box.make@<Bool>(true) | Box(b, n) => b + n end",
        Errors(["b: Expecting type Int but got inconsistent type Bool"]),
      ),
      row(
        "reading a whole tree",
        tree
        ++ "let sum : Tree.T -> Int = fun t -> case t | Leaf => 0 | Node(l, x, r) => sum(l) + x + sum(r) end in\nsum(Tree.add(3, Tree.add(1, Tree.empty)))",
        int("4"),
      ),
      row(
        "a part of a tree is a tree of the module",
        tree
        ++ "case Tree.add(3, Tree.add(1, Tree.empty)) | Node(_, _, r) => Tree.size(r) | Leaf => 9 end",
        int("1"),
      ),
    ],
  ),
  (
    "holes and ?",
    [
      row(
        ~instead=int("1"),
        "a hole for the pattern",
        count ++ "case M.make(3) | ? => 1 end",
        int("case Count(3) | ? => 1 end"),
      ),
      row(
        ~instead=int("1"),
        "a hole in the pattern",
        count ++ "case M.make(3) | Count(?) => 1 end",
        int("case Count(3) | Count(?) => 1 end"),
      ),
      row(
        "a hole for the definition",
        "module M : { readonly type T = + Count(Int); let zero : T } = { type T = ?; let zero = Count(0) } in\ncase M.zero | Count(n) => n end",
        int("0"),
      ),
      row(
        "matching a value of unknown type",
        count ++ "let h : ? = M.make(5) in\ncase h | Count(n) => n end",
        Errors([not_defined]),
      ),
      row(
        "? as a way in",
        count
        ++ "type U = + Count(Int) in\nlet h : ? = (Count(-5) : U) in\nM.read(h)",
        int("-5"),
      ),
    ],
  ),
  (
    "equality",
    [
      row(
        ~instead=
          Errors([
            "M.make(1) == M.make(1): Values of type M.T cannot be compared: M hides what the type is",
          ]),
        "two counts",
        count ++ "M.make(1) == M.make(1)",
        bool("true"),
      ),
      row(
        "two trees of the same numbers",
        tree
        ++ "Tree.add(1, Tree.add(2, Tree.empty)) == Tree.add(2, Tree.add(1, Tree.empty))",
        bool("false"),
      ),
      row(
        "with a constructor",
        count ++ "M.make(1) == Count(1)",
        Errors([only_in_patterns]),
      ),
    ],
  ),
  (
    "the short ways to write one",
    [
      /* `readonly` at a type item of a module without a signature stands for the
         module at its own signature, with `readonly` there. */
      row(
        "readonly in a module without a signature",
        short ++ "case Count.make(-3) | Count(n) => n end",
        int("0"),
      ),
      row(
        "readonly in a module without a signature, constructing",
        short ++ "let c : Count.T = Count(-3) in\n1",
        Errors([
          "Count: Constructor Count of Count.T can only be used in patterns outside of Count; Count.make makes one",
        ]),
      ),
      /* Where the type is shown, `type Count` brings the constructor Count, and
         that hides the module Count. */
      row(
        "the type and the module of one name",
        short
        ++ "type Count = Count.T in\nlet c : Count = Count.make(3) in\nlet Count(n) = c in\nn",
        int("3"),
      ),
      row(
        "the type and the module of one name, the constructor of another",
        "module Count = { readonly type T = + C(Int); let make(n : Int) = C(n) } in\ntype Count = Count.T in\nlet c : Count = Count.make(3) in\nlet C(n) = c in\nn",
        int("3"),
      ),
      /* A sum type alone, as today: a type apart from Int that everybody makes,
         and the same as one with the same constructors. */
      row(
        "a sum type is not an Int",
        "type Count = + Count(Int) in\nCount(3) + 1",
        Errors([
          "Count(3): Expecting type Int but got inconsistent type Count",
        ]),
      ),
      row(
        "two sum types",
        "type Count = + Count(Int) in\ntype Id = + Id(Int) in\nlet c : Count = Id(3) in\n1",
        Errors(["Id(3): Expecting type Count but got inconsistent type Id"]),
      ),
      row(
        "two sum types with the same constructors",
        "type A = + Id(Int) in\ntype B = + Id(Int) in\nlet a : A = Id(3) in\nlet Id(n) = (a : B) in\nn",
        int("3"),
      ),
    ],
  ),
  (
    "private before an item",
    [
      qualified(
        "whole module",
        "{ private let h = 42; let x = 1 }",
        "{ let x : Int }",
        m => "module M = " ++ m ++ " in M",
        Gives({
          ty: "{ let x : Int }",
          value: "{ let x = 1 }",
        }),
      ),
      qualified(
        "module equality",
        "{ private let h = fun n -> n; let x = 1 }",
        "{ let x : Int }",
        m => "module M = " ++ m ++ " in M == M",
        bool("true"),
      ),
      qualified(
        "used inside",
        "{ private let h = fun (n : Int) -> n * 2; let twice = fun (n : Int) -> h(n) }",
        "{ let twice : Int -> Int }",
        m => "module M = " ++ m ++ " in\nM.twice(4)",
        int("8"),
      ),
      qualified(
        "used outside",
        "{ private let h = fun (n : Int) -> n * 2; let twice = fun (n : Int) -> h(n) }",
        "{ let twice : Int -> Int }",
        m => "module M = " ++ m ++ " in\nM.h(4)",
        Errors(["h: Member h is private to M"]),
      ),
      row(
        "a public type depends on a private module value",
        "module M = { private let p = { readonly type T = + C }; type X = p.T } in 1",
        Errors([
          "p.T: Type p.T is hidden, and p is not in scope outside; return it in a module together with p",
        ]),
      ),
      row(
        "a public path for the private module value",
        "module M = { private let p = { readonly type T = + C; let x = C }; module P = p; let x = p.x } in case M.x | C => 1 end",
        int("1"),
      ),
      row(
        "a public member depends on a private module value",
        "module M = { private let p = { readonly type T = + C; let x = C }; let x = p.x } in 1",
        Errors([
          "p.x: Type p.T is hidden, and p is not in scope outside; return it in a module together with p",
        ]),
      ),
      row(
        "private type",
        "module M = { private type T = Int } in 1",
        Errors(["T: private can only precede let in a module"]),
      ),
      row(
        "private module",
        "module M = { private module P = {} } in 1",
        Errors(["P: private can only precede let in a module"]),
      ),
    ],
  ),
  (
    "readonly before a type item",
    [
      row(
        "matching",
        "module Count = { readonly type T = + Count(Int); let make(n : Int) = Count(if n < 0 then 0 else n) } in\ncase Count.make(-3) | Count(n) => n end",
        int("0"),
      ),
      row(
        "constructing",
        "module M = { readonly type T = + Count(Int); let make(n : Int) = Count(if n < 0 then 0 else n) } in\nlet c : M.T = Count(-3) in\n1",
        Errors([only_in_patterns]),
      ),
    ],
  ),
  (
    "words before items under a written signature",
    [
      row(
        "a different sum in the module",
        "module M : { readonly type T = + C(Int) } = { type T = + D(Int) } in 0",
        Errors([
          "+ D(Int): Type member T is defined as + D(Int) but its signature declares + C(Int)",
        ]),
      ),
      row(
        "a nested path retains its pattern",
        "module M = { readonly type T = + C(Int); let x = C(3) } in module P = { module N = M } in case P.N.x | C(n) => n end",
        int("3"),
      ),
      row(
        "both signature and implementation say readonly",
        "module M : { readonly type T = + C(Int); let x : T } = { readonly type T = + C(Int); let x = C(3) } in let C(n) = M.x in n",
        int("3"),
      ),
      row(
        "no maker when the argument needs a T",
        "module M = { readonly type T = + C(Int); let keep(t : T) : T = t } in C(1)",
        Errors([
          "C: Constructor C of M.T can only be used in patterns outside of M",
        ]),
      ),
      row(
        "a private value shadowed by a public one",
        "module M = { private let h = 1; let h = h + 1 } in M.h",
        int("2"),
      ),
      row(
        "a nested readonly constructor is still only a pattern",
        "module M = { module N = { readonly type T = + C; let x = C } } in C",
        Errors([
          "C: Constructor C of M.N.T can only be used in patterns outside of M.N",
        ]),
      ),
      row(
        "two matching paths give no unique constructor hint",
        "module A = { readonly type T = + C } in module B = { readonly type T = + C } in C",
        Errors(["C: Constructor is not defined"]),
      ),
      row(
        "a hole does not expose a readonly sum",
        "module M : { type T = ?; let x : T } = { readonly type T = + C(Int); let x = C(1) } in 1",
        int("1"),
      ),
      row(
        "readonly cannot be made visible",
        "module M : { type T = + C } = { readonly type T = + C } in 1",
        Errors(["T: Type member T is readonly but its signature shows it"]),
      ),
      row(
        "private in a signature",
        "module M : { private let x : Int } = { let x = 1 } in 1",
        Errors([
          "private let x:Int: A signature cannot declare private members",
        ]),
      ),
      row(
        "not a sum",
        "module M = { readonly type T = Int } in 1",
        Errors([
          "Int: Expected a sum type after readonly; type T without a definition hides it",
        ]),
      ),
      row(
        "fully hidden",
        "module M : {type T; let x : T} = { readonly type T = + C; let x = C } in case M.x | C => 0 end",
        Errors(["C: Constructor is not defined"]),
      ),
      row(
        "private helper and inferred result",
        "module Count = { readonly type T = + Count(Int); private let floor = 0; let make(n : Int) = Count(if n < floor then floor else n) } in case Count.make(-1) | Count(n) => n end",
        int("0"),
      ),
      row(
        "inferred result stays a path",
        "module M = { readonly type T = + C(Int); let x = C(1) } in M.x + 1",
        Errors(["M.x: Expecting type Int but got inconsistent type M.T"]),
      ),
      row(
        "private, where the signature lists it",
        "module M : { let h : Int; let x : Int } = { private let h = 1; let x = 2 } in\n1",
        Errors(["h: Member h is private but its signature declares it"]),
      ),
    ],
  ),
];

/* A path to a readonly sum must supply both the identity for comparing
   values and the sum for checking patterns. */
let made = {
  let make = "module Make(n : Int) = { readonly type T = + Count(Int); private let k = n; let make(x : Int) : T = Count(x + k) } in ";
  let m = make ++ "module M = Make(1) in ";
  let poly = "type S(a) = { readonly type T = + Box(a); let v : T } in module Wrap@<a>(x : a) : S(a) = { type T = + Box(a); let v = Box(x) } in ";
  let use = "let read(m : { let v : Int }) = m.v in ";
  [
    row(
      "literal helper beside a readonly type",
      "let f(m : { readonly type T = + C(Int); let x : T }) = case m.x | C(n) => n end in f({ type T = + C(Int); let helper = 1; let x = C(helper) })",
      int("1"),
    ),
    row(
      "case on a call",
      make ++ "case Make(2).make(3) | Count(x) => x end",
      int("5"),
    ),
    row(
      "pattern at a call path",
      m ++ "let read(Count(x) : Make(1).T) = x in read(M.make(3))",
      int("4"),
    ),
    row(
      "a maker alias",
      m
      ++ "let f = Make in let x : f(1).T = M.make(0) in case x | Count(n) => n end",
      int("1"),
    ),
    row(
      "another maker argument",
      m ++ "module N = Make(2) in let x : M.T = N.make(0) in 1",
      Errors(["N.make(0): Expecting type M.T but got inconsistent type N.T"]),
    ),
    row(
      "private result helper",
      m ++ "M.k",
      Errors(["k: Member k is private to M"]),
    ),
    row(
      "construct through an alias",
      m ++ "let x : M.T = Count(0) in 1",
      Errors([only_in_patterns]),
    ),
    row(
      "written result signature",
      poly ++ "case Wrap@<Int>(4).v | Box(x) => x end",
      int("4"),
    ),
    row(
      "written call path",
      poly
      ++ "let x : Wrap@<Int>(5).T = Wrap@<Int>(5).v in let Box(n) = x in n",
      int("5"),
    ),
    row(
      "private item in argument",
      use ++ "read({ private let x = 1; let v = x + 2 })",
      int("3"),
    ),
    row(
      "private polymorphic helper in argument",
      use ++ "read({ private let id@<a>(x : a) = x; let v = id@<Int>(6) })",
      int("6"),
    ),
    row(
      "private alias inside maker",
      "module P(n : Int) = { private let f(x : Int) = n + x; let v = f(2) } in P(4).v",
      int("6"),
    ),
  ];
};

/* Small clients of module casts. The signature may hide the representation
   again, but casting a helper must preserve its captured environment. */
let small_casts = [
  row(
    "captured private value",
    "module M : { let f : Int -> Int } = { private let k = 2; let f(n : Int) = n + k } in M.f(3)",
    int("5"),
  ),
  row(
    "hidden after readonly",
    "module M : { type T; let v : T } = { readonly type T = + Count(Int); let v = Count(1) } in case M.v | Count(n) => n end",
    Errors([not_defined]),
  ),
  row(
    "known after a hole",
    "module M = { ?; private let h = 2; let x = h } in ((M : ?) : { let x : Int }).x",
    int("2"),
  ),
  row(
    "nested closure",
    "module M : { module N : { let f : Int -> Int } } = { private let k = 3; module N = { let f(x : Int) = x + k } } in M.N.f(4)",
    int("7"),
  ),
  row(
    "a readonly sum after a cast",
    "module M : { readonly type T = + C(Int); let v : T } = { type T = + C(Int); private let n = 3; let v = C(n) } in let C(x) = M.v in x",
    int("3"),
  ),
];

let rows =
  named_rows(
    programs @ [("Made modules", made), ("Small casts", small_casts)],
  );

let cases = List.map(rows, ~f=case);

/* A private helper from the module generator, used by a public constructor.
   The observation is always a client value. Returning the module itself
   would deliberately expose more fields when private is removed. */
let gen_client = {
  open QCheck.Gen;
  let* (name, item, ty) =
    Test_Evaluator_ModuleLaws.gen_literal(["x", "y", "h"]);
  let* parameter = bool;
  let* written = bool;
  let* alias = bool;
  let* maker = bool;
  let* match_ = bool;
  let* pair = bool;
  let* ctr = oneof_list(["C", "Count", "Box"]);
  let t = parameter ? "T(" ++ ty ++ ")" : "T";
  let decl =
    "type "
    ++ (parameter ? "T(a)" : "T")
    ++ " = + "
    ++ ctr
    ++ "("
    ++ (parameter ? "a" : ty)
    ++ ")";
  let second = pair ? "; type P = (" ++ t ++ ", Int)" : "";
  let value_ty = pair ? "P" : t;
  let signature =
    written
      ? " : { readonly "
        ++ decl
        ++ second
        ++ "; let value : "
        ++ value_ty
        ++ " }"
      : "";
  let owner = maker ? "F(1)" : "M";
  let client = alias ? "module N = " ++ owner ++ " in " : "";
  let x = (alias ? "N" : owner) ++ ".value";
  let use =
    pair
      ? "case " ++ x ++ " | (" ++ ctr ++ "(n), _) => n end"
      : match_
          ? "case " ++ x ++ " | " ++ ctr ++ "(n) => n end"
          : "let " ++ ctr ++ "(n) = " ++ x ++ " in n";
  return(
    (maker ? "module F(k : Int)" : "module M")
    ++ signature
    ++ " = { "
    ++ (written ? "" : "readonly ")
    ++ decl
    ++ second
    ++ "; private "
    ++ item
    ++ "; let value : "
    ++ value_ty
    ++ (pair ? " = (" : " = ")
    ++ ctr
    ++ "("
    ++ name
    ++ (pair ? "), 2) } in " : ") } in ")
    ++ client
    ++ use,
  );
};
/* Compare the same observation through two interfaces. For a rejected
   client the spelling of the type may differ, but the reason must agree. */
let interface_law = (name, make, same) => {
  let cases = {
    open QCheck.Gen;
    let* ctr = oneof_list(["Box", "C", "K"]);
    let* n = int_range(0, 9);
    let* alias = bool;
    let path = alias ? "N" : "M";
    let around = (m, use) =>
      "module M = " ++ m ++ " in " ++ (alias ? "module N = M in " : "") ++ use;
    let (source, other) = make(around, path, ctr, Int.to_string(n));
    return((source, other));
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=40,
    name,
    QCheck.make(~print=((a, b)) => a ++ "\n" ++ b, cases),
    ((a, b)) =>
    same(given(a), given(b))
  );
};

let same_result = (a, b) =>
  switch (a, b) {
  | (Gives(a), Gives(b)) => String.equal(a.value, b.value)
  | _ => false
  };
let both_reject = (reason, a, b) =>
  List.for_all(
    [a, b],
    ~f=
      fun
      | Errors([error]) => String.is_substring(error, ~substring=reason)
      | Errors(_)
      | Gives(_) => false,
  );

let interface_laws = {
  let visible = source => (
    source,
    String.substr_replace_all(source, ~pattern="readonly ", ~with_=""),
  );
  interface_law(
    "a visible pair can name its readonly sibling",
    (_around, path, c, n) => {
      let t = "type T = + " ++ c ++ "(Int)";
      let make = (pair, ty) =>
        "module M : { readonly "
        ++ t
        ++ pair
        ++ "; let p : "
        ++ ty
        ++ " } = { "
        ++ t
        ++ pair
        ++ "; let p = ("
        ++ c
        ++ "(0), "
        ++ n
        ++ ") } in "
        ++ (String.equal(path, "M") ? "" : "module N = M in ")
        ++ "let (_, k) = "
        ++ path
        ++ ".p in k";
      (make("; type P = (T, Int)", "P"), make("", "(T, Int)"));
    },
    same_result,
  )
  @ interface_law(
      "a second member preserves constructor coverage",
      (around, path, c, n) => {
        let make = (pair, ty) =>
          around(
            "{ readonly type T = + "
            ++ c
            ++ "(Int)"
            ++ pair
            ++ "; let p : "
            ++ ty
            ++ " = ("
            ++ c
            ++ "("
            ++ n
            ++ "), 2) }",
            "case " ++ path ++ ".p | (" ++ c ++ "(a), b) => a + b end",
          );
        (make("; type P = (T, Int)", "P"), make("", "(T, Int)"));
      },
      same_result,
    )
  @ interface_law(
      "constructor parameters require the same coverage",
      (around, path, c, n) =>
        visible(
          around(
            "{ readonly type T = + Empty + "
            ++ c
            ++ "(Int); let x : T = "
            ++ c
            ++ "("
            ++ n
            ++ ") }",
            "let f = fun (Empty : "
            ++ path
            ++ ".T) -> 0 in f("
            ++ path
            ++ ".x)",
          ),
        ),
      both_reject("not exhaustive"),
    )
  @ List.concat_map(
      [
        ("a value", ".x", false),
        ("its module", "", false),
        ("a containing module", "", true),
      ],
      ~f=((name, field, nested)) => {
        let compare = (payload, value, around, path, c, n) => {
          let m =
            "{ readonly type T = + "
            ++ c
            ++ "("
            ++ payload
            ++ "); let x : T = "
            ++ c
            ++ "("
            ++ value(n)
            ++ ") }";
          let m = nested ? "{ module Inner = " ++ m ++ " }" : m;
          let side = path ++ field;
          visible(around(m, side ++ " == " ++ side));
        };
        interface_law(
          "an integer payload permits equality on " ++ name,
          compare("Int", Fn.id),
          same_result,
        )
        @ interface_law(
            "functions in a payload preclude equality on " ++ name,
            compare("Int -> Int", n => "fun n -> " ++ n),
            both_reject("has no equality"),
          );
      },
    )
  @ interface_law(
      "an inferred interface omits both modules' helpers",
      (around, path, _, n) => {
        let m = h => "{ private let h = " ++ h ++ "; let x = " ++ n ++ " }";
        let use = a =>
          around(
            a(m("1")),
            "module B = " ++ a(m("2")) ++ " in " ++ path ++ " == B",
          );
        (use(Fn.id), use(m => "(" ++ shown(m) ++ " : { let x : Int })"));
      },
      same_result,
    );
};
let laws = {
  let law = (~quick=2, ~gen=gen_client, name, holds) =>
    QuickAndSlow.law(
      ~quick,
      ~count=80,
      name,
      QCheck.make(~print=Fn.id, gen),
      holds,
    );
  let erases = (word, program) =>
    switch (
      given(program),
      given(String.substr_replace_all(program, ~pattern=word, ~with_="")),
    ) {
    | (Gives(a), Gives(b)) =>
      String.equal(a.value, b.value)
      && (String.equal(word, "readonly ") || String.equal(a.ty, b.ty))
    | _ => false
    };
  law("removing readonly preserves the client value", erases("readonly "))
  @ law(
      "making private lets public preserves the client value and type",
      erases("private "),
    )
  @ law(
      ~quick=1,
      /* Even an illegal prefix belongs to the item it diagnoses. */
      ~gen=
        QCheck.Gen.(
          oneof([
            gen_client,
            {
              let* prefix = oneof_list(["private", "readonly"]);
              let+ n = int_range(1, 9);
              "{ "
              ++ prefix
              ++ " module P = { let x = "
              ++ Int.to_string(n)
              ++ " } }";
            },
          ])
        ),
      "both parsers read the printed client",
      program => {
        Test_Menhir.check_printed_term(read(program));
        true;
      },
    );
};

let tests = (
  "Statics.PrivateTypesDesign",
  [
    Alcotest.test_case(
      "each program can be read with its modifiers, and has its own name",
      `Quick,
      () => {
        List.iter(rows, ~f=((name, { program, stands_for, _ })) =>
          List.iter([program, ...Option.to_list(stands_for)], ~f=program =>
            switch (read(program)) {
            | _ => ()
            | exception e =>
              Alcotest.fail(
                name ++ ": " ++ Exn.to_string(e) ++ "\n" ++ program,
              )
            }
          )
        );
        Alcotest.(check(option(string)))(
          "a name twice",
          None,
          List.find_a_dup(List.map(rows, ~f=fst), ~compare=String.compare),
        );
      },
    ),
    Alcotest.test_case(
      "prefixes survive both parsers and printing", `Quick, () =>
      List.iter(
        [
          "module Count = { readonly type T = + Count(Int); private let h = 1; let x = Count(h) } in 1",
          "module M : { readonly type T(a) = + C(a); let x : T(Int) } = ? in 1",
        ],
        ~f=source => {
          let term = read(source);
          Test_Menhir.alco_check(
            source,
            term,
            Test_Menhir.make_term_parse(source),
          );
          Test_Menhir.alco_check(
            source,
            term,
            read(Test_Menhir.print_exp(term)),
          );
        },
      )
    ),
    Alcotest.test_case(
      "the stepper reads the same private payload",
      `Quick,
      () => {
        let program = "module M = { readonly type T = + C(Int); private let h = 3; let x = C(h) } in case M.x | C(n) => n end";
        Alcotest.(check(option(string)))(
          program,
          Some("3"),
          List.last(shown_steps(program)),
        );
      },
    ),
    Alcotest.test_case(
      "the stepper returns the public module",
      `Quick,
      () => {
        let body = "{ private let h = 42; let x = 1 }";
        Alcotest.(check(option(string)))(
          "module value",
          Some("{ let x = 1 }"),
          List.last(shown_steps(body)),
        );
      },
    ),
    Alcotest.test_case(
      "an edit to a private helper changes the exported value",
      `Quick,
      () => {
        open Test_Evaluator_Incremental;
        let source =
          read("module M = { private let h = 42; let x = h + 1 } in M");
        let edited = replace_int_lit(~from=42, ~to_=2, source);
        let (_, _, cache) = eval_incr(source);
        let (result, _, _) = eval_incr(~prev=cache, edited);
        let (fresh, _, _) = eval_incr(read("{ let x = 3 }"));
        Alcotest.check(
          Test_Evaluator_Prelude.dhexp_typ,
          "public value after edit",
          fresh,
          result,
        );
      },
    ),
    Alcotest.test_case(
      "a misplaced prefix has one error on the word", `Quick, () =>
      List.iter(
        [
          (
            "private let x = 1 in x",
            "private can only precede let in a module",
          ),
          (
            "readonly type T = + C in C",
            "readonly must precede a type with a sum definition in a module or signature",
          ),
          (
            "{ private 3; let x = 1 }",
            "private can only precede let in a module",
          ),
        ],
        ~f=((source, expected)) => {
          let errors =
            Test_Menhir.make_term_parse(source)
            |> Test_Statics_Prelude.statics
            |> Haz3lcore.ErrorPrint.all
            |> List.map(~f=e => snd(split_error(e)));
          Alcotest.(check(list(string)))(source, [expected], errors);
        },
      )
    ),
    Alcotest.test_case(
      "a shadowed readonly declaration cannot escape", `Quick, () =>
      switch (
        given(
          "module M = { readonly type T = + C(Int); let read(c : T) = (case c | C(n) => n end); type T = Bool } in M.read(C(-5))",
        )
      ) {
      | Errors([error])
          when
            String.is_substring(
              error,
              ~substring="This member needs readonly type T",
            ) =>
        ()
      | result => Alcotest.fail(String.concat(~sep="\n", show(result)))
      }
    ),
    Alcotest.test_case(
      "a view with the right type path diagnoses its wrong value", `Quick, () =>
      switch (
        given(
          "module M = { readonly type T = + C(Int); let y = 2 } in module N : { type T = M.T; let y : Bool } = M in N.y",
        )
      ) {
      | Errors([error])
          when
            String.is_substring(error, ~substring="y:Bool")
            && String.is_substring(error, ~substring="y:Int") =>
        ()
      | result => Alcotest.fail(String.concat(~sep="\n", show(result)))
      }
    ),
    ...cases @ laws @ interface_laws,
  ],
);
