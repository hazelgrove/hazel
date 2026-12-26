open Test_ModuleDesign;
open Test_HiddenTypesDesign;

type row = {
  name: string,
  program: string,
  gives,
  /* It gives the same without the word `private`, so today. */
  as_shown: bool,
  /* Another answer that is reasonable too, not the one proposed. */
  instead: option(gives),
  /* A program that uses only a written signature, and is to give the same. */
  stands_for: option(string),
};

let row = (~as_shown=false, ~instead=?, ~stands_for=?, name, program, gives) => {
  name,
  program,
  gives,
  as_shown,
  instead,
  stands_for,
};

/* The program without what makes a type member readonly, and with every
   member of a module in its signature. */
let shown = (program: string): string =>
  List.fold(
    ["private ", "readonly "], ~init=program, ~f=(program, word) =>
    String.substr_replace_all(program, ~pattern=word, ~with_="")
  );

/* Words before the items of a module say what the signature that it synthesizes
   says of them: `private` leaves the item out, and a `readonly type` is one there. [around] is the program around the
   module, which stands for the module without the words at that signature. */
let qualified =
    (~as_shown=?, ~instead=?, name, items, signature, around, gives) =>
  row(
    ~as_shown?,
    ~instead?,
    ~stands_for=around("(" ++ shown(items) ++ " : " ++ signature ++ ")"),
    name,
    around(items),
    gives,
  );

let int = value =>
  Gives({
    ty: "Int",
    value,
  });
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
      row(
        ~as_shown=true,
        "a case",
        count ++ "case M.make(3) | Count(n) => n end",
        int("3"),
      ),
      row(
        ~as_shown=true,
        "in a tuple",
        count ++ "case (M.make(3), 1) | (Count(n), k) => n + k end",
        int("4"),
      ),
      row(
        ~as_shown=true,
        "in another constructor",
        count
        ++ "let o : Option(M.T) = Some(M.make(3)) in\ncase o | Some(Count(n)) => n | None => 0 end",
        int("3"),
      ),
      row(
        ~as_shown=true,
        ~instead=int("3"),
        "in another constructor, its type not written",
        count ++ "case Some(M.make(3)) | Some(Count(n)) => n | None => 0 end",
        Errors([not_defined]),
      ),
      row(
        ~as_shown=true,
        "a let",
        count ++ "let Count(n) = M.make(3) in\nn",
        int("3"),
      ),
      row(
        ~as_shown=true,
        "a function's argument",
        count ++ "let f = fun (Count(n) : M.T) -> n + 1 in\nf(M.make(3))",
        int("4"),
      ),
      row(
        ~as_shown=true,
        "a function's argument, its type not written",
        count ++ "let f = fun Count(n) -> n + 1 in\nf(M.make(3))",
        Errors([not_defined]),
      ),
      row(
        ~as_shown=true,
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
        ~as_shown=true,
        "a case is missing",
        tree ++ "case Tree.empty | Leaf => 0 end",
        Errors(["case Tree.empty | Leaf => 0 end: Match is not exhaustive"]),
      ),
      row(
        ~as_shown=true,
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
        ~as_shown=true,
        "where nothing is expected",
        count ++ "Count(-1)",
        Errors([not_defined]),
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
        ~as_shown=true,
        "a second name of the module",
        count
        ++ "module N = M in\ncase N.make(4) | Count(n) => M.read(N.make(n)) end",
        int("4"),
      ),
      row(
        ~as_shown=true,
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
        Errors([
          "M: Type member T is readonly in M but its signature declares + Count(Int)",
        ]),
      ),
      row(
        "leaving its module's scope",
        "let c = (" ++ count ++ "M.make(3)) in\n1",
        Errors([
          "M.make(3): Type M.T is hidden, and M is not in scope outside; return it in a module together with M",
        ]),
      ),
      row(
        ~as_shown=true,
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
        ~as_shown=true,
        "one's own, in an expression",
        own ++ "case Count(true) | Count(b) => b end",
        bool("true"),
      ),
      row(
        ~as_shown=true,
        "the module's, in a pattern",
        own ++ "case M.make(5) | Count(n) => n end",
        int("5"),
      ),
      row(
        ~as_shown=true,
        "both in one pattern",
        own
        ++ "case (Count(true), M.make(3)) | (Count(b), Count(n)) => if b then n else 0 end",
        int("3"),
      ),
      row(
        ~instead=
          Errors([
            "Count(true): Expecting type M.T but got inconsistent type U",
          ]),
        "one's own where the module's type is expected",
        own ++ "M.read(Count(true))",
        Errors([only_in_patterns]),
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
        ~as_shown=true,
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
        ~as_shown=true,
        "a parameter",
        box
        ++ "case Box.make@<Bool>(true) | Box(b, n) => if b then n else 1 end",
        int("0"),
      ),
      row(
        ~as_shown=true,
        "a parameter, used as another type",
        box ++ "case Box.make@<Bool>(true) | Box(b, n) => b + n end",
        Errors(["b: Expecting type Int but got inconsistent type Bool"]),
      ),
      row(
        ~as_shown=true,
        "reading a whole tree",
        tree
        ++ "let sum : Tree.T -> Int = fun t -> case t | Leaf => 0 | Node(l, x, r) => sum(l) + x + sum(r) end in\nsum(Tree.add(3, Tree.add(1, Tree.empty)))",
        int("4"),
      ),
      row(
        ~as_shown=true,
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
        ~as_shown=true,
        ~instead=int("1"),
        "a hole for the pattern",
        count ++ "case M.make(3) | ? => 1 end",
        int("case Count(3) | ? => 1 end"),
      ),
      row(
        ~as_shown=true,
        ~instead=int("1"),
        "a hole in the pattern",
        count ++ "case M.make(3) | Count(?) => 1 end",
        int("case Count(3) | Count(?) => 1 end"),
      ),
      row(
        ~as_shown=true,
        "a hole for the definition",
        "module M : { readonly type T = + Count(Int); let zero : T } = { type T = ?; let zero = Count(0) } in\ncase M.zero | Count(n) => n end",
        int("0"),
      ),
      row(
        ~as_shown=true,
        "matching a value of unknown type",
        count ++ "let h : ? = M.make(5) in\ncase h | Count(n) => n end",
        Errors([not_defined]),
      ),
      row(
        ~as_shown=true,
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
        ~as_shown=true,
        ~instead=
          Errors([
            "M.make(1) == M.make(1): Values of type M.T cannot be compared: M hides what the type is",
          ]),
        "two counts",
        count ++ "M.make(1) == M.make(1)",
        bool("true"),
      ),
      row(
        ~as_shown=true,
        "two trees of the same numbers",
        tree
        ++ "Tree.add(1, Tree.add(2, Tree.empty)) == Tree.add(2, Tree.add(1, Tree.empty))",
        bool("false"),
      ),
      row(
        ~as_shown=true,
        "with a constructor",
        count ++ "M.make(1) == Count(1)",
        Errors([not_defined]),
      ),
    ],
  ),
  (
    "the short ways to write one",
    [
      /* `readonly` at a type item of a module without a signature stands for the
         module at its own signature, with `readonly` there. */
      row(
        ~as_shown=true,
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
        ~as_shown=true,
        "the type and the module of one name, the constructor of another",
        "module Count = { readonly type T = + C(Int); let make(n : Int) = C(n) } in\ntype Count = Count.T in\nlet c : Count = Count.make(3) in\nlet C(n) = c in\nn",
        int("3"),
      ),
      /* A sum type alone, as today: a type apart from Int that everybody makes,
         and the same as one with the same constructors. */
      row(
        ~as_shown=true,
        "a sum type is not an Int",
        "type Count = + Count(Int) in\nCount(3) + 1",
        Errors([
          "Count(3): Expecting type Int but got inconsistent type Count",
        ]),
      ),
      row(
        ~as_shown=true,
        "two sum types",
        "type Count = + Count(Int) in\ntype Id = + Id(Int) in\nlet c : Count = Id(3) in\n1",
        Errors(["Id(3): Expecting type Count but got inconsistent type Id"]),
      ),
      row(
        ~as_shown=true,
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
        ~as_shown=true,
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
      row("private type","module M = { private type T = Int } in 1",Errors(["T: private can only precede let"])),
      row("private module","module M = { private module P = {} } in 1",Errors(["P: private can only precede let"])),
    ],
  ),
  (
    "readonly before a type item",
    [
      row(
        ~as_shown=true,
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
        "private, where the signature lists it",
        "module M : { let h : Int; let x : Int } = { private let h = 1; let x = 2 } in\n1",
        Errors(["h: Member h is private but its signature declares it"]),
      ),
    ],
  ),
];

let rows =
  List.concat_map(programs, ~f=((group, rows)) =>
    List.map(rows, ~f=row => (group ++ ": " ++ row.name, row))
  );

let case = (~as_read, (name, { program, gives, instead, _ })) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(list(string)))(
      program
      ++ Option.value_map(instead, ~default="", ~f=instead =>
           "\n(the other answer: "
           ++ String.concat(~sep="; ", show(instead))
           ++ ")"
         ),
      show(gives),
      show(given(as_read(program))),
    )
  );

let cases = List.map(rows, ~f=case(~as_read=Fn.id));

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
    Alcotest.test_case("prefixes survive both parsers and printing", `Quick, () =>
      List.iter(["module Count = { readonly type T = + Count(Int); private let h = 1; let x = Count(h) } in 1",
        "module M : { readonly type T(a) = + C(a); let x : T(Int) } = ? in 1"], ~f=source => {
        let term = Test_Menhir.menhir_parse(source);
        Test_Menhir.alco_check(source, term, Test_Menhir.make_term_parse(source));
        Test_Menhir.alco_check(source, term, Test_Menhir.menhir_parse(Test_Menhir.print_exp(term)));
      })
    ),
    ...List.filter_map(rows,~f=((name,row) as named) =>
      if(String.is_substring(row.program,~substring=": { readonly type")){
        switch(row.gives){
        | Gives({ty,_}) => Some(Alcotest.test_case(name,`Quick,()=>{
             let e=read(row.program);
             let info=Test_Statics_Prelude.statics(e);
             Alcotest.(check(list(string)))(row.program,[], Haz3lcore.ErrorPrint.all(info));
             Alcotest.(check(option(string)))(row.program,Some(ty), Test_Statics_Prelude.synthesized_type(info,e) |> Option.map(~f=Language.Typ.pretty_print));
           }))
        | Errors([msg]) when String.is_substring(msg,~substring="can only be used") || String.is_substring(msg,~substring="is readonly in") =>
          Some(Alcotest.test_case(name,`Quick,()=>Alcotest.(check(bool))(row.program,true,!List.is_empty(errors_by_term(row.program)))))
        | Errors(_) => Some(case(~as_read=Fn.id,named))
        }
      }else{None;}
    ),
  ],
);
