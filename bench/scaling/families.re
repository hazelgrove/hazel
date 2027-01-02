/* The program families of the scaling check. How to add one:
   docs/performance.md, "Scaling benchmarks". */

type t = {
  name: string,
  /* The program of size n, for n >= 1. */
  text: int => string,
  /* Where the edit goes: right after the first occurrence of this text,
     about halfway through the program. It types a digit there, so the text
     should end in a number (or a name). */
  edit_after: int => string,
  /* The largest size measured, a power of two and at least 4. */
  largest: int,
  /* Whether to evaluate with a probe on every expression and pattern, as the
     setting "probe all" does. */
  probed: bool,
  /* Exercise the typing reader even if Menhir accepts the text. */
  by_typing: bool,
};

let repeat = (n: int, f: int => string): string =>
  String.concat("", List.init(n, f));

/* A number for part i of a program, distinct from the others and from any
   the text has for another reason, so that edit_after can find it. */
let lit = EditorWork.edit_literal;
let middle_lit = (n: int): string => lit(n / 2);

/* let f0 : Int -> Int = fun x -> x + 1000 in
   let f1 : Int -> Int = fun x -> f0(x) + 1001 in ... f{n-1}(1) */
let function_chain = (n: int): string =>
  repeat(n, i =>
    Printf.sprintf(
      "let f%d : Int -> Int = fun x -> %s + %s in\n",
      i,
      i == 0 ? "x" : Printf.sprintf("f%d(x)", i - 1),
      lit(i),
    )
  )
  ++ Printf.sprintf("f%d(1)", n - 1);

/* type T0 = Int in let v0 : T0 = 1000 in
   type T1 = T0 in let v1 : T1 = 1001 in ... v{n-1} */
let type_chain = (n: int): string =>
  repeat(n, i =>
    Printf.sprintf(
      "type T%d = %s in\nlet v%d : T%d = %s in\n",
      i,
      i == 0 ? "Int" : Printf.sprintf("T%d", i - 1),
      i,
      i,
      lit(i),
    )
  )
  ++ Printf.sprintf("v%d", n - 1);

/* module M0 = { let a = 1000 } in module M1 = { let a = M0.a + 1001 } in
   ... M{n-1}.a */
let module_chain = (n: int): string =>
  repeat(n, i =>
    Printf.sprintf(
      "module M%d = { let a = %s%s } in\n",
      i,
      i == 0 ? "" : Printf.sprintf("M%d.a + ", i - 1),
      lit(i),
    )
  )
  ++ Printf.sprintf("M%d.a", n - 1);

let module_of = (n, member) =>
  "module M = {\n"
  ++ String.concat(";\n", List.init(n, member))
  ++ "\n} in M.x0";

let module_patterns = (n: int): string =>
  module_of(n, i =>
    switch (i mod 8) {
    | 0
    | 2
    | 4 => Printf.sprintf("let (x%d, y%d) = (%s, 1)", i, i, lit(i))
    | 1 => "let _ = " ++ lit(i)
    | 3 => "test " ++ lit(i) ++ " > 0 end"
    /* The first binding is shadowed before any use. */
    | 5
    | 6 => Printf.sprintf("let r%d = %s", i / 8, lit(i))
    | _ => Printf.sprintf("let x%d = %s", i, lit(i))
    }
  );

/* type A = Int in type B = + L(A) + R(A) in type T = + C0(B) + C1(B) + ... in
   let f : Int -> T = fun x -> C0(L(x)) in
   let xs : [T] = [f(1000), f(1001), ...] in xs
   n constructors and 4n expressions expected to be a T, each of a type that is
   known. What statics asks about an expected type at each expression must not
   go through all of it: work would grow as n^2. No tuple in T, so that asking
   whether it has labels goes all the way (#2782). Calls rather than
   constructors, whose own statics goes through T at each of them, and four
   for each, so that they outweigh the definition of T, which also grows a
   little faster than n: so its largest size is 16. */
let sum_type_values = (n: int): string =>
  "type A = Int in\ntype B = + L(A) + R(A) in\ntype T ="
  ++ repeat(n, i => Printf.sprintf(" + C%d(B)", i))
  ++ " in\nlet f : Int -> T = fun x -> C0(L(x)) in\nlet xs : [T] = ["
  ++ String.concat(
       ", ",
       List.init(4 * n, i => Printf.sprintf("f(%s)", lit(i))),
     )
  ++ "] in\nxs";

/* Values of two names for one type, in turn, put together two at a time. */
let names_that_meet = (n: int): string =>
  "type A = (Int, Int) in type B = (Int, Int) in "
  ++ "let a : A = (1, 2) in let b : B = (3, 4) in "
  ++ repeat(n, i =>
       Printf.sprintf("%s :: (%s, 1) :: ", i mod 2 == 0 ? "a" : "b", lit(i))
     )
  ++ "[]";

/* ((0 + 1000) + 1001) ... */
let nested_parens = (n: int): string =>
  repeat(n, _ => "(")
  ++ "0"
  ++ repeat(n, i => Printf.sprintf(" + %s)", lit(i)));

/* let x0 = let x1 = ... 0 ... in x1 + 1001 in x0 + 1000: each let is the
   definition of the one around it. */
let nested_lets = (n: int): string =>
  repeat(n, i => Printf.sprintf("let x%d = ", i))
  ++ "0"
  ++ repeat(
       n,
       i => {
         let i = n - 1 - i;
         Printf.sprintf(" in x%d + %s", i, lit(i));
       },
     );

/* (l0=1000, l1=1001, ...) */
let labeled_tuple = (n: int): string =>
  "("
  ++ String.concat(
       ", ",
       List.init(n, i => Printf.sprintf("l%d=%s", i, lit(i))),
     )
  ++ ")";

/* module M : { type T = Int; let x0 : T; let x1 : T; ... } =
     { type T = Int; let x0 = 1000; let x1 = 1001; ... } in
   [M.x0, M.x1, ...]
   A module of n members, each checked at a type of its signature and used. */
let module_members = (n: int): string => {
  let each = (sep, f) => String.concat(sep, List.init(n, f));
  Printf.sprintf(
    "module M : { type T = Int; %s } = { type T = Int; %s } in [%s]",
    each("; ", Printf.sprintf("let x%d : T")),
    each("; ", i => Printf.sprintf("let x%d = %s", i, lit(i))),
    each(", ", Printf.sprintf("M.x%d")),
  );
};

/* Each cast member must keep its position relative to a hole. */
let members_at_hole = n => {
  let each = f => String.concat("; ", List.init(n, f));
  Printf.sprintf(
    "module M : { %s; ? } = { %s; ? } in M.x0",
    each(Printf.sprintf("let x%d : Int")),
    each(i => Printf.sprintf("let x%d = %s", i, lit(i))),
  );
};

/* module M = {
     type T0 = Int; ... type T7 = Int;
     let x0 : (T0, ..., T7) = 1000; let x1 : (T0, ..., T7) = 1001; ... } in 0
   A module of 8 types and n values that each mention all of the types. What an
   item exports is said by the names of the members before it, and these are not
   to be gone through for each: work would grow as n^2. */
let module_exports = (n: int): string => {
  let types = List.init(8, Printf.sprintf("T%d"));
  let values =
    List.init(
      n,
      i => {
        let ty = String.concat(", ", types);
        Printf.sprintf("let x%d : (%s) = %s", i, ty, lit(i));
      },
    );
  Printf.sprintf(
    "module M = { %s } in 0",
    String.concat(
      "; ",
      List.map(Printf.sprintf("type %s = Int"), types) @ values,
    ),
  );
};

/* Both arguments name the previous call. Its path occurs twice but is one object. */
let module_call_chain = (n: int): string =>
  "type N = { type T; let x : T } in\n"
  ++ "module F(a : N, b : N) : N = { type T = a.T; let x = a.x } in\n"
  ++ "module M0 : N = { type T = Int; let x = 1000 } in\n"
  ++ repeat(n, i =>
       Printf.sprintf("module M%d = F(M%d, M%d) in\n", i + 1, i, i)
     )
  ++ Printf.sprintf("let x : F(M%d, M%d).T = M%d.x in 1", n - 1, n - 1, n);

/* Each named pair has two references to the previous argument. */
let shared_tuple_argument = n =>
  "type P0=Int in let p0=1000 in\n"
  ++ repeat(n, i =>
       Printf.sprintf(
         "type P%d=(P%d,P%d) in let p%d=(p%d,p%d) in\n",
         i + 1,
         i,
         i,
         i + 1,
         i,
         i,
       )
     )
  ++ Printf.sprintf("fun (f:P%d -> Int) -> let _=f(p%d) in 0", n, n);

/* module M0 = { type T = Int; let x : T = 1000 } in
   module M1 = { type T = M0.T; let x : T = M0.x + 1001 } in ... M{n-1}.x
   Each type is a path to the one before. */
let module_type_chain = (n: int): string =>
  repeat(n, i =>
    i == 0
      ? Printf.sprintf(
          "module M0 = { type T = Int; let x : T = %s } in\n",
          lit(0),
        )
      : Printf.sprintf(
          "module M%d = { type T = M%d.T; let x : T = M%d.x + %s } in\n",
          i,
          i - 1,
          i - 1,
          lit(i),
        )
  )
  ++ Printf.sprintf("M%d.x", n - 1);

/* module M = { type T0 = Int; let x0 : T0 = 1000;
     module M = { type T1 = T0; let x1 : T1 = x0 + 1001; ... } } in M.M...x{n-1}
   What is known of a module holds all of the modules in it. */
let modules_in_modules = (n: int): string => {
  let rec from = i =>
    i == n
      ? ""
      : Printf.sprintf(
          "%smodule M = {\ntype T%d = %s; let x%d : T%d = %s%s%s }",
          i == 0 ? "" : ";\n",
          i,
          i == 0 ? "Int" : Printf.sprintf("T%d", i - 1),
          i,
          i,
          i == 0 ? "" : Printf.sprintf("x%d + ", i - 1),
          lit(i),
          from(i + 1),
        );
  from(0) ++ " in\n" ++ repeat(n, _ => "M.") ++ Printf.sprintf("x%d", n - 1);
};

/* { let a = { let a = ... 1000 } }
   Without a type or a use: the name of each block ends inside of the next. */
let blocks_in_blocks = (n: int): string =>
  repeat(n, _ => "{ let a = ") ++ lit(0) ++ repeat(n, _ => " }");

/* module M0 = { DEF = 1000 } in
   module M1 = { module A = M0; module B = M0; let y = 1001 } in ...
   M{n-1}.A.A...x
   One module in 2^i places of M{i}: it is to be gone through once. */
let module_held_twice = (~first, n: int): string =>
  first
  ++ lit(0)
  ++ " } in\n"
  ++ repeat(n - 1, i =>
       Printf.sprintf(
         "module M%d = { module A = M%d; module B = M%d; let y = %s } in\n",
         i + 1,
         i,
         i,
         lit(i + 1),
       )
     )
  ++ Printf.sprintf("M%d.", n - 1)
  ++ repeat(n - 1, _ => "A.")
  ++ "x";

/* let f = fun (m : { type T; let x : T }) -> fun (k : Int) ->
     { module M0 = m; module M1 = { module A = M0; module B = M0; let y = 1001 }; ...;
       let z = m.x } in 0
   The same below an arrow, where the name m ends. */
let functor_holds_twice = (n: int): string =>
  "let f = fun (m : { type T; let x : T }) -> fun (k : Int) -> {\nmodule M0 = m;\n"
  ++ repeat(n - 1, i =>
       Printf.sprintf(
         "module M%d = { module A = M%d; module B = M%d; let y = %s };\n",
         i + 1,
         i,
         i,
         lit(i + 1),
       )
     )
  ++ "let z = m.x } in 0";

/* module M = { type T = Int; let x : T = 999 } in
   module N0 = M in let y0 : N0.T = N0.x + 1000 in
   module N1 = M in let y1 : N1.T = N1.x + 1001 in ... y{n-1} */
let module_of_many_names = (~first, n: int): string =>
  first
  ++ "999 } in\n"
  ++ repeat(n, i =>
       Printf.sprintf(
         "module N%d = M in let y%d : (N%d.T, Int) = (N%d.x, %s) in\n",
         i,
         i,
         i,
         i,
         lit(i),
       )
     )
  ++ Printf.sprintf("y%d", n - 1);

/* A module without a signature, whose n members each use the one before:
   module M = { type T0 = Int; let x0 : T0 = 1000; type T1 = Int;
     let x1 : T1 = x0 + 1001; ... } in [M.x0, M.x1, ...] */
let members_in_turn = (n: int): string =>
  "module M = {\n"
  ++ String.concat(
       ";\n",
       List.init(n, i =>
         Printf.sprintf(
           "type T%d = Int; let x%d : T%d = %s%s",
           i,
           i,
           i,
           i == 0 ? "" : Printf.sprintf("x%d + ", i - 1),
           lit(i),
         )
       ),
     )
  ++ "\n} in\n";
let module_of_many_members = (n: int): string =>
  members_in_turn(n)
  ++ "["
  ++ String.concat(", ", List.init(n, Printf.sprintf("M.x%d")))
  ++ "]";

/* n probes, each of eight names other than the m whose member is edited. */
let probes_before = (last, n) =>
  "let m = { let x = 2; let y = 3 } in\n"
  ++ "let (b, c, d, e, f, g, h, i) = (1, 1, 1, 1, 1, 1, 1, 1) in\n"
  ++ repeat(n, i =>
       Printf.sprintf("let a%d = ^^probe((b, c, d, e, f, g, h, i)) in\n", i)
     )
  ++ last;

/* The module of many members, and n modules that each use one of them. */
let users_of_a_module = (n: int): string =>
  members_in_turn(n)
  ++ repeat(n, i =>
       Printf.sprintf(
         "module U%d = { type T = M.T%d; let y : T = M.x%d + 1 } in\n",
         i,
         i,
         i,
       )
     )
  ++ Printf.sprintf("U%d.y", n - 1);

/* n modules beside each other. Each uses the one before, one halfway to the
   first, and the first. */
let modules_beside = (~signature, n: int): string =>
  repeat(n, i =>
    Printf.sprintf(
      "module M%d%s = { type T = Int; let x : T = %s; %s } in\n",
      i,
      signature,
      lit(i),
      i == 0
        ? "let f = fun (y : Int) -> y"
        : Printf.sprintf(
            "let f = fun (y : Int) -> let a : M%d.T = M%d.x in let b : M%d.T = M%d.x in M0.f(M%d.f(y))",
            i - 1,
            i - 1,
            i / 2,
            i / 2,
            i / 2,
          ),
    )
  )
  ++ Printf.sprintf("M%d.x", n - 1);

/* let f0 = fun PARAM -> BODY in f0(1), where BODY(0, inner) holds the same for
   f1 as INNER, and so on, down to INNERMOST. DEF is given each function's
   text, and ANNOTATION is written after each name. */
let nested_called =
    (
      ~def: string => string=Fun.id,
      ~annotation="",
      ~param="x : Int",
      ~innermost="x",
      ~body: (int, string) => string,
      n: int,
    )
    : string => {
  let rec go = i =>
    i == n
      ? innermost
      : Printf.sprintf(
          "let f%d%s = %s in f%d(1)",
          i,
          annotation,
          def(Printf.sprintf("fun %s -> %s", param, body(i, go(i + 1)))),
          i,
        );
  go(0);
};

/* test 1000 > 0 end; test 1001 > 0 end; ... 7 */
let test_chain = (n: int): string =>
  repeat(n, i => Printf.sprintf("test %s > 0 end;\n", lit(i))) ++ "7";

/* As nested functions, but each calls itself, so statics takes the recursive
   path at every level. */
let call_inner = (i, inner) =>
  Printf.sprintf(
    "if x < 1 then %s else (%s) + f%d(x - 1)",
    lit(i),
    inner,
    i,
  );

let nested_recursive = nested_called(~body=call_inner);

/* Each returns a tuple with one labeled entry, which holds the next. */
let nested_labeled_result =
  nested_called(~innermost="(a=x)", ~body=(i, inner) =>
    Printf.sprintf(
      "(a=if x < 1 then %s else (%s).a + f%d(x - 1).a)",
      lit(i),
      inner,
      i,
    )
  );

/* The parameter is labeled. A call has the label, or leaves it out. */
let nested_labeled_parameter =
  nested_called(~param="(a=x : Int)", ~body=(i, inner) =>
    Printf.sprintf(
      "if x < 1 then %s else (%s) + f%d(a=x - 1)",
      lit(i),
      inner,
      i,
    )
  );

/* Where a type with one labeled field is expected, statics looks at the type of
   what is there before it puts it into the tuple. In these three each such
   place holds the next, in a definition or an argument, which are ascribed that
   type. */

/* let f0 : Int -> (a=Int) = fun x -> let f1 : Int -> (a=Int) = ... in f1(1)
   in f0(1) */
let nested_annotated_functions =
  nested_called(~annotation=" : Int -> (a=Int)", ~body=(_, inner) => inner);

/* let y0 : (a=Int) = let y1 : (a=Int) = ... 0 ... in y1.a + 1001
   in y0.a + 1000 */
let nested_annotated_lets = (n: int): string =>
  repeat(n, i => Printf.sprintf("let y%d : (a=Int) = ", i))
  ++ "0"
  ++ repeat(
       n,
       i => {
         let i = n - 1 - i;
         Printf.sprintf(" in y%d.a + %s", i, lit(i));
       },
     );

/* let f : (a=Int) -> Int = fun (a=x) -> x in f(1000 + f(1001 + ... 0)) */
let nested_labeled_arguments = (n: int): string =>
  "let f : (a=Int) -> Int = fun (a=x) -> x in "
  ++ repeat(n, i => Printf.sprintf("f(%s + ", lit(i)))
  ++ "0"
  ++ repeat(n, _ => ")");

/* Each calls itself, and holds the next in the definition of a variable that is
   ascribed a type with one label. */
let nested_labeled_definition =
  nested_called(~body=(i, inner) =>
    Printf.sprintf(
      "if x < 1 then %s else let v : (a=Int) = 1 + (%s) in v.a + f%d(x - 1)",
      lit(i),
      inner,
      i,
    )
  );

/* let m0 : { let f : Int -> Int } = { let f(y : Int) : Int = ... + f(y - 1) }
   in m0.f(1), where the ... holds the same for m1. The signature is a type with
   one label too. */
let nested_signatures = (n: int): string => {
  let rec go = i =>
    i == n
      ? "0"
      : Printf.sprintf(
          "let m%d : { let f : Int -> Int } = { let f(y : Int) : Int = if y < 1 then %s else (%s) + f(y - 1) } in m%d.f(1)",
          i,
          lit(i),
          go(i + 1),
          i,
        );
  go(0);
};

/* Each first defines a helper whose parameter has the function's name, which
   hides the function in the helper only. */
let nested_shadowed =
  nested_called(~body=(i, inner) =>
    Printf.sprintf("let g(f%d) = 1 in %s", i, call_inner(i, inner))
  );

/* Each holds the next after a derivation, and does not call itself. A pass over
   a derivation cannot stand in for one where the function has another type. */
let nested_derivations =
  nested_called(~body=(i, inner) =>
    Printf.sprintf("let d = of_alfa_exp %s end in (%s)", lit(i), inner)
  );

/* let r = NESTED in [0, 1, ...], for a NESTED that evaluation does not go into:
   the list is there to give that stage work that grows with n. */
let beside_items = (nested: string, n: int): string =>
  Printf.sprintf(
    "let r = %s in %s",
    nested,
    EditorWork.items("[", "]", 4 * n),
  );

/* As nested recursive, but each function is ascribed a type that is not a
   function's, so its let is not recursive, and calling it is stuck. */
let nested_ascribed = (n: int): string =>
  beside_items(
    nested_called(~def=Printf.sprintf("((%s) : Int)"), ~body=call_inner, n),
    n,
  );

/* Each function holds the next in a statement or type hole. Neither
   runs the nested call. Keep the same work beside it for evaluation. */
let nested_binding = (binding: string => string, n: int): string => {
  let body = (i, inner) =>
    Printf.sprintf(
      "%s in if x < 1 then %s else f%d(x - 1)",
      binding(inner),
      lit(i),
      i,
    );
  beside_items(nested_called(~body, n), n);
};

let nested_theorems =
  nested_binding(Printf.sprintf("theorem p = (%s) == 1"));

/* Each statement declares a type of its own. */
let nested_theorems_with_types =
  nested_binding(
    Printf.sprintf("theorem p = (type T = Int in ((%s) : T) == 1)"),
  );

/* Only a form that no type has can stand here: the `(...)` of `Int (...)`
   are a type application's. */
let nested_type_holes =
  nested_binding(Printf.sprintf("let p = (? : test (%s) == 1 end)"));

/* Modules in members of modules, each with a type that differs from its
   signature's and a member that is of neither type:
   (module M : { type T = Bool; let x : T; let z : Int } =
     { type T = Int; let x = ...; let z = 1001 } in "") */
let rec nested_mismatched_members = (n: int): string =>
  n == 0
    ? "\"\""
    : Printf.sprintf(
        "(module M : { type T = Bool; let x : T; let z : Int } =\n{ type T = Int; let x = %s; let z = %s } in \"\")",
        nested_mismatched_members(n - 1),
        lit(n),
      );

/* A value of a sum type that is given on from call to call, one constructor
   bigger each time: a list of n, or a tree of depth n whose halves are one
   object. A call that goes through its argument makes the evaluation of the one
   grow like n^2 and that of the other like 2^n. */
let growing_list = (n: int): string =>
  Printf.sprintf(
    {|type L = + Nil + Cons(Int, L) in
let mk : (Int, L) -> L =
  fun (n, acc) -> if n == 0 then acc else mk(n - 1, Cons(n, acc)) in
let _ = mk(%d, Nil) in 0|},
    n,
  );
let growing_tree = (n: int): string =>
  Printf.sprintf(
    {|type T = + Leaf + Node(T, T) in
let mk : (Int, T) -> T =
  fun (n, acc) -> if n == 0 then acc else mk(n - 1, Node(acc, acc)) in
let _ = mk(%d, Leaf) in 0|},
    n,
  );

/* type T = (x0=FIRST, x1=(T..x0, T..x0), x2=(T..x1, T..x1), ...): each entry takes the
   one before it twice. */
let doubled_entries = (first: string, n: int): string =>
  Printf.sprintf(
    "type T = (x0=%s%s) in let v : T..x%d = ? in 1",
    first,
    repeat(n, i => Printf.sprintf(", x%d=(T..x%d, T..x%d)", i + 1, i, i)),
    n,
  );

/* type T = (c0=Int, c1=[T..c0], ..., x0=(T..c300, Int), x1=(T..c300, T..x0), ...):
   each of the N entries x leads into one that is 300 entries deep. */
let deep_entries = (n: int): string => {
  let past = 300;
  Printf.sprintf(
    "type T = (c0=Int%s, x0=(T..c%d, Int)%s) in let v : T..x%d = ? in 1",
    repeat(past, i => Printf.sprintf(", c%d=[T..c%d]", i + 1, i)),
    past,
    repeat(n, i => Printf.sprintf(", x%d=(T..c%d, T..x%d)", i + 1, past, i)),
    n,
  );
};

/* type T = (x0=([T..x0], [T..x1], ...), x1=([T..x0], [T..x1], ...), ...): a syntax tree
   written as one record, with an entry for each class of terms. */
let mutual_entries = (~family, n: int): string => {
  let (def, next, use, last) =
    family ? ("T(a)", "T([a])", "T(Int)", "a") : ("T", "T", "T", "Int");
  let all =
    String.concat(", ", List.init(n, Printf.sprintf("[%s..x%d]", next)));
  Printf.sprintf(
    "type %s = (%s, last=%s) in let v : %s..x0 = ? in 1",
    def,
    String.concat(
      ", ",
      List.init(n, i => Printf.sprintf("x%d=(%s)", i, all)),
    ),
    last,
    use,
  );
};

/* A sibling reached through its own recursive record. The binder of U
   cannot change which entry T..xj is. */
let nested_entries = (n: int): string => {
  let all =
    List.init(
      n,
      Printf.sprintf("[(rec U -> (data=T..x%d, tail=[U]))..data]"),
    )
    |> String.concat(", ");
  let fields = List.init(n, i => Printf.sprintf("x%d=(%s)", i, all));
  Printf.sprintf(
    "type T = (%s) in let v : T..x0 = ? in 1",
    String.concat(", ", fields),
  );
};

/* A dot at each definition and each use. Finding a head goes around
   the circle or stops at the list, with a growing argument. */
let entry_circle = (~family, n: int): string => {
  let def = family ? "A(t)" : "A";
  let next = family ? "A([t])" : "A";
  let use = family ? "A(Int)" : "A";
  let field = i =>
    Printf.sprintf(
      "x%d=%s",
      i,
      family && i == n - 1
        ? "[A(t)..x0]" : Printf.sprintf("%s..x%d", next, (i + 1) mod n),
    );
  "type "
  ++ def
  ++ " = ("
  ++ String.concat(", ", List.init(n, field))
  ++ ") in "
  ++ repeat(n, i => Printf.sprintf("let x : %s..x%d = ? in ", use, i))
  ++ "1";
};

/* rec T0 -> (x=Int, bad=T0..x(Int), next=rec T1 -> (x=T0..x, bad=T1..x(Int), ...)):
   the entry `bad` applies what is no type function, which shows only once the
   type around it is known. */
let nested_mistakes = (n: int): string => {
  let rec go = i =>
    i == n
      ? "Int"
      : Printf.sprintf(
          "rec T%d -> (x=%s, bad=T%d..x(Int), next=%s)",
          i,
          i == 0 ? "Int" : Printf.sprintf("T%d..x", i - 1),
          i,
          go(i + 1),
        );
  Printf.sprintf("let v : %s = ? in 1", go(0));
};

/* The slowest first: run.js starts them in this order, and a slow one started
   last would finish alone. */
let typed_open = ((name, opening)): t => {
  name: "typed open " ++ name,
  text: n =>
    opening ++ repeat(n, i => Printf.sprintf("let x = %s in\n", lit(i))),
  edit_after: middle_lit,
  largest: 256,
  by_typing: true,
  probed: false,
};

let editor_families: list(t) = [
  {
    name: "typed let chain",
    text: n => "let change=-5 in\n" ++ EditorWork.let_chain(n),
    edit_after: n => Printf.sprintf("x%d + 1", n / 2 - 1),
    largest: 32,
    by_typing: true,
    probed: false,
  },
  {
    name: "typed module",
    text: n =>
      "let change=-5 in\nmodule M = {\n"
      ++ String.concat(
           ";\n",
           List.init(n, i => Printf.sprintf("let x%d = %s", i, lit(i))),
         )
      ++ "\n} in M.x0",
    edit_after: middle_lit,
    largest: 32,
    by_typing: true,
    probed: false,
  },
  {
    name: "typed case",
    text: n =>
      "let change=-5 in\ncase change\n"
      ++ repeat(n, i => Printf.sprintf("| %d => %s\n", i, lit(i)))
      ++ "| _ => 0\nend",
    edit_after: middle_lit,
    largest: 64,
    by_typing: true,
    probed: false,
  },
  {
    /* Grow both dimensions so a walk per binder is quadratic. */
    name: "poly placement",
    text: n => EditorWork.poly_placement(~leaves=32 * n, n),
    edit_after: _ => "1",
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested derivations",
    text: nested_derivations,
    edit_after: middle_lit,
    /* Its slow parse (see `known`) leaves no time for more. */
    largest: 8,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested type holes",
    text: nested_type_holes,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "sum type",
    text: EditorWork.sum_type,
    edit_after: middle_lit,
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "values of a sum type",
    text: sum_type_values,
    edit_after: n => lit(2 * n),
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "growing list",
    text: growing_list,
    edit_after: _ => "n - 1",
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "growing tree",
    text: growing_tree,
    edit_after: _ => "n - 1",
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "names that meet",
    text: names_that_meet,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "function chain",
    text: function_chain,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "let chain",
    text: EditorWork.let_chain,
    edit_after: n => Printf.sprintf("x%d + 1", n / 2 - 1),
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    /* Only its evaluation differs from that of "let chain". */

    name: "probed let chain",
    text: EditorWork.let_chain,
    edit_after: n => Printf.sprintf("x%d + 1", n / 2 - 1),
    largest: 64,
    by_typing: false,
    probed: true,
  },
  {
    name: "test chain",
    text: test_chain,
    edit_after: middle_lit,
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "type chain",
    text: type_chain,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    /* Edit a member halfway through a mix of patterns and expressions. */
    name: "module patterns",
    text: module_patterns,
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    /* Each item extends the exports but shadows r. */
    name: "module shadowing",
    text: n =>
      module_of(n, i =>
        Printf.sprintf("let (x%d, y%d, r) = (%s, 1, 2)", i, i, lit(i))
      ),
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    name: "module chain",
    text: module_chain,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested lets",
    text: nested_lets,
    edit_after: middle_lit,
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested functions",
    text: EditorWork.nested_functions(~name=Printf.sprintf("f%d")),
    edit_after: n => Printf.sprintf("in f%d(x", n / 2),
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested parens",
    text: nested_parens,
    edit_after: middle_lit,
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "list",
    text: EditorWork.items("[", "]"),
    edit_after: n => Printf.sprintf(", %d", n / 2),
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "tuple",
    text: EditorWork.items("(", ")"),
    edit_after: n => Printf.sprintf(", %d", n / 2),
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "labeled tuple",
    text: labeled_tuple,
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested mismatched members",
    text: nested_mismatched_members,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "module members",
    text: module_members,
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    name: "module members at a hole",
    text: members_at_hole,
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    name: "module exports",
    text: module_exports,
    edit_after: middle_lit,
    largest: 1024,
    by_typing: false,
    probed: false,
  },
  {
    name: "module call chain",
    text: module_call_chain,
    edit_after: _ => lit(0),
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "shared tuple argument",
    text: shared_tuple_argument,
    edit_after: _ => lit(0),
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "module type chain",
    text: module_type_chain,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "modules in modules",
    text: modules_in_modules,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "blocks in blocks",
    text: blocks_in_blocks,
    edit_after: _ => lit(0),
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "module held twice",
    text:
      module_held_twice(~first="module M0 = { type T = Int; let x : T = "),
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "hidden module held twice",
    text:
      module_held_twice(
        ~first="module M0 : { type T; let x : T } = { type T = Int; let x = ",
      ),
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "functor of two parameters holds twice",
    text: functor_holds_twice,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "module of many names",
    text:
      module_of_many_names(~first="module M = { type T = Int; let x : T = "),
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    name: "hidden module of many names",
    text:
      module_of_many_names(
        ~first="module M : { type T; let x : T } = { type T = Int; let x = ",
      ),
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    name: "module of many members",
    text: module_of_many_members,
    edit_after: middle_lit,
    largest: 1024,
    by_typing: false,
    probed: false,
  },
  {
    /* Each let sees the same changed read after all the remaining x's. */
    name: "unchanged reads before a changed member",
    text: n =>
      "module M = { let x = 2; let y = 3 } in\n"
      ++ repeat(n, i => Printf.sprintf("let a%d = M.x in\n", i))
      ++ "M.y",
    edit_after: _ => "let y = 3",
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    /* The m at the end is not the changed one. */
    name: "unchanged reads before a shadowed name",
    text: n =>
      "let m = { let x = 2; let y = 3 } in\n"
      ++ repeat(n, i => Printf.sprintf("let a%d = m.x in\n", i))
      ++ "let m = 9 in m",
    edit_after: _ => "let y = 3",
    largest: 128,
    by_typing: false,
    probed: false,
  },
  {
    /* Each let reads both the unchanged field and an outer clean binding. */
    name: "unchanged reads with a clean binding",
    text: n =>
      "let b = 1 in\n"
      ++ "let m = { let x = 2; let y = 3 } in\n"
      ++ repeat(n, i => Printf.sprintf("let a%d = m.x + b in\n", i))
      ++ "9",
    edit_after: _ => "let y = 3",
    largest: 128,
    by_typing: false,
    probed: false,
  },
  {
    /* Only the last probe captures the changed m. */
    name: "probes before one that captures a changed name",
    text: probes_before("^^probe(m.x)"),
    edit_after: _ => "let y = 3",
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    /* No probe captures the changed m, and only the end reads y. */
    name: "probes before a changed member",
    text: probes_before("m.y"),
    edit_after: _ => "let y = 3",
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    /* Editing one tuple element dirties all n names alongside 2n probes. */
    name: "dirty bindings before probes",
    text: n =>
      "let ("
      ++ String.concat(", ", List.init(n, Printf.sprintf("a%d")))
      ++ ") = ("
      ++ String.concat(", ", List.init(n, i => i == 0 ? "3" : "1"))
      ++ ") in\n(["
      ++ String.concat(", ", List.init(n, Printf.sprintf("a%d")))
      ++ "],\n"
      ++ repeat(n, i =>
           Printf.sprintf("let p%d = (^^probe(0), ^^probe(0)) in\n", i)
         )
      ++ "0)",
    edit_after: _ => "= (3",
    largest: 128,
    by_typing: false,
    probed: false,
  },
  {
    /* Editing one tuple element dirties all n modules whose unchanged
       fields are read alongside 2n probes. */
    name: "dirty module members before probes",
    text: n =>
      "let ("
      ++ String.concat(", ", List.init(n, Printf.sprintf("m%d")))
      ++ ") = ("
      ++ String.concat(
           ", ",
           List.init(n, i =>
             i == 0 ? "{ let x = 1; let y = 3 }" : "{ let x = 1; let y = 2 }"
           ),
         )
      ++ ") in\n(["
      ++ String.concat(", ", List.init(n, Printf.sprintf("m%d.x")))
      ++ "],\n"
      ++ repeat(n, i =>
           Printf.sprintf("let p%d = (^^probe(0), ^^probe(0)) in\n", i)
         )
      ++ "0)",
    edit_after: _ => "let y = 3",
    largest: 128,
    by_typing: false,
    probed: false,
  },
  {
    name: "users of a module",
    text: users_of_a_module,
    edit_after: middle_lit,
    largest: 256,
    by_typing: false,
    probed: false,
  },
  {
    name: "modules beside each other",
    text: modules_beside(~signature=""),
    edit_after: middle_lit,
    largest: 128,
    by_typing: false,
    probed: false,
  },
  {
    name: "hidden modules beside each other",
    text:
      modules_beside(
        ~signature=" : { type T; let x : T; let f : Int -> Int }",
      ),
    edit_after: middle_lit,
    largest: 128,
    by_typing: false,
    probed: false,
  },
  {
    /* Isolate the check for label casts from collecting a module's exports.
       None of the enclosing definitions needs to open the tuple type. */
    name: "lets returning a tuple",
    text: n => repeat(n, _ => "let _ = 0 in ") ++ labeled_tuple(n),
    edit_after: middle_lit,
    largest: 128,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested recursive",
    text: nested_recursive,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested shadowed",
    text: nested_shadowed,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested ascribed",
    text: nested_ascribed,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested theorems with types",
    text: nested_theorems_with_types,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested theorems",
    text: nested_theorems,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested labeled result",
    text: nested_labeled_result,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested labeled parameter",
    text: nested_labeled_parameter,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested annotated functions",
    text: nested_annotated_functions,
    edit_after: n => Printf.sprintf("in f%d(1", n / 2),
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested annotated lets",
    text: nested_annotated_lets,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested labeled arguments",
    text: nested_labeled_arguments,
    edit_after: middle_lit,
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested labeled definition",
    text: nested_labeled_definition,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested signatures",
    text: nested_signatures,
    edit_after: middle_lit,
    largest: 16,
    by_typing: false,
    probed: false,
  },
  {
    name: "doubled entries",
    text: doubled_entries("Int"),
    edit_after: _ => "in 1",
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "doubled entries, of a hole",
    text: doubled_entries("?"),
    edit_after: _ => "in 1",
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "doubled entries, of a variable",
    text: n => "typfun q -> " ++ doubled_entries("q", n),
    edit_after: _ => "in 1",
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "endless entries",
    text: deep_entries,
    edit_after: _ => "in 1",
    largest: 64,
    by_typing: false,
    probed: false,
  },
  {
    name: "mutual entries",
    text: mutual_entries(~family=false),
    edit_after: _ => "in 1",
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "mutual entries at arguments",
    text: mutual_entries(~family=true),
    edit_after: _ => "in 1",
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested entries",
    text: nested_entries,
    edit_after: _ => "in 1",
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "circle of entries",
    text: entry_circle(~family=false),
    edit_after: _ => "in 1",
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "circle with growing arguments",
    text: entry_circle(~family=true),
    edit_after: _ => "in 1",
    largest: 32,
    by_typing: false,
    probed: false,
  },
  {
    name: "nested mistakes",
    text: nested_mistakes,
    edit_after: _ => "in 1",
    largest: 32,
    by_typing: false,
    probed: false,
  },
];

/* Long chains exercise the checks at each ⧖ reduction in Menhir. */
let hole_chain = (name, operand, prefix, suffix): t => {
  name,
  text: n =>
    prefix ++ String.concat(" ⧖ ", List.init(n, _ => operand)) ++ suffix,
  edit_after: _ => operand,
  largest: 2048,
  by_typing: false,
  probed: false,
};

let menhir_only = [
  hole_chain("expression holes", "1", "", ""),
  hole_chain("pattern holes", "x", "let ", " = 1 in x"),
  hole_chain("binder holes", "a", "typfun ", " -> 1"),
];

let all =
  List.map(typed_open, EditorWork.open_forms) @ editor_families @ menhir_only;
