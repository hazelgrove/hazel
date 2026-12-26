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
};

let repeat = (n: int, f: int => string): string =>
  String.concat("", List.init(n, f));

/* A number for part i of a program, distinct from the others and from any
   the text has for another reason, so that edit_after can find it. */
let lit = (i: int): string => string_of_int(1000 + i);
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

/* A sum type of n constructors, and a match with a rule for each. */
let sum_type = (n: int): string =>
  "type T ="
  ++ repeat(n, i => Printf.sprintf(" + C%d(Int)", i))
  ++ " in\nlet f = fun t : T ->\ncase t\n"
  ++ repeat(n, i => Printf.sprintf("| C%d(x) => x + %s\n", i, lit(i)))
  ++ Printf.sprintf("end in\nf(C%d(1))", n - 1);

/* let x = (0, 0) in case x | (1000, 0) => 0 | (1001, 0) => 0 | (1002, ?) => 0
   | (1003, 0) => 0 ... | _ => 0 end
   3n rules, every third with a hole. Whether a rule is redundant does not
   depend on those before it with a hole, and is to be asked of all of them at
   once: of each on its own, work would grow as n^2 (#3419). */
let rules_with_holes = (n: int): string =>
  "let x = (0, 0) in\ncase x\n"
  ++ repeat(3 * n, i =>
       Printf.sprintf("| (%s, %s) => 0\n", lit(i), i mod 3 == 2 ? "?" : "0")
     )
  ++ "| _ => 0\nend";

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

/* A definition that leaves out a type argument is walked by statics once more, and
   with it all that is in it (docs/type-inference.md). In the next two, what is
   inside, or after, is not to be gone through again: work would double with each
   i. */
let with_id = (text: string): string =>
  "let id : a -> a = fun x -> x in\n" ++ text;

/* let u0 = (let y = id(...) in y) + 1000 in u0
   where the argument is the next. The definition of u leaves out nothing itself,
   and that of y does. */
let nested_type_arguments = (n: int): string => {
  let rec go = i =>
    i == n
      ? "1"
      : Printf.sprintf(
          "let u%d = (let y = id((%s)) in y) + %s in u%d",
          i,
          go(i + 1),
          lit(i),
          i,
        );
  with_id(go(0));
};

/* Each definition depends on the callback's parameter, which still
   has an open type on the first walk of the enclosing call. */
let callbacks = (~fn, n) => {
  let rec go = i => {
    let xs = i == 0 ? "[(a=1)]" : Printf.sprintf("[x%d]", i - 1);
    let body = i + 1 == n ? Printf.sprintf("x%d", i) : go(i + 1);
    Printf.sprintf(
      "umap(%s, fun x%d -> let y%d = %s%s in y%d%s)",
      xs,
      i,
      i,
      fn ? "fun _ -> " : "",
      body,
      i,
      fn ? "(0)" : "",
    );
  };
  "let umap : ([a], a -> b) -> [b] = fun (xs,f) -> case xs | [] => [] | x :: ys => f(x) :: umap@<a,b>(ys,f) end in "
  ++ go(0);
};

/* The result type at each level holds the same inner type in
   the body of Option and in its name. */
let nested_named_arguments = n =>
  "let so : a -> Option(a) = fun x -> Some(x) in "
  ++ "let no : Int -> Option(a) = fun _ -> None in "
  ++ repeat(n, i => "[no(" ++ lit(i) ++ "), so(")
  ++ "1"
  ++ repeat(n, _ => ")]");

/* theorem t0 = id(1000) == 1 in theorem t1 = id(1001) == 1 in ... 7 */
let theorem_chain = (n: int): string =>
  with_id(
    repeat(n, i =>
      Printf.sprintf("theorem t%d = id(%s) == 1 in\n", i, lit(i))
    )
    ++ "7",
  );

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

/* Each function holds the next in a type, in what BINDING(inner) binds, and
   evaluation does not go into types. */
let nested_in_type = (binding: string => string, n: int): string => {
  let body = (i, inner) =>
    Printf.sprintf(
      "let %s in if x < 1 then %s else f%d(x - 1)",
      binding(inner),
      lit(i),
      i,
    );
  beside_items(nested_called(~body, n), n);
};

/* In a pattern's annotation, as a let looks at its pattern more often than at
   its definition. */
let nested_proof_types =
  nested_in_type(Printf.sprintf("p : proof_of (%s) == 1 end = ?"));

/* As nested proof types, but each expression declares a type of its own, so
   what is in it is read in another scope at every level, and resolved again
   (Typ.resolve_vars_in_exp). */
let nested_proof_types_with_types =
  nested_in_type(
    Printf.sprintf("p : proof_of (type T = Int in ((%s) : T) == 1) end = ?"),
  );

/* The type is a hole that holds the expression. Only a form that no type has
   can stand there: the `(...)` of `Int (...)` are a type application's. */
let nested_type_holes =
  nested_in_type(Printf.sprintf("p = (? : test (%s) == 1 end)"));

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

/* The slowest first: run.js starts them in this order, and a slow one started
   last would finish alone. */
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

/* Each function has its own open parameter. An edit changes one
   constant and leaves all the exported types unchanged. */
let unannotated = n =>
  repeat(n, i =>
    Printf.sprintf("let f%d = fun x -> (x, %s) in\n", i, lit(i))
  )
  ++ "f0(1)";
/* A mark independent of all the open parameters. */
let nested_mistake = n => {
  let rec loop = (i, arg) =>
    i == n
      ? "(" ++ arg ++ ", oops)"
      : Printf.sprintf(
          "let f%d = fun x%d -> %s in f%d(%s)",
          i,
          i,
          loop(i + 1, "x" ++ string_of_int(i)),
          i,
          arg,
        );
  loop(0, "true");
};
let all: list(t) = [
  {
    name: "nested functions with an unbound name",
    text: nested_mistake,
    edit_after: n => "fun x" ++ string_of_int(n / 2),
    largest: 8,
    probed: false,
  },
  {
    name: "unannotated functions",
    text: unannotated,
    edit_after: middle_lit,
    largest: 64,
    probed: false,
  },
  {
    name: "nested derivations",
    text: nested_derivations,
    edit_after: middle_lit,
    /* Its slow parse (see `known`) leaves no time for more. */
    largest: 8,
    probed: false,
  },
  {
    name: "nested type holes",
    text: nested_type_holes,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "sum type",
    text: sum_type,
    edit_after: middle_lit,
    largest: 64,
    probed: false,
  },
  {
    name: "values of a sum type",
    text: sum_type_values,
    edit_after: n => lit(2 * n),
    largest: 16,
    probed: false,
  },
  {
    name: "rules with holes",
    text: rules_with_holes,
    edit_after: n => lit(3 * n / 2),
    largest: 32,
    probed: false,
  },
  {
    name: "growing list",
    text: growing_list,
    edit_after: _ => "n - 1",
    largest: 64,
    probed: false,
  },
  {
    name: "growing tree",
    text: growing_tree,
    edit_after: _ => "n - 1",
    largest: 16,
    probed: false,
  },
  {
    name: "function chain",
    text: function_chain,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "let chain",
    text: EditorWork.let_chain,
    edit_after: n => Printf.sprintf("x%d + 1", n / 2 - 1),
    largest: 64,
    probed: false,
  },
  {
    /* Only its evaluation differs from that of "let chain". */

    name: "probed let chain",
    text: EditorWork.let_chain,
    edit_after: n => Printf.sprintf("x%d + 1", n / 2 - 1),
    largest: 64,
    probed: true,
  },
  {
    name: "test chain",
    text: test_chain,
    edit_after: middle_lit,
    largest: 64,
    probed: false,
  },
  {
    name: "type chain",
    text: type_chain,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "module chain",
    text: module_chain,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "nested lets",
    text: nested_lets,
    edit_after: middle_lit,
    largest: 64,
    probed: false,
  },
  {
    name: "nested functions",
    text: EditorWork.nested_functions(~name=Printf.sprintf("f%d")),
    edit_after: n => Printf.sprintf("in f%d(x", n / 2),
    largest: 32,
    probed: false,
  },
  {
    name: "nested parens",
    text: nested_parens,
    edit_after: middle_lit,
    largest: 64,
    probed: false,
  },
  {
    name: "list",
    text: EditorWork.items("[", "]"),
    edit_after: n => Printf.sprintf(", %d", n / 2),
    largest: 64,
    probed: false,
  },
  {
    name: "tuple",
    text: EditorWork.items("(", ")"),
    edit_after: n => Printf.sprintf(", %d", n / 2),
    largest: 64,
    probed: false,
  },
  {
    name: "labeled tuple",
    text: labeled_tuple,
    edit_after: middle_lit,
    largest: 256,
    probed: false,
  },
  {
    name: "nested mismatched members",
    text: nested_mismatched_members,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "module members",
    text: module_members,
    edit_after: middle_lit,
    largest: 64,
    probed: false,
  },
  {
    name: "module exports",
    text: module_exports,
    edit_after: middle_lit,
    largest: 1024,
    probed: false,
  },
  {
    name: "module type chain",
    text: module_type_chain,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "nested recursive",
    text: nested_recursive,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested named arguments",
    text: nested_named_arguments,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "callback lets",
    text: callbacks(~fn=false),
    edit_after: n => "y" ++ string_of_int(n / 2),
    largest: 32,
    probed: false,
  },
  {
    name: "callback functions",
    text: callbacks(~fn=true),
    edit_after: n => "y" ++ string_of_int(n / 2),
    largest: 32,
    probed: false,
  },
  {
    name: "nested type arguments",
    text: nested_type_arguments,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "theorem chain",
    text: theorem_chain,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested shadowed",
    text: nested_shadowed,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested ascribed",
    text: nested_ascribed,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested proof types with types",
    text: nested_proof_types_with_types,
    edit_after: middle_lit,
    /* Its slow parse (see `statics_only`) leaves no time for more. */
    largest: 4,
    probed: false,
  },
  {
    name: "nested proof types",
    text: nested_proof_types,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested labeled result",
    text: nested_labeled_result,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested labeled parameter",
    text: nested_labeled_parameter,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested annotated functions",
    text: nested_annotated_functions,
    edit_after: n => Printf.sprintf("in f%d(1", n / 2),
    largest: 32,
    probed: false,
  },
  {
    name: "nested annotated lets",
    text: nested_annotated_lets,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "nested labeled arguments",
    text: nested_labeled_arguments,
    edit_after: middle_lit,
    largest: 32,
    probed: false,
  },
  {
    name: "nested labeled definition",
    text: nested_labeled_definition,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
  {
    name: "nested signatures",
    text: nested_signatures,
    edit_after: middle_lit,
    largest: 16,
    probed: false,
  },
];
