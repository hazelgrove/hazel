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

/* A sum type of n constructors, and a match with a rule for each. */
let sum_type = (n: int): string =>
  "type T ="
  ++ repeat(n, i => Printf.sprintf(" + C%d(Int)", i))
  ++ " in\nlet f = fun t : T ->\ncase t\n"
  ++ repeat(n, i => Printf.sprintf("| C%d(x) => x + %s\n", i, lit(i)))
  ++ Printf.sprintf("end in\nf(C%d(1))", n - 1);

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

/* module M0 = { type T = Int; let x : T = 1000 } in
   module M1 = { type T = M0.T; let x : T = M0.x + 1001 } in ... M{n-1}.x
   Each type is a path to the one before. */
let module_chain = (n: int): string =>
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

/* type S0 = { type T = Int; let x : T } in
   type S1 = { type T = Int; let x : T; let a : S0; let b : S0 } in ...
   let m : S{n-1} = ? in let u : ? = m in
   type O = + N + C(S{n-1}) in let o : O = N in let c = o == o in
   [1000, 1001, ...]
   Each signature declares a type, and two members share the one below, which
   is 2^n places of the last. What goes through a type takes it once (TypWalk).
   The module goes through `?`, and a value whose type has the signature is
   compared, which asks whether there is a function in it. The list is there for the stages that go into no type. */
let shared_signatures = (n: int): string =>
  repeat(n, i =>
    i == 0
      ? "type S0 = { type T = Int; let x : T } in\n"
      : Printf.sprintf(
          "type S%d = { type T = Int; let x : T; let a : S%d; let b : S%d } in\n",
          i,
          i - 1,
          i - 1,
        )
  )
  ++ Printf.sprintf(
       "let m : S%d = ? in\nlet u : ? = m in\ntype O = + N + C(S%d) in\nlet o : O = N in\nlet c = o == o in [%s]",
       n - 1,
       n - 1,
       String.concat(", ", List.init(n, lit)),
     );

/* let f0 = fun PARAM -> BODY in f0(1), where BODY(0, inner) holds the same for
   f1 as INNER, and so on, down to INNERMOST. DEF is given each function's
   text. */
let nested_called =
    (
      ~def: string => string=Fun.id,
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
          "let f%d = %s in f%d(1)",
          i,
          def(Printf.sprintf("fun %s -> %s", param, body(i, go(i + 1)))),
          i,
        );
  go(0);
};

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

/* The type is a hole that holds the expression. Only a form that no type has
   can stand there: the `(...)` of `Int (...)` are a type application's. */
let nested_type_holes =
  nested_in_type(Printf.sprintf("p = (? : test (%s) == 1 end)"));

/* The slowest first: run.js starts them in this order, and a slow one started
   last would finish alone. */
let all: list(t) = [
  {
    name: "nested derivations",
    text: nested_derivations,
    edit_after: middle_lit,
    /* Its slow parse (see `known`) leaves no time for more. */
    largest: 8,
  },
  {
    name: "nested proof types",
    text: nested_proof_types,
    edit_after: middle_lit,
    /* Its slow parse (see `known`) leaves no time for more. */
    largest: 4,
  },
  {
    name: "sum type",
    text: sum_type,
    edit_after: middle_lit,
    largest: 64,
  },
  {
    name: "values of a sum type",
    text: sum_type_values,
    edit_after: n => lit(2 * n),
    largest: 16,
  },
  {
    name: "function chain",
    text: function_chain,
    edit_after: middle_lit,
    largest: 32,
  },
  {
    name: "let chain",
    text: EditorWork.let_chain,
    edit_after: n => Printf.sprintf("x%d + 1", n / 2 - 1),
    largest: 64,
  },
  {
    name: "type chain",
    text: type_chain,
    edit_after: middle_lit,
    largest: 32,
  },
  {
    name: "nested lets",
    text: nested_lets,
    edit_after: middle_lit,
    largest: 64,
  },
  {
    name: "nested functions",
    text: EditorWork.nested_functions(~name=Printf.sprintf("f%d")),
    edit_after: n => Printf.sprintf("in f%d(x", n / 2),
    largest: 32,
  },
  {
    name: "nested parens",
    text: nested_parens,
    edit_after: middle_lit,
    largest: 64,
  },
  {
    name: "list",
    text: EditorWork.items("[", "]"),
    edit_after: n => Printf.sprintf(", %d", n / 2),
    largest: 64,
  },
  {
    name: "tuple",
    text: EditorWork.items("(", ")"),
    edit_after: n => Printf.sprintf(", %d", n / 2),
    largest: 64,
  },
  {
    name: "labeled tuple",
    text: labeled_tuple,
    edit_after: middle_lit,
    largest: 256,
  },
  {
    name: "module members",
    text: module_members,
    edit_after: middle_lit,
    largest: 64,
  },
  {
    name: "module chain",
    text: module_chain,
    edit_after: middle_lit,
    largest: 32,
  },
  {
    name: "shared signatures",
    text: shared_signatures,
    edit_after: middle_lit,
    largest: 32,
  },
  {
    name: "nested recursive",
    text: nested_recursive,
    edit_after: middle_lit,
    largest: 16,
  },
  {
    name: "nested shadowed",
    text: nested_shadowed,
    edit_after: middle_lit,
    largest: 16,
  },
  {
    name: "nested ascribed",
    text: nested_ascribed,
    edit_after: middle_lit,
    largest: 16,
  },
  {
    name: "nested type holes",
    text: nested_type_holes,
    edit_after: middle_lit,
    /* Its slow parse (see `statics_only`) leaves no time for more. */
    largest: 4,
  },
  {
    name: "nested labeled result",
    text: nested_labeled_result,
    edit_after: middle_lit,
    largest: 16,
  },
  {
    name: "nested labeled parameter",
    text: nested_labeled_parameter,
    edit_after: middle_lit,
    largest: 16,
  },
];
