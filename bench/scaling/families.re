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

/* let f0 = fun x : Int -> if x < 1 then 1000 else (let f1 = ... in f1(1))
     + f0(x - 1) in f0(1)
   As nested functions, but each calls itself, so statics takes the recursive
   path at every level. */
let nested_recursive = (n: int): string => {
  let rec go = i =>
    i == n
      ? "x"
      : Printf.sprintf(
          "let f%d = fun x : Int -> if x < 1 then %s else (%s) + f%d(x - 1) in f%d(1)",
          i,
          lit(i),
          go(i + 1),
          i,
          i,
        );
  go(0);
};

/* test 1000 > 0 end; test 1001 > 0 end; ... 7 */
let test_chain = (n: int): string =>
  repeat(n, i => Printf.sprintf("test %s > 0 end;\n", lit(i))) ++ "7";

/* let loop = fun m -> if m < 1 then 0 else loop(m - 1) in
   let y0 = 1000 in let y1 = 1001 in ... loop(8n)
   With everything probed, what the loop records passes through every `let`. */
let lets_around_loop = (n: int): string =>
  "let loop = fun m -> if m < 1 then 0 else loop(m - 1) in\n"
  ++ repeat(n, i => Printf.sprintf("let y%d = %s in\n", i, lit(i)))
  ++ Printf.sprintf("loop(%d)", 8 * n);

/* The slowest first: run.js starts them in this order, and a slow one started
   last would finish alone. */
let all: list(t) = [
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
    /* In "probed let chain" each probe has one sample, and at sizes that take
       seconds, joining what was recorded is still little beside the rest. */
    name: "lets around a probed loop",
    text: lets_around_loop,
    edit_after: middle_lit,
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
    name: "nested recursive",
    text: nested_recursive,
    edit_after: middle_lit,
    largest: 4,
    probed: false,
  },
];
