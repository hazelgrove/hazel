open Haz3lcore;

/* Use the same definitions for the drawing law and its work bounds.
   Every line has a unique numeral for the edit. */
let literal = i => Int.to_string(10000 + i);
let rows = (n, sep, row) =>
  List.init(n, ~f=i => row(i, literal(i))) |> String.concat(~sep);

let local_body = n =>
  rows(n, "\n  ", Printf.sprintf("let x%d = %s in")) ++ "\n  x";
let member = n => "let f = fun x ->\n  " ++ local_body(n);

let table = n =>
  "let xs = [\n"
  ++ rows(n, ",\n", Printf.sprintf("  (x=%d, y=%s)"))
  ++ "\n] in 0";

let definitions = n => {
  let cells = rows(n, ",\n", (_, s) => "  " ++ s);
  let rules = sep => rows(n, sep, Printf.sprintf("| %d => %s"));
  let local =
    "let prices = [\n"
    ++ rows(n, ",\n", Printf.sprintf("    (cost=%d, count=%s)"))
    ++ "\n  ] in\n  x";
  [
    (
      "module",
      /* A ModLet is a prefix with a separate value here. The reader
         retains the pattern and value on either side of =. */
      2,
      "module M = {\n"
      ++ rows(n, ";\n", Printf.sprintf("  let x%d = %s"))
      ++ "\n} in 0",
    ),
    ("list", 1, "let xs = [\n" ++ cells ++ "\n] in 0"),
    ("table", 8, table(n)),
    (
      "case",
      2,
      "let f = fun x -> case x\n" ++ rules("\n") ++ "\n| _ => 0\nend in 0",
    ),
    ("chain", 2, member(n) ++ " in 0"),
    (
      "member-chain",
      2,
      "module M = {\n" ++ member(n) ++ ";\nlet g = 1\n} in 0",
    ),
    (
      "chain-case",
      2,
      "let f = fun x ->\n"
      ++ rows(n, "\n", Printf.sprintf("  let x%d = %s in"))
      ++ "\n  case x\n  | 1 => 2\n  | _ => 0\n  end in 0",
    ),
    ("local-table", 8, "let f = fun x ->\n  " ++ local ++ "\nin 0"),
    (
      "local-list",
      1,
      "let f = fun x -> let xs = [\n" ++ cells ++ "\n] in x in 0",
    ),
    (
      "local-case",
      2,
      "let f = fun x ->\n  let y = case x\n  "
      ++ rules("\n  ")
      ++ "\n  | _ => 0\n  end in\n  [\n    y\n  ] in 0",
    ),
    (
      "member-local-table",
      8,
      "module M = {\nlet f = fun x -> let g = fun y -> "
      ++ local
      ++ " in g;\nlet z = 1\n} in 0",
    ),
    (
      "inline-local-table",
      8,
      "module M = { let f = fun x -> " ++ local ++ " } in 0",
    ),
  ];
};

/* Require exactly one replacement with the original id. */
let replace = (seg, needle, replacement) => {
  let hits = ref(0);
  let changed =
    Zipper.MapPiece.of_segment(
      fun
      | Tile(t) when Tile.has_label(t, [needle]) => {
          incr(hits);
          [
            Tile({
              ...t,
              form: Tok(replacement),
            }),
          ];
        }
      /* Only the chosen token changes. Keep all other pieces and ids. */
      | p => [p],
      seg,
    );
  Alcotest.(check(int, "changed " ++ needle, 1, hits^));
  changed;
};

/* Small enough for the caret to reach every member. Include blank
   lines either side of comments, literal projectors and open forms. */
let item_programs = (~root): array(string) => {
  let sep = Sort.equal(root, Mod) ? ";" : " in";
  let outer = (body, tail) =>
    "module M = {\n" ++ body ++ "\n}" ++ sep ++ "\n" ++ tail;
  let programs = [|
    "let a = 1" ++ sep ++ "\nlet b = 2" ++ sep ++ "\na + b",
    "let a = (1,2)" ++ sep ++ "\n#hello#\n\nlet b = ",
    "let a = ^^slider(42)" ++ sep ++ "\n\nlet b = ^^fold(a)" ++ sep ++ "\nb",
    "let x = [1, 2]" ++ sep ++ "\nlet y = (x",
    "let f = fun x -> x" ++ sep ++ "\nf(2) + 3 * 4",
    "let a = 1" ++ sep ++ "\n#hi#\n\nlet b = (a + 1)" ++ sep ++ "\n",
    outer("  let a = 1;\n  #hi#\n\n  let b = 2 in b", "M.a"),
    outer("  let a = 1;\n  let b = ", "M.a"),
    outer(
      "module N = {\nlet f = fun x ->\nlet a = ^^slider(4) in\nlet b = in\nlet c = 3 in\n(a, b, c)\n}",
      "M.N.f",
    ),
    "let f = fun x ->\nlet y = 1 in\nlet z = 2 in\nx" ++ sep ++ "\nlet g = 2",
    outer("  let x = ^^slider(42);\n  let y = 2", "M.x"),
    outer("  let a = 1\n  let b = 2", "M.b"),
    outer(
      "  module N = {\n    let x = 1;\n    let y = 2\n  };\n  3",
      "M.N.x",
    ),
    outer("  let a = 1;\n\n  #a\nb#\n  let b = 2;", "M.a"),
    "case x\n| 1 => 2\n| y => ",
    "module M = {\n  let x = 1;\n  let y = (2",
    "type T = +A + B(Int)"
    ++ sep
    ++ "\nlet x : T = A"
    ++ sep
    ++ "\ncase x\n| A => 1\n| B(n) => n\nend",
    "test 1 == 1 end;\nlet a = 2" ++ sep ++ "\ntest a == 2 end",
    "module M : {let a : Int; type T} = {\n  let a = 1;\n  type T = Int\n}"
    ++ sep
    ++ "\nuse M in\nhide 1 in\na",
    outer(
      "  test 1 == 1 end;\n  type T = Int;\n  let f = fun x -> if x then let z = 3 in\nz else 4",
      "M.f",
    ),
  |];
  if (Sort.equal(root, Exp)) {
    Array.append(
      programs,
      Array.of_list(
        List.map(definitions(3), ~f=((_, _, text)) => text)
        /* What the regular shapes leave out: a projector in a row or for
           one, patterns that take over ids, an operator before the list,
           and a chain with an unfinished definition. */
        @ [
          "let xs = [\n  (x=1, y=^^slider(5)),\n  ^^fold((1, 2)),\n  (3, (4, 5))\n] in xs",
          "let f = fun x -> case x\n| -1 => 1\n| (a=y, b=2) => y\n| [1, z] => z\nend in f",
          "let xs = 1 :: [\n(1, 2),\n(3, 4)\n] in xs",
          "let f = fun x ->\n  let a = 1 in\n  let b = in\n  let c = (3 in\n  [a,\n b] in f",
        ],
      ),
    );
  } else {
    programs;
  };
};

/* A closer can take earlier members into its operand. Keep at least
   one before it. With none after, the closer can be the body's root. */
let stray_closer = (~root, ~closer, (before, after, digit, nested)) => {
  let member = i => {
    let value =
      nested ? "fun x -> (x + " ++ Int.to_string(i) ++ ", [1, 2, x])" : "1";
    "  let v" ++ Int.to_string(i) ++ " = " ++ value;
  };
  let body =
    List.init(before + after + 2, ~f=member) |> String.concat(~sep=";\n");
  let (source, first) =
    Sort.equal(root, Sort.Mod)
      ? (body, 0) : ("module M = {\n" ++ body ++ "\n} in 3", 1);
  let move =
    Action.Move(
      Point(
        {
          row: first + before + 1,
          col: String.length(member(before + 1)),
        },
        None,
      ),
    );
  (
    source,
    move,
    [
      Action.Insert(closer),
      Insert(Int.to_string(digit + 1)),
      Insert("2"),
    ],
  );
};

let edge_programs = [
  ("two defs", "let a = 1 in\nlet b = 2 in\na + b"),
  ("same-line defs", "let a = 1 in let b = 2 in\na + b"),
  ("tail op tree", "let a = 1 in\na + 2 * 3 - 4"),
  ("continuation", "let a = 1 +\n2 +\n3 in\na"),
  ("type alias", "type t = Int in\nlet x: t = 1 in\nx"),
  ("test item", "let a = 1 in\ntest a == 1 end;\nlet b = a + 1 in\nb"),
  ("seq semis", "let f = fun x -> x in\nf(1); f(2); f(3)"),
  ("list adoption", "let xs = [1,\n2, 3] in\nxs"),
  ("multiline tuple", "let t = (1,\n2,\n3) in\nt"),
  (
    "case adoption",
    "let f = fun x ->\ncase x\n| 1 => 2\n| _ => 3\nend in\nf(0)",
  ),
  ("comments", "let a = 1 in\n# note #\nlet b = 2 in\na + b"),
  ("blank lines", "let a = 1 in\n\n\nlet b = 2 in\nb"),
  ("leading blank", "\nlet a = 1 in\na"),
  ("single expr", "1 + 2 * 3"),
  ("trailing lb", "let a = 1 in\na\n"),
  ("trailing blanks", "let a = 1 in\na\n\n"),
  ("tuple top", "let t = (1, 2) in\nt"),
  ("use", "use X in\nzz"),
  ("theorem", "theorem t = 1 in\nzz"),
  ("let under fun", "fun x ->\nlet y = x in\ny"),
  ("let under else", "if true then 1 else\nlet y = 2 in\ny"),
  ("let under operator", "1 +\nlet y = 2 in\ny"),
  ("let under fun under let", "let a = 1 in\nfun x ->\nlet y = x in\na"),
];

/* mid-typing states: unfinished forms, missing operands, open delimiters */
let incomplete_programs = [
  ("empty definition", "let x = in\nx"),
  ("unfinished last def", "let a = 1 in\nlet b ="),
  ("fun without a body", "let f = fun x -> in\nf(1)"),
  ("missing operand", "let a = 1 in\nlet b = a +\nin b"),
  ("unfinished case", "let a = 1 in\ncase a\n| 1 =>"),
  ("open paren", "let t = (1,\n2 in t"),
  ("open list", "let xs = [1, 2 in xs"),
  ("empty type", "type t = in 1"),
  ("bare keyword", "let a = 1 in\nlet"),
  ("unfinished member", "module M = {\n  let x = 1;\n  let y =\n} in M.x"),
  ("if without else", "let a = 1 in\nif a == 1 then 2"),
  ("def without body", "let a = 1 in\nlet b = 2"),
  /* body holes under use/theorem, or off the binding-form spine */
  ("use", "use X in\nzz"),
  ("theorem", "theorem t = 1 in\nzz"),
  ("operand above a let", "let a = 1 in\nx\nlet b = 2 in\nzz"),
  ("let under fun", "fun x ->\nlet y = x in\nzz"),
  ("let under else", "if true then 1 else\nlet y = 2 in\ny"),
  ("let under operator", "1 +\nlet y = 2 in\ny"),
];
