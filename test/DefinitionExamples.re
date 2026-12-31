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

/* Keep the id and the untouched pieces. Require that the edit lands once. */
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
      | p => [p],
      seg,
    );
  Alcotest.(check(int, "changed " ++ needle, 1, hits^));
  changed;
};
