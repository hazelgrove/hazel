let enabled = f => {
  let switch_ = Language.QuotedText.two_comments;
  let old = switch_^;
  switch_ := true;
  Exn.protect(~f, ~finally=() => switch_ := old);
};

/* #3861's grammar positions with a gap which must leave both sides live. */
let programs = {
  open QCheck.Gen;
  let* (left, right) =
    oneof_list([
      ("", "1"),
      ("1 + ", "2"),
      ("? + ", "?"),
      ("\"#\" ++ ", "\"x\""),
      ("(`#` = ", "1, x = 2)"),
      ("let y = 1 in ", "y"),
      ("fun ", "x -> x"),
      ("type ", "T = Int in 1"),
      ("module ", "M = {} in 1"),
      ("(x = 1, ", "y = 2)"),
      ("case x ", "| A => 0 end"),
      ("(1 : ", "Int)"),
      ("{ let x = ", "1 }"),
      ("case x | A => ", "0 end"),
    ]);
  let* body = oneof_list(["", " work ", " 123", " λ ", " (\"?", "   "]);
  let* depth = int_range(1, 6);
  let nest = (n, pair) => String.concat(List.init(n, ~f=_ => pair));
  let+ gap =
    oneof_list([
      "#",
      "#" ++ body ++ " #3710 #(",
      "#(" ++ body,
      "#(" ++ body ++ ")#",
      "#( first\n" ++ body ++ ")#",
      nest(depth, "#(") ++ body ++ nest(depth, ")#"),
      "#( a #( b )#",
      "#( \"#(\" )#",
      "#( # note )##(x)#",
    ]);
  (left ++ gap ++ "\n" ++ right, left ++ right);
};
let arb = QCheck.make(~print=QCheck.Print.(pair(string, string)), programs);

/* Arbitrary text as well, including an odd number of hashes in a line
   or whole program and more than one pair to their right. */
let fragments_with = layout => {
  open QCheck.Gen;
  let+ parts =
    list_size(
      int_range(1, 6),
      oneof_list(
        Language.QuotedText.two_comments^
          ? ["#", "#(", ")#", "##", "a", "3", "#(x)#", "#123", ...layout]
          : ["#", "##", "a", "3", "#x#", "#123", ...layout],
      ),
    );
  "#" ++ String.concat(parts);
};

let fragments = fragments_with([" ", "\n"]);

/* The suites still exercising the previous syntax need a matching gap. */
let paired =
  QCheck.Gen.map(((_, code)) => ("#gap#\n" ++ code, code), programs);
let paired_arb =
  QCheck.make(~print=QCheck.Print.(pair(string, string)), paired);
