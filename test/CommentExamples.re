/* Insert comments in a gap whose neighbours must both remain code.
   Generate the expected program at the same time, independently of the
   lexers. In particular an issue number after the second # is code. */
let programs = {
  open QCheck.Gen;
  let* (left, right) =
    oneof_list([
      ("", "1"),
      ("1 + ", "2"),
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
  let* issue = oneof_list(["3", "123", "3710"]);
  let+ (gap, code) =
    oneof_list([
      ("#", ""),
      ("#" ++ body, ""),
      ("#" ++ body ++ "#", ""),
      ("# first\n" ++ body ++ "#", ""),
      ("## #" ++ body, ""),
      ("# a #" ++ issue ++ " + #" ++ body, issue ++ " + "),
    ]);
  String.is_empty(code)
    ? (left ++ gap ++ "\n" ++ right, left ++ right)
    : (gap ++ "\n1", code ++ "1");
};

let arb = QCheck.make(~print=QCheck.Print.(pair(string, string)), programs);

/* Arbitrary text as well, including an odd number of hashes in a line
   or whole program and more than one pair to their right. */
let fragments_with = layout => {
  open QCheck.Gen;
  let+ parts =
    list_size(
      int_range(1, 6),
      oneof_list(["#", "##", "a", "3", "#x#", "#123", ...layout]),
    );
  "#" ++ String.concat(parts);
};

let fragments = fragments_with([" ", "\n"]);
