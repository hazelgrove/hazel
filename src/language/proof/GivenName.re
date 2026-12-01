/* The names a focus gives the facts the connectives around an
 * occurrence yield (`ProofCheck.Given`):
 * `given` for a lone fact, else `given1`, `given2`, … in order. */
let name = (~count: int, i: int): Var.t =>
  count == 1 ? "given" : "given" ++ string_of_int(i + 1);

/* Whether `x` is a name `name` gives. */
let is_one = (x: Var.t): bool =>
  switch (String.chop_prefix(x, ~prefix="given")) {
  | Some("") => true
  | Some(digits) =>
    String.for_all(digits, ~f=Char.is_digit)
    && !String.is_prefix(digits, ~prefix="0")
  | None => false
  };
