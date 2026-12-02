open Alcotest;
open Language;

let name = (x: option(Var.t)): option(string) =>
  Option.map(x, ~f=Var.to_string);

let accepts = s =>
  test_case("Var.of_string accepts " ++ s, `Quick, () =>
    check(option(string), s, Some(s), name(Var.of_string(s)))
  );

let rejects = s =>
  test_case("Var.of_string rejects " ++ s, `Quick, () =>
    check(option(string), s, None, name(Var.of_string(s)))
  );

/* next_name is total on the private type: what it makes reads back. */
let next_name_property =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="Var.next_name keeps a variable's name a variable's name",
      ~count=100,
      QCheck.(pair(oneofl(["x", "f1", "M", "$x", "M.x"]), int_bound(3))),
      ((base, n)) => {
        let x =
          List.fold(
            List.init(n + 1, ~f=_ => ()),
            ~init=Var.of_literal(base),
            ~f=(x, ()) =>
            Var.next_name(x)
          );
        Option.is_some(Var.of_string(Var.to_string(x)));
      },
    ),
  );

let tests = (
  "Var",
  List.map(~f=accepts, ["x", "x'", "M", "$x", "M.x"])
  /* `$e` and `$v` are a filter's meta-variables, not variables */
  @ List.map(~f=rejects, ["", "1x", "true", "_", "+", "$e", "$v"])
  @ [next_name_property],
);
