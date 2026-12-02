open Alcotest;
open Language;

let name = (x: option(WrittenVar.t)): option(string) =>
  Option.map(x, ~f=WrittenVar.to_string);

let accepts = s =>
  test_case("WrittenVar.of_string accepts " ++ s, `Quick, () =>
    check(option(string), s, Some(s), name(WrittenVar.of_string(s)))
  );

/* A capitalized name is a variable (Var) only as a module binder that
   elaboration makes; written, it is a constructor or a module */
let rejects = s =>
  test_case("WrittenVar.of_string rejects " ++ s, `Quick, () =>
    check(option(string), s, None, name(WrittenVar.of_string(s)))
  );

let decoding_rejects_capitalized =
  test_case("Decoding refuses a capitalized name", `Quick, () =>
    check(
      bool,
      "M",
      true,
      switch (WrittenVar.t_of_sexp(Sexplib.Sexp.Atom("M"))) {
      | _ => false
      | exception _ => true
      },
    )
  );

let tests = (
  "WrittenVar",
  List.map(~f=accepts, ["x", "x'", "$x", "M.x"])
  @ List.map(~f=rejects, ["M", "M'", "", "1x"])
  @ [decoding_rejects_capitalized],
);
