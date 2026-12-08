open Poly;
/* ErrorPrint renders unknown types as "?" (issue #2977), never as nothing. */
open Alcotest;
open Haz3lcore;
open Language;

let errors_of = (code: string): list(string) =>
  switch (Parser.to_zipper(~root=Exp, code)) {
  | None => ["parse failure"]
  | Some(z) =>
    fst(
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
      ),
    )
    |> ErrorPrint.all
  };

let contains = (needle: string, hay: string): bool =>
  String.is_substring(hay, ~substring=needle);

let check_has = (code: string, expected: string) => {
  let errs = errors_of(code);
  if (!List.exists(errs, ~f=contains(expected))) {
    fail(
      Printf.sprintf(
        "expected an error containing %S, got: [%s]",
        expected,
        String.concat(~sep="; ", errs),
      ),
    );
  };
};

let tests = [
  (
    "ErrorPrint unknown types",
    [
      test_case(
        "unbound type variable keeps its name (T -> T), not blank", `Quick, () =>
        check_has(
          "let f = fun (x : T) -> x in (f : Int)",
          "got inconsistent type T -> T",
        )
      ),
      test_case(
        "labeled tuple with unknown entries prints a=?, b=?", `Quick, () =>
        check_has(
          "let x : Int = (a=?, b=?) in x",
          "got inconsistent type (a=?, b=?)",
        )
      ),
      test_case("plain unknown type prints ?", `Quick, () =>
        check_has(
          "let f : Int = fun (x : ?) -> x in f",
          "got inconsistent type ? -> ?",
        )
      ),
      test_case("unknown expected type prints ?", `Quick, () =>
        check_has("let x : ? -> Bool = 1 in x", "Expecting type ? -> Bool")
      ),
    ],
  ),
];
