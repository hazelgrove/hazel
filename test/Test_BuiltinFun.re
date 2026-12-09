open Alcotest;
open Language;

let builtin_fun = testable(BuiltinFun.pp, BuiltinFun.equal);

let names = (fs: list(BuiltinFun.t)): list(string) =>
  List.map(fs, ~f=BuiltinFun.to_string) |> List.sort(~compare=String.compare);

let tests = (
  "BuiltinFun",
  [
    test_case(
      "to_string: generated names",
      `Quick,
      () => {
        check(
          string,
          "op",
          "int_plus",
          BuiltinFun.to_string(Op(Int(Plus))),
        );
        check(
          string,
          "conversion",
          "sint_of_int",
          BuiltinFun.to_string(Convert(Int, SInt)),
        );
        check(
          string,
          "conversion",
          "string_of_nat",
          BuiltinFun.to_string(Convert(Nat, String)),
        );
        check(
          string,
          "compare",
          "int_compare",
          BuiltinFun.to_string(Compare(Int)),
        );
        check(string, "mod", "sint_mod", BuiltinFun.to_string(Mod(SInt)));
      },
    ),
    test_case("of_string inverts to_string on every builtin", `Quick, () =>
      List.iter(BuiltinFun.all, ~f=f =>
        check(
          option(builtin_fun),
          BuiltinFun.to_string(f),
          Some(f),
          BuiltinFun.of_string(BuiltinFun.to_string(f)),
        )
      )
    ),
    test_case("of_string: names with no builtin", `Quick, () =>
      List.iter(
        ["poly_eq", "int_of_int", "bool_compare", "bool_mod", "mod"], ~f=s =>
        check(option(builtin_fun), s, None, BuiltinFun.of_string(s))
      )
    ),
    test_case("all is exactly the implemented builtins", `Quick, () =>
      check(
        list(string),
        "names",
        names(List.map(Builtins.forms_init, ~f=fst)),
        names(BuiltinFun.all),
      )
    ),
  ],
);
