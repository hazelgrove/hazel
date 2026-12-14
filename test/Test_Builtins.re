open Alcotest;
open Language;

let tests = (
  "Builtins",
  [
    test_case("ctx_init binds every builtin under its name", `Quick, () =>
      List.iter(BuiltinFun.all, ~f=f =>
        check(
          bool,
          BuiltinFun.to_string(f),
          true,
          Option.is_some(
            Ctx.lookup_var(
              Builtins.ctx_init(None),
              BuiltinFun.to_string(f),
            ),
          ),
        )
      )
    ),
  ],
);
