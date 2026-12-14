open Alcotest;
open Language;

let tests = (
  "Builtins",
  [
    test_case("fn_of builds each builtin once", `Quick, () =>
      List.iter(BuiltinFun.all, ~f=f =>
        check(
          bool,
          BuiltinFun.to_string(f),
          true,
          phys_equal(Builtins.fn_of(f), Builtins.fn_of(f)),
        )
      )
    ),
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
