open Alcotest;
open Language;

let tests = (
  "Builtins",
  [
    test_case("fn_of: None where a variant names no builtin", `Quick, () =>
      List.iter(
        BuiltinFun.[
          Op(Poly(Equals)),
          Convert(Int, Int),
          Compare(Bool),
          Mod(Bool),
          Mod(String),
        ],
        ~f=f =>
        check(
          bool,
          BuiltinFun.to_string(f),
          true,
          Option.is_none(Builtins.fn_of(f)),
        )
      )
    ),
    test_case(
      "ctx_init binds every implemented builtin under its name", `Quick, () =>
      List.iter(BuiltinFun.all, ~f=f =>
        switch (Builtins.fn_of(f)) {
        | None => ()
        | Some(_) =>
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
        }
      )
    ),
  ],
);
