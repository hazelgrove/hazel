open Alcotest;
open Language;

let in_scope = List.filter(BuiltinFun.all, ~f=BuiltinFun.in_scope);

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
    test_case(
      "ctx_init binds every builtin in scope under its name", `Quick, () =>
      List.iter(in_scope, ~f=f =>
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
    test_case("ctx_init binds no evaluator-only builtin", `Quick, () =>
      List.iter(BuiltinFun.all, ~f=f =>
        if (!BuiltinFun.in_scope(f)) {
          check(
            bool,
            BuiltinFun.to_string(f),
            false,
            Option.is_some(
              Ctx.lookup_var(
                Builtins.ctx_init(None),
                BuiltinFun.to_string(f),
              ),
            ),
          );
        }
      )
    ),
    test_case("env_init binds exactly the names ctx_init types", `Quick, () =>
      check(
        list(string),
        "names",
        Builtins.ctx_init(None)
        |> Ctx.get_var_entries
        |> List.map(~f=(e: Ctx.var_entry) => TyVar.written(e.name))
        |> List.sort(~compare=String.compare),
        Builtins.env_init
        |> Environment.to_list
        |> List.map(~f=fst)
        |> List.sort(~compare=String.compare),
      )
    ),
    /* The converse of the binding test above: env_init holds no builtin
       function but those, each under its own name. */
    test_case(
      "env_init's builtin functions are exactly those in scope",
      `Quick,
      () => {
        let bound =
          List.filter(Environment.to_list(Builtins.env_init), ~f=((_, e)) =>
            Exp.equal_cls(Exp.cls_of_term(Exp.term_of(e)), BuiltinFun)
          );
        check(
          list(string),
          "names",
          List.map(in_scope, ~f=BuiltinFun.to_string)
          |> List.sort(~compare=String.compare),
          List.map(bound, ~f=fst) |> List.sort(~compare=String.compare),
        );
        List.iter(bound, ~f=((name, e)) =>
          check(
            bool,
            name,
            true,
            switch (BuiltinFun.of_string(name)) {
            | Some(f) =>
              DHExp.fast_equal(e, IdTagged.FreshGrammar.Exp.builtin_fun(f))
            | None => false
            },
          )
        );
      },
    ),
  ],
);
