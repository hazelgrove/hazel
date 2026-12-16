/* The names a probe's call display puts beside a call's arguments */
open Alcotest;
open Language;
open Test_Statics_Prelude;

/* get_arg_var_info at the call in [code], an application of f */
let arg_names = (code: string): list(option(string)) => {
  let calls =
    Id.Map.fold(
      statics(parse_exp(code)),
      ~init=[],
      ~f=(~key as id, ~data as info: Info.t, calls) =>
      switch (info) {
      | InfoExp({user_term: {term: Ap(_, {term: Var("f"), _}, _), _}, _})
          when Id.equal(id, Info.id_of(info)) => [
          info,
          ...calls,
        ]
      | _ => calls
      }
    );
  switch (calls) {
  | [call] => Haz3lcore.ProbeProj.get_arg_var_info(call)
  | _ => failf("expected one call of f, found %d", List.length(calls))
  };
};

let tests = (
  "ProbeProj",
  [
    test_case("Positional arguments are named by their variables", `Quick, () =>
      check(
        list(option(string)),
        "names",
        [Some("y"), Some("x")],
        arg_names(
          "let f = fun (a, b) -> a in let x = 1 in let y = 2 in f(y, x)",
        ),
      )
    ),
    /* the argument value has labeled entries in f's order, not as written */
    test_case("Labeled arguments are not named by position", `Quick, () =>
      check(
        list(option(string)),
        "names",
        [None, None],
        arg_names(
          "let f = fun (a=p, b=q) -> p in let x = 1 in let y = 2 in f(b=y, a=x)",
        ),
      )
    ),
  ],
);
