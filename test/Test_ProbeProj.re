open Alcotest;
open Haz3lcore;

/* A probe on a call names the function it calls and labels the arguments
   by the variables passed. Parens and projectors around the function or an
   argument do not change what is called, and a module member is called by
   its qualified name. */

let parse = (s: string): Language.Exp.t =>
  switch (Parser.to_term(s, ~root=Language.Sort.Exp)) {
  | Some(e) => e
  | None => fail("failed to parse " ++ s)
  };

/* Statics for the first call in `e` (pre-order). */
let first_call_info = (e: Language.Exp.t): Language.Statics.Info.t => {
  module M = {
    exception Found(Language.Exp.t);
  };
  let ap =
    switch (
      Language.Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (e.term) {
            | Ap(_) => raise(M.Found(e))
            | _ => continue(e)
            },
        e,
      )
    ) {
    | exception (M.Found(ap)) => ap
    | _ => fail("no call found")
    };
  let (info_map, _) =
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Int)),
      e,
    );
  switch (Id.Map.find_opt(Language.Exp.rep_id(ap), info_map)) {
  | Some(info) => info
  | None => fail("no statics for the call")
  };
};

let info_of_text = (s: string) => first_call_info(parse(s));

/* Wraps every reference to variable `name` in a fold projector. */
let fold_var = (name: string, e: Language.Exp.t): Language.Exp.t => {
  let (module F) = ProjectorInit.to_module(Fold);
  Language.Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Var(x) when String.equal(x, name) =>
          let model =
            switch (F.init(Exp(e))) {
            | Some(m) => m
            | None => fail("fold should init on a variable")
            };
          {
            ...e,
            term:
              Projector(
                {
                  kind: Fold,
                  model,
                },
                e,
              ),
          };
        | _ => continue(e)
        },
    e,
  );
};

let fn_name = info => ProbeProj.get_fn_name_from_statics(info);

let var = Language.IdTagged.FreshGrammar.Exp.var;
let dot = Language.IdTagged.FreshGrammar.Exp.dot;

let fn_name_tests = [
  test_case("bare variable", `Quick, () =>
    check(
      option(string),
      "f",
      Some("f"),
      fn_name(info_of_text("let f = fun x -> x in f(1)")),
    )
  ),
  test_case("parenthesized variable", `Quick, () =>
    check(
      option(string),
      "(f)",
      Some("f"),
      fn_name(info_of_text("let f = fun x -> x in (f)(1)")),
    )
  ),
  test_case("projected variable", `Quick, () =>
    check(
      option(string),
      "folded f",
      Some("f"),
      fn_name(
        first_call_info(fold_var("f", parse("let f = fun x -> x in f(1)"))),
      ),
    )
  ),
  test_case("module member", `Quick, () =>
    check(
      option(string),
      "M.f",
      Some("M.f"),
      fn_name(
        info_of_text("module M = {\n  let f = fun x -> x\n} in\nM.f(1)"),
      ),
    )
  ),
  test_case("lambda", `Quick, () =>
    check(
      option(string),
      "lambda",
      Some({js|λ|js}),
      fn_name(info_of_text("(fun x -> x)(1)")),
    )
  ),
  test_case("type application", `Quick, () =>
    check(
      option(string),
      "f@<Int>",
      Some("f"),
      fn_name(
        info_of_text("let f = typfun a -> fun (x : a) -> x in f@<Int>(1)"),
      ),
    )
  ),
  test_case("module member, parenthesized field", `Quick, () =>
    check(
      option(string),
      "M.(f)",
      Some("M.f"),
      ProbeProj.name_of_head(
        dot(
          var("M"),
          Language.IdTagged.FreshGrammar.Exp.parens(
            Language.IdTagged.FreshGrammar.Exp.label("f"),
          ),
        ),
      ),
    )
  ),
  /* The field of a `Dot` names nothing unless it is a label. */
  test_case("dot with a non-label field", `Quick, () =>
    check(
      option(string),
      "M.?",
      None,
      ProbeProj.name_of_head(
        dot(var("M"), Language.IdTagged.FreshGrammar.Exp.empty_hole()),
      ),
    )
  ),
];

let arg_var_tests = [
  test_case("parenthesized tuple argument", `Quick, () =>
    check(
      list(option(string)),
      "f((y, z))",
      [Some("y"), Some("z")],
      ProbeProj.get_arg_var_info(
        info_of_text(
          "let f = fun (a, b) -> a in let y = 1 in let z = 2 in f((y, z))",
        ),
      ),
    )
  ),
  test_case("projected argument", `Quick, () =>
    check(
      list(option(string)),
      "folded y",
      [Some("y")],
      ProbeProj.get_arg_var_info(
        first_call_info(
          fold_var("y", parse("let f = fun x -> x in let y = 1 in f(y)")),
        ),
      ),
    )
  ),
  test_case("projected tuple element", `Quick, () =>
    check(
      list(option(string)),
      "folded y among args",
      [Some("y"), None],
      ProbeProj.get_arg_var_info(
        first_call_info(
          fold_var(
            "y",
            parse("let f = fun (a, b) -> a in let y = 1 in f(y, 2)"),
          ),
        ),
      ),
    )
  ),
];

/* Pin and Step-into are offered on a call whose function position is a
   variable, also under Parens or a projector; never on a lambda. */
let sample_without_frame: Language.Sample.t = {
  id: 0,
  syntax_id: Language.Id.invalid,
  value: Language.IdTagged.FreshGrammar.Exp.empty_hole(),
  env: Language.Sample.Env.empty,
  call_stack: [],
  args: None,
  frame: None,
  time: 0.0,
  seq: 0,
  origin: Probe,
  step_start: 0,
  step_end: 0,
};

let var_ap = info => Option.is_some(Language.Sample.Focus.cur_var_ap(info));
let step_into = info => ProbeProj.can_step_into(info, sample_without_frame);

let step_into_tests = [
  test_case(
    "bare variable",
    `Quick,
    () => {
      let info = info_of_text("let f = fun x -> x in f(1)");
      check(bool, "pin", true, var_ap(info));
      check(bool, "step into", true, step_into(info));
    },
  ),
  test_case(
    "parenthesized variable",
    `Quick,
    () => {
      let info = info_of_text("let f = fun x -> x in (f)(1)");
      check(bool, "pin", true, var_ap(info));
      check(bool, "step into", true, step_into(info));
    },
  ),
  test_case(
    "projected variable",
    `Quick,
    () => {
      let info =
        first_call_info(fold_var("f", parse("let f = fun x -> x in f(1)")));
      check(bool, "pin", true, var_ap(info));
      check(bool, "step into", true, step_into(info));
    },
  ),
  test_case(
    "parenthesized builtin",
    `Quick,
    () => {
      let info = info_of_text("(string_length)(\"a\")");
      check(bool, "pin", true, var_ap(info));
      check(bool, "no step into a builtin", false, step_into(info));
    },
  ),
  test_case(
    "lambda",
    `Quick,
    () => {
      let info = info_of_text("(fun x -> x)(1)");
      check(bool, "no pin", false, var_ap(info));
      check(bool, "no step into", false, step_into(info));
    },
  ),
];

let tests = [
  ("ProbeProj: call name", fn_name_tests),
  ("ProbeProj: argument names", arg_var_tests),
  ("ProbeProj: pin and step into", step_into_tests),
];
