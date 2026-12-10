/* Auto-probe target selection (AutoProbePerform.toplevel_def_body_id). Input
 * carries a `¦` caret marker; each test checks the probed expression's text
 * ("<none>" if no probe is placed). */
open Alcotest;
open Haz3lcore;
open Language;
open Action;
open Poly;

let caret_char = "¦";

let string_to_ltr_actions = (s: string): list(Action.t) =>
  s |> Token.to_list |> List.map(~f=c => Action.Insert(c));

let mv_l = (n: int): list(Action.t) =>
  List.init(n, ~f=_ => Action.Move(Local(Left, ByChar)));

let perform = (zip: Zipper.t, actions: list(Action.t)): Zipper.t => {
  let perform = (a: Action.t, z: Zipper.t) =>
    Perform.go(
      ~settings=Language.CoreSettings.off,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root=Exp,
      a,
      {
        zipper: z,
        col_target: None,
      },
    );
  List.fold_left(
    ~f=
      (z: Zipper.t, a: Action.t) =>
        switch (perform(a, z)) {
        | Ok(z) => z
        | Error(err) =>
          Alcotest.fail("Failed on action: " ++ Action.Failure.show(err))
        },
    ~init=zip,
    actions,
  );
};

let mk = (init: string): list(Action.t) => {
  let rec split =
          (before: list(string), rest: list(string))
          : (list(string), list(string)) =>
    switch (rest) {
    | [] => Alcotest.fail("No caret in: " ++ init)
    | [hd, ...tl] =>
      String.equal(hd, caret_char)
        ? (List.rev(before), tl) : split([hd, ...before], tl)
    };
  let (before, after) = split([], Token.to_list(init));
  let s = Token.of_list(before @ after);
  string_to_ltr_actions(s) @ mv_l(List.length(after));
};

let probed_str = (z: Zipper.t): string => {
  let root_segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{term, _} = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<none>"
  | Some(id) =>
    let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, z);
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) =>
      Printer.of_segment(~holes=" ", ~indent="", ~is_single_line=false, seg)
    | None => "<id not in term_data: " ++ Id.to_string(id) ++ ">"
    };
  };
};

let auto = (~name, ~input, ~probed) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = mk(input) |> perform(Zipper.init());
      check(
        testable(Fmt.string, String.equal),
        probed,
        probed,
        probed_str(z),
      );
    },
  );

let param_anchor_str = (z: Zipper.t): string => {
  let root_segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{term, _} = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<no def>"
  | Some(def_id) =>
    switch (ProbePerform.function_sugar_param_anchors(info_map, def_id)) {
    | [] => "<none>"
    | ids =>
      let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, z);
      ids
      |> List.map(~f=id =>
           switch (TermData.segment(id, syntax.term_data)) {
           | Some(seg) =>
             Printer.of_segment(
               ~holes=" ",
               ~indent="",
               ~is_single_line=false,
               seg,
             )
           | None => "<id not in term_data>"
           }
         )
      |> String.concat(~sep=" | ");
    }
  };
};

let param = (~name, ~input, ~param) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = mk(input) |> perform(Zipper.init());
      check(
        testable(Fmt.string, String.equal),
        param,
        param,
        param_anchor_str(z),
      );
    },
  );

let basic_let_tests = [
  auto(
    ~name="cursor in let body (single line) probes body",
    ~input="let x = 5 in ¦x + 1",
    ~probed="x + 1",
  ),
  auto(
    ~name="cursor in def probes def",
    ~input="let x = ¦5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor on pat probes def",
    ~input="let ¦x = 5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor on `in` keyword probes def",
    ~input="let x = 5 ¦in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor after `in ` then space then body probes body",
    ~input="let x = 5 in ¦ x + 1",
    ~probed="x + 1",
  ),
];

let nested_let_tests = [
  auto(
    ~name="cursor in innermost body of nested let probes that body",
    ~input="let x = 5 in let y = 2 in ¦x + y",
    ~probed="x + y",
  ),
  auto(
    ~name="cursor in middle let's def probes that def",
    ~input="let x = 5 in let y = ¦2 in x + y",
    ~probed="2",
  ),
  auto(
    ~name="cursor on `let` of second let probes second let's def",
    ~input="let x = 5 in ¦let y = 2 in x + y",
    ~probed="2",
  ),
];

let seq_tests = [
  auto(
    ~name="cursor in e1 of seq probes e1",
    ~input="¦foo(); bar()",
    ~probed="foo()",
  ),
  auto(
    ~name="cursor on `;` probes e1",
    ~input="foo()¦; bar()",
    ~probed="foo()",
  ),
  auto(
    ~name="cursor in e2 of seq probes e2",
    ~input="foo(); ¦bar()",
    ~probed="bar()",
  ),
];

let bare_expression_tests = [
  auto(
    ~name="cursor on bare expression probes it",
    ~input="¦1 + 2",
    ~probed="1 + 2",
  ),
];

/* fn-def sugar reuses the surface Let's id, duplicating it in the ancestor
 * chain — used to mis-target the fn body. Guards the dedup_adjacent workaround
 * in AutoProbePerform.toplevel_def_body_id. */
let function_sugar_tests = [
  auto(
    ~name="sugar: cursor in let body probes let body (not the function body)",
    ~input="let f(x: Int): Int = x + 1 in ¦f(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar: cursor in function body probes function body",
    ~input="let f(x: Int): Int = ¦x + 1 in f(5)",
    ~probed="x + 1",
  ),
  auto(
    ~name="sugar inside let-body call probes let body",
    ~input="let f(x: Int): Int = x + 1 in f¦(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar no return type: cursor in let body probes let body",
    ~input="let f(x: Int) = x + 1 in ¦f(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar no return type: cursor in function body probes function body",
    ~input="let f(x: Int) = ¦x + 1 in f(5)",
    ~probed="x + 1",
  ),
];

let tyalias_tests = [
  auto(
    ~name="cursor in tyalias body probes body (transparent)",
    ~input="type T = Int in ¦x + 1",
    ~probed="x + 1",
  ),
  auto(
    ~name="cursor in tyalias type does not probe",
    ~input="type T = ¦Int in x + 1",
    ~probed="<none>",
  ),
];

/* Every definition form (DefForm) is transparent to the Caret-mode walk, not
 * just let and type: a program led by `use`, `theorem`, `module` or a stepper
 * filter used to anchor on the whole program (Caret acted like All). */
let definition_form_tests = [
  auto(
    ~name="use: cursor in later let's def probes that def",
    ~input="use Float in let x = ¦5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="theorem: cursor in later let's def probes that def",
    ~input="theorem t = true in let x = ¦5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="theorem: cursor in body probes body",
    ~input="theorem t = true in ¦x + 1",
    ~probed="x + 1",
  ),
  auto(
    ~name="theorem: cursor on keyword does not probe the whole program",
    ~input="¦theorem t = true in x + 1",
    ~probed="<none>",
  ),
  auto(
    ~name="module: cursor in later let's def probes that def",
    ~input="module M = {let a = 1} in let x = ¦5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="filter: cursor in later let's def probes that def",
    ~input="hide 1 in let x = ¦5 in x + 1",
    ~probed="5",
  ),
  /* A cursor inside a header that is never evaluated probes nothing, as on
     its keyword: it must not fall back to probing the cursor's subterm. */
  auto(
    ~name="theorem: cursor in proposition probes nothing",
    ~input="let x = 1 in theorem t = ¦true in x",
    ~probed="<none>",
  ),
  auto(
    ~name="theorem: cursor in a let inside the proposition probes nothing",
    ~input="theorem t = (let a = ¦true in a) in 1",
    ~probed="<none>",
  ),
  auto(
    ~name="filter: cursor in pattern probes nothing",
    ~input="hide ¦1 in 2",
    ~probed="<none>",
  ),
  auto(
    ~name="use: cursor in type probes nothing",
    ~input="use Fl¦oat in 2",
    ~probed="<none>",
  ),
];

/* fn-def sugar anchors the param pattern separately
 * (function_sugar_param_anchors) so params probe on the header line. */
let param_anchor_tests = [
  param(
    ~name="sugar one-line: param anchor is the param tuple",
    ~input="let f(x: Int, y: Int): Int = ¦x + y in f(1, 2)",
    ~param="x: Int, y: Int",
  ),
  param(
    ~name="sugar no return type: param anchor is the param",
    ~input="let f(x: Int) = ¦x + 1 in f(1)",
    ~param="x: Int",
  ),
  param(
    ~name="curried sugar: one param anchor per argument group",
    ~input="let f(x: Int)(y: Int): Int = ¦x + y in f(1)(2)",
    ~param="x: Int | y: Int",
  ),
  param(
    ~name="sugar: cursor in let body still resolves param anchor",
    ~input="let f(x: Int): Int = x + 1 in ¦f(5)",
    ~param="<none>",
  ),
  param(
    ~name="plain let: no param anchor",
    ~input="let x = ¦5 in x + 1",
    ~param="<none>",
  ),
  param(
    ~name="bare expression: no param anchor",
    ~input="¦1 + 2",
    ~param="<none>",
  ),
];

/* Mirrors step_into_call_stack. Regression: sugar defs resolved to
   "<no body>" because Pat.bindings dropped the function name. */
let step_into_resolution = (~fn: string, program: string): (string, string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let root_segment = Zipper.unselect_and_zip(zipper);
  let MakeTerm.{term, _} = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, zipper);
  let render = id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) =>
      Printer.of_segment(~holes=" ", ~indent="", ~is_single_line=true, seg)
    | None => "<not-in-syntax>"
    };
  let binding_id =
    Id.Map.fold(
      (_id, info, acc) =>
        switch (acc, info) {
        | (Some(_), _) => acc
        | (None, Info.InfoExp({user_term: {term: Ap(_, fexpr, _), _}, _})) =>
          switch (IdTagged.term_of(fexpr)) {
          | Var(n) when n == fn =>
            switch (Statics.Map.lookup(IdTagged.rep_id(fexpr), info_map)) {
            | Some(ci_var) => Info.get_binding_site(ci_var)
            | None => None
            }
          | _ => None
          }
        | _ => acc
        },
      info_map,
      None,
    );
  switch (binding_id) {
  | None => ("<no binding>", "<no binding>")
  | Some(bid) =>
    switch (
      Statics.Map.enclosing_let_of_binding(~statics=info_map, ~binding_id=bid)
    ) {
    | None => ("<no body>", "<no body>")
    | Some(body_id) =>
      let param =
        switch (ProbePerform.function_sugar_param_anchors(info_map, body_id)) {
        | [] => "<none>"
        | ps => ps |> List.map(~f=render) |> String.concat(~sep=" | ")
        };
      (render(body_id), param);
    }
  };
};

let step_into = (~name, ~fn, ~program, ~body, ~param) =>
  test_case(
    name,
    `Quick,
    () => {
      let (b, p) = step_into_resolution(~fn, program);
      check(testable(Fmt.string, String.equal), "body", body, b);
      check(testable(Fmt.string, String.equal), "param", param, p);
    },
  );

let step_into_tests = [
  step_into(
    ~name="sugar: resolves body + params",
    ~fn="f",
    ~program="let f(x: Int, y: Int): Int = x + y in f(1, 2)",
    ~body="x + y",
    ~param="x: Int, y: Int",
  ),
  step_into(
    ~name="sugar no return type: resolves body + param",
    ~fn="f",
    ~program="let f(x: Int) = x + 1 in f(2)",
    ~body="x + 1",
    ~param="x: Int",
  ),
  step_into(
    ~name="curried sugar: resolves body + every param group",
    ~fn="f",
    ~program="let f(x: Int)(y: Int): Int = x + y in f(1)(2)",
    ~body="x + y",
    ~param="x: Int | y: Int",
  ),
  step_into(
    ~name="sugar: call nested under another let still resolves",
    ~fn="f",
    ~program="let f(x: Int): Int = x + 1 in let g = 5 in f(g)",
    ~body="x + 1",
    ~param="x: Int",
  ),
  step_into(
    ~name="fun literal: resolves Fun def body, no sugar param anchor",
    ~fn="f",
    ~program="let f = fun (x: Int, y: Int) -> x + y in f(1, 2)",
    ~body="fun (x: Int, y: Int) -> x + y",
    ~param="<none>",
  ),
];

/* Function-position heads seen through Parens/Projector wrappers: probing the
 * function name of `(f)(2)` probes the call, and step-into resolves the
 * callee statically, as for a bare `f(2)`. */
let head_program = (program: string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let MakeTerm.{term, _} = MakeTerm.go(Zipper.unselect_and_zip(zipper));
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, zipper);
  let render = id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) =>
      Printer.of_segment(~holes=" ", ~indent="", ~is_single_line=true, seg)
    | None => "<not-in-syntax>"
    };
  let find = (pred: Exp.t => bool): Id.t =>
    switch (
      Id.Map.fold(
        (id, info, acc) =>
          switch (acc, info) {
          | (None, Info.InfoExp({user_term, _})) when pred(user_term) =>
            Some(id)
          | _ => acc
          },
        info_map,
        None,
      )
    ) {
    | Some(id) => id
    | None => fail("no matching term in: " ++ program)
    };
  (info_map, render, find);
};

let head_target = (~name, ~fn, ~program, ~probed) =>
  test_case(
    name,
    `Quick,
    () => {
      let (info_map, render, find) = head_program(program);
      let var_id =
        find(e =>
          switch (IdTagged.term_of(e)) {
          | Var(n) => n == fn
          | _ => false
          }
        );
      check(
        list(string),
        "probed",
        probed,
        ProbeTargets.target_subterm_ids(var_id, info_map)
        |> List.map(~f=render),
      );
    },
  );

let static_step_into = (~name, ~program, ~body) =>
  test_case(
    name,
    `Quick,
    () => {
      let (info_map, render, find) = head_program(program);
      let ap_id =
        find(e =>
          switch (IdTagged.term_of(e)) {
          | Ap(_) => true
          | _ => false
          }
        );
      check(
        string,
        "body",
        body,
        switch (ProbePerform.static_callee_body_id(info_map, ap_id)) {
        | Some(id) => render(id)
        | None => "<none>"
        },
      );
    },
  );

let wrapped_head_tests = [
  head_target(
    ~name="probing f in f(2) probes the call",
    ~fn="f",
    ~program="let f(x: Int): Int = x + 1 in f(2)",
    ~probed=["f(2)"],
  ),
  head_target(
    ~name="probing f in (f)(2) probes the call",
    ~fn="f",
    ~program="let f(x: Int): Int = x + 1 in (f)(2)",
    ~probed=["(f)(2)"],
  ),
  head_target(
    ~name="probing f in ((f))(2) probes the call",
    ~fn="f",
    ~program="let f(x: Int): Int = x + 1 in ((f))(2)",
    ~probed=["((f))(2)"],
  ),
  head_target(
    ~name="probing f in ^^fold(f)(2) probes the call",
    ~fn="f",
    ~program="let f(x: Int): Int = x + 1 in ^^fold(f)(2)",
    ~probed=["^^fold(f)(2)"],
  ),
  static_step_into(
    ~name="static step-into: bare function position",
    ~program="let f(x: Int): Int = x + 1 in f(2)",
    ~body="x + 1",
  ),
  static_step_into(
    ~name="static step-into: parenthesized function position",
    ~program="let f(x: Int): Int = x + 1 in (f)(2)",
    ~body="x + 1",
  ),
  static_step_into(
    ~name="static step-into: nested-paren function position",
    ~program="let f(x: Int): Int = x + 1 in ((f))(2)",
    ~body="x + 1",
  ),
  static_step_into(
    ~name="static step-into: projector-wrapped function position",
    ~program="let f(x: Int): Int = x + 1 in ^^fold(f)(2)",
    ~body="x + 1",
  ),
];

/* "All" mode: one root multiprobe expands to a probe per source row across
 * the whole program. Unlike Test_MultiProbe, which narrows via
 * target_subterm_ids (covering only the first definition). */
let all_probed_strs = (program: string): list(string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let root_segment = Zipper.unselect_and_zip(zipper);
  let MakeTerm.{term, _} = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, zipper);
  switch (AutoProbePerform.program_root_id(syntax)) {
  | None => []
  | Some(root_id) =>
    ProbeTargets.ids_from_term(~syntax, ~info_map, root_id)
    |> List.filter_map(~f=id =>
         switch (TermData.segment(id, syntax.term_data)) {
         | Some(seg) =>
           Some(
             Printer.of_segment(
               ~holes=" ",
               ~indent="",
               ~is_single_line=true,
               seg,
             ),
           )
         | None => None
         }
       )
  };
};

let all = (~name, ~input, ~probed: list(string)) =>
  test_case(name, `Quick, () =>
    check(list(string), name, probed, all_probed_strs(input))
  );

let all_mode_tests = [
  all(
    ~name="let-chain: one probe per definition + final body",
    ~input="let x = 1 in\nlet y = x + 2 in\nx + y",
    ~probed=["1", "x + 2", "x + y"],
  ),
  all(
    ~name="sequence: each component, function body not the fun value",
    ~input="let f = fun x -> x + 1 in\nf(1);\nf(2)",
    ~probed=["x + 1", "f(1)", "f(2)"],
  ),
  all(
    ~name="bare expression: single probe on the whole expression",
    ~input="1 + 2",
    ~probed=["1 + 2"],
  ),
  all(
    ~name="multi-line def: header pattern, def value, final body",
    ~input="let n =\n  1 + 2 in\nn",
    ~probed=["n", "1 + 2", "n"],
  ),
];

let tests = [
  ("Autoprobe.All", all_mode_tests),
  ("Autoprobe.BasicLet", basic_let_tests),
  ("Autoprobe.ParamAnchor", param_anchor_tests),
  ("Autoprobe.StepInto", step_into_tests),
  ("Autoprobe.NestedLet", nested_let_tests),
  ("Autoprobe.Seq", seq_tests),
  ("Autoprobe.FunctionSugar", function_sugar_tests),
  ("Autoprobe.BareExpression", bare_expression_tests),
  ("Autoprobe.TyAlias", tyalias_tests),
  ("Autoprobe.DefinitionForms", definition_form_tests),
  ("Autoprobe.WrappedHeads", wrapped_head_tests),
];
