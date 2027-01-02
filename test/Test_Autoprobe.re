/* Auto-probe target selection (AutoProbePerform.toplevel_def_body_id). Input
 * carries a `¦` caret marker; each test checks the probed expression's text
 * ("<none>" if no probe is placed). */
open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let probed_str = (z: Zipper.t): string => {
  let root_segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<none>"
  | Some(id) =>
    let syntax =
      CachedSyntax.mk(
        ~show_implicit_quantifiers=true,
        ~info_map,
        ~dyn_map=Id.Map.empty,
        z,
      );
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes=" ", seg)
    | None => "<id not in term_data: " ++ Id.to_string(id) ++ ">"
    };
  };
};

let auto = (~name, ~input, ~probed) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Indication.(mk(input) |> perform(Zipper.init()));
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
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<no def>"
  | Some(def_id) =>
    switch (ProbePerform.function_sugar_param_anchors(info_map, def_id)) {
    | [] => "<none>"
    | ids =>
      let syntax =
        CachedSyntax.mk(
          ~show_implicit_quantifiers=true,
          ~info_map,
          ~dyn_map=Id.Map.empty,
          z,
        );
      ids
      |> List.map(~f=id =>
           switch (TermData.segment(id, syntax.term_data)) {
           | Some(seg) => Printer.of_segment(~holes=" ", seg)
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
      let z = Test_Indication.(mk(input) |> perform(Zipper.init()));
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
    ~name="a module member probes its definition",
    ~input="module M = { let f(x) = ¦x + 1 } in M.f(2)",
    ~probed="x + 1",
  ),
  auto(
    ~name="the continuation probes the call",
    ~input="module M = { let f(x) = x + 1 } in ¦M.f(2)",
    ~probed="M.f(2)",
  ),
  auto(
    ~name="a type member has no probe",
    ~input="{ type T = ¦Int; let x = 1 }",
    ~probed="<none>",
  ),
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

/* Putting a definition before a let preserves the caret probe in its RHS. */
let continuation_probe = ((family, header)) =>
  auto(
    ~name=Form.show_family(family) ++ " preserves the continuation probe",
    ~input=header ++ "let x = ¦5 in x + 1",
    ~probed="5",
  );

let definition_form_tests =
  List.map(Test_DefForm.def_families, ~f=continuation_probe)
  @ [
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
    ~name="only value parameters of a mixed header have probe anchors",
    ~input="let f(x : Int)@<a>(y : a) = ¦x in f(1)@<Bool>(true)",
    ~param="x : Int | y : a",
  ),
  param(
    ~name="a module header anchors a module parameter in its definition",
    ~input="module F@<a>(X : { let v : a }) = ¦X.v in F@<Int>({ let v = 1 })",
    ~param="X : { let v : a }",
  ),
  param(
    ~name="an inner module header anchors its parameters",
    ~input="{ module F@<a>(X : { let v : a })(x : a) = ¦X.v }",
    ~param="X : { let v : a } | x : a",
  ),
  param(
    ~name="a module function anchors its parameter",
    ~input="module M = { let f(x) = ¦x + 1 } in M.f(2)",
    ~param="x",
  ),
  param(
    ~name="a parenthesized module bound with let anchors its parameter",
    ~input="let m = ({ let f(x) = ¦x + 1 }) in m.f(2)",
    ~param="x",
  ),
  param(
    ~name="a nested module function anchors each argument group",
    ~input="{ module M = { let f(x: Int)(y: Int): Int = ¦x + y } }",
    ~param="x: Int | y: Int",
  ),
  param(
    ~name="a call in the continuation of a module has no parameter anchor",
    ~input="module M = { let f(x) = x + 1 } in ¦M.f(2)",
    ~param="<none>",
  ),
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

let head_program = (program: string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let MakeTerm.{ term, _ } = MakeTerm.go(Zipper.unselect_and_zip(zipper));
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax =
    CachedSyntax.mk(
      ~show_implicit_quantifiers=true,
      ~info_map,
      ~dyn_map=Id.Map.empty,
      zipper,
    );
  let render = id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes=" ", seg)
    | None => "<not-in-syntax>"
    };
  let find = (pred: Exp.t => bool): Id.t =>
    switch (
      Id.Map.fold(info_map, ~init=None, ~f=(~key as id, ~data as info, acc) =>
        switch (acc, info) {
        | (None, Info.InfoExp({ user_term, _ })) when pred(user_term) =>
          Some(id)
        | _ => acc
        }
      )
    ) {
    | Some(id) => id
    | None => fail("no matching term in: " ++ program)
    };
  (info_map, render, find);
};

/* Resolve through the same static lookup that stepping uses. */
let step_into_resolution = (~fn: string, program: string): (string, string) => {
  let (info_map, render, find) = head_program(program);
  let ap_id =
    find(e =>
      switch (e.term) {
      | Ap(_, f, _) =>
        switch (Exp.strip_wrappers(f).term) {
        | Var(n) => String.equal(n, fn)
        | _ => false
        }
      | _ => false
      }
    );
  switch (ProbePerform.static_callee(info_map, ap_id)) {
  | None => ("<no body>", "<no body>")
  | Some((body_id, params)) =>
    let param =
      switch (params) {
      | [] => "<none>"
      | ps => ps |> List.map(~f=render) |> String.concat(~sep=" | ")
      };
    (render(body_id), param);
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
    ~name="a module call resolves the definition through a short header",
    ~fn="f",
    ~program="module f(x: Int) = x + 1 in f(2)",
    ~body="x + 1",
    ~param="x: Int",
  ),
  step_into(
    ~name="a call in a module resolves the definition and parameter",
    ~fn="f",
    ~program="{ let f(x) = x + 1; let y = f(2) }",
    ~body="x + 1",
    ~param="x",
  ),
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

/* Collect evaluator samples for all probed expressions and keep the syntax
   and statics needed to step through the same frames. */
let evaluated_probes = (program: string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let syntax = CachedSyntax.init(zipper);
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(zipper, ~root=Exp);
  let (info_map, elaborated) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let targets =
    Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
      switch (info) {
      | InfoExp(_) =>
        Some(
          Sample.{
            full: false,
            refs: Statics.Map.refs_in(info_map, id),
          },
        )
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoLabel(_)
      | InfoHyp(_)
      | InfoMPat(_)
      | InfoDrv(_)
      | Secondary(_) => None
      }
    );
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  (zipper, syntax, info_map, EvaluatorState.get_probes(state));
};

let evaluated_calls = program => {
  let (zipper, syntax, info_map, probes) = evaluated_probes(program);
  let stacks =
    Id.Map.fold(probes, ~init=[], ~f=(~key as _, ~data as samples, stacks) =>
      List.map(samples, ~f=(sample: Sample.t) => sample.call_stack) @ stacks
    );
  (zipper, syntax, info_map, stacks);
};

let called_definitions = program => {
  let (_, syntax, _, stacks) = evaluated_calls(program);
  let ids =
    List.concat_map(
      stacks,
      ~f=List.filter_map(~f=(frame: CallStack.frame) => frame.fn_def_id),
    );
  List.map(ids, ~f=id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes="?", seg)
    | None => "nowhere"
    }
  )
  |> List.dedup_and_sort(~compare=String.compare);
};

let called_definition = (~name, ~program, ~definitions) =>
  test_case(name, `Quick, () =>
    check(list(string), program, definitions, called_definitions(program))
  );

let called_definition_tests = [
  called_definition(
    ~name="a value that is quantified implicitly",
    ~program="let xs : [a] = [] in xs@<Int>",
    ~definitions=["[]"],
  ),
  called_definition(
    ~name="a function that is quantified implicitly",
    ~program="let id : a -> a = fun x -> x in id@<Int>(1)",
    ~definitions=["fun x -> x"],
  ),
  called_definition(
    ~name="a recursive function that is quantified implicitly",
    ~program=
      "let last : [a] -> Int = fun x -> case x | [] => 0 | h :: t => last@<a>(t) end in last@<Int>([1])",
    ~definitions=["fun x -> case x | [] => 0 | h :: t => last@<a>(t) end"],
  ),
  called_definition(
    ~name="a written typfun and what is in it",
    ~program="let id = typfun a -> fun (x : a) -> x in id@<Int>(1)",
    ~definitions=["fun (x : a) -> x", "typfun a -> fun (x : a) -> x"],
  ),
];

/* Function-position heads seen through Parens/Projector wrappers: probing the
 * function name of `(f)(2)` probes the call, and step-into resolves the
 * callee statically, as for a bare `f(2)`. */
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

/* Stepping with a real frame reaches the parameter of the called function. */
let step_through_alias = (definition, head) => {
  let program = definition ++ " in let g = f in " ++ head ++ "(1)";
  test_case(
    program,
    `Quick,
    () => {
      let (z, syntax, info_map, stacks) = evaluated_calls(program);
      let (frame, rest) =
        List.find_map_exn(
          stacks,
          ~f=
            fun
            | [{ fn_def_id: Some(_), _ } as frame, ...rest] =>
              Some((frame, rest))
            | _ => None,
        );
      let statics: CachedStatics.t = {
        ...CachedStatics.empty,
        info_map,
      };
      let info = Option.value_exn(Statics.Map.lookup(frame.id, info_map));
      check(
        bool,
        "the probe can dispatch Step Into for this call",
        true,
        Option.exists(Sample.Focus.cur_var_ap(info), ~f=Id.equal(frame.id)),
      );
      let jumped =
        ProbePerform.go(~syntax, ~statics, StepInto(rest, frame), z);
      let id = Option.value_exn(Indicated.index(jumped));
      switch (Statics.Map.lookup(id, info_map)) {
      | Some(InfoPat({ user_term: { term: Var("x"), _ }, _ })) => ()
      | _ => fail("Step Into missed parameter x")
      };
    },
  );
};

/* Equal names in the two positions have distinct probe targets. */
let call_positions =
  test_case(
    "only the head of (f)(f) probes the call",
    `Quick,
    () => {
      let (info_map, _, find) = head_program("let f(x) = x in (f)(f)");
      let call =
        find(e =>
          switch (e.term) {
          | Ap(_) => true
          | _ => false
          }
        );
      switch (Statics.Map.lookup(call, info_map)) {
      | Some(InfoExp({ user_term: { term: Ap(_, head, arg), _ }, _ })) =>
        let target = (id, expected) =>
          check(
            list(string),
            "target ids",
            [Id.to_string(expected)],
            List.map(
              ProbeTargets.target_subterm_ids(id, info_map),
              ~f=Id.to_string,
            ),
          );
        let arg = Exp.rep_id(Exp.strip_wrappers(arg));
        target(Exp.rep_id(Exp.strip_wrappers(head)), call);
        target(arg, arg);
      | _ => fail("no call")
      };
    },
  );

let wrapped_head_tests = [
  call_positions,
  head_target(
    ~name=
      "probing a wrapped head through a deferred application reaches the call",
    ~fn="f",
    ~program="let f(x, y) = x + y in ((f)(_, 2))(1)",
    ~probed=["((f)(_, 2))(1)"],
  ),
  head_target(
    ~name="a deferred application alone has no completed call to probe",
    ~fn="f",
    ~program="let f(x, y) = x + y in (f)(_, 2)",
    ~probed=["f"],
  ),
  step_through_alias("let f(x) = x", "(g)"),
  step_through_alias("let f = fun x -> x", "^^fold(g)"),
  step_through_alias("let f(x) = x", "g"),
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
  step_into(
    ~fn="f",
    ~param="x: Int",
    ~name="static step-into: bare function position",
    ~program="let f(x: Int): Int = x + 1 in f(2)",
    ~body="x + 1",
  ),
  step_into(
    ~fn="f",
    ~param="x: Int",
    ~name="static step-into: parenthesized function position",
    ~program="let f(x: Int): Int = x + 1 in (f)(2)",
    ~body="x + 1",
  ),
  step_into(
    ~fn="f",
    ~param="x: Int",
    ~name="static step-into: nested-paren function position",
    ~program="let f(x: Int): Int = x + 1 in ((f))(2)",
    ~body="x + 1",
  ),
  step_into(
    ~fn="f",
    ~param="x: Int",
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
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax =
    CachedSyntax.mk(
      ~show_implicit_quantifiers=true,
      ~info_map,
      ~dyn_map=Id.Map.empty,
      zipper,
    );
  switch (AutoProbePerform.program_root_id(syntax)) {
  | None => []
  | Some(root_id) =>
    ProbeTargets.ids_from_term(~syntax, ~info_map, root_id)
    |> List.filter_map(~f=id =>
         switch (TermData.segment(id, syntax.term_data)) {
         | Some(seg) => Some(Printer.of_segment(~holes=" ", seg))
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
    ~name="a function that is quantified implicitly: its body, too",
    ~input="let f = fun (x : a) -> x in\nlet g : a -> a = fun x -> x in\n1",
    ~probed=["x", "x", "1"],
  ),
  all(
    ~name="a function with a written typfun: its body, too",
    ~input="let f = typfun a -> fun (x : a) -> x in\n1",
    ~probed=["x", "1"],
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

/* What the cell samples with probe_all on (CachedStatics.targets) */
let probe_all_settings = probe_all => {
  let base = Web.Settings.Model.init;
  {
    ...base,
    core: {
      ...base.core,
      probe_all,
    },
  };
};

let calculate_cell =
    (
      ~probe_all=true,
      ~is_edited,
      ~statics_mode=Web.StaticsMode.Normal,
      ~tail_probe=false,
      ~queue_worker=None,
      cell,
    ) =>
  Web.CellEditor.Update.calculate(
    ~settings=probe_all_settings(probe_all).core,
    ~tail_probe,
    ~drawers=tail_probe,
    ~is_edited,
    ~statics_mode,
    ~queue_worker,
    ~stitch=Fn.id,
    cell,
  );

let cell_of = (input: string): Web.CellEditor.Model.t =>
  Test_Indication.(mk(input) |> perform(Zipper.init()))
  |> Editor.Model.mk(~root=Exp)
  |> Web.CellEditor.Model.mk;

let targets_of = (cell: Web.CellEditor.Model.t): Sample.targets =>
  cell.editor.statics.targets;

let fresh_targets = (~probe_all, cell: Web.CellEditor.Model.t): Sample.targets =>
  CachedStatics.init(
    ~settings=probe_all_settings(probe_all).core,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    ~root=Exp,
    cell.editor.editor.state.zipper,
  ).
    targets;

let check_targets = (name, expected, actual) =>
  check(
    bool,
    name,
    true,
    Id.Map.equal(Sample.equal_capture_spec, expected, actual),
  );

let perform_cell = (~probe_all=true, a: Action.t, cell) =>
  Web.CellEditor.Update.update(
    ~settings=probe_all_settings(probe_all),
    MainEditor(Perform(a)),
    cell,
  ).
    model;

/* INPUT analyzed, then KEYS typed before the pause that statics waits for */
let typed_and_waiting =
    (
      ~probe_all=true,
      ~tail_probe=false,
      ~queue_worker=None,
      input: string,
      keys: list(string),
    ) => {
  let loaded =
    cell_of(input)
    |> calculate_cell(~probe_all, ~tail_probe, ~is_edited=true);
  let waiting =
    List.fold(keys, ~init=loaded, ~f=(cell, key) =>
      cell
      |> perform_cell(~probe_all, Insert(key))
      |> calculate_cell(
           ~probe_all,
           ~tail_probe,
           ~queue_worker,
           ~is_edited=true,
           ~statics_mode=Defer,
         )
    );
  (loaded, waiting);
};

/* ⌘E on a term typed since statics last ran: statics catches up first, or
   nothing is known of the term and no probe is placed. A caret move still
   waits. */
let probe_on_new_term = (~probe_all, ()) => {
  let (_, waiting) =
    typed_and_waiting(~probe_all, "let x = 1 in x¦", ["+", "3"]);
  let step = (a, cell) =>
    cell
    |> perform_cell(~probe_all, a)
    |> calculate_cell(
         ~probe_all,
         ~is_edited=Action.is_edit(a),
         ~statics_mode=Defer,
       );
  let moved =
    waiting
    |> step(Move(Local(Left, ByChar)))
    |> step(Move(Local(Right, ByChar)));
  check(
    bool,
    "a caret move does not run statics",
    true,
    phys_equal(
      waiting.editor.statics.info_map,
      moved.editor.statics.info_map,
    ),
  );
  let probed = step(Probe(ToggleManual), moved);
  check(
    int,
    "a probe was placed",
    1,
    List.length(probed.editor.editor.state.zipper.refractors.manuals),
  );
};

/* What the context menu shows */
let menu_view = (~inject_menu, cell: Web.CellEditor.Model.t) => {
  let { editor, statics, context_menu, _ }: Web.CodeWithStatics.Model.t =
    cell.editor;
  Web.ContextMenu.view(
    ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
    ~inject_menu,
    ~syntax=editor.syntax,
    ~info_map=statics.info_map,
    ~elaborated=statics.elaborated,
    ~font_metrics=Web.FontMetrics.init,
    ~model=context_menu,
    editor.state.zipper,
  );
};

let menu_text = cell =>
  menu_view(~inject_menu=_ => Virtual_dom.Vdom.Effect.Ignore, cell)
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
  |> Virtual_dom_test_helpers.Node_helpers.inner_text;

let toggle_menu = (~probe_all, cell) =>
  Web.CellEditor.Update.update(
    ~settings=probe_all_settings(probe_all),
    MainEditor(ContextMenu(Toggle)),
    cell,
  ).
    model;

/* The right click toggles the menu. Opened on a term typed since statics
   last ran, it offers what it would after the pause. */
let menu_on_new_term = (~probe_all, ()) => {
  let (_, waiting) =
    typed_and_waiting(~probe_all, "let x = 1 in x¦", ["+", "3"]);
  let toggle = toggle_menu(~probe_all);
  let after_pause =
    waiting
    |> calculate_cell(~probe_all, ~is_edited=false, ~statics_mode=Force)
    |> toggle
    |> menu_text;
  check(
    bool,
    "there is a probe to add",
    true,
    String.is_substring(after_pause, ~substring="Add probe"),
  );
  let opened = toggle(waiting);
  check(string, "the same within it", after_pause, menu_text(opened));
  let closed = toggle(opened);
  check(
    bool,
    "toggled again, closed",
    false,
    Web.CodeWithStatics.Model.context_menu_is_open(closed.editor),
  );
};

let pause_tests = [
  test_case(
    "a probe on a term typed before the pause",
    `Quick,
    probe_on_new_term(~probe_all=false),
  ),
  test_case(
    "the same with probe_all on",
    `Quick,
    probe_on_new_term(~probe_all=true),
  ),
  test_case(
    "the context menu on a term typed before the pause",
    `Quick,
    menu_on_new_term(~probe_all=false),
  ),
  test_case(
    "the same menu with probe_all on",
    `Quick,
    menu_on_new_term(~probe_all=true),
  ),
];

let probe_all_tests = [
  test_case(
    "new code is a target after the pause in typing",
    `Quick,
    () => {
      let (loaded, waiting) =
        typed_and_waiting("let x = 1 in x¦", ["+", "3"]);
      check_targets(
        "the same while statics waits",
        targets_of(loaded),
        targets_of(waiting),
      );
      let refreshed =
        calculate_cell(~is_edited=false, ~statics_mode=Force, waiting);
      check(
        bool,
        "more after the pause",
        true,
        Id.Map.length(targets_of(refreshed))
        > Id.Map.length(targets_of(loaded)),
      );
      check_targets(
        "all of the new program",
        fresh_targets(~probe_all=true, refreshed),
        targets_of(refreshed),
      );
    },
  ),
  test_case(
    "a probe placed before the pause does not wait for it",
    `Quick,
    () => {
      let (_, waiting) = typed_and_waiting("let x = 1¦ in x", ["2"]);
      let probed =
        waiting
        |> perform_cell(Probe(ToggleManual))
        |> calculate_cell(~is_edited=true, ~statics_mode=Defer);
      check(
        int,
        "a probe was placed",
        1,
        Id.Map.length(probed.editor.statics.probe_ids),
      );
      check(
        bool,
        "statics ran for it",
        false,
        phys_equal(
          waiting.editor.statics.info_map,
          probed.editor.statics.info_map,
        ),
      );
    },
  ),
  test_case(
    "switching probe_all changes the targets without an edit",
    `Quick,
    () => {
      let off =
        cell_of("let x = 1 in x + 2¦")
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(int, "none when off", 0, Id.Map.length(targets_of(off)));
      let on = calculate_cell(~is_edited=false, off);
      check_targets(
        "every term when on",
        fresh_targets(~probe_all=true, on),
        targets_of(on),
      );
      let off = calculate_cell(~probe_all=false, ~is_edited=false, on);
      check(int, "none when off again", 0, Id.Map.length(targets_of(off)));
    },
  ),
];

/* CodeWithStatics records the first pass before cleanup can change the
   probe set and legitimately trigger a second statics calculation. */
let after_edit = (z, edit) => {
  let settings = probe_all_settings(true).core;
  let statics =
    CachedStatics.init(
      ~settings,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      z,
    );
  let cell = Web.CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp));
  let cell =
    perform_cell(
      edit,
      {
        ...cell,
        editor: {
          ...cell.editor,
          statics,
        },
      },
    );
  module Metrics = Web.PerfMetrics;
  let saved = Metrics.history^;
  Fun.protect(
    ~finally=
      () => {
        Metrics.sync(~enabled=false);
        Metrics.history := saved;
      },
    () => {
      Metrics.sync(~enabled=true);
      let editor =
        Metrics.time_frame(() =>
          Web.CodeEditable.Update.calculate(
            ~settings,
            ~is_edited=true,
            ~statics_mode=Defer,
            ~stitch=Fn.id,
            ~dynamics=Dynamics.Map.empty,
            ~is_dynamic_term=false,
            cell.editor,
          )
        );
      check(
        option(string),
        "first statics pass",
        Some("Deferred"),
        Option.map(
          List.hd_exn(Metrics.history^).statics_outcome,
          ~f=Metrics.show_statics_outcome,
        ),
      );
      editor.editor.state.zipper;
    },
  );
};

let check_fold_roundtrip = (z: Zipper.t) => {
  let (id, entry) = List.hd_exn(z.refractors.manuals);
  let step = (z, edit) => {
    let z = after_edit(Test_Editing.perform(z, [Select(All)]), edit);
    check(
      bool,
      "same probe",
      true,
      Refractors.RefractorList.equal([(id, entry)], z.refractors.manuals),
    );
    z;
  };
  let folded = step(z, Test_Editing.fold);
  check(bool, "folded", true, Test_Editing.has_fold(folded));
  let unfolded = step(folded, Project(RemoveIndicated));
  check(bool, "unfolded", false, Test_Editing.has_fold(unfolded));
};

/* A comment has a measured position but no term. A saved probe on that
   piece still belongs to the program. */
let measured_probe = () => {
  let z = Test_Editing.parse_zipper("1 + #( comment )# 2¦");
  let comment =
    List.find_exn(
      Zipper.unselect_and_zip(z),
      ~f=
        fun
        | Secondary(w) => Haz3lcore.Secondary.is_comment(w)
        | Tile(_)
        | Grout(_)
        | Projector(_) => false,
    );
  let id = Piece.id(comment);
  let z = Zipper.add_manual(id, Probe, z);
  let syntax = CachedSyntax.init(z);
  check(
    bool,
    "measured",
    true,
    Option.is_some(Measured.find_opt_by_id(id, syntax.measured)),
  );
  check(bool, "no term", false, Id.Map.mem(syntax.term_data, id));
  let z = ProbePerform.remove_colliding_probes(~syntax, z);
  check(bool, "probe still present", true, Zipper.has_manual(z, id));
  check_fold_roundtrip(z);
};

/* The probe inside a fold has no row but still has its original target. */
let folded_probe = () => {
  let z =
    PersistentZipper.parse_text(~source="fold", ~root=Exp, "^^probe(1) + 2")
    |> Option.value_exn;
  check_fold_roundtrip(z);
};

/* Deleting a target removes its probe even while statics waits for a pause. */
let deleted_probes = (name, code, count, select, edit, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let loaded =
        PersistentZipper.parse_text(~source=name, ~root=Exp, code)
        |> Option.value_exn;
      let selected = Test_Editing.perform(loaded, [select]);
      check(
        int,
        "placed before edit",
        count,
        List.length(selected.refractors.manuals),
      );
      let z = after_edit(selected, edit);
      check(
        string,
        "remaining code",
        expected,
        Printer.of_segment(
          ~holes="",
          ~refractors=[],
          Zipper.unselect_and_zip(z),
        ),
      );
      check(int, "remaining probes", 0, List.length(z.refractors.manuals));
    },
  );

/* A pending request can lose just one of its targets before samples arrive. */
let pending_after_cut = line => {
  let z =
    PersistentZipper.parse_text(
      ~source="pending",
      ~root=Exp,
      "let x = ^^probe(1) in\n^^probe(3)",
    )
    |> Option.value_exn;
  let ids = List.map(z.refractors.manuals, ~f=fst);
  check(int, "two pending probes", 2, List.length(ids));
  let selected =
    Test_Editing.perform(ProbePerform.set_pending_probe(ids, z), [line]);
  let z = Test_Editing.perform(selected, [Cut]);
  let z =
    ProbeFocus.editor_effects(
      ~is_edited=true,
      ~syntax=CachedSyntax.init(z),
      ~info_map=Statics.Map.empty,
      ~dynamics=Dynamics.Map.empty,
      z,
    );
  let live = Piece.id(List.last_exn(Zipper.unselect_and_zip(z)));
  check(bool, "surviving probe", true, Zipper.has_manual(z, live));
  check(
    option(list(string)),
    "only the surviving probe is pending",
    Some([Id.show(live)]),
    Option.map(z.refractors.pending_probe_cursor, ~f=List.map(~f=Id.show)),
  );
};

/* Caret autoprobe must not keep a deleted definition id in autoprobe_target
   when statics is deferred after deleting the definition body. */
let caret_autoprobe_deleted_deferred = () => {
  let at = (row, col) => Util.Point.mk(~row, ~col);
  let settings = probe_all_settings(false).core;
  let z =
    Test_Indication.(mk("let x = ¦1 + 2 in\n3") |> perform(Zipper.init()));
  let editor =
    Web.CodeEditable.Model.mk(Editor.Model.mk(z, ~root=Exp))
    |> Web.CodeEditable.Update.calculate(
         ~settings,
         ~autoprobe_mode=AutoProbe.Caret,
         ~is_edited=true,
         ~statics_mode=Normal,
         ~stitch=Fn.id,
         ~dynamics=Dynamics.Map.empty,
         ~is_dynamic_term=false,
       );
  check(
    int,
    "autoprobe target placed",
    1,
    List.length(editor.editor.state.zipper.refractors.autoprobe_target),
  );
  let cell: Web.CellEditor.Model.t = {
    editor,
    result: Web.EvalResult.Model.init,
  };
  let cell =
    cell
    |> perform_cell(
         ~probe_all=false,
         Select(PointToPoint((at(0, 8), at(0, 13)))),
       )
    |> perform_cell(~probe_all=false, Destruct(Local(Left, ByChar)));
  let after =
    Web.CodeEditable.Update.calculate(
      ~settings,
      ~autoprobe_mode=AutoProbe.Caret,
      ~is_edited=true,
      ~statics_mode=Defer,
      ~stitch=Fn.id,
      ~dynamics=Dynamics.Map.empty,
      ~is_dynamic_term=false,
      cell.editor,
    );
  let r = after.editor.state.zipper.refractors;
  let live_ids =
    Segment.IDs.all(Zipper.unselect_and_zip(after.editor.state.zipper));
  let dead =
    List.filter(r.autoprobe_target, ~f=id =>
      !List.mem(live_ids, id, ~equal=Id.equal)
    );
  check(int, "no dead autoprobe_target", 0, List.length(dead));
  check(int, "no multis.ids", 0, Id.Map.length(r.multis.ids));
};

let deletion_tests = {
  let at = (row, col) => Util.Point.mk(~row, ~col);
  let line = Action.Select(PointToPoint((at(0, 0), at(1, 0))));
  let backspace = Action.Destruct(Local(Left, ByChar));
  [
    test_case(
      "caret autoprobe drops deleted target during deferred statics",
      `Quick,
      caret_autoprobe_deleted_deferred,
    ),
    test_case("cut one of two pending targets", `Quick, () =>
      pending_after_cut(line)
    ),
    test_case("a measured piece survives", `Quick, measured_probe),
    test_case("a folded probe survives", `Quick, folded_probe),
    deleted_probes(
      "delete a probed line",
      "let x = ^^probe(1 + 2) in\n3",
      1,
      line,
      backspace,
      "3",
    ),
    deleted_probes(
      "merge probed shards",
      "xlet ^^probe(=)^^probe(in)",
      2,
      Move(Point(at(0, 1), None)),
      backspace,
      "let =in",
    ),
  ];
};

let tests = [
  ("Autoprobe.Deletion", deletion_tests),
  ("Autoprobe.All", all_mode_tests),
  ("Autoprobe.ProbeAll", probe_all_tests),
  ("Autoprobe.Pause", pause_tests),
  ("Autoprobe.BasicLet", basic_let_tests),
  ("Autoprobe.ParamAnchor", param_anchor_tests),
  ("Autoprobe.StepInto", step_into_tests),
  ("Autoprobe.CalledDefinition", called_definition_tests),
  ("Autoprobe.NestedLet", nested_let_tests),
  ("Autoprobe.Seq", seq_tests),
  ("Autoprobe.FunctionSugar", function_sugar_tests),
  ("Autoprobe.BareExpression", bare_expression_tests),
  ("Autoprobe.TyAlias", tyalias_tests),
  ("Autoprobe.DefinitionForms", definition_form_tests),
  ("Autoprobe.WrappedHeads", wrapped_head_tests),
];
