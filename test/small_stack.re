/* A small stack chosen in test/dune. Long programs must not require
   another nested call for every line. */
open Alcotest;
open Haz3lcore;
open Language;
module F = IdTagged.FreshGrammar;
let lines = 3000;
let print = Printer.of_segment(~holes="?", ~refractors=[]);

let read = text =>
  switch (FastParse.parsed_of_text(~root=Exp, text)) {
  | Error(why) => fail("fast parse failed: " ++ why)
  | Ok({ segment, _ }) =>
    check(string, "exact text", text, print(segment));
    segment;
  };

let read_bindings = () => {
  let text = EditorWork.let_chain(lines);
  let seg = read(text);
  check(string, "layout", text, print(PrettySegment.prettify(seg)));
  let term = MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;
  let ast =
    Grammar.map_exp_annotation(_ => false, term)
    |> MenhirParser.Conversion.Exp.of_core;
  let rec depth = (count, e: MenhirParser.AST.exp) =>
    switch (e) {
    | Let(_, _, body) => depth(count + 1, body)
    /* This counts only consecutive Let nodes from the root.
       Any other constructor ends that prefix. */
    | _ => count
    };
  check(int, "every definition", lines, depth(0, ast));
};

let ctx = Builtins.ctx_init(Some(Int));
let check_type = (infos, e, ty, what) => {
  let info: Info.exp =
    Statics.Map.lookup_exp(Exp.rep_id(e), infos) |> Option.value_exn;
  check(Test_Statics_Prelude.testable_typ, what, ty, info.elab_syn_ty);
};

/* #3141. The last x needs both the earlier x and the intervening
   function. Its type must make it all the way back to the first let. */
let mixed = () => {
  let n = 4000;
  let x = i => "x" ++ Int.to_string(i / 3 * 3);
  let f = i => "f" ++ Int.to_string(i);
  let last = F.Exp.var(x(n - 1));
  let rec chain = (i, body) =>
    if (i < 0) {
      body;
    } else {
      let line =
        F.(
          switch (i mod 3) {
          | 0 =>
            let def =
              i == 0
                ? Exp.int(0)
                : Exp.ap(Forward, Exp.var(f(i - 1)), Exp.var(x(i - 1)));
            Exp.let_(Pat.var(x(i)), def, body);
          | 1 =>
            Exp.ty_alias(TPat.var("T" ++ Int.to_string(i)), Typ.int(), body)
          | _ =>
            Exp.let_(
              Pat.ap(Pat.var(f(i)), Pat.var("y")),
              Exp.bin_op(Int(Plus), Exp.var("y"), Exp.int(1)),
              body,
            )
          }
        );
      chain(i - 1, line);
    };
  let e = chain(n - 1, last);
  let (infos, _) = Statics.mk(CoreSettings.on, ctx, e);
  check_type(infos, last, F.Typ.int(), "the innermost variable");
  check_type(infos, e, F.Typ.int(), "the outermost binding");
};

let context = () => {
  let name = TyVar.of_written("T");
  let extend = (ctx, t) => Ctx.extend_alias(ctx, name, Typ.rep_id(t), t);
  let from = extend(Ctx.empty, F.Typ.bool());
  let onto = extend(Ctx.empty, F.Typ.bool());
  let newest = F.Typ.int();
  let extended =
    extend(
      List.fold(List.init(lines, ~f=_ => F.Typ.int()), ~init=from, ~f=extend),
      newest,
    );
  let shadows = ctx =>
    check(
      bool,
      "last declaration wins",
      true,
      Option.exists(
        Ctx.lookup_tvar_id(ctx, name),
        ~f=Id.equal(Typ.rep_id(newest)),
      ),
    );
  shadows(extended);
  let rebased = Ctx.retail(~from, ~onto, extended) |> Option.value_exn;
  shadows(rebased);
  check(
    bool,
    "replaces exactly the old suffix",
    true,
    phys_equal(List.drop(rebased.entries, lines + 1), onto.entries),
  );
};

let members = () => {
  let items = List.init(lines, ~f=i => "let x = " ++ Int.to_string(i));
  let text = "{ " ++ String.concat(~sep="; ", items) ++ " }";
  let seg = read(text);
  let e = MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;
  let st =
    CachedStatics.init_from_term(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      e,
    );
  check(int, "all members check", 0, List.length(st.error_ids));
  switch (st.elaborated.term) {
  | Module(items) => check(int, "member count", lines, List.length(items))
  /* Only a module can expose the member list being checked. */
  | _ => fail("expected a module")
  };
};

let other_forms = () => {
  let name = i => "x" ++ Int.to_string(i);
  let program = ref(F.Exp.bool(false));
  for (i in lines - 1 downto 0) {
    let body = program^;
    program :=
      (
        switch (i mod 7) {
        | 0 =>
          F.Exp.let_(
            F.Pat.ap(F.Pat.var(name(i)), F.Pat.var("x")),
            F.Exp.var("x"),
            body,
          )
        | 1 =>
          F.Exp.ty_alias(
            F.TPat.var("T" ++ Int.to_string(i)),
            F.Typ.int(),
            body,
          )
        | 2 =>
          F.Exp.module_exp(
            F.MPat.var("M" ++ Int.to_string(i)),
            F.Exp.module_([]),
            body,
          )
        | 3 => F.Exp.theorem(F.Hyp.var(name(i)), F.Exp.bool(true), body)
        | 4 => F.Exp.use(F.Typ.int(), body)
        | 5 =>
          F.Exp.filter(
            Filter({
              pat: F.Exp.int(i),
              act: (Step, One),
            }),
            body,
          )
        | _ => F.Exp.seq(F.Exp.test(F.Exp.bool(true)), body)
        }
      );
  };
  program^;
};
let condition = () => {
  let program = other_forms();
  let valid = (what, e) => {
    let st =
      CachedStatics.init_from_term(
        ~settings=CoreSettings.on,
        ~is_dynamic_term=false,
        e,
      );
    check(int, what, 0, List.length(st.error_ids));
  };
  /* The free type names of the condition decide where the implicit type
     abstraction for the annotation belongs. */
  let identity = () => F.Exp.fn(F.Pat.var("x"), F.Exp.var("x"), None, None);
  let p =
    F.Pat.asc(
      F.Pat.var("f"),
      F.Typ.arrow(F.Typ.var("a"), F.Typ.var("a")),
    );
  valid(
    "a program in a condition",
    F.Exp.let_(p, F.Exp.if_(program, identity(), identity()), F.Exp.int(0)),
  );
  let ana = Typ.temp(Prod([Typ.labeled_entry("a", F.Typ.bool())]));
  let (info, _, _) =
    Statics.uexp_to_info_map(
      ~ana,
      ~ctx,
      ~ancestors=[],
      program,
      Id.Map.empty,
    );
  check(
    Test_Statics_Prelude.testable_typ,
    "the one labeled field",
    ana,
    info.elab_syn_ty,
  );
};

/* Each alias is the one before it, and the last one is used. */
let aliases = () => {
  let name = i => "T" ++ Int.to_string(i);
  let text =
    String.concat(
      List.init(4000, ~f=i =>
        Printf.sprintf(
          "type %s = %s in\n",
          name(i),
          i == 0 ? "Int" : name(i - 1),
        )
      ),
    )
    ++ "let y : T3999 = 1 in y + 1";
  let statics = EditorWork.statics(EditorWork.zipper_of(text));
  check(int, "every alias is an Int", 0, List.length(statics.error_ids));
};

let labels = () => {
  let entries = f => String.concat(~sep=", ", List.init(lines, ~f));
  let check_last = (errors, ty) => {
    let text =
      Printf.sprintf(
        "let r : (%s) = (%s) in r.a%d",
        entries(i =>
          Printf.sprintf("a%d=%s", i, i == lines - 1 ? ty : "Int")
        ),
        entries(i => Printf.sprintf("a%d=%d", i, i)),
        lines - 1,
      );
    let statics = EditorWork.statics(EditorWork.zipper_of(text));
    check(
      int,
      "the last entry: " ++ ty,
      errors,
      List.length(statics.error_ids),
    );
  };
  check_last(0, "Int");
  check_last(1, "String");
};

let format = () => {
  let text = String.concat(~sep=";", List.init(lines, ~f=Int.to_string));
  let zipper = EditorWork.zipper_of(text);
  let statics = EditorWork.statics(zipper);
  let syntax = EditorWork.syntax(zipper, statics);
  switch (
    Perform.go(
      ~settings=CoreSettings.on,
      ~statics,
      ~syntax,
      ~root=Exp,
      Format(Pretty),
      {
        zipper,
        col_target: None,
      },
    )
  ) {
  | Ok(z) =>
    check(
      string,
      "the same expressions",
      text,
      print(Zipper.zip(z)) |> String.filter(~f=c => !Char.is_whitespace(c)),
    )
  | Error(_) => fail("the program was not formatted")
  };
};

let display = ExpToSegment.Settings.of_core(~inline=false, CoreSettings.on);
let render = () => {
  let seg =
    ExpToSegment.exp_to_segment(~ctx, ~settings=display, other_forms());
  let text = print(seg);
  check(
    bool,
    "the last expression is printed",
    true,
    String.is_substring(text, ~substring="false"),
  );
  check(
    bool,
    "the first binding is printed",
    true,
    String.is_substring(text, ~substring="x0"),
  );
};
let tests = (
  "Long programs",
  [
    test_case("display the first and last lines", `Slow, render),
    test_case(
      "check a program in a condition and at a labeled type",
      `Slow,
      condition,
    ),
    test_case("check 4000 mixed bindings", `Slow, mixed),
    test_case("replay with the same stack limit", `Quick, () =>
      check(
        string,
        "select this runner",
        "HAZEL_TEST_SHARD= node --stack-size=768 -r ./test/idb_stub.js _build/default/test/small_stack.bc.js test '^Long programs$' 0",
        SuiteShard.rerun_command(
          ~getenv=_ => None,
          ~title="Long programs",
          ~index=0,
        ),
      )
    ),
    test_case("index and rebase a context", `Quick, context),
    test_case("check 4000 aliases, each of the one before", `Slow, aliases),
    test_case("check a tuple of 3000 labels at its type", `Slow, labels),
    test_case("format a semicolon chain", `Slow, format),
    test_case("check all module members", `Slow, members),
    test_case("read and lay out 3000 bindings", `Slow, read_bindings),
    test_case("read a semicolon chain", `Slow, () =>
      ignore(
        read(String.concat(~sep="; ", List.init(lines, ~f=Int.to_string))),
      )
    ),
  ],
);

/* Reuse the bindings and their ids when changing just the last literal. */
let bindings = n =>
  List.init(n, ~f=_ =>
    (IdTagged.IdTag.fresh(), F.Pat.var("x"), F.Exp.int(1))
  );

/* let x = 1 in ... let x = 1 in LAST, and what the evaluator is told of it */
let chain = (bindings, last: Exp.t): (Exp.t, EvalInfo.t) => {
  let statics = ref(Id.Map.empty);
  let noted = (e: Exp.t) => {
    let entry: EvalInfo.entry = {
      program_term: e,
      co_ctx: CoCtx.empty,
      probe_targets: ProbeTargets(SubexpProbeTargets.empty),
    };
    statics := Id.Map.set(statics^, ~key=Exp.rep_id(e), ~data=entry);
    e;
  };
  let program =
    List.fold(bindings, ~init=noted(last), ~f=(body, (ann, pat, rhs)) =>
      noted(F.Exp.let_(~ann, pat, noted(rhs), body))
    );
  (
    program,
    {
      ...EvalInfo.empty,
      statics: statics^,
    },
  );
};

/* What the worker gets: a copy, in which the program shares nothing with the
   cache. */
let sent = (request: 'a): 'a =>
  Marshal.from_string(Marshal.to_string(request, []), 0);

let evaluate = (~prev=IncrEval.empty, (program, eval_info)) => {
  let (prev, program, eval_info) = sent((prev, program, eval_info));
  let (value, state) =
    Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, program);
  (value, state.incr_eval);
};

let count = Id.Map.length;

/* Check multiplicity as well as identity. A reused parent stands for
   every expression under it, even after the worker copies its entries. */
let check_frozen = (label, ids, cache) => {
  let sorted = List.sort(~compare=Id.compare);
  let actual = IncrEval.frozen_ids(cache);
  check(int, label, List.length(ids), List.length(actual));
  check(
    bool,
    label,
    true,
    List.equal(Id.equal, sorted(ids), sorted(actual)),
  );
};

let reuse = (n, ()) => {
  let bindings = bindings(n);
  let last = F.Exp.int(0);
  let (program, info) as request = chain(bindings, last);
  let (value, first) = evaluate(request);
  check(
    bool,
    "evaluates to zero",
    true,
    Equality.syntactic.exp(last, value),
  );
  check(
    int,
    "each expression has an entry",
    2 * n + 1,
    count(first.entries),
  );

  let (value, again) = evaluate(~prev=first, request);
  check(bool, "still zero", true, Equality.syntactic.exp(last, value));
  check(
    bool,
    "the program is reused as a whole",
    true,
    Id.Map.mem(again.reused, Exp.rep_id(program)),
  );
  check(int, "with every entry in it", 2 * n + 1, count(again.entries));
  check_frozen(
    "and all of it shows as reused",
    Id.Map.keys(info.statics),
    again,
  );
  let next = F.Exp.int(~ann=last.annotation, 2);
  let (value, after) = evaluate(~prev=again, chain(bindings, next));
  check(
    bool,
    "only the last digit changed",
    true,
    Equality.syntactic.exp(next, value),
  );
  check(
    bool,
    "old whole program invalid",
    false,
    Id.Map.mem(after.reused, Exp.rep_id(program)),
  );
  check_frozen(
    "keeps exactly the unchanged right hand sides",
    List.map(bindings, ~f=((_, _, rhs)) => Exp.rep_id(rhs)),
    after,
  );
  check(int, "still every entry", 2 * n + 1, count(after.entries));
};

/* Each comparison must reach the final literal without using the stack
   once per definition. The two chains share neither syntax nor ids. */
let compare_last = (~erased, name, wrap) => {
  let chain = last => Fn.apply_n_times(~n=1000, wrap, F.Exp.int(last));
  let original = chain(0);
  let copy = chain(0);
  let changed = chain(1);
  let check_last = (how, same) => {
    check(bool, name ++ how ++ " equal", true, same(original, copy));
    check(bool, name ++ how ++ " changed", false, same(original, changed));
  };
  let remembered = Equality.syntactic_with_annotations_remembering();
  check(
    bool,
    name ++ " remembers a copy",
    true,
    remembered.exp(original, sent(original)),
  );
  check_last(" syntax", Equality.syntactic.exp);
  check_last(" meaning", Equality.semantic.exp);
  let erase =
    Equality.equality({
      ...Equality.semantic_settings,
      ignore_dynamic_errors: true,
      ignore_ascriptions: true,
    });
  check_last(" ignoring wrappers", erase.exp);
  let bare = F.Exp.int(0);
  check(
    bool,
    name ++ " syntax keeps the form",
    false,
    Equality.syntactic.exp(original, bare),
  );
  check(bool, name ++ " on the left", erased, erase.exp(original, bare));
  check(bool, name ++ " on the right", erased, erase.exp(bare, original));
};

/* All forms that bind or sequence what follows, including erased filters. */
let comparisons = {
  let through = (~erased, (name, wrap)) =>
    test_case("compare through 1,000 " ++ name ++ " forms", `Quick, () =>
      compare_last(~erased, name, wrap)
    );
  F.(
    List.map(
      ~f=through(~erased=false),
      [
        ("let", body => Exp.let_(Pat.var("x"), Exp.int(1), body)),
        (
          "theorem",
          body => Exp.theorem(Hyp.var("t"), Exp.bool(true), body),
        ),
        ("type", body => Exp.ty_alias(TPat.var("A"), Typ.int(), body)),
        ("use", body => Exp.use(Typ.int(), body)),
        (
          "module",
          body => Exp.module_exp(MPat.var("M"), Exp.module_([]), body),
        ),
        ("semicolon", body => Exp.seq(Exp.int(1), body)),
      ],
    )
    @ List.map(
        ~f=through(~erased=true),
        [
          (
            "filter",
            body =>
              Exp.filter(
                Filter({
                  pat: Exp.int(3),
                  act: (Eval, All),
                }),
                body,
              ),
          ),
          (
            "residue",
            body => Exp.filter(StepperFilter.residue(0, (Step, One)), body),
          ),
          ("parentheses", body => Exp.parens(body)),
          (
            "fold",
            body =>
              Exp.projector(
                {
                  kind: Fold,
                  model: "",
                },
                body,
              ),
          ),
          ("ascription", body => Exp.asc(body, Typ.int())),
          (
            "dynamic error",
            body => Exp.dynamic_error_hole(body, DivideByZero),
          ),
        ],
      )
  );
};

let stream = () => {
  let last = F.Exp.int(lines);
  let check_last = (name, e) => {
    let stream: IncrEval.outbox(EvaluatorState.t) = {
      ...IncrEval.empty_outbox,
      current:
        Some({
          id: Exp.rep_id(last),
          state: {
            ...EvaluatorState.empty,
            step_count: 17,
          },
        }),
    };
    let state = StreamCollector.collect_stream_state(stream, e);
    check(int, name, 17, state.step_count);
  };
  let (program, _) = chain(bindings(lines), last);
  check_last("through bindings", program);
  let xs = List.init(20000, ~f=F.Exp.int) @ [last];
  check_last("through the list", F.Exp.list_lit(~ty=F.Typ.int(), xs));
};

module H = Virtual_dom_test_helpers.Node_helpers;
let check_true = (what, b) => check(bool, what, true, b);
let view = syntax => {
  let { segment, measured, shape_map, refractor_rows, term_data, _ }: CachedSyntax.t = syntax;
  let nodes =
    Web.Code.view(
      ~measured,
      ~settings=Web.Settings.Model.init,
      ~shape_map,
      ~refractor_rows,
      ~font_metrics=Web.FontMetrics.init,
      ~term_data,
      ~buffer_ids=[],
      segment,
    );
  let last = "x" ++ Int.to_string(lines - 1);
  check(
    int,
    "both the final definition and its use are visible",
    2,
    List.count(Test_DrawingLaw.flatten(nodes), ~f=node =>
      String.equal(H.inner_text(node), last)
    ),
  );
};

let page = () => {
  let text = EditorWork.let_chain(lines);
  let zipper = EditorWork.zipper_of(text);
  let statics = EditorWork.statics(zipper);
  check_true("checking the chain", List.is_empty(statics.error_ids));
  let all_targets =
    CachedStatics.compute_targets(
      ~settings={
        ...CoreSettings.on,
        probe_all: true,
      },
      ~term=statics.term,
      ~info_map=statics.info_map,
      ~probe_ids=Id.Map.empty,
    );
  let rec last = (e: Exp.t) => {
    check_true(
      "probe_all targets every line",
      Id.Map.mem(all_targets, Exp.rep_id(e)),
    );
    switch (e.term) {
    | Let(p, def, body) =>
      check_true(
        "probe_all targets the pattern",
        Id.Map.mem(all_targets, Pat.rep_id(p)),
      );
      check_true(
        "probe_all targets the definition",
        Id.Map.mem(all_targets, Exp.rep_id(def)),
      );
      last(body);
    /* The ancestor count below requires exactly the generated Let
       prefix. Its first non-Let is the final probe target. */
    | _ => Exp.rep_id(e)
    };
  };
  let id = last(statics.term);
  check_true(
    "scope at the end",
    List.length(Statics.Map.ancestors_of(id, statics.info_map)) == lines,
  );
  let syntax = EditorWork.syntax(zipper, statics);
  let (_, point) =
    Option.value_exn(
      TermData.extreme_measures(id, syntax.term_data, syntax.measured),
    );
  check_true("last row", point.row == lines);
  view(syntax);
  let exact: ExpToSegment.Settings.t = {
    ...ExpToSegment.Settings.editable(~inline=true),
    secondary: PreserveExact,
    parenthesization: Structural,
  };
  let same = (what, seg) =>
    check_true(what, String.equal(text, print(seg)));
  same(
    "source",
    ExpToSegment.exp_to_segment(~ctx, ~settings=exact, statics.term),
  );
  same(
    "display",
    ExpToSegment.exp_to_segment(~ctx, ~settings=display, statics.elaborated),
  );
  same("layout", PrettySegment.prettify(syntax.segment));

  let edit = suffix => {
    let z =
      switch (
        Perform.go(
          ~settings=CoreSettings.on,
          ~statics,
          ~syntax,
          ~root=Exp,
          Insert(suffix),
          {
            zipper,
            col_target: None,
          },
        )
      ) {
      | Ok(z) => z
      | Error(_) => fail("insert at end")
      };
    let st = EditorWork.statics(z);
    check(int, "errors after typing", 0, List.length(st.error_ids));
    let syntax = EditorWork.syntax(z, st);
    check(string, "after typing", text ++ suffix, print(syntax.segment));
    view(syntax);
    st;
  };
  ignore(edit("\n"));
  let evaluate = (~prev=IncrEval.empty, st: CachedStatics.t, expected) => {
    let info =
      EvalInfo.of_info_map(
        ~probe_all=false,
        ~targets=st.targets,
        st.info_map,
      );
    let (term, eval_info) = sent((st.elaborated, info));
    let (value, state) =
      Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, term);
    check_true(
      "value of last line",
      Equality.syntactic.exp(value, F.Exp.int(expected)),
    );
    state.incr_eval;
  };
  let prev = evaluate(statics, lines - 1);
  let after = evaluate(~prev, edit("1"), lines);
  check_true(
    "reused unchanged definitions",
    Id.Map.length(after.reused) >= lines,
  );
};

/* Returning the function forces all its saved environments to open.
   The result has one function for each definition, ending in identity. */
let nested_values = () => {
  let n = 200;
  let text =
    List.init(n, ~f=i =>
      Printf.sprintf(
        "let f%d = fun x -> %s in ",
        i + 1,
        i == 0 ? "x" : Printf.sprintf("f%d(x)", i),
      )
    )
    |> String.concat;
  let st =
    EditorWork.statics(
      EditorWork.zipper_of(text ++ "f" ++ Int.to_string(n)),
    );
  check_true("well typed", List.is_empty(st.error_ids));
  let (result, _) =
    Evaluator.evaluate(~env=Builtins.env_init, st.elaborated);
  let rec depth = (i, e: Exp.t) =>
    switch (Exp.strip_value_wrappers(e).term) {
    | Fun(_, body, _, _) =>
      switch (Exp.strip_value_wrappers(body).term) {
      | Ap(_, f, _) => depth(i + 1, f)
      | Var("x") => i + 1
      | _ => fail("expected a call or the innermost variable")
      }
    | _ => fail("expected an expanded function")
    };
  check(int, "expanded functions", n, depth(0, result));
};

let worker = (
  "Long evaluation",
  [
    test_case("collect the last step", `Slow, stream),
    test_case("edit and run the last line", `Slow, page),
    test_case("reuse and edit 1000 lets", `Slow, reuse(1000)),
    test_case("return 200 nested functions", `Slow, nested_values),
  ]
  @ comparisons,
);

/* Each level has its own [finally], as the search for a type's head does. At
   some of these depths the runtime's own test for an overflow overflows. */
let overflow_is_recognized = () => {
  let rec down = (size, n): int =>
    1
    + Exn.protect(
        ~f=() => size == 0 ? down(0, n + 1) : pad(size, n),
        ~finally=ignore,
      )
  and pad = (size, n) => size == 0 ? down(0, n + 1) : 1 + pad(size - 1, n);
  for (size in 0 to 200) {
    switch (down(size, 0)) {
    | _ => fail("expected an overflow")
    | exception exn =>
      check(
        bool,
        Exn.to_string(exn),
        true,
        Util.JsUtil.is_stack_overflow(exn),
      )
    };
  };
  check(
    bool,
    "another exception",
    false,
    Util.JsUtil.is_stack_overflow(Failure("Stack overflow")),
  );
};

/* The head of each member's type is found through the one before it. */
let deep_members = text => {
  let statics =
    text(
      "module M = { type T0 = Int; "
      ++ String.concat(
           ~sep="; ",
           List.init(1500, ~f=i =>
             Printf.sprintf("type T%d = T%d", i + 1, i)
           ),
         )
      ++ " } in let y : M.T1500 = 1 in y",
    );
  check(
    bool,
    "checked, or reported as too deep",
    true,
    CachedStatics.is_too_deep(statics) || List.is_empty(statics.error_ids),
  );
};

let depth = () => {
  let statics = z => {
    let editor = Editor.Model.mk(~root=Exp, z);
    Web.CodeWithStatics.Update.calculate(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~is_edited=true,
      ~stitch=Fn.id,
      ~dynamics=Dynamics.Map.empty,
      Web.CodeWithStatics.Model.mk(editor),
    ).
      statics;
  };
  let body =
    Fn.apply_n_times(
      ~n=1500,
      e => F.Exp.bin_op(Int(Plus), e, F.Exp.int(1)),
      F.Exp.int(0),
    );
  let fn = F.Exp.fn(F.Pat.var("x"), body, None, None);
  switch (
    WorkerServer.evaluate_sync({
      expr: fn,
      eval_info_map: EvalInfo.empty,
      prev: IncrEval.empty,
    })
  ) {
  | Error(NestedTooDeeply(Evaluation)) => ()
  | Error(_)
  | Ok(_) => fail("expected depth failure in the worker")
  };
  let text = String.concat(~sep="+", List.init(500, ~f=_ => "1"));
  let z =
    PersistentZipper.parse_text(~source="depth", ~root=Exp, text)
    |> Option.value_exn;
  check(string, "preserves the program", text, print(Zipper.zip(z)));
  let deep = statics(z);
  let statics = text => statics(EditorWork.zipper_of(text));
  deep_members(statics);
  let calculate = (~queue_worker=None, st, model) =>
    Web.EvalResult.Update.calculate(
      ~settings=CoreSettings.on,
      ~queue_worker,
      ~is_edited=true,
      st,
      model,
    );
  let shown = (model: Web.EvalResult.Model.t) =>
    Util.Calc.get_value(model.result);
  let footer = model => {
    let settings = Web.Settings.Model.init;
    let globals =
      Web.Globals.Model.init(
        ~settings={
          ...settings,
          core: CoreSettings.on,
        },
        (),
      );
    let footer =
      Web.EvalResult.View.footer(
        ~globals={
          ...globals,
          inject_global: _ => Ui_effect.Ignore,
        },
        ~signal=_ => Ui_effect.Ignore,
        ~inject=_ => Ui_effect.Ignore,
        ~selected=None,
        ~locked=false,
        model,
      );
    module H = Virtual_dom_test_helpers.Node_helpers;
    Virtual_dom.Vdom.Node.div(footer) |> H.unsafe_convert_exn;
  };
  let stage = (expected, model) => {
    let node = footer(model);
    check(
      int,
      "no stepper for a missing program",
      0,
      List.length(H.select(node, ~selector=".stepper")),
    );
    check(
      string,
      "the footer reports the stage",
      ProgramResult.depth_message(expected),
      H.select(node, ~selector=".error-msg")
      |> List.map(~f=H.inner_text)
      |> String.concat,
    );
  };
  let failed = calculate(deep, Web.EvalResult.Model.init);
  stage(Checking, failed);
  let value = (expected, model) =>
    switch (shown(model)) {
    | ResultOk({ result, _ }) =>
      check_true(
        "shallow program ran",
        Equality.syntactic.exp(result, F.Exp.int(expected)),
      )
    | ResultPending(_)
    | ResultFail(_) => fail("evaluation did not resume")
    };
  let short = calculate(statics("2"), failed);
  value(2, short);
  let stepping =
    Web.EvalResult.Update.update(
      ~settings=Web.Settings.Model.init,
      ToggleStepper,
      short,
    ).
      model;
  let failed = calculate(deep, stepping);
  stage(Checking, failed);
  let resumed = calculate(statics("6"), failed);
  value(6, resumed);
  let shows_stepper = model =>
    check_true(
      "stepper visible",
      !List.is_empty(H.select(footer(model), ~selector=".stepper")),
    );
  shows_stepper(resumed);
  List.iter([ProgramResult.Timeout, NestedTooDeeply(Evaluation)], ~f=err =>
    shows_stepper({
      ...resumed,
      result: OldValue(ResultFail(err)),
    })
  );
  let request = statics("3");
  let failed =
    calculate(
      ~queue_worker=Some(_ => raise(Stack_overflow)),
      request,
      {
        ...short,
        theorems: {
          ...short.theorems,
          thms: Calculated([Id.mk()]),
        },
      },
    );
  stage(Evaluation, failed);
  check_true(
    "no theorem of the program before",
    List.is_empty(Util.Calc.get_saved([], failed.theorems.thms)),
  );
  stage(
    Evaluation,
    calculate(
      ~queue_worker=Some(_ => fail("retried the same program")),
      request,
      failed,
    ),
  );
  value(4, calculate(statics("4"), failed));
  let tuple =
    Fn.apply_n_times(
      ~n=1500,
      e => F.Exp.tuple([e, F.Exp.int(1)]),
      F.Exp.int(0),
    );
  let pending = calculate(~queue_worker=Some(_ => 1), request, short);
  let reply =
    Web.EvalResult.Update.update(
      ~settings=Web.Settings.Model.init,
      UpdateResult(
        ResultOk({
          result: tuple,
          state: EvaluatorState.empty,
        }),
      ),
      pending,
    ).
      model;
  let failed = calculate(request, reply);
  stage(Evaluation, failed);
  value(5, calculate(statics("5"), failed));
};
/* The usual programs are short. Put an arbitrary one after more
   definitions than a recursive pass could cross at this limit. */
let under_lets = (n, e) =>
  Fn.apply_n_times(
    ~n,
    body => F.Exp.let_(F.Pat.wild(), F.Exp.int(0), body),
    e,
  );
let in_function = under_lets(640);
let in_program = under_lets(360);
let programs =
  Programs.arb({
    ...Programs.running,
    size: 1,
  });

/* The definition sees the captured value and the body sees the new binder, even after a long prefix. */
let closes_under_lets = e => {
  let close = body => {
    let fn = F.Exp.fn(F.Pat.var("arg"), body, None, None);
    let term = F.Exp.let_(F.Pat.var("captured"), F.Exp.int(7), fn);
    fst(Evaluator.evaluate(~env=Builtins.env_init, term));
  };
  let tail = F.Exp.tuple([F.Exp.var("captured"), F.Exp.var("arg"), e]);
  let shadow = def => F.Exp.let_(F.Pat.var("captured"), def, tail);
  let expected =
    switch (close(shadow(F.Exp.int(7))).term) {
    | Fun(p, body, ty, name) => F.Exp.fn(p, in_function(body), ty, name)
    /* Only a returned Fun has the parameter and body needed to
       build the expected closure. */
    | _ => fail("expected a returned function")
    };
  Equality.syntactic.exp(
    expected,
    close(in_function(shadow(F.Exp.var("captured")))),
  );
};

/* Unused bindings preserve both the type at the end and the type of the program. */
let preserves_type = e => {
  let typ = (m, e) =>
    (Statics.Map.lookup_exp(Exp.rep_id(e), m) |> Option.value_exn).
      elab_syn_ty;
  let checked = e => fst(Statics.mk(CoreSettings.on, ctx, e));
  let expected = typ(checked(e), e);
  let long = in_program(e);
  let m = checked(long);
  let same = Test_Statics_Prelude.typ_equal(expected);
  same(typ(m, e)) && same(typ(m, long));
};
/* Unused lets in a named function preserve the type of its application. */
let preserves_call_type = e => {
  let call = body =>
    F.Exp.let_(
      F.Pat.var("f"),
      F.Exp.fn(F.Pat.asc(F.Pat.var("arg"), F.Typ.int()), body, None, None),
      F.Exp.ap(Forward, F.Exp.var("f"), F.Exp.int(4)),
    );
  let typ = body => {
    let program = call(body);
    let (infos, _) = Statics.mk(CoreSettings.on, ctx, program);
    (Statics.Map.lookup_exp(Exp.rep_id(program), infos) |> Option.value_exn).
      elab_syn_ty;
  };
  Test_Statics_Prelude.typ_equal(typ(e), typ(in_function(e)));
};

let laws = (
  "Long scope",
  QuickAndSlow.law(
    ~count=10,
    ~parts=1,
    "unused lets inside a named function preserve the call type",
    programs,
    preserves_call_type,
  )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=10,
      ~parts=1,
      "a shadowing definition sees the captured value under unused lets",
      programs,
      closes_under_lets,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=10,
      ~parts=1,
      "unused lets preserve the inner and outer types",
      programs,
      preserves_type,
    ),
);
/* Only a real orphan rule asks completion to inspect the whole
   skeleton. Cut case and end off a match after the bindings. */
let orphan = () => {
  let prefix = String.concat(List.init(5000, ~f=_ => "let x = 1 in "));
  let defs = read(prefix ++ "1") |> List.drop_last_exn;
  let rule = Test_CanonicalCompletion.orphan_rules_seg("case 1 | A => 2 end");
  let result =
    CanonicalCompletion.complete_segment_deep(~sort=Exp, defs @ rule);
  let text = Test_CanonicalCompletion.print_seg(result.completed_seg);
  check(
    string,
    "all definitions and the rule wrapped once",
    "case" ++ prefix ++ " 1 | A => 2end ",
    text,
  );
};
let () =
  SuiteRunner.run(
    SuiteRunner.prepare([
      tests,
      worker,
      laws,
      ("Orphan", [test_case("a case after bindings", `Slow, orphan)]),
      (
        "Depth",
        [
          test_case("recover after checking and evaluation", `Slow, depth),
          test_case(
            "an overflow is recognized wherever it happens",
            `Quick,
            overflow_is_recognized,
          ),
        ],
      ),
      Test_LongSegments.tests,
      ("Long prints", [Test_ExpToSegment.strip_long]),
    ]),
  );
