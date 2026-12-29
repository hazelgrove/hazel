/* A page and a worker have different stacks (test/dune). Send the checked
   program and its post-edit version to the worker, including the information
   it gets for its cache. */
open Haz3lcore;
open Language;
module F = IdTagged.FreshGrammar;
module H = Virtual_dom_test_helpers.Node_helpers;

let lines = 3000;
let require = (what, ok) =>
  if (!ok) {
    failwith(what);
  };
let print = Printer.of_segment(~holes="?", ~refractors=[]);
let display = ExpToSegment.Settings.of_core(~inline=false, CoreSettings.on);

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
  require(
    "the last reference is visible",
    List.exists(List.rev(nodes), ~f=node =>
      String.equal(H.inner_text(H.unsafe_convert_exn(node)), last)
    ),
  );
};

/* Long `;` chains, lists, tuples and module bodies must parse on the page's
   stack, and incomplete tiles / orphaned rules at the end of a long chain
   must complete on it too. */
let flat_and_incomplete = () => {
  let check_parse = (what, text) =>
    switch (FastParse.parsed_of_text(~root=Exp, text)) {
    | Error(why) => failwith(what ++ ": fast parser gave up: " ++ why)
    | Ok({ segment, _ }) =>
      require(
        what ++ ": read as written",
        String.equal(text, print(segment)),
      )
    };
  let seq_text =
    String.concat(~sep="; ", List.init(lines + 1, ~f=Int.to_string));
  check_parse("3,000-item semicolon chain", seq_text);
  check_parse("3,000-element list", EditorWork.items("[", "]", lines));
  check_parse("3,000-element tuple", EditorWork.items("(", ")", lines));
  let mod_members =
    String.concat(
      ~sep="; ",
      List.init(lines, ~f=i => "let x = " ++ Int.to_string(i)),
    );
  check_parse(
    "3,000-member module",
    "module M = { " ++ mod_members ++ "; let x = 0 } in M.x",
  );
  /* Incomplete let at the end of a 3,000-line chain exercises
     CanonicalCompletion.rule_chain_spans across the full right-nested skel. */
  let text = EditorWork.let_chain(lines);
  let base_seg =
    switch (FastParse.of_text(~root=Exp, text)) {
    | Some(seg) => seg
    | None => failwith("parse let_chain for completion")
    };
  let (form, sort) = Form.classify_label(Sort.Exp, ["let", "=", "in"]);
  let open_let =
    Piece.Tile(Tile.split_shards(Id.mk(), form, sort, [0]) |> List.hd_exn);
  let completed =
    CanonicalCompletion.complete_segment_deep(
      ~sort=Sort.Exp,
      base_seg @ [open_let],
    );
  require(
    "completed 3,000-line chain with trailing incomplete let",
    !List.is_empty(completed.completed_seg),
  );
};

/* #2611, with an edit at the very end as in #1952. */
let page = () => {
  let text = EditorWork.let_chain(lines);
  let zipper = EditorWork.zipper_of(text);
  let statics = EditorWork.statics(zipper);
  require("checking the chain", List.is_empty(statics.error_ids));
  /* Live probing of every expression on the 984 KiB page stack. */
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
  require(
    "probe_all targets every line",
    Id.Map.length(all_targets) >= lines,
  );
  let rec last = (e: Exp.t) =>
    switch (e.term) {
    | Let(_, _, body) => last(body)
    | _ => Exp.rep_id(e)
    };
  let id = last(statics.term);
  require(
    "scope at the end",
    List.length(Statics.Map.ancestors_of(id, statics.info_map)) == lines,
  );
  let syntax = EditorWork.syntax(zipper, statics);
  let (_, point) =
    Option.value_exn(
      TermData.extreme_measures(id, syntax.term_data, syntax.measured),
    );
  require("last row", point.row == lines);
  view(syntax);
  let exact: ExpToSegment.Settings.t = {
    ...ExpToSegment.Settings.editable(~inline=true),
    secondary: PreserveExact,
    parenthesization: Structural,
  };
  let same = (what, seg) => require(what, String.equal(text, print(seg)));
  same("source", ExpToSegment.exp_to_segment(~settings=exact, statics.term));
  same(
    "display",
    ExpToSegment.exp_to_segment(~settings=display, statics.elaborated),
  );
  same("layout", PrettySegment.prettify(syntax.segment));
  /* Edit in place at the end (`x2999 + 0` -> `x2999 + 01`), preserving
     binding ids so the worker re-evaluates incrementally with ~prev. */
  let edited_digit =
    switch (
      Perform.go(
        ~settings=CoreSettings.on,
        ~statics,
        ~syntax,
        ~root=Exp,
        Insert("1"),
        {
          zipper,
          col_target: None,
        },
      )
    ) {
    | Ok(z) => z
    | Error(_) => failwith("typing 1 after the last line")
    };
  let after_digit = EditorWork.statics(edited_digit);
  require("checking after typing 1", List.is_empty(after_digit.error_ids));
  let syntax_digit = EditorWork.syntax(edited_digit, after_digit);
  require(
    "digit after the program",
    String.equal(print(syntax_digit.segment), text ++ "1"),
  );
  view(syntax_digit);
  let edited =
    switch (
      Perform.go(
        ~settings=CoreSettings.on,
        ~statics,
        ~syntax,
        ~root=Exp,
        Insert("\n"),
        {
          zipper,
          col_target: None,
        },
      )
    ) {
    | Ok(z) => z
    | Error(_) => failwith("Enter after the last line")
    };
  let after = EditorWork.statics(edited);
  require("checking after Enter", List.is_empty(after.error_ids));
  let syntax = EditorWork.syntax(edited, after);
  require(
    "newline after the program",
    String.equal(print(syntax.segment), text ++ "\n"),
  );
  view(syntax);
  let info1 =
    EvalInfo.of_info_map(
      ~probe_all=false,
      ~targets=statics.targets,
      statics.info_map,
    );
  let info2 =
    EvalInfo.of_info_map(
      ~probe_all=false,
      ~targets=after_digit.targets,
      after_digit.info_map,
    );
  Marshal.to_channel(
    Stdlib.stdout,
    (statics.elaborated, info1, after_digit.elaborated, info2),
    [],
  );
};

let worker = () => {
  let (term1, info1, term2, info2) = Marshal.from_channel(Stdlib.stdin);
  let (v1, state1) =
    Evaluator.evaluate(~env=Builtins.env_init, ~eval_info=info1, term1);
  require(
    "the whole chain evaluated",
    Equality.syntactic.exp(v1, F.Exp.int(lines - 1)),
  );
  /* Incremental re-evaluation after editing the last literal on the 500 KiB
     worker stack. */
  let (v2, state2) =
    Evaluator.evaluate(
      ~prev=state1.incr_eval,
      ~env=Builtins.env_init,
      ~eval_info=info2,
      term2,
    );
  require(
    "edited chain re-evaluated incrementally",
    Equality.syntactic.exp(v2, F.Exp.int(lines)),
  );
  require(
    "unchanged bindings were reused",
    Id.Map.length(state2.incr_eval.reused) >= lines,
  );
  /* StreamCollector walking the full 3,000-line chain on the 500 KiB stack. */
  let _ =
    StreamCollector.collect_stream_state(
      {
        completed: IncrEval.empty,
        current: None,
      },
      term1,
    );
  ();
};

/* A single walk must also cope with changes of form along the way. */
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
        | 3 => F.Exp.theorem(F.Pat.var(name(i)), F.Exp.bool(true), body)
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
  let check = (what, e) => {
    let st =
      CachedStatics.init_from_term(
        ~settings=CoreSettings.on,
        ~is_dynamic_term=false,
        e,
      );
    require(what, List.is_empty(st.error_ids));
  };
  /* The free type names of the condition decide where the implicit type
     abstraction for the annotation belongs. */
  let identity = () => F.Exp.fn(F.Pat.var("x"), F.Exp.var("x"), None, None);
  let p =
    F.Pat.asc(
      F.Pat.var("f"),
      F.Typ.arrow(F.Typ.var("a"), F.Typ.var("a")),
    );
  check(
    "a program in a condition",
    F.Exp.let_(
      p,
      F.Exp.if_(program^, identity(), identity()),
      F.Exp.int(0),
    ),
  );
  let segment = ExpToSegment.exp_to_segment(~settings=display, program^);
  require(
    "the last expression is printed",
    String.is_substring(print(segment), ~substring="false"),
  );
  let ana = Typ.temp(Prod([Typ.labeled_entry("a", F.Typ.bool())]));
  let (info, _) =
    Statics.mk(
      ~ana,
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      program^,
    );
  require(
    "checked against a labeled field",
    Id.Map.mem(info, Exp.rep_id(program^)),
  );
  /* Each member contributes a definition. Keep the number of exports
     small so the test measures length independently of tuple width. */
  check(
    "module members",
    F.Exp.module_(
      List.init(lines, ~f=i => F.Mod.mod_let(F.Pat.var("x"), F.Exp.int(i))),
    ),
  );
};

let () =
  switch (Stdlib.Sys.argv[1]) {
  | "page" =>
    other_forms();
    flat_and_incomplete();
    page();
  | "worker" => worker()
  | _ => failwith("expected page or worker")
  };
