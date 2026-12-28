open Alcotest;
open Haz3lcore;
open Language;
open OutlineHarness;

let after_dot = () => {
  let seg = CorpusUtil.seg_of("x.test true end");
  let rows = Outline.build(Outline.create(), seg);
  check(
    string,
    "a test at a missing label",
    "result [test true]",
    show(rows),
  );
  check(bool, "jump", true, check_locations(seg));
};

/* Selecting `= x in y` and typing ( leaves the right-hand shards of
   the let inside a pattern. A fresh text parse doesn't reach this state. */
let stranded = () => {
  let z = Zipper.unzip(CorpusUtil.seg_of("let y = x in y"));
  let before_equals =
    Fn.apply_n_times(
      ~n=7,
      z => Option.value_exn(Move.by_token(Left, z)),
      z,
    );
  let changed =
    List.fold(
      [Action.Select(Resize(Line(Right))), Insert("(")],
      ~init=before_equals,
      ~f=Test_RoundtripFuzz.apply,
    );
  let source = MakeTerm.semantic_source(changed);
  check(bool, "both lets are reachable", true, check_locations(source));
};

/* Completion inserts a hole before the star. It has no position
   in the source. The result row should take us to the star. */
let leading_hole = () => {
  let seg = CorpusUtil.seg_of("type T *");
  check(
    string,
    "a partial expression",
    "type T, result",
    show(Outline.build(Outline.create(), seg)),
  );
  check(bool, "the result has a destination", true, check_locations(seg));
  /* At +let both sides of the + indicate its operands. The caret
     after the + can also be the destination of the let. */
  check(
    bool,
    "a real leading hole",
    true,
    check_locations(CorpusUtil.seg_of("+let y = 2 in y")),
  );
  check(
    bool,
    "tests touching an operator",
    true,
    check_locations(CorpusUtil.seg_of("test true end+test false end")),
  );
};

let locations = (~root) =>
  QuickAndSlow.law(
    ~quick=12,
    ~count=500,
    "one row per parsed definition, member, use and test, in order, with a working jump at "
    ++ Sort.show(root),
    QCheck_Util.arb_program(~root, ()),
    e =>
    check_locations(~root, of_exp(~root, e))
  );

let repeated = () => {
  let rows = of_text("let x = 1 in let x = { let x = 2; let x = 3 } in x");
  let index = EntryPath.update(EntryPath.empty, rows);
  let rec check_level = (above, rows) =>
    List.iter(
      rows,
      ~f=(e: Outline.entry) => {
        let path = above @ [e];
        check(
          bool,
          e.label,
          true,
          List.equal(phys_equal, path, EntryPath.of_piece(index, e.id)),
        );
        check_level(path, e.children);
      },
    );
  check_level([], rows);
};

module Tree = Web.OutlineTree;
module Eval = Web.EvalResult;

let statics = (~root=Sort.Exp, source) =>
  CachedStatics.init(
    ~settings=CoreSettings.on,
    ~root,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    Zipper.unzip(source),
  );

let request = (~syntax, ~paths, ~statics, ~evaluation, old) => {
  let problems =
    ProblemCollection.make(
      ~display_warnings=false,
      [
        {
          label: None,
          sources: [
            {
              statics,
              syntax,
            },
          ],
        },
      ],
    );
  Tree.request(
    ~program=syntax.segment,
    ~paths,
    ~problems,
    ~statics,
    ~evaluation,
    old,
  );
};

let structural = () => {
  let check_source = text => {
    let source = CorpusUtil.seg_of(text);
    let syntax = CachedSyntax.init(~root=Exp, Zipper.unzip(source));
    let rows = Outline.build(Outline.create(), source);
    let paths = EntryPath.update(EntryPath.empty, rows);
    let draw = (statics, old) =>
      request(~syntax, ~paths, ~statics, ~evaluation=Eval.Model.init, old);
    let pending = draw(CachedStatics.empty, Tree.empty);
    let fresh = draw(statics(source), pending);
    List.iter([pending, fresh, draw(CachedStatics.empty, fresh)], ~f=marks =>
      check(
        list(int),
        text,
        [1, 0],
        List.map(rows, ~f=Tree.errors(marks, ~folded=true)),
      )
    );
  };
  check_source("type T *");
  check_source("let x = 2 3 in x");
};

let projector = () => {
  let seg =
    CorpusUtil.seg_of(
      "let a = ^^fold(module M = {let x = missing; let y = 2} in M.y) in a",
    );
  check(
    bool,
    "all rows are reachable at a projector",
    true,
    check_locations(seg),
  );
  let rows = Outline.build(Outline.create(), seg);
  let marks =
    request(
      ~syntax=CachedSyntax.init(~root=Exp, Zipper.unzip(seg)),
      ~paths=EntryPath.update(EntryPath.empty, rows),
      ~statics=statics(seg),
      ~evaluation=Eval.Model.init,
      Tree.empty,
    );
  check(
    list(int),
    "the error lands where the fold is shown",
    [1, 0],
    List.map(rows, ~f=Tree.errors(marks, ~folded=false)),
  );
};

/* Parsing puts the continuation of a let under the let. It isn't part of
   that definition. Subtract it to get each definition's own extent.
   A folded row must hold exactly the errors in that extent. Opening the
   row redistributes its count, whatever other rows are open. */
let extent = (sugar, (e, continuation)) => {
  let ids = ref(Id.Map.empty);
  let visit = (f, e) =>
    Exp.each_tag(
      t =>
        List.iter(
          t.ids,
          ~f=id => {
            f(id);
            Option.iter(Id.Map.find(sugar, id), ~f=def =>
              Exp.each_tag(tag => List.iter(tag.ids, ~f), def)
            );
          },
        ),
      e,
    );
  visit(id => ids := Id.Map.set(ids^, ~key=id, ~data=()), e);
  Option.iter(continuation, ~f=visit(id => ids := Id.Map.remove(ids^, id)));
  ids^;
};
/* A statement is the left operand of a sequence. That boundary
   wins over an enclosing expression with the very same first piece,
   as in (1; 2, bad). For a result keep the outermost expression. */
let error_regions = (term_data, term) => {
  let expressions = ref(Id.Map.empty);
  let remember = (~statement, e: Exp.t) =>
    TermData.segment(Exp.rep_id(e), term_data)
    |> Option.bind(
         ~f=List.find(~f=p => !Segment.skip_secondary_and_grout(p)),
       )
    |> Option.iter(~f=p => {
         let key = Piece.id(p);
         if (statement || !Id.Map.mem(expressions^, key)) {
           expressions := Id.Map.set(expressions^, ~key, ~data=(e, None));
         };
       });
  let at_expression = (e: Exp.t) =>
    switch (e.term) {
    | Seq(first, _) => remember(~statement=true, first)
    | _ => remember(~statement=false, e)
    };
  /* Each generated function or ascription belongs to its written
     binder. Expand once per binding, without traversing its body. */
  let sugar = ref(Id.Map.empty);
  let empty = Exp.temp(EmptyHole);
  let at_binding = p => {
    let (_, def) = SugaredLet.desugar(p, empty);
    if (!phys_equal(def, empty)) {
      sugar := Id.Map.set(sugar^, ~key=Pat.rep_id(p), ~data=def);
    };
  };
  let definitions =
    parsed_items(~term_data, ~at_expression, ~at_binding, term);
  id =>
    Option.first_some(
      Id.Map.find(definitions, id),
      Id.Map.find(expressions^, id),
    )
    |> Option.map(~f=extent(sugar^));
};

let check_errors = (~root, ~expect_error=false, e) => {
  /* All source errors in this program are inside a definition, including
     any in an otherwise unlabelled expression. Include one foreign id. */
  let p = Pat.fresh(Var("root"));
  let source =
    of_exp(
      ~root,
      Sort.equal(root, Mod)
        ? Exp.fresh(Module([Mod.fresh(ModLet(p, e))]))
        : Exp.fresh(Let(p, e, Exp.fresh(Var("root")))),
    );
  let rows = Outline.build(~root, Outline.create(), source);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let checked = statics(~root, source);
  if (expect_error && List.is_empty(checked.error_ids)) {
    failf("no diagnostic in %s", CorpusUtil.text_of(source));
  };
  let syntax = CachedSyntax.init(~root, Zipper.unzip(source));
  let region = error_regions(syntax.term_data, checked.term);
  let regions =
    List.fold(
      flatten(rows), ~init=Id.Map.empty, ~f=(regions, entry: Outline.entry) =>
      switch (region(entry.id)) {
      | Some(ids) => Id.Map.set(regions, ~key=entry.id, ~data=ids)
      | None =>
        switch (entry.kind, TermData.segment(entry.id, syntax.term_data)) {
        | (Statement | Result, Some(seg)) =>
          /* An invalid recovered term need not have an expression.
             Its written payload still has a parser range. */
          let ids =
            List.fold(Segment.IDs.all(seg), ~init=Id.Map.empty, ~f=(set, id) =>
              Id.Map.set(set, ~key=id, ~data=())
            );
          Id.Map.set(regions, ~key=entry.id, ~data=ids);
        | _ =>
          QCheck.Test.fail_reportf(
            "no parsed region for %s of %s in %s",
            entry.label,
            show(rows),
            CorpusUtil.text_of(source),
          )
        }
      }
    );
  let verify = (expected, ids) => {
    let marks =
      request(
        ~syntax,
        ~paths,
        ~statics={
          ...checked,
          error_ids: ids,
        },
        ~evaluation=Eval.Model.init,
        Tree.empty,
      );
    let rec verify_row = (entry: Outline.entry) => {
      let folded = Tree.errors(marks, ~folded=true, entry);
      let open_count =
        List.fold(
          entry.children,
          ~init=Tree.errors(marks, ~folded=false, entry),
          ~f=(n, c) =>
          n + verify_row(c)
        );
      let expected =
        List.count(ids, ~f=Id.Map.mem(Id.Map.find_exn(regions, entry.id)));
      if (expected != folded || folded != open_count) {
        QCheck.Test.fail_reportf(
          "%s in %s: parsed %d, folded %d, open %d",
          entry.label,
          show(rows) ++ " of " ++ CorpusUtil.text_of(source),
          expected,
          folded,
          open_count,
        );
      };
      folded;
    };
    let total = List.fold(rows, ~init=0, ~f=(n, r) => n + verify_row(r));
    if (expected != total) {
      QCheck.Test.fail_reportf(
        "%d errors, counted %d in %s",
        expected,
        total,
        show(rows),
      );
    };
  };
  verify(0, [Id.mk()]);
  List.iter(checked.error_ids, ~f=id => verify(1, [id]));
  verify(List.length(checked.error_ids), checked.error_ids);
  /* Remove the outer in or closing brace. Before the first check the
     unfinished definition should have exactly one syntax error. */
  let prefix =
    if (Sort.equal(root, Mod)) {
      List.drop_last_exn(source) @ fst(Piece.pop_r(List.last_exn(source)));
    } else {
      fst(Piece.pop_r(List.hd_exn(source)));
    };
  let unfinished = Segment.reassemble(prefix);
  let rows = Outline.build(~root, Outline.create(), unfinished);
  let pending =
    request(
      ~syntax=CachedSyntax.init(~root, Zipper.unzip(unfinished)),
      ~paths=EntryPath.update(EntryPath.empty, rows),
      ~statics=CachedStatics.empty,
      ~evaluation=Eval.Model.init,
      Tree.empty,
    );
  let first = List.hd_exn(rows);
  Tree.errors(pending, ~folded=false, first) == 1
  && Tree.errors(pending, ~folded=true, first) == 1
  || QCheck.Test.fail_reportf(
       "missing closer after %s in %s",
       CorpusUtil.text_of(unfinished),
       show(rows),
     );
};
let errors = (~root) =>
  QuickAndSlow.law(
    ~quick=7,
    ~count=240,
    "one count per error at the deepest visible definition at "
    ++ Sort.show(root),
    QCheck_Util.arb_program(~root, ()),
    check_errors(~root),
  );

/* Keep ids deliberately. A worker can answer a previous edition long
   after an edit. Never transfer the answer to an edited row. */
let late = () => {
  let before =
    CorpusUtil.seg_of(
      "module M = { let one = bad; let two = missing } in test true end; test false end; 0",
    );
  let cache = Outline.create();
  let rows = Outline.build(cache, before);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let checked = statics(before);
  let run = (checked, model) =>
    Eval.Update.calculate(
      ~pinned=None,
      ~settings=CoreSettings.on,
      ~queue_worker=None,
      checked,
      model,
    );
  let done_ = run(checked, Eval.Model.init);
  /* Moving into a module reassembles the tiles around the caret. */
  let member = List.nth_exn(flatten(rows), 1);
  let moved =
    Option.value_exn(Move.jump_to_tile(Zipper.unzip(before), member.id));
  let syntax = CachedSyntax.init(~root=Exp, moved);
  let marks =
    request(~syntax, ~paths, ~statics=checked, ~evaluation=done_, Tree.empty);
  let edit = (seg, needle, repl) => {
    let (edited, found) =
      CorpusUtil.edit_token(~at=`First, ~keep_id=true, ~needle, ~repl, seg);
    check(bool, needle, true, found);
    edited;
  };
  /* Restoring from history can give even the unchanged parts fresh
     records with the original ids. */
  let restored = Segment.t_of_sexp(Segment.sexp_of_t(before));
  let after = edit(edit(restored, "bad", "1"), "true", "false");
  let changed = Outline.build(cache, after);
  let syntax = CachedSyntax.init(~root=Exp, Zipper.unzip(after));
  let paths = EntryPath.update(paths, changed);
  let reduced =
    request(~syntax, ~paths, ~statics=checked, ~evaluation=done_, marks);
  let fresh = statics(after);
  let pending =
    Eval.Update.calculate(
      ~pinned=None,
      ~settings=CoreSettings.on,
      ~queue_worker=Some(_ => Web.WorkerClient.new_request_id()),
      fresh,
      done_,
    );
  let waiting =
    request(~syntax, ~paths, ~statics=fresh, ~evaluation=pending, reduced);
  /* The run ends without an answer, so no test has a current result. */
  let failed =
    Eval.Update.calculate(
      ~pinned=None,
      ~settings=CoreSettings.on,
      ~queue_worker=Some(_ => Web.WorkerClient.new_request_id()),
      fresh,
      Eval.Update.update(
        ~settings=Web.Settings.Model.init,
        UpdateResult(ResultFail(Timeout)),
        pending,
      ).
        model,
    );
  let stopped =
    request(~syntax, ~paths, ~statics=fresh, ~evaluation=failed, waiting);
  let current =
    request(
      ~syntax,
      ~paths,
      ~statics=fresh,
      ~evaluation=run(fresh, Eval.Model.init),
      waiting,
    );
  let expect = (name, rows, marks, want, tests) => {
    check(
      list(int),
      name,
      want,
      List.map(flatten(rows), ~f=r => Tree.errors(marks, ~folded=false, r)),
    );
    let results =
      List.filter_map(flatten(rows), ~f=(e: Outline.entry) =>
        Poly.equal(e.kind, Test)
          ? Some(
              Option.map(Tree.test(marks, e.id), ~f=TestStatus.to_string),
            )
          : None
      );
    check(list(option(string)), name, tests, results);
  };
  expect(
    "checked",
    rows,
    marks,
    [0, 1, 1, 0, 0, 0],
    [Some("Pass"), Some("Fail")],
  );
  expect(
    "old check and run",
    changed,
    reduced,
    [0, 0, 1, 0, 0, 0],
    [None, Some("Fail")],
  );
  expect(
    "old run",
    changed,
    waiting,
    [0, 0, 1, 0, 0, 0],
    [None, Some("Fail")],
  );
  expect("failed run", changed, stopped, [0, 0, 1, 0, 0, 0], [None, None]);
  expect(
    "new run",
    changed,
    current,
    [0, 0, 1, 0, 0, 0],
    [Some("Fail"), Some("Fail")],
  );
  /* Turning off checking or evaluation is different from waiting for
     a worker. EvalResult deliberately preserves its previous dynamics. */
  let disabled = (settings, statics) => {
    let evaluation =
      Eval.Update.calculate(
        ~pinned=None,
        ~settings,
        ~queue_worker=None,
        statics,
        done_,
      );
    request(~syntax, ~paths, ~statics, ~evaluation, current);
  };
  let off = {
    ...CoreSettings.on,
    dynamics: false,
  };
  expect(
    "evaluation disabled",
    changed,
    disabled(off, fresh),
    [0, 0, 1, 0, 0, 0],
    [None, None],
  );
  expect(
    "checking disabled",
    changed,
    disabled(
      {
        ...off,
        statics: false,
      },
      CachedStatics.empty,
    ),
    [0, 0, 0, 0, 0, 0],
    [None, None],
  );
};

/* Drive the same request and updates as the worker. Draw whether a
   batch arrives, how far it gets, and whether the run succeeds. Bound
   evaluation even if the edits have made a divergent program. */
let run_worker = (checked, (fail, batch), ~observe) => {
  let job = ref(None);
  let calculate = model =>
    Eval.Update.calculate(
      ~settings=CoreSettings.on,
      ~pinned=None,
      ~queue_worker=
        Some(
          request => {
            job := Some(request);
            Web.WorkerClient.new_request_id();
          },
        ),
      checked,
      model,
    );
  let update = (model, action) =>
    Eval.Update.update(~settings=Web.Settings.Model.init, action, model).model
    |> calculate;
  let pending = calculate(Eval.Model.init);
  let { expr, eval_info_map, prev }: WorkerProgram.prepared =
    WorkerProgram.prepare(Option.value_exn(job^));
  let evaluation =
    Evaluator.start_yielding_evaluation(
      ~prev,
      ~eval_info=eval_info_map,
      ~env=Builtins.env_init,
      expr,
    );
  let rec advance = (model, batch, evaluation) => {
    /* A timeout is possible at every point where an answer is pending.
       Try it even when the generated run goes on to report more. */
    let stopped = update(model, UpdateResult(ResultFail(Timeout)));
    observe(model, stopped);
    switch (batch) {
    | None when fail => stopped
    | _ =>
      let step_budget = Option.value(batch, ~default=500);
      switch (Evaluator.run_yielding_slice(~step_budget, evaluation)) {
      | EvaluationCompleted(_) when fail => stopped
      | EvaluationCompleted((result, state)) =>
        update(
          model,
          UpdateResult(
            ResultOk({
              result,
              state,
            }),
          ),
        )
      | EvaluationYielded(next) =>
        if (Option.is_none(batch)) {
          stopped;
        } else {
          let model = update(model, StartStreamingEval);
          let stream = Evaluator.drain_streaming_outbox(next);
          let model = update(model, MergeStreamingEval(stream));
          advance(model, None, next);
        }
      };
    };
  };
  advance(pending, batch, evaluation);
};

type edition = {
  entries: Outline.t,
  paths: EntryPath.t,
  checked: CachedStatics.t,
  evaluation: Eval.Model.t,
  structural: Tree.t,
  marks: Tree.t,
};

let signs = (~root) => {
  module Fuzz = Test_RoundtripFuzz;
  let programs = Fuzz.programs_with_tests(~root);
  let run = QCheck.(pair(bool, option(int_range(1, 20))));
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "only unchanged entries keep signs until the next answer at "
    ++ Sort.show(root),
    QCheck.(
      pair(
        Fuzz.edits_of(programs),
        pair(run, list_size(Gen.int_range(0, 7), run)),
      )
    ),
    (((start, left, ns), (first, more))) => {
      let runs = Array.of_list([first, ...more]);
      let cache = Outline.create();
      let empty = {
        entries: [],
        paths: EntryPath.empty,
        checked: CachedStatics.empty,
        evaluation: Eval.Model.init,
        structural: Tree.empty,
        marks: Tree.empty,
      };
      let check_edition = (old, run, z) => {
        let source = MakeTerm.semantic_source(z);
        let syntax = CachedSyntax.init(~root, Zipper.unzip(source));
        let rows = Outline.build(~root, cache, source);
        let entries = flatten(rows);
        let paths = EntryPath.update(old.paths, rows);
        let draw = (statics, evaluation, marks) =>
          request(~syntax, ~paths, ~statics, ~evaluation, marks);
        let structural =
          draw(CachedStatics.empty, Eval.Model.init, Tree.empty);
        let stale =
          draw(
            {
              ...old.checked,
              requested: CachedStatics.fresh_revision(),
            },
            old.evaluation,
            old.marks,
          );
        let fail = (phase, name) =>
          QCheck.Test.fail_reportf(
            "%s at %s in %s",
            phase,
            name,
            CorpusUtil.text_of(source),
          );
        let count = marks => Tree.errors(marks, ~folded=false);
        /* Look for the entry itself anywhere in the old tree. A stable
           id, name or position alone is insufficient. Structural errors
           come directly from the new editor, even before a check. */
        let kept = entry => List.exists(old.entries, ~f=phys_equal(entry));
        let previous = (entry: Outline.entry) =>
          kept(entry) ? Tree.test(old.marks, entry.id) : None;
        List.iter(
          entries,
          ~f=(entry: Outline.entry) => {
            let inherited =
              kept(entry)
                ? count(old.marks, entry) - count(old.structural, entry) : 0;
            if (count(stale, entry) != inherited
                + count(structural, entry)
                || !Poly.equal(Tree.test(stale, entry.id), previous(entry))) {
              fail("outdated check", entry.label);
            };
          },
        );
        let checked = statics(~root, source);
        let marks = ref(stale);
        let finish = (phase, evaluation) => {
          let done_ = draw(checked, evaluation, marks^);
          if (!Tree.same_signs(done_, draw(checked, evaluation, Tree.empty))) {
            fail(phase, show(rows));
          };
          done_;
        };
        let observe = (evaluation, stopped) => {
          marks := draw(checked, evaluation, marks^);
          let fresh = draw(checked, evaluation, Tree.empty);
          let reports =
            Option.value_map(
              Eval.Model.test_results(evaluation), ~default=[], ~f=r =>
              r.test_map
            );
          List.iter(
            entries,
            ~f=(entry: Outline.entry) => {
              let expected =
                switch (TestMap.lookup(entry.id, reports)) {
                | None => previous(entry)
                | Some(instances) => Some(TestMap.joint_status(instances))
                };
              if (count(marks^, entry) != count(fresh, entry)
                  || !Poly.equal(Tree.test(marks^, entry.id), expected)) {
                fail("pending run", entry.label);
              };
            },
          );
          ignore(finish("failed run", stopped));
        };
        let evaluation = run_worker(checked, run, ~observe);
        let marks = finish("finished run", evaluation);
        {
          entries,
          paths,
          checked,
          evaluation,
          structural,
          marks,
        };
      };
      /* Try the first batch before any signs can mask its results, then
         run to completion to have signs to keep or discard. The quick run
         checks a short prefix. The full run checks every keystroke. */
      let z =
        Fuzz.position(
          Zipper.unzip(CorpusUtil.seg_of(~root, programs[start])),
          left,
        );
      let initial = check_edition(empty, (false, snd(first)), z);
      let steps = List.concat_map(ns, ~f=Fuzz.wide_edit);
      let steps = QuickAndSlow.is_quick_run ? List.take(steps, 2) : steps;
      ignore(
        List.foldi(
          steps,
          ~init=(initial, z),
          ~f=(i, (old, z), action) => {
            let z = Fuzz.apply_at(~root, z, action);
            (check_edition(old, runs[i mod Array.length(runs)], z), z);
          },
        ),
      );
      true;
    },
  );
};

module H = Virtual_dom_test_helpers.Node_helpers;

let keyboard = () => {
  open Web.OutlineFollow;
  let command = (~closed=false, ~inside=false, marked) =>
    shortcut(~closed, ~inside, ~marked, ~fallback=() => "M");
  check(
    bool,
    "open even if the button has focus",
    true,
    Poly.equal(command(~closed=true, ~inside=true, None), `Open),
  );
  check(
    bool,
    "enter on marked member",
    true,
    Poly.equal(command(Some("b")), `Focus("b")),
  );
  check(
    bool,
    "first row if nothing is marked",
    true,
    Poly.equal(command(None), `Focus("M")),
  );
  check(
    bool,
    "back to the editor",
    true,
    Poly.equal(command(~inside=true, Some("b")), `Editor),
  );
  /* Walk M [a, b], z, then fold M. Only visible rows have indices. */
  let press = (index, key, expected) => {
    let expanded = index == 0 ? Some(true) : None;
    let actual = navigate(~expanded, ~position=() => (index, 4), key);
    check(
      bool,
      key ++ " at " ++ Int.to_string(index),
      true,
      Poly.equal(actual, expected),
    );
  };
  press(0, "ArrowUp", Stay);
  press(0, "ArrowRight", Row(1));
  press(1, "ArrowRight", Stay);
  press(1, "ArrowDown", Row(2));
  press(2, "Enter", Jump);
  press(2, " ", Jump);
  press(2, "Escape", Editor);
  press(2, "ArrowLeft", Parent);
  press(2, "End", Row(3));
  press(3, "ArrowDown", Stay);
  press(3, "ArrowUp", Row(2));
  press(3, "Home", Row(0));
  press(0, "ArrowLeft", Toggle);
  let folded = key =>
    navigate(~expanded=Some(false), ~position=() => (0, 2), key);
  check(bool, "skip hidden rows", true, Poly.equal(folded("End"), Row(1)));
  check(bool, "expand", true, Poly.equal(folded("ArrowRight"), Toggle));
  check(
    bool,
    "other keys reach the page",
    true,
    Poly.equal(folded("o"), Unhandled),
  );
};

let inspector_names = () => {
  let rows =
    of_text(
      "module M = {type T = Int; let f(x) = let y = x in y; module N = {let a = 1}} in "
      ++ "let g(x) = x in theorem a = true in 1; g(2)",
    );
  let node =
    Web.OutlineSidebar.view(
      ~jump=_ => Ui_effect.Ignore,
      ~toggle=_ => Ui_effect.Ignore,
      ~marks=Tree.empty,
      ~path=[],
      Web.OutlineSidebar.create(),
      rows,
    )
    |> H.unsafe_convert_exn;
  let labels =
    List.map(
      H.select(node, ~selector=".outline-row"),
      ~f=
        fun
        | Element({ attributes, _ }) => {
            let get = key =>
              List.Assoc.find_exn(attributes, key, ~equal=String.equal);
            let title = get("title");
            check(string, "screen reader", title, get("aria-label"));
            title;
          }
        | Text(_)
        | Widget => fail("expected a row"),
    );
  check(
    list(string),
    "as in the cursor inspector",
    [
      Exp.show_cls(ModuleExp) ++ " M",
      Mod.show_cls(ModType) ++ " T",
      Mod.show_cls(ModLet) ++ " f",
      Exp.show_cls(Let) ++ " y",
      Mod.show_cls(ModuleMod) ++ " N",
      Mod.show_cls(ModLet) ++ " a",
      Exp.show_cls(Let) ++ " g",
      Exp.show_cls(Theorem) ++ " a",
      Exp.show_cls(Seq),
      "Result",
    ],
    labels,
  );
};

let folding = () => {
  let slide = Web.OutlineSidebar.create();
  let source =
    CorpusUtil.seg_of(
      "module M = { let a = bad; let b = missing } in let x = 4 in x",
    );
  let cache = Outline.create();
  let rows = Outline.build(cache, source);
  let a = List.nth_exn(flatten(rows), 1);
  let actions = ref([]);
  let jump = id => {
    actions := [id, ...actions^];
    Ui_effect.Ignore;
  };
  let view = (slide, source) => {
    let rows = Outline.build(cache, source);
    let paths = EntryPath.update(EntryPath.empty, rows);
    let marks =
      request(
        ~syntax=CachedSyntax.init(~root=Exp, Zipper.unzip(source)),
        ~paths,
        ~statics=statics(source),
        ~evaluation=Eval.Model.init,
        Tree.empty,
      );
    Web.OutlineSidebar.view(
      ~jump,
      ~toggle=
        id => {
          Web.OutlineSidebar.toggle(slide, id);
          Ui_effect.Ignore;
        },
      ~marks,
      ~path=EntryPath.of_piece(paths, a.id),
      slide,
      rows,
    )
    |> H.unsafe_convert_exn;
  };
  let verify = (node, label, counts) => {
    let text = selector =>
      H.select(node, ~selector)
      |> List.map(~f=n => String.strip(H.inner_text(n)));
    check(
      list(string),
      "marked",
      [label],
      text(".outline-row[aria-current] .outline-name"),
    );
    check(
      list(string),
      "one badge per visible owner",
      counts,
      text(".outline-errors"),
    );
  };
  let fold = node => {
    Js_of_ocaml.(
      H.User_actions.click_on(
        H.select_first_exn(node, ~selector=".outline-arrow"),
        ~extra_event_fields=[
          ("stopPropagation", Js.Unsafe.inject(Js.wrap_callback(() => ()))),
        ],
      )
    );
  };
  let open_ = view(slide, source);
  verify(open_, "a", ["1", "1"]);
  let handles = node =>
    H.select(node, ~selector=".outline-row[draggable] .outline-more")
    |> List.length;
  check(
    int,
    "actions on each definition, except the result",
    4,
    handles(open_),
  );
  H.User_actions.click_on(
    H.select_first_exn(open_, ~selector=".outline-row[aria-current]"),
  );
  check(
    bool,
    "the marked row jumps to a",
    true,
    Poly.equal(actions^, [a.id]),
  );
  let before = Web.OutlineSidebar.built(slide);
  let (edited, _) =
    CorpusUtil.edit_token(~keep_id=true, ~needle="x", ~repl="z", source);
  let open_ = view(slide, edited);
  verify(open_, "a", ["1", "1"]);
  check(
    int,
    "only x got a new row view",
    1,
    Web.OutlineSidebar.built(slide) - before,
  );
  fold(open_);
  let closed = view(slide, edited);
  verify(closed, "M", ["2"]);
  check(int, "hidden members have no handles", 2, handles(closed));
  let saved = Web.OutlineSidebar.folded(slide);
  verify(
    view(Web.OutlineSidebar.create(~folded=saved, ()), edited),
    "M",
    ["2"],
  );
  verify(view(Web.OutlineSidebar.create(), edited), "a", ["1", "1"]);
  fold(closed);
  verify(view(slide, edited), "a", ["1", "1"]);
};

/* Replay one real key on the repository's 4k-line program. This counts
   work, independently of the speed of the machine running the test. */
let large_edit = () => {
  let tree = Outline.create();
  let panel = Web.OutlineSidebar.create();
  let show = (index, z) => {
    let seg = MakeTerm.semantic_source(z);
    let rows = Outline.build(tree, seg);
    let index = EntryPath.update(index, rows);
    ignore(
      Web.OutlineSidebar.view(
        ~jump=_ => Ui_effect.Ignore,
        ~toggle=_ => Ui_effect.Ignore,
        ~marks=Tree.empty,
        ~path=EntryPath.at_caret(index, z),
        panel,
        rows,
      ),
    );
    index;
  };
  let z = Zipper.unzip(CorpusUtil.mega_seg("mega-4k.hz"));
  let before = show(EntryPath.empty, z);
  let entries = Outline.built(tree);
  let views = Web.OutlineSidebar.built(panel);
  check(bool, "hundreds of rows", true, entries > 200);
  check(int, "one view per row", entries, views);
  let changed = Option.value_exn(Insert.go("1", z, ~root=Exp));
  ignore(show(before, changed));
  check(int, "the final expression alone", 1, Outline.built(tree) - entries);
  check(
    int,
    "the label is unchanged, no new view",
    0,
    Web.OutlineSidebar.built(panel) - views,
  );
};

module Cmd = Web.OutlineCommand;
let commands = () => {
  let seg =
    CorpusUtil.seg_of(
      "module M = { let a = 1; let b = 2 } in module A = M in theorem t = true in 0",
    );
  let entries = Outline.build(Outline.create(), seg);
  let paths = EntryPath.update(EntryPath.empty, entries);
  let at = i => List.nth_exn(flatten(entries), i).id;
  let block = i => Cmd.block(~entries, ~paths, at(i));
  let choose = (~range, selected, a, b) =>
    Cmd.choose(
      ~range,
      ~anchor=Some(at(a)),
      ~selected=List.map(selected, ~f=at),
      block(b),
      at(b),
    )
    |> List.map(~f=id =>
         List.findi_exn(flatten(entries), ~f=(_, r) => Id.equal(id, r.id))
         |> fst
       );
  check(
    list(int),
    "backward range",
    [0, 3, 4],
    choose(~range=true, [4], 4, 0),
  );
  check(
    list(int),
    "different parent",
    [2],
    choose(~range=true, [4], 4, 2),
  );
  check(
    list(int),
    "toggle one more",
    [0, 4],
    choose(~range=false, [0], 0, 4),
  );
  check(list(int), "toggle off", [0], choose(~range=false, [0, 4], 4, 4));
  let key = (i, key) =>
    Cmd.resolve(block(i), [at(i)], Option.value_exn(Cmd.of_key(key)));
  let action = (i, k, want) =>
    check(bool, k, true, Poly.equal(key(i, k), Ok(want)));
  action(1, "Backspace", Cmd.Edit(Delete));
  action(1, "Delete", Cmd.Edit(Delete));
  action(2, "D", Cmd.Edit(Duplicate));
  action(2, "h", Cmd.Edit(Move(After(at(0)))));
  action(0, "j", Cmd.Edit(Move(After(at(3)))));
  action(3, "l", Cmd.Edit(Move(Into(at(0)))));
  action(1, "x", Cmd.Select);
  action(1, "F2", Cmd.RenameAt(at(1)));
  let overrides = [(Web.ShortcutAction.label(RenameSymbol), Some("F8"))];
  check(
    bool,
    "reassigned F2",
    true,
    Option.is_none(Cmd.of_key(~overrides, "F2")),
  );
  check(
    bool,
    "reassigned rename",
    true,
    Poly.equal(Some(Cmd.Rename), Cmd.of_key(~overrides, "F8")),
  );
  action(0, "M", Cmd.Show);
  check(bool, "result stays last", true, Result.is_error(key(4, "j")));
  let drop = (i, j, fraction, want, refusal) => {
    let row = List.nth_exn(flatten(entries), j);
    let (mark, place) =
      Cmd.landing(
        ~module_=Poly.equal(row.kind, Outline.Module),
        ~result=row.fixed,
        ~fraction,
        row.id,
      );
    check(string, "mark", want, mark);
    let preview =
      Cmd.check(~root=Exp, ~program=seg, block(i), [at(i)], Move(place));
    check(
      option(string),
      "drop",
      Option.map(refusal, ~f=EntryEdit.describe),
      Result.error(preview),
    );
  };
  drop(1, 0, 0.5, "into", None);
  drop(2, 0, 0.5, "into", Some(AlreadyThere));
  drop(4, 0, 0.5, "into", Some(NoMemberForm));
  drop(1, 3, 0.5, "into", Some(NotModule));
  drop(1, 2, 0.1, "before", Some(AlreadyThere));
  drop(2, 1, 0.9, "after", Some(AlreadyThere));
  drop(0, 3, 0.9, "after", None);
  drop(0, 5, 0.9, "before", None);
};

/* Drive the mounted tree handlers, including the menu's own key handler.
   The page only supplies the DOM facts read by the listeners. */
let row_events = () => {
  module Js = Js_of_ocaml.Js;
  let js = Js.Unsafe.inject;
  let noop = js(Js.wrap_callback(() => ()));
  let program = CorpusUtil.seg_of("module M = {} in theorem t = true in 0");
  let entries = Outline.build(Outline.create(), program);
  let paths = EntryPath.update(EntryPath.empty, entries);
  let send = ref((_, _) => fail("dispatched a refused edit"));
  let node =
    Web.OutlineSidebar.view(
      ~context={
        root: Exp,
        program,
        entries,
        paths,
      },
      ~jump=_ => Ui_effect.Ignore,
      ~toggle=_ => Ui_effect.Ignore,
      ~edit=(ids, op) => send^(ids, op),
      ~marks=Tree.empty,
      ~path=[],
      Web.OutlineSidebar.create(),
      entries,
    )
    |> H.unsafe_convert_exn;
  let menu = H.select_first_exn(node, ~selector="#outline-actions");
  let tree = H.select_first_exn(node, ~selector=".outline-body");
  let box =
    js(
      Js.Unsafe.obj([|
        ("top", js(0)),
        ("bottom", js(100)),
        ("left", js(0)),
      |]),
    );
  let rect = js(Js.wrap_callback(() => box));
  let element = attributes => {
    let el =
      Js.Unsafe.obj([|("getBoundingClientRect", rect), ("focus", noop)|]);
    let put = (k, v) => Js.Unsafe.set(el, k, v);
    List.iter(attributes, ~f=((k, v)) => put(k, js(Js.string(v))));
    put("closest", js(Js.wrap_callback(_ => el)));
    put(
      "setAttribute",
      js(Js.wrap_callback((k, v) => put(Js.to_string(k), v))),
    );
    put(
      "removeAttribute",
      js(Js.wrap_callback(k => put(Js.to_string(k), js(Js.null)))),
    );
    put("getAttribute", js(Js.wrap_callback(k => Js.Unsafe.get(el, k))));
    el;
  };
  let row_id = k => Web.OutlineFollow.row_id(List.nth_exn(entries, k).id);
  let m = element([("id", row_id(0)), ("data-module", "true")]);
  let t = element([("id", row_id(1))]);
  let buttons = List.map(Cmd.commands, ~f=_ => element([]));
  let select = selector => {
    let rows =
      switch (Js.to_string(selector)) {
      | "#outline-actions button" => buttons
      | ".history-focus[aria-selected]" =>
        Js.Opt.test(Js.Unsafe.get(t, "aria-selected")) ? [t] : []
      | _ => []
      };
    Js.Unsafe.obj([|
      ("length", js(List.length(rows))),
      ("item", js(Js.wrap_callback(i => List.nth_exn(rows, i)))),
    |]);
  };
  let opened = ref(false);
  let popover =
    Js.Unsafe.obj([|
      ("style", js(Js.Unsafe.obj([||]))),
      ("offsetWidth", js(100)),
      ("offsetHeight", js(100)),
      ("showPopover", js(Js.wrap_callback(() => opened := true))),
      ("hidePopover", js(Js.wrap_callback(() => opened := false))),
      ("querySelector", js(Js.wrap_callback(_ => Js.null))),
    |]);
  let asked = ref("");
  let by_id = id => {
    asked := Js.to_string(id);
    String.equal(asked^, "outline-actions") ? popover : t;
  };
  let trigger = (node, event_name, target, fields) =>
    H.trigger(
      node,
      ~event_name,
      ~extra_fields=[
        ("target", js(target)),
        ("preventDefault", noop),
        ("stopPropagation", noop),
        ...fields,
      ],
    );
  let press = (node, k) =>
    trigger(
      node,
      "onkeydown",
      t,
      [
        ("key", js(Js.string(k))),
        ("code", js(Js.string(k))),
        ("ctrlKey", js(Js._false)),
        ("altKey", js(Js._false)),
        ("metaKey", js(Js._false)),
        ("shiftKey", js(Js._false)),
      ],
    );
  FakePage.with_props(
    FakePage.document(),
    [
      ("getElementById", js(Js.wrap_callback(by_id))),
      ("querySelectorAll", js(Js.wrap_callback(select))),
    ],
    () => {
      press(tree, "l");
      press(tree, "m");
      check(bool, "M opens", true, opened^);
      let into = List.nth_exn(buttons, 2);
      check(
        string,
        "why disabled",
        EntryEdit.describe(NoMemberForm),
        Js.to_string(Js.Unsafe.get(into, "title")),
      );
      press(menu, "x");
      check(bool, "X closes", false, opened^);
      check(
        string,
        "X selects",
        "true",
        Js.to_string(Js.Unsafe.get(t, "aria-selected")),
      );
      Js.Unsafe.set(t, "aria-selected", Js.null);
      trigger(
        tree,
        "ondragstart",
        t,
        [("dataTransfer", js(Js.Unsafe.obj([|("setData", noop)|])))],
      );
      let hover = y =>
        trigger(tree, "ondragover", m, [("clientY", js(y))]);
      hover(10);
      check(
        string,
        "top edge",
        "before",
        Js.to_string(Js.Unsafe.get(m, "data-drop")),
      );
      hover(50);
      check(
        bool,
        "no mark in the middle",
        false,
        Js.Opt.test(Js.Unsafe.get(m, "data-drop")),
      );
      trigger(tree, "ondrop", m, [("clientY", js(50))]);
      /* History must still see the chosen rows when the edit runs. The
         focus then goes to where the edit put them. */
      let chosen = () => Js.Opt.test(Js.Unsafe.get(t, "aria-selected"));
      let focus = ref(None);
      send :=
        (
          (ids, op) => {
            check(bool, "chosen while the edit runs", true, chosen());
            focus :=
              Result.ok(EntryEdit.apply(~root=Exp, program, ids, op))
              |> Option.bind(~f=(c: EntryEdit.change) => c.focus);
            Ui_effect.Ignore;
          }
        );
      Js.Unsafe.set(t, "aria-selected", js(Js.string("true")));
      press(tree, "d");
      let focused = ref("");
      Js.Unsafe.set(t, "focus", Js.wrap_callback(() => focused := asked^));
      FakePage.layout();
      check(bool, "cleared after it", false, chosen());
      check(
        option(string),
        "focus on the copy",
        Option.map(focus^, ~f=Web.OutlineFollow.row_id),
        Some(focused^),
      );
    },
  );
};

/* Read the mounted sibling order in the direction of the move. The
   leading chosen row must advance one place and take the others along. */
let advances = (~key, ~order, ~selected, ~actual) => {
  let first = List.hd_exn(selected);
  let index =
    List.findi_exn(order, ~f=(_, id) => Id.equal(id, first)) |> fst;
  let others =
    List.filter(order, ~f=id => !List.mem(selected, id, ~equal=Id.equal));
  let (before, after) = List.split_n(others, index - 1);
  List.equal(Id.equal, before @ selected @ after, actual)
  || QCheck.Test.fail_report(key ++ " moved the wrong rows");
};

/* Choosing individual rows in reverse click order must give the
   same group in source order, even when there are gaps. */
let choose_rows = (block, wanted) => {
  let chosen =
    List.fold(List.rev(wanted), ~init=[], ~f=(selected, id) =>
      Cmd.choose(~range=false, ~anchor=None, ~selected, block, id)
    );
  if (!List.equal(Id.equal, wanted, chosen)) {
    QCheck.Test.fail_report("toggle lost or reordered a row");
  };
  chosen;
};

/* A key, the menu command and a drop must propose the same move.
   Preview and application must focus the first chosen row. */
let move_group = (~key, ~cmd, ~fraction, seg, entries, ids, parent) => {
  let paths = EntryPath.update(EntryPath.empty, entries);
  let first = List.hd_exn(ids);
  let block = Cmd.block(~entries, ~paths, first);
  let (_, place) =
    Cmd.landing(~module_=true, ~result=false, ~fraction, parent);
  let op = EntryEdit.Move(place);
  if (!Poly.equal(Cmd.of_key(key), Some(cmd))
      || !Poly.equal(Cmd.resolve(block, ids, cmd), Ok(Cmd.Edit(op)))) {
    QCheck.Test.fail_report(key ++ " and drop disagree");
  };
  switch (Cmd.check(~root=Exp, ~program=seg, block, ids, op)) {
  | Ok(Some(id)) when Id.equal(id, first) => ()
  | Ok(_) => QCheck.Test.fail_report(key ++ " preview lost the first row")
  | Error(msg) => QCheck.Test.fail_report(key ++ " preview: " ++ msg)
  };
  switch (EntryEdit.apply(~root=Exp, seg, ids, op)) {
  | Ok({ program, focus: Some(id) }) when Id.equal(id, first) => (
      program,
      Outline.build(Outline.create(), program),
    )
  | Ok(_) => QCheck.Test.fail_report(key ++ " lost the first row")
  | Error(why) => QCheck.Test.fail_report(EntryEdit.describe(why))
  };
};

/* Select a backward range below a folded module. L appends the
   group to its members. H puts it back, leaving both orders intact. */
let into_and_out = (seg, entries, ids, idx, bits) => {
  let rows = List.map(~f=(e: Outline.entry) => e.id);
  let module_at = es => List.nth_exn(es, idx);
  let md: Outline.entry = module_at(entries);
  let (prefix, rest) = List.split_n(ids, idx + 1);
  let (group, suffix) =
    List.split_n(rest, 1 + bits / 16 mod (List.length(rest) - 1));
  let paths = EntryPath.update(EntryPath.empty, entries);
  let first = List.hd_exn(group);
  let block = Cmd.block(~entries, ~paths, first);
  let chosen =
    Cmd.choose(
      ~range=true,
      ~anchor=List.last(group),
      ~selected=[],
      block,
      first,
    );
  let require = (label, a, b) =>
    if (!List.equal(Id.equal, a, b)) {
      QCheck.Test.fail_report(label);
    };
  require("Shift range", group, chosen);
  let (inside, nested) =
    move_group(~key="l", ~cmd=In, ~fraction=0.5, seg, entries, chosen, md.id);
  require("L kept other rows", prefix @ suffix, rows(nested));
  require(
    "L appended",
    rows(md.children) @ group,
    rows(module_at(nested).children),
  );
  let (_, back) =
    move_group(
      ~key="h",
      ~cmd=Out,
      ~fraction=0.9,
      inside,
      nested,
      chosen,
      md.id,
    );
  require("H restored siblings", ids, rows(back));
  require(
    "H restored members",
    rows(md.children),
    rows(module_at(back).children),
  );
};

/* There are four moves and two previews per draw. In the quick draw
   choose at least two rows so a key using the wrong end fails. */
let move_siblings =
  QuickAndSlow.law(
    ~quick=1,
    ~count=150,
    ~slow_cases=QCheck.(pair(int_bound(9), int_bound(4095))),
    "K and J gather siblings, L and H move a range into a module and back",
    QCheck.(pair(int_bound(2), map(n => n lor 6, int_bound(15)))),
    ((extra, bits)) => {
      let count = 3 + extra;
      let idx = 1 + bits mod (count - 2);
      let boundaries = Test_RoundtripFuzz.member_boundaries;
      let (module_, members) =
        switch (bits mod (Array.length(boundaries) + 2)) {
        | 0 => ("module M = { let inside = 0 } in ", 1)
        | k when k > Array.length(boundaries) => (
            "module M : { type T = Int; let y : T } = { module N = A; type T = Int; let hidden = 1; let y = hidden } in ",
            4,
          )
        | k =>
          let sep = boundaries[k - 1];
          (
            "module M : { let y : Int } = {let x = 1" ++ sep ++ "let y = x} in ",
            2,
          );
        };
      let source =
        List.init(count, ~f=i =>
          i == idx ? module_ : "let x" ++ Int.to_string(i) ++ " = 0 in "
        )
        |> String.concat;
      let seg = CorpusUtil.seg_of(source ++ "0");
      let entries = Outline.build(Outline.create(), seg);
      let paths = EntryPath.update(EntryPath.empty, entries);
      /* Draw the selection from the mounted rows with a folded module
         in the middle, independently of how commands find siblings. */
      let m = List.nth_exn(entries, idx);
      if (List.length(m.children) != members) {
        QCheck.Test.fail_report("missing members before folding " ++ module_);
      };
      let folded = [m.id];
      let panel =
        Web.OutlineSidebar.view(
          ~jump=_ => Ui_effect.Ignore,
          ~toggle=_ => Ui_effect.Ignore,
          ~marks=Tree.empty,
          ~path=[],
          Web.OutlineSidebar.create(~folded, ()),
          entries,
        )
        |> H.unsafe_convert_exn;
      let ids =
        H.select(panel, ~selector=".outline-row")
        |> List.map(
             ~f=
               fun
               | H.Element({ attributes, _ }) =>
                 List.Assoc.find_exn(attributes, "id", ~equal=String.equal)
                 |> Web.OutlineFollow.id_of_row
                 |> Option.value_exn
               | Text(_)
               | Widget => fail("row element"),
           );
      let move = (key, orient) => {
        let order = orient(List.drop_last_exn(ids));
        let chosen =
          List.filteri(order, ~f=(i, _) => i > 0 && bits land 1 lsl i != 0);
        let selected =
          List.is_empty(chosen) ? [List.nth_exn(order, 1)] : chosen;
        let targets = orient(selected);
        let block = Cmd.block(~entries, ~paths, List.hd_exn(targets));
        let targets = choose_rows(block, targets);
        let cmd = Option.value_exn(Cmd.of_key(key));
        switch (Cmd.resolve(block, targets, cmd)) {
        | Ok(Edit(op)) =>
          switch (EntryEdit.apply(~root=Exp, seg, targets, op)) {
          | Error(why) =>
            QCheck.Test.fail_report(key ++ ": " ++ EntryEdit.describe(why))
          | Ok({ program, _ }) =>
            let out =
              Outline.build(Outline.create(), program)
              |> List.map(~f=(r: Outline.entry) => r.id);
            let actual = orient(List.drop_last_exn(out));
            Id.equal(List.last_exn(ids), List.last_exn(out))
            && advances(~key, ~order, ~selected, ~actual);
          }
        | Ok(Show | Select | RenameAt(_) | OpenCell(_) | ZoomInto(_))
        | Error(_) => QCheck.Test.fail_report(key ++ " did not give an edit")
        };
      };
      into_and_out(seg, entries, ids, idx, bits);
      move("k", Fn.id) && move("j", List.rev);
    },
  );

/* History stores the id before the row moves. On the next display the
   browser may have destroyed the original element altogether. */
let zoom_button = () => {
  let panel = Web.OutlineSidebar.create();
  let md = List.hd_exn(of_text("module M = {} in 0"));
  let show = body =>
    Web.OutlineSidebar.view(
      ~jump=_ => Ui_effect.Ignore,
      ~toggle=_ => Ui_effect.Ignore,
      ~marks=Tree.empty,
      ~path=[],
      panel,
      [
        {
          ...md,
          body,
        },
      ],
    )
    |> H.unsafe_convert_exn
    |> H.select(~selector=".outline-row .open-cell")
    |> List.length;
  check(int, "unfinished", 1, show(None));
  check(int, "closed", 2, show(md.body));
  check(int, "reopened", 1, show(None));
};

let row_focus = () => {
  module Js = Js_of_ocaml.Js;
  let js = Js.Unsafe.inject;
  let focus = ref(0);
  let id = Web.OutlineFollow.row_id(Id.mk());
  let selected = ref([]);
  let mounted = ref(true);
  let before =
    Js.Unsafe.obj([|
      ("id", js(Js.string(id))),
      (
        "classList",
        js(
          Js.Unsafe.obj([|
            (
              "contains",
              js(
                Js.wrap_callback(c =>
                  Js.bool(String.equal(Js.to_string(c), "history-focus"))
                ),
              ),
            ),
          |]),
        ),
      ),
    |]);
  let after =
    Js.Unsafe.obj([|
      ("focus", js(Js.wrap_callback(() => incr(focus)))),
      (
        "setAttribute",
        js(
          Js.wrap_callback((key, value) =>
            selected :=
              [(Js.to_string(key), Js.to_string(value)), ...selected^]
          ),
        ),
      ),
    |]);
  let lookup = key =>
    String.equal(id, Js.to_string(key)) ? js(after) : js(Js.null);
  FakePage.with_props(
    FakePage.document(),
    [
      ("activeElement", js(before)),
      (
        "querySelectorAll",
        js(
          Js.wrap_callback(_ =>
            Js.Unsafe.obj([|
              ("length", js(mounted^ ? 1 : 0)),
              ("item", js(Js.wrap_callback(_ => before))),
            |])
          ),
        ),
      ),
      ("getElementById", js(Js.wrap_callback(lookup))),
    ],
    () => {
      let snap = FocusEffect.capture();
      mounted := false;
      FocusEffect.restore(snap);
      ignore(FocusEffect.execute(): bool);
      check(int, "focused the new row", 1, focus^);
      check(
        list(pair(string, string)),
        "restored selection",
        [("aria-selected", "true")],
        selected^,
      );
    },
  );
};

let alias_drop_target = () => {
  let rows = of_text("module M = { let x = 1 } in module N = M in N.x");
  let node =
    Web.OutlineSidebar.view(
      ~jump=_ => Ui_effect.Ignore,
      ~toggle=_ => Ui_effect.Ignore,
      ~marks=Tree.empty,
      ~path=[],
      Web.OutlineSidebar.create(),
      rows,
    )
    |> H.unsafe_convert_exn;
  let has_module_attr = id =>
    switch (
      H.select_first_exn(node, ~selector="#" ++ Web.OutlineFollow.row_id(id))
    ) {
    | Element({ attributes, _ }) =>
      List.Assoc.mem(attributes, "data-module", ~equal=String.equal)
    | Text(_)
    | Widget => fail("expected a row")
    };
  let m = List.nth_exn(rows, 0);
  let n = List.nth_exn(rows, 1);
  check(
    bool,
    "module literal accepts drops inside",
    true,
    has_module_attr(m.id),
  );
  check(
    bool,
    "module alias does not advertise drop-into",
    false,
    has_module_attr(n.id),
  );
  check(
    bool,
    "middle of module alias lands before instead of refused into",
    true,
    Poly.equal(
      Cmd.landing(
        ~module_=has_module_attr(n.id),
        ~result=false,
        ~fraction=0.4,
        n.id,
      ),
      ("before", EntryEdit.Before(n.id)),
    ),
  );
};

let check_error_text = (~root, src) => {
  let seg = CorpusUtil.seg_of(src);
  let (parsed, _) = MakeTerm.from_segment_for_sem(~root=Exp, seg);
  check(
    bool,
    src,
    true,
    check_errors(~root, ~expect_error=true, parsed.term),
  );
};

/* The last tuple entry does not belong to the statement before ;. */
let seq_in_tuple = () =>
  List.iter(
    [Sort.Exp, Mod],
    ~f=root => {
      check_error_text(~root, "(1; 2, bad)");
      check_error_text(~root, "(bad; 2, 3)");
    },
  );

/* An error in the generated function belongs to the written binding. */
let sugared_inexhaustive = () => {
  check_error_text(~root=Exp, "let f(1) = 2 in f");
  check_error_text(~root=Exp, "let f(1)(2) = 3 in f");
  check_error_text(~root=Mod, "{ let f(1) = 2 }");
};

/* The sequence itself is ill typed. Its separator belongs to the
   enclosing definition even when both operands are well typed. */
let sequence_error = () => {
  check_error_text(~root=Exp, "(1; 2) @< Int >");
  check_error_text(~root=Mod, "{ (1; 2) @< Int > }");
};

/* A caret touching the separator still points to the finished item. */
let sequence_caret = () =>
  List.iter(
    ["let x = (1¦; 2) in x", "let x = (1;¦ 2) in x"],
    ~f=src => {
      let z = Test_Editing.parse_with_caret(src);
      let rows =
        Outline.build(Outline.create(), MakeTerm.semantic_source(z));
      let marked =
        EntryPath.at_caret(EntryPath.update(EntryPath.empty, rows), z);
      check(
        list(string),
        src,
        ["x", "statement"],
        List.map(marked, ~f=row => row.label),
      );
    },
  );

/* Reusing the panel must change both the drop target and the menu
   when a semicolon turns the same test into a statement. */
let buttons = (panel, rows, id) => {
  let node =
    Web.OutlineSidebar.view(
      ~jump=_ => Ui_effect.Ignore,
      ~toggle=_ => Ui_effect.Ignore,
      ~marks=Tree.empty,
      ~path=[],
      panel,
      rows,
    )
    |> H.unsafe_convert_exn;
  let selector = "#" ++ Web.OutlineFollow.row_id(id);
  switch (H.select_first_exn(node, ~selector)) {
  | Element({ attributes, _ }) =>
    let has = key => List.Assoc.mem(attributes, key, ~equal=String.equal);
    (
      has("data-result"),
      has("draggable"),
      List.length(H.select(node, ~selector=selector ++ " .outline-more")),
    );
  | Text(_)
  | Widget => fail("expected an outline row")
  };
};

/* J and range selection stop at the same result. */
let test_commands = (~fixed, entries: Outline.t) => {
  let x = List.hd_exn(entries);
  let t = List.nth_exn(entries, 1);
  let paths = EntryPath.update(EntryPath.empty, entries);
  let block = Cmd.block(~entries, ~paths, x.id);
  check(bool, "test keeps its kind", true, Poly.equal(t.kind, Outline.Test));
  let down =
    fixed
      ? Error("Already at the bottom") : Ok(Cmd.Edit(Move(After(t.id))));
  check(
    bool,
    "J stops before the result",
    true,
    Poly.equal(Cmd.resolve(block, [x.id], Cmd.Down), down),
  );
  check(
    bool,
    "selection omits the result",
    fixed,
    List.is_empty(
      Cmd.choose(~range=false, ~anchor=None, ~selected=[], block, t.id),
    ),
  );
  t;
};

/* Inserting a separator changes the controls without changing the test id. */
let tail_test = () => {
  let z = Test_Editing.parse_with_caret("let x = 1 in test true end¦");
  let cache = Outline.create();
  let panel = Web.OutlineSidebar.create();
  let inspect = (~fixed, z) => {
    let seg = MakeTerm.semantic_source(z);
    let entries = Outline.build(cache, seg);
    let cold = Outline.build(Outline.create(), seg);
    check(bool, "warm rows match cold", true, Poly.equal(entries, cold));
    let t = test_commands(~fixed, entries);
    let controls = buttons(panel, entries, t.id);
    check(
      bool,
      "same controls as a new panel",
      true,
      Poly.equal(controls, buttons(Web.OutlineSidebar.create(), cold, t.id)),
    );
    check(
      bool,
      "drop target, drag and menu",
      true,
      Poly.equal(controls, (fixed, !fixed, fixed ? 0 : 1)),
    );
    t.id;
  };
  let id = inspect(~fixed=true, z);
  let next = Test_Editing.perform(z, [Insert(";"), Insert("0")]);
  check(
    bool,
    "same tile becomes a statement",
    true,
    Id.equal(id, inspect(~fixed=false, next)),
  );
  ignore(inspect(~fixed=true, z));
};

/* The controls and the edit agree about the same test in a value,
   a pair of parentheses, a sequence, and a member list. */
let test_positions = () => {
  let expect = (~root=Sort.Exp, src, fixed) => {
    let seg = CorpusUtil.seg_of(~root, src);
    let entries = Outline.build(~root, Outline.create(), seg);
    let row =
      List.find_exn(flatten(entries), ~f=r =>
        Poly.equal(r.kind, Outline.Test)
      );
    check(bool, src, fixed, row.fixed);
    switch (EntryEdit.apply(~root, seg, [row.id], Delete)) {
    | Ok(_) => check(bool, src, false, fixed)
    | Error(Result) => check(bool, src, true, fixed)
    | Error(reason) => failf("%s in %s", EntryEdit.describe(reason), src)
    };
  };
  expect("test true end", true);
  expect("hint \"a\" test true end", true);
  expect("let f = test true end in f", true);
  expect("(test true end)", true);
  expect("test true end; 0", false);
  expect("{test true end}", false);
  expect(~root=Mod, "test true end;", false);
};
let tests = (
  "EntryPath",
  [
    test_case("bare tests in result position", `Quick, tail_test),
    test_case("a test as a value or member", `Quick, test_positions),
    test_case(
      "closing brace changes the cached buttons",
      `Quick,
      zoom_button,
    ),
    test_case(
      "sequence inside a tuple attributes later tuple errors to parent",
      `Quick,
      seq_in_tuple,
    ),
    test_case(
      "module alias is not a drop-into container",
      `Quick,
      alias_drop_target,
    ),
    test_case("a test after a dot", `Quick, after_dot),
    test_case("repeated names have their own paths", `Quick, repeated),
  ]
  @ [test_case("mounted row, menu and drop handlers", `Quick, row_events)]
  @ move_siblings
  @ [test_case("selection, keys and drop zones", `Quick, commands)]
  @ locations(~root=Exp)
  @ locations(~root=Mod)
  @ errors(~root=Exp)
  @ errors(~root=Mod)
  @ signs(~root=Exp)
  @ signs(~root=Mod)
  @ [
    test_case("a remounted row takes focus on undo", `Quick, row_focus),
    test_case("focus and navigate the visible rows", `Quick, keyboard),
    test_case(
      "the cursor inspector names rows for sight and speech",
      `Quick,
      inspector_names,
    ),
    test_case("an old answer only annotates unchanged rows", `Quick, late),
    test_case(
      "a fold keeps errors and the caret on its own slide",
      `Quick,
      folding,
    ),
    test_case(
      "a key on mega-4k rebuilds one entry and keeps its view",
      `Slow,
      large_edit,
    ),
    test_case("a definition inside a fold projector", `Quick, projector),
    test_case("an unmatched let in a pattern", `Quick, stranded),
    test_case("leading hole after an incomplete type", `Quick, leading_hole),
    test_case("syntax errors while a check is pending", `Quick, structural),
    test_case(
      "inexhaustive pattern in function sugar",
      `Quick,
      sugared_inexhaustive,
    ),
    test_case("error on a sequence separator", `Quick, sequence_error),
    test_case("caret beside a sequence separator", `Quick, sequence_caret),
  ],
);
