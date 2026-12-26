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
  Tree.request(~syntax, ~paths, ~problems, ~statics, ~evaluation, old);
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
let extent = ((e, continuation)) => {
  let ids = ref(Id.Map.empty);
  Exp.each_tag(
    t =>
      List.iter(t.ids, ~f=id => ids := Id.Map.set(ids^, ~key=id, ~data=())),
    e,
  );
  Option.iter(continuation, ~f=body =>
    Exp.each_tag(
      t => List.iter(t.ids, ~f=id => ids := Id.Map.remove(ids^, id)),
      body,
    )
  );
  ids^;
};
let check_errors = (~root, e) => {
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
  let syntax = CachedSyntax.init(~root, Zipper.unzip(source));
  let regions = Id.Map.map(parsed_items(checked.term), ~f=extent);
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
        Option.value_map(
          Id.Map.find(regions, entry.id), ~default=folded, ~f=set =>
          List.count(ids, ~f=Id.Map.mem(set))
        );
      if (expected != folded || folded != open_count) {
        QCheck.Test.fail_reportf(
          "%s in %s: parsed %d, folded %d, open %d",
          entry.label,
          show(rows),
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
      ~is_edited=true,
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
      ~is_edited=true,
      ~queue_worker=Some(_ => 0),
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
      ~is_edited=false,
      ~queue_worker=Some(_ => 0),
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
        ~is_edited=true,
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

module H = Virtual_dom_test_helpers.Node_helpers;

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

let tests = (
  "EntryPath",
  [
    test_case("a test after a dot", `Quick, after_dot),
    test_case("repeated names have their own paths", `Quick, repeated),
  ]
  @ locations(~root=Exp)
  @ locations(~root=Mod)
  @ errors(~root=Exp)
  @ errors(~root=Mod)
  @ [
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
  ],
);
