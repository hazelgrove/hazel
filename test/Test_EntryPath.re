open Alcotest;
open Haz3lcore;
open Language;
open OutlineHarness;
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

let problems = (~syntax, ~statics) =>
  ProblemCollection.make(
    ~display_warnings=false,
    [
      {
        label: None,
        sources: [
          {
            statics,
            runtime_errors: Id.Map.empty,
            syntax,
          },
        ],
      },
    ],
  );

let request = (~syntax, ~paths, ~statics, ~evaluation, old) => {
  let problems = problems(~syntax, ~statics);
  Tree.request(
    ~source=syntax.segment,
    ~paths,
    ~problems,
    ~statics,
    ~evaluation,
    old,
  );
};

let structural = () => {
  let check_source = (~want=[1, 0], text) => {
    let source = seg(text);
    let syntax = CachedSyntax.init(Zipper.unzip(source));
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
        want,
        List.map(rows, ~f=Tree.errors(marks, ~folded=true)),
      )
    );
  };
  check_source(~want=[2, 0], "let x = 1 2");
  check_source("type T *");
  check_source("let x = 2 3 in x");
};

/* Give the editor a changed spelling with all ids intact. A lookup
   by id alone would show the previous result beside the new text. */
let change = (source, needle, replacement) => {
  let found = ref(false);
  let edit = (p: Piece.t) =>
    switch (p) {
    | Tile({ form: Tok(t), _ } as tile) when String.equal(t, needle) =>
      found := true;
      Piece.Tile({
        ...tile,
        form: Tok(replacement),
      });
    | Tile(_)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => p
    };
  let after = Segment.map_deep(List.map(~f=edit), source);
  check(bool, needle, true, found^);
  after;
};
module H = Virtual_dom_test_helpers.Node_helpers;

/* Tooltip and accessible name use the same class as the cursor inspector. */
let inspector_names = () => {
  let rows =
    AtOnce.zipper(
      "module M = {type T = Int; let f(x) = let y = x in y; module N = {let a = 1}} in "
      ++ "let g(x) = x in theorem a = true in 1; g(2)",
    )
    |> Zipper.unselect_and_zip
    |> Outline.build(Outline.create());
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

/* A key on a row jumps. The same key bubbling from one of its buttons
   must leave the browser free to activate that button. */
let button_keys = () =>
  Test_HazelDOM.with_page(() => {
    open Js_of_ocaml;
    let jumps = ref(0);
    open Virtual_dom.Vdom;
    let keys =
      Web.OutlineFollow.keys(
        ~jump=() => Ui_effect.of_thunk(() => incr(jumps)),
        ~toggle=() => Ui_effect.Ignore,
        ~parent=None,
        ~expanded=None,
      );
    let row =
      Node.div(~attrs=[keys], [Node.button([Node.text("Open")])])
      |> Node.to_dom_js_of_ocaml;
    let button = Js.Unsafe.get(Js.Unsafe.get(row, "childNodes"), 0);
    let press = (key, target, consumed) => {
      jumps := 0;
      let prevented = ref(false);
      let fields = FakePage.key_fields(~prevent=() => prevented := true, key);
      FakePage.dispatch(target, "keydown", fields);
      check(bool, key ++ " prevented", consumed, prevented^);
      check(int, key ++ " jumps", consumed ? 1 : 0, jumps^);
    };
    List.iter(
      ["Enter", " "],
      ~f=key => {
        press(key, row, true);
        press(key, button, false);
      },
    );
  });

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
let folding = () => {
  let slide = Web.OutlineSidebar.create();
  let source =
    seg("module M = { let a = bad; let b = missing } in let x = 4 in x");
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
        ~syntax=CachedSyntax.init(Zipper.unzip(source)),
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
  let edited = change(source, "x", "z");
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

let check_owners = (s, expected) => {
  let source = seg(s);
  let syntax = CachedSyntax.init(Zipper.unzip(source));
  let rows = Outline.build(Outline.create(), source);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let marks =
    request(
      ~syntax,
      ~paths,
      ~statics=statics(source),
      ~evaluation=Eval.Model.init,
      Tree.empty,
    );
  check(
    list(int),
    s ++ " in " ++ show(rows),
    expected,
    List.map(flatten(rows), ~f=Tree.errors(marks, ~folded=false)),
  );
};
/* An error hidden by a fold is shown where the fold is drawn. */
let projector = () => {
  let s = "let a = ^^fold(module M = {let x = missing; let y = 2} in M.y) in a";
  let source = seg(s);
  let rows = Outline.build(Outline.create(), source);
  check_parse(~root=Exp, source, rows);
  check_jumps(source, EntryPath.update(EntryPath.empty, rows), rows);
  check_owners(s, [1, 0, 0, 0, 0]);
};
/* The two operands of a sequence are part of the same surrounding
   definition. Only the expression before the semicolon is a statement. */
let owners = () => {
  check_owners("(1; 2, bad)", [1, 0]);
  check_owners("(bad; 2, 3)", [0, 1]);
  check_owners("(1; 2) @< Int >", [2, 0]);
  check_owners("{ (1; 2) @< Int > }", [0, 2, 0]);
};
/* A bad application of a sequence belongs to its binding. An unbound
   name in the first operand belongs to the statement on that row. */
let statement_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=40,
    "the statement and its containing binding have their own errors",
    QCheck.(quad(int_bound(4), int_bound(4), bool, int_bound(99))),
    ((n, k, reverse, value)) => {
      let number = Int.to_string(value);
      let application = ("(" ++ number ++ "; 2) @< Int >", [2, 0]);
      let unbound = ("(bad; " ++ number ++ ")", [0, 1]);
      let padding = n => List.init(n, ~f=_ => (number, [0]));
      let (first, last) =
        reverse ? (application, unbound) : (unbound, application);
      let bindings = padding(n) @ [first, ...padding(k)] @ [last];
      let text =
        List.mapi(bindings, ~f=(i, (body, _)) =>
          "let x" ++ Int.to_string(i) ++ " = " ++ body ++ " in\n"
        )
        |> String.concat;
      check_owners(text ++ number, List.concat_map(bindings, ~f=snd) @ [0]);
      true;
    },
  );

let parameters = () => {
  List.iter(
    ["let f(1) = 2 in f", "let f(1)(2) = 3 in f", "{ let f(1) = 2 }"],
    ~f=s => {
      let source = seg(s);
      let syntax = CachedSyntax.init(Zipper.unzip(source));
      let rows = Outline.build(Outline.create(), source);
      let paths = EntryPath.update(EntryPath.empty, rows);
      let marks =
        request(
          ~syntax,
          ~paths,
          ~statics=statics(source),
          ~evaluation=Eval.Model.init,
          Tree.empty,
        );
      let f =
        List.find_exn(flatten(rows), ~f=r => String.equal(r.label, "f"));
      check(bool, s, true, Tree.errors(marks, ~folded=false, f) > 0);
    },
  );
};

let check_now =
    (~settings=CoreSettings.on, ~queue_worker=None, statics, model) =>
  Eval.Update.calculate(
    ~settings,
    ~queue_worker,
    ~is_edited=true,
    statics,
    model,
  );
let delayed = Some(_ => Web.WorkerClient.new_request_id());

let test_results = (marks, rows) =>
  List.filter_map(flatten(rows), ~f=r =>
    Poly.equal(r.kind, Outline.Test)
      ? Some(Option.map(Tree.test(marks, r.id), ~f=TestStatus.to_string))
      : None
  );

/* A test whose text changed has no old sign, even when its id survives.
   A timeout cannot borrow an answer from a previous evaluation. */
let late = () => {
  let source =
    AtOnce.zipper(
      "module M = { let one = bad; let two = missing } in test true end; test false end; 0",
    )
    |> Zipper.unselect_and_zip;
  let cache = Outline.create();
  let rows = Outline.build(cache, source);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let checked = statics(source);
  let finished = check_now(checked, Eval.Model.init);
  let member = List.nth_exn(flatten(rows), 1);
  let moved =
    Option.value_exn(Move.jump_to_tile(Zipper.unzip(source), member.id));
  let syntax = CachedSyntax.init(moved);
  let first =
    request(
      ~syntax,
      ~paths,
      ~statics=checked,
      ~evaluation=finished,
      Tree.empty,
    );
  let errors = (name, rows, marks, counts) =>
    check(
      list(int),
      name,
      counts,
      List.map(flatten(rows), ~f=Tree.errors(marks, ~folded=false)),
    );
  errors("first check", rows, first, [0, 1, 1, 0, 0, 0]);
  check(
    list(option(string)),
    "finished",
    [Some("Pass"), Some("Fail")],
    test_results(first, rows),
  );
  /* A reload can copy even the pieces the edit leaves alone. */
  let restored = Segment.t_of_sexp(Segment.sexp_of_t(source));
  let after = change(change(restored, "bad", "1"), "true", "false");
  let rows = Outline.build(cache, after);
  let paths = EntryPath.update(paths, rows);
  let syntax = CachedSyntax.init(Zipper.unzip(after));
  let show =
      (~counts=[0, 0, 1, 0, 0, 0], name, expected, checked, evaluation, old) => {
    let marks = request(~syntax, ~paths, ~statics=checked, ~evaluation, old);
    errors(name, rows, marks, counts);
    check(list(option(string)), name, expected, test_results(marks, rows));
    marks;
  };
  let expected = [None, Some("Fail")];
  let before_check = show("old check", expected, checked, finished, first);
  let fresh = statics(after);
  let queued = check_now(~queue_worker=delayed, fresh, finished);
  let pending =
    show("awaiting worker", expected, fresh, queued, before_check);
  let delivered = result =>
    Eval.Update.update(
      ~settings=Web.Settings.Model.init,
      UpdateResult(result),
      queued,
    ).
      model
    |> check_now(~queue_worker=delayed, fresh);
  let failure = delivered(ResultFail(Timeout));
  let full = check_now(fresh, Eval.Model.init);
  let ready = delivered(Util.Calc.get_value(full.result));
  ignore(show("timeout", [None, None], fresh, failure, pending));
  let current =
    show("new run", [Some("Fail"), Some("Fail")], fresh, ready, pending);
  /* An explicit stop is final even if the evaluator still holds a result. */
  let off = {
    ...CoreSettings.on,
    dynamics: false,
  };
  let muted = check_now(~settings=off, fresh, ready);
  ignore(show("evaluation disabled", [None, None], fresh, muted, current));
  let disabled =
    check_now(
      ~settings={
        ...off,
        statics: false,
      },
      CachedStatics.empty,
      ready,
    );
  ignore(
    show(
      ~counts=[0, 0, 0, 0, 0, 0],
      "checking disabled",
      [None, None],
      CachedStatics.empty,
      disabled,
      current,
    ),
  );
};

/* Use the evaluator's own yield and drain operations. At each answer
   also try a timeout right there. The final run starts from nothing. */
let stream = (checked, budget, observe) => {
  let job = ref(None);
  let calculate =
    check_now(
      ~queue_worker=
        Some(
          r => {
            job := Some(r);
            Web.WorkerClient.new_request_id();
          },
        ),
      checked,
    );
  let update = (m, a) =>
    Eval.Update.update(~settings=Web.Settings.Model.init, a, m).model
    |> calculate;
  let pending = calculate(Eval.Model.init);
  let { expr, eval_info_map, prev }: WorkerServer.Request.value =
    Option.value_exn(job^);
  let evaluation =
    Evaluator.start_yielding_evaluation(
      ~prev,
      ~eval_info=eval_info_map,
      ~env=Builtins.env_init,
      expr,
    );
  let rec run = (m, e, step_budget) => {
    observe(m, update(m, UpdateResult(ResultFail(Timeout))));
    switch (Evaluator.run_yielding_slice(~step_budget, e)) {
    | EvaluationCompleted((result, state)) =>
      update(
        m,
        UpdateResult(
          ResultOk({
            result,
            state,
          }),
        ),
      )
    | EvaluationYielded(next) =>
      let m =
        update(
          m,
          MergeStreamingEval(Evaluator.drain_streaming_outbox(next)),
        );
      run(m, next, Int.max_value);
    };
  };
  run(update(pending, StartStreamingEval), evaluation, budget);
};

let reported = (m, id) =>
  Option.bind(Eval.Model.test_results(m), ~f=r =>
    List.find_map(List.zip_exn(r.test_map, r.statuses), ~f=(((i, _), s)) =>
      Id.equal(i, id) ? Some(s) : None
    )
  );

/* Before a new report, unchanged tests retain their answer and the
   edited test is blank. After timeout only this run's reports remain. */
let streamed = ((nested, n, budget)) => {
  let tests =
    List.init(n, ~f=i => "test " ++ Int.to_string(i) ++ " == 1 end")
    |> String.concat(~sep="; ");
  let text = nested ? "module M = {" ++ tests ++ "} in 1" : tests ++ "; 1";
  let source = seg(text);
  let cache = Outline.create();
  let rows = Outline.build(cache, source);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let st = statics(source);
  let old = check_now(st, Eval.Model.init);
  let prior =
    request(
      ~syntax=CachedSyntax.init(Zipper.unzip(source)),
      ~paths,
      ~statics=st,
      ~evaluation=old,
      Tree.empty,
    );
  let source = change(source, "0", "1");
  let rows = Outline.build(cache, source);
  let paths = EntryPath.update(paths, rows);
  let checked = statics(source);
  let syntax = CachedSyntax.init(Zipper.unzip(source));
  let draw = (evaluation, marks) =>
    request(~syntax, ~paths, ~statics=checked, ~evaluation, marks);
  let entries =
    List.filter(flatten(rows), ~f=r => Poly.equal(r.kind, Outline.Test));
  check(int, "test rows", n, List.length(entries));
  let marks = ref(prior);
  let agree = (~pending=false, phase, model, marks) =>
    List.iteri(
      entries,
      ~f=(i, r) => {
        let keep = pending && i > 0 ? reported(old, r.id) : None;
        let expected = Option.first_some(reported(model, r.id), keep);
        if (!Poly.equal(Tree.test(marks, r.id), expected)) {
          QCheck.Test.fail_reportf("%s at %s in %s", phase, r.label, text);
        };
      },
    );
  let observe = (pending, timeout) => {
    marks := draw(pending, marks^);
    agree(~pending=true, "pending test", pending, marks^);
    agree("timeout", pending, draw(timeout, marks^));
  };
  let completed = stream(checked, budget, observe);
  let fresh = check_now(checked, Eval.Model.init);
  agree("finished", fresh, draw(completed, marks^));
  true;
};
let stream_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    "partial results and timeout agree with the tests actually reported",
    QCheck.(triple(bool, int_range(2, 6), int_range(1, 40))),
    streamed,
  );

/* Reading every error in the Problems panel gives exactly the total on
   visible rows, for every choice of folded levels. */
let counted = (~expected=?, source, bits) => {
  let syntax = CachedSyntax.init(Zipper.unzip(source));
  let checked = statics(source);
  let rows = Outline.build(Outline.create(), source);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let problems = problems(~syntax, ~statics=checked);
  let marks =
    Tree.request(
      ~source,
      ~paths,
      ~problems,
      ~statics=checked,
      ~evaluation=Eval.Model.init,
      Tree.empty,
    );
  let total =
    List.sum((module Int), problems.counts, ~f=((cat, count)) =>
      switch (cat) {
      | Syntax
      | Static => count
      | Runtime
      | Hole
      | Warning
      | Projector => 0
      }
    );
  Option.iter(expected, ~f=n => check(int, "errors in Problems", n, total));
  let rec visit = (bits, rows) =>
    List.sum(
      (module Int),
      rows,
      ~f=e => {
        let folded = bits mod 2 == 1;
        Tree.errors(marks, ~folded, e)
        + (folded ? 0 : visit(bits / 2, e.children));
      },
    );
  List.iter(
    [0, 1, bits],
    ~f=bits => {
      let visible = visit(bits, rows);
      if (visible != total) {
        QCheck.Test.fail_reportf(
          "Problems has %d, visible rows %d at %d: %s in %s",
          total,
          visible,
          bits,
          show(rows),
          text(source),
        );
      };
    },
  );
};

/* The parser puts the whole continuation under a declaration. Remove
   those ids to get the extent of the declaration as written. */
let extents = term => {
  let regions = ref(Id.Map.empty);
  /* A sum constructor has its own tag. Use the same complete walk that
     supplies ids for the checker, including those inside types. */
  let ids = e => {
    let found = ref(Id.Set.empty);
    Exp.each_tag(
      ({ ids, _ }) => found := List.fold(ids, ~init=found^, ~f=Id.Set.add),
      e,
    );
    found^;
  };
  declarations(
    term,
    (id, e, body) => {
      let inside = ids(e);
      let after = Option.value_map(body, ~default=Id.Set.empty, ~f=ids);
      let region = id => Id.Set.mem(inside, id) && !Id.Set.mem(after, id);
      regions := Id.Map.set(regions^, ~key=id, ~data=region);
    },
  );
  regions^;
};

/* Folding a declaration counts every error within its own extent.
   Opening it only redistributes those marks among it and its children. */
let check_counts = (regions, rows, marks, ids) => {
  let rec count = (row: Outline.entry) => {
    let folded = Tree.errors(marks, ~folded=true, row);
    let visible =
      Tree.errors(marks, ~folded=false, row)
      + List.sum((module Int), row.children, ~f=count);
    if (visible != folded) {
      QCheck.Test.fail_reportf(
        "%s has %d open and %d folded",
        row.label,
        visible,
        folded,
      );
    };
    Option.iter(
      Id.Map.find(regions, row.id),
      ~f=region => {
        let parsed = List.count(ids, ~f=region);
        if (parsed != folded) {
          QCheck.Test.fail_reportf(
            "%s in %s has %d parsed errors but shows %d",
            row.label,
            show(rows),
            parsed,
            folded,
          );
        };
      },
    );
    folded;
  };
  let total = List.sum((module Int), rows, ~f=count);
  if (total != List.length(ids)) {
    QCheck.Test.fail_reportf(
      "%d errors, counted %d in %s",
      List.length(ids),
      total,
      show(rows),
    );
  };
};

let missing_closer = source => {
  let source = Segment.reassemble(fst(Piece.pop_r(List.hd_exn(source))));
  let rows = Outline.build(Outline.create(), source);
  let pending =
    request(
      ~syntax=CachedSyntax.init(Zipper.unzip(source)),
      ~paths=EntryPath.update(EntryPath.empty, rows),
      ~statics=CachedStatics.empty,
      ~evaluation=Eval.Model.init,
      Tree.empty,
    );
  List.iter([true, false], ~f=folded =>
    if (Tree.errors(pending, ~folded, List.hd_exn(rows)) != 1) {
      QCheck.Test.fail_reportf(
        "expected one missing closer in %s",
        text(source),
      );
    }
  );
};

/* Check the whole program even when showing its members. There is no
   separate checker for bare members. */
let error_sites = (~root, bad, e) => {
  let p = Pat.fresh(Var("root"));
  let e = Exp.map_term(~f_exp=QCheck_Util.strip_error_hole, e);
  let mod_ = Sort.equal(root, Mod);
  let source =
    QCheck_Util.editable_segment(
      mod_
        ? Exp.fresh(Module([Mod.fresh(ModLet(p, e))]))
        : Exp.fresh(Let(p, e, Exp.fresh(Var("root")))),
    );
  let part =
    switch (mod_, source) {
    | (true, [Tile({ children: [body], _ })]) => body
    | (true, _) => fail("expected a module literal")
    | (false, _) => source
    };
  let rows = Outline.build(~root, Outline.create(), part);
  check_parse(~root, part, rows);
  let checked = statics(source);
  if (!List.is_empty(checked.error_ids)) {
    QuickAndSlow.reach(bad);
  };
  let syntax = CachedSyntax.init(Zipper.unzip(source));
  let paths = EntryPath.update(EntryPath.empty, rows);
  let regions = extents(checked.term);
  let verify = (reported, expected) => {
    let marks =
      request(
        ~syntax,
        ~paths,
        ~statics={
          ...checked,
          error_ids: reported,
        },
        ~evaluation=Eval.Model.init,
        Tree.empty,
      );
    /* A hidden implicit binder has no written tag. Follow its mark
       to the place the editor draws it before looking up the region. */
    let sites =
      List.map(expected, ~f=id =>
        Option.value_exn(
          ErrorSites.located(
            ~info_map=checked.info_map,
            ~measured=syntax.measured,
            id,
          ),
        )
      );
    check_counts(regions, rows, marks, sites);
  };
  verify([Id.mk()], []);
  List.iter(checked.error_ids, ~f=id => verify([id], [id]));
  verify(checked.error_ids, checked.error_ids);
  missing_closer(source);
  true;
};

let ownership = (~root) => {
  let bad = QuickAndSlow.aim(~minimum=20, "definitions with errors");
  QuickAndSlow.law(
    ~aims=[bad],
    ~quick=2,
    ~count=240,
    ~parts=6,
    "each folded definition owns exactly its parsed errors at "
    ++ Sort.show(root),
    EditorPrograms.expressions(~size=10, ~fuel=2),
    error_sites(~root, bad),
  );
};

let partial_test = () => {
  let z =
    Test_Editing.perform(
      Test_Editing.parse_with_caret("test¦ true end"),
      [Destruct(Local(Left, ByChar))],
    );
  let source = MakeTerm.semantic_source(z);
  counted(source, 0);
  let rows = Outline.build(Outline.create(), source);
  let index = EntryPath.update(EntryPath.empty, rows);
  check(
    string,
    "caret after tes",
    "true",
    show(EntryPath.at_caret(index, z)),
  );
};

let error_law = {
  let draws = speed =>
    QCheck.(pair(EditorPrograms.edits(~root=Exp, speed), int_bound(255)));
  QuickAndSlow.law(
    ~slow_cases=draws(`Slow),
    ~quick=1,
    ~parts=10,
    ~count=100,
    "each syntax or static error counted once, even folded",
    draws(`Quick),
    (((source, left, actions), bits)) => {
      let checked = z => {
        counted(MakeTerm.semantic_source(z), bits);
        z;
      };
      let start = checked(EditorPrograms.start(source, left));
      ignore(
        List.fold(actions, ~init=start, ~f=(z, a) =>
          checked(Test_RoundtripFuzz.apply(z, a))
        ),
      );
      true;
    },
  );
};

/* A key rebuilds the item it changes and just its ancestors. Compare
   the kept entries to an independent fresh outline as well as counting. */
let rebuilt = (want, z) => {
  let cache = Outline.create();
  let views = Web.OutlineSidebar.create();
  let draw = (index, z) => {
    let rows = Outline.build(cache, MakeTerm.semantic_source(z));
    let index = EntryPath.update(index, rows);
    ignore(
      Web.OutlineSidebar.view(
        ~jump=_ => Ui_effect.Ignore,
        ~toggle=_ => Ui_effect.Ignore,
        ~marks=Tree.empty,
        ~path=EntryPath.at_caret(index, z),
        views,
        rows,
      ),
    );
    (index, rows);
  };
  let (index, _) = draw(EntryPath.empty, z);
  let entries = Outline.built(cache);
  let n = Web.OutlineSidebar.built(views);
  check(int, "one title per row", entries, n);
  let after = Option.value_exn(Insert.go("1", z, ~root=Exp));
  let (kept, rows) = draw(index, after);
  let fresh =
    Outline.build(Outline.create(), MakeTerm.semantic_source(after));
  check(bool, "fresh rows", true, Poly.equal(rows, fresh));
  check_paths(MakeTerm.semantic_source(after), kept, rows);
  Stdio.printf(
    "of %d rows, built %d, titles %d\n",
    entries,
    Outline.built(cache) - entries,
    Web.OutlineSidebar.built(views) - n,
  );
  check(
    int,
    "changed item and parents",
    want,
    Outline.built(cache) - entries,
  );
  check(int, "same titles", 0, Web.OutlineSidebar.built(views) - n);
  entries;
};
/* Editing one member replaces it and its parent. The other rows
   keep the very records that hold their error and test marks. */
let locality = () => {
  let cache = Outline.create();
  let source =
    seg(
      "module M = { let a = 1; let b = 2; test a == 1 end } in let y = M.b in y",
    );
  let before = Outline.build(cache, source);
  let count = Outline.built(cache);
  let edited = change(source, "2", "3");
  let after = Outline.build(cache, edited);
  check(
    bool,
    "full rebuild",
    true,
    Poly.equal(after, Outline.build(Outline.create(), edited)),
  );
  check(int, "only b and M", 2, Outline.built(cache) - count);
  List.iter2_exn(flatten(before), flatten(after), ~f=(a, b) =>
    check(
      bool,
      a.label,
      !List.mem(["M", "b"], a.label, ~equal=String.equal),
      phys_equal(a, b),
    )
  );
};

let nested_edit = () => {
  let z =
    Test_Editing.parse_with_caret(
      "module M = { let a = 1; module N = { let b = 2¦; let c = 4 }} in M.a",
    );
  check(int, "three members, two modules, result", 6, rebuilt(3, z));
};
let long_edit = () => {
  let program =
    List.init(3999, ~f=i => "let x" ++ Int.to_string(i) ++ " = 1 in\n")
    |> String.concat;
  check(
    int,
    "one row per item",
    4000,
    rebuilt(1, Zipper.unzip(seg(program ++ "0"))),
  );
};

/* A missing in at the start leaves the last key's reach unchanged.
   The parsed piece owners and index must agree with a full rebuild. */
let unfinished = (n, ()) => {
  let part = i =>
    "let x" ++ Int.to_string(i) ++ " = 1" ++ (i == 0 ? "\n" : " in\n");
  let source = seg(String.concat(List.init(n, ~f=part)) ++ "0");
  let (_, masks) = MakeTerm.from_segment_for_sem(source);
  check(int, "one completion", 1, Id.Map.length(masks));
  check(int, "one row per item", n + 1, rebuilt(1, Zipper.unzip(source)));
};

/* The same completed tree gives a different button when its closing
   brace is written. Reuse has to distinguish both transitions. */
let inferred = () => {
  let source =
    Test_Editing.mk_zipper("module M = { let x = 1¦")
    |> MakeTerm.semantic_source;
  let ((_, snapshot), _) = MakeTerm.from_segment_for_sem(source);
  let cache = Outline.create();
  let visit = (source, visible) => {
    let rows = Outline.build(cache, source);
    check(
      bool,
      "same as a fresh outline",
      true,
      Poly.equal(Outline.build(Outline.create(), source), rows),
    );
    check(
      bool,
      "zoom button",
      visible,
      Option.is_some(List.hd_exn(rows).body),
    );
  };
  visit(source, false);
  visit(snapshot.completed, true);
  visit(source, false);
};
/* Completion can discard a leading hole or a gap at an opaque
   projector. Each written error still belongs to the result row. */
let removed_gap = (expected, initial, actions, ()) => {
  let z = Test_Editing.parse_with_caret(initial);
  let after = Test_Editing.perform(~settings=CoreSettings.on, z, actions);
  counted(~expected, MakeTerm.semantic_source(after), 0);
};

let tests = (
  "EntryPath",
  ownership(~root=Exp)
  @ ownership(~root=Mod)
  @ error_law
  @ stream_law
  @ [
    test_case("an unfinished test keyword", `Quick, partial_test),
    test_case("one key on line 4000", `Slow, long_edit),
    test_case(
      "an edit rebuilds only the member and its parent",
      `Quick,
      locality,
    ),
    test_case("one key in a submodule", `Quick, nested_edit),
    test_case("old signs and a timeout after an edit", `Quick, late),
    test_case("a definition inside a fold projector", `Quick, projector),
    test_case("errors round a semicolon", `Quick, owners),
    test_case("non-exhaustive function parameters", `Quick, parameters),
    test_case(
      "mark the finished statement beside its separator",
      `Quick,
      sequence_caret,
    ),
    test_case("structural errors while checking", `Quick, structural),
    test_case(
      "the cursor inspector names rows for sight and speech",
      `Quick,
      inspector_names,
    ),
    test_case("focus and navigate the visible rows", `Quick, keyboard),
    test_case("a button owns Enter and Space", `Quick, button_keys),
    test_case("fold and unfold a module in one slide", `Quick, folding),
    test_case("a missing in and a key in the result", `Quick, unfinished(2)),
    test_case("one missing in among 100 lets", `Slow, unfinished(100)),
    test_case("one missing in among 1000 lets", `Slow, unfinished(1000)),
    test_case(
      "a written brace replacing the same inferred brace",
      `Quick,
      inferred,
    ),
  ]
  @ statement_law
  @ [
    test_case(
      "the gap after a projector at a missing parenthesis",
      `Quick,
      removed_gap(2, "¦\n1", [Insert("("), Paste("^^probe()")]),
    ),
    test_case(
      "a leading gap when removing a projector",
      `Quick,
      removed_gap(
        1,
        "¦ 1",
        [
          Paste("^^probe()"),
          Probe(ToggleManual),
          Project(SetIndicated(Specific(Fold))),
          Project(SetIndicated(Specific(Fold))),
        ],
      ),
    ),
  ],
);
