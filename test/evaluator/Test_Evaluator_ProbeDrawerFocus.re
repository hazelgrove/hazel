open Alcotest;
open Haz3lcore;
open Language;
open Test_Evaluator_ProbeFocus;

/* Where the drawer of a probe (ValueOutline) meets the sample focus
   (ProbeFocus.re): folds and sizes are the probe's and stay what they are
   whichever call is shown, and changing them moves no focus, ends no pin and
   runs nothing. After each step the rows reserved in the code are asked to be
   those of the drawer as it is drawn. */

/* rows: 0 the parameter, 1 the body, 3 and 4 the calls */
let two_gardens = {|let count(bed) =
  bed
in
let a = count([(name = "basil", tags = ["herb", "annual"], water = 2)]) in
let b = count([(name = "mint", tags = ["herb"], water = 5), (name = "sage", tags = [], water = 1)]) in
(a, b)|};

let entry_of = (id, t): Refractors.entry => {
  let r = cell_zipper(t.Live.cell).refractors;
  switch (List.Assoc.find(r.manuals, id, ~equal=Id.equal)) {
  | Some(entry) => entry
  | None => Id.Map.find_exn(r.multis.ephemerals, id)
  };
};
let model_of = (id, t): ProbeProj.probe_model =>
  entry_of(id, t).model
  |> Sexplib.Sexp.of_string
  |> ProbeProj.probe_model_of_sexp;

let info_of = (id, t): ProjectorBase.info => {
  let ed = Live.editor(t);
  ProjectorInfo.mk_info(
    Refractors.to_projector(
      CachedSyntax.refractor_syntax_piece(id, ed.syntax.term_data),
      id,
      entry_of(id, t),
    ),
    ~sample_focus=ed.z.refractors.sample_focus,
    ~statics=ed.info_map,
    ~dynamics=ed.dynamics,
    ~elaborated=None,
    ~show_implicit_quantifiers=false,
  );
};

/* What the drawer does to its probe, as the page sends it. */
let drawer_does = (id, action: ProbeProj.action, t) => {
  let idx =
    ProjectorPerform.refractor_list(cell_zipper(t.Live.cell))
    |> List.findi(~f=(_, id') => Id.equal(id, id'))
    |> Option.value_exn
    |> fst;
  let model =
    ProbeProj.M.update(
      ProbeProj.M.model_of_sexp(
        Sexplib.Sexp.of_string(entry_of(id, t).model),
      ),
      info_of(id, t),
      ProbeProj.M.action_of_sexp(ProbeProj.sexp_of_action(action)),
    );
  Live.act(
    Project(
      SetModel(
        idx,
        Probe,
        Sexplib.Sexp.to_string(ProbeProj.M.sexp_of_model(model)),
        None,
      ),
    ),
    t,
  );
};

let reserved = (id, t): int =>
  Id.Map.find(Live.editor(t).syntax.refractor_rows, id)
  |> Option.value(~default=0);

let as_drawn = (msg, id, t) => {
  let model =
    ProbeProj.M.model_of_sexp(
      Sexplib.Sexp.of_string(entry_of(id, t).model),
    );
  let drawn =
    switch (ProbeProj.M.placeholder(model, info_of(id, t)).vertical) {
    | Tab(n) => n
    | Inline
    | Block(_) => 0
    };
  check(int, msg ++ ": as many rows as drawn", drawn, reserved(id, t));
};

/* the first record of a list, and its tags */
let first: ValueOutline.step = {
  through: List,
  name: None,
  nth: 0,
};
let record: ValueOutline.path = {
  up: [first],
  part: Some(Tuple),
};
let tags: ValueOutline.path = {
  up: [
    {
      through: Tuple,
      name: Some("tags"),
      nth: 0,
    },
    first,
  ],
  part: Some(List),
};

let folds =
  Alcotest.testable(
    (ppf, folds) =>
      Format.pp_print_string(
        ppf,
        String.concat(
          ~sep="; ",
          List.map(folds, ~f=[%show: (ValueOutline.path, bool)]),
        ),
      ),
    List.equal(((p, a), (q, b)) =>
      ValueOutline.equal_path(p, q) && Bool.equal(a, b)
    ),
  );

let same_folds = (msg, expected, id, t) =>
  check(folds, msg, expected, model_of(id, t).folds);

/* As Live.click, for a line that an open drawer above has moved. */
let click_on = (id, k, t) =>
  Live.act(
    Project(
      SampleFocus(
        Capture(
          Sample.capture_of_sample(
            List.nth_exn(samples_of(Live.editor(t), id), k),
          ),
        ),
      ),
    ),
    t,
  )
  |> Live.focus_probe(id);

let opened = t => {
  let id = probe_on_row(Live.editor(t), 1);
  (
    id,
    t
    |> drawer_does(id, SetDrawerMode(true))
    |> drawer_does(id, SetFold(record, true))
    |> drawer_does(id, SetFold(tags, true)),
  );
};
let both = [(tags, true), (record, true)];

let tests = (
  "Evaluator.ProbeDrawerFocus",
  [
    test_case(
      "a step to another call keeps the folds, and the rows follow",
      `Quick,
      () => {
        let t = Live.load(two_gardens) |> Live.click(1, 0);
        let before = t;
        let call = probe_on_row(Live.editor(t), 3);
        let (id, t) = opened(t);
        Live.same_focus("folding moves no focus", before, t);
        check(
          bool,
          "nor asks for one",
          true,
          Option.is_none(Live.request(t)),
        );
        same_folds("opened", both, id, t);
        as_drawn("the first call", id, t);
        let rows = reserved(id, t);
        let t = t |> Live.click(1, 1);
        same_folds("in the other call", both, id, t);
        as_drawn("the other call", id, t);
        check(
          bool,
          "which has another height",
          true,
          reserved(id, t) != rows,
        );
        let t = t |> click_on(call, 0);
        same_folds("from the call's own line", both, id, t);
        as_drawn("where it is called", id, t);
        check(int, "the first call again", rows, reserved(id, t));
      },
    ),
    test_case(
      "a fold under a pin leaves the pin, and what it hides stays hidden",
      `Quick,
      () => {
        let t = Live.load(two_gardens) |> Live.pin_enclosing_call(1, 1);
        let pinned = Live.focus(t);
        let (id, t) = opened(t);
        check(focus_testable, "the pin", pinned, Live.focus(t));
        check(
          int,
          "one sample",
          1,
          List.length(
            Option.value_exn(info_of(id, t).dynamics).line.samples,
          ),
        );
        as_drawn("pinned", id, t);
        let t = Live.unpin(t);
        same_folds("unpinned", both, id, t);
        as_drawn("unpinned", id, t);
      },
    ),
    test_case(
      "a fold while results stream in stays, and runs nothing again",
      `Quick,
      () => {
        let t =
          Live.load(two_gardens)
          |> Live.click(1, 1)
          /* water = 5 becomes 57 */
          |> Live.caret_to(4, 57)
          |> Live.act(Insert("7"));
        let waiting = List.length(t.queued^);
        check(int, "one run is asked for", 1, waiting);
        List.iter(
          [1, 40, 120],
          ~f=steps => {
            let t = t |> Live.stream(~steps);
            let focus = t;
            let (id, t) = opened(t);
            Live.same_focus("while it streams", focus, t);
            check(int, "no other run", waiting, List.length(t.queued^));
            same_folds("while it streams", both, id, t);
            as_drawn("while it streams", id, t);
            let t = t |> Live.stream(~steps=steps + 100);
            same_folds("with more samples", both, id, t);
            as_drawn("with more samples", id, t);
            /* the worker answers the one request; the others share its queue */
            let queued = t.queued^;
            let t = Live.finish(t);
            t.queued := queued;
            same_folds("at the end", both, id, t);
            as_drawn("at the end", id, t);
          },
        );
      },
    ),
    test_case(
      "on a line that shows none, Many has the one a click goes to in view",
      `Quick,
      () => {
        let t =
          Live.load(
            "let g(x) = x in\nlet h(y) = y in\nlet b(z) = (h(z), g(z)) in\nlet a = map(["
            ++ String.concat(~sep=", ", List.init(40, ~f=Int.to_string))
            ++ "], g) in\n(a, b(100))",
          )
          |> Live.click(1, 0);
        let id = probe_on_row(Live.editor(t), 0);
        let info = info_of(id, t);
        let { line, _ }: Dynamics.Info.t = Option.value_exn(info.dynamics);
        check(option(int), "it shows none", None, line.index);
        let goes_to = Option.map(line.goes_to, ~f=s => s.id);
        check(
          option(int),
          "the last of 41",
          Option.map(List.last(line.samples), ~f=s => s.id),
          goes_to,
        );
        let shown =
          ProbeProj.many_samples(
            ~settings={
              ...ProbeProj.Settings.init,
              window: Many,
            },
            info,
          )
          |> Option.value_exn;
        check(bool, "of more than fit", true, List.length(shown) < 41);
        check(
          bool,
          "in view",
          true,
          List.exists(shown, ~f=s =>
            Option.equal(Int.equal, Some(s.id), goes_to)
          ),
        );
      },
    ),
    test_case(
      "a table that needs the drawer goes with it, also from a line with none",
      `Quick,
      () => {
        let rows =
          String.concat(~sep=", ", List.init(9, ~f=sprintf("(n = %d)")));
        let t =
          Live.load(
            sprintf(
              "let g(x) = x in\nlet h(y) = y in\nlet b(z) = (h(z), g(z)) in\nb([%s])",
              rows,
            ),
          );
        let id = probe_on_row(Live.editor(t), 0);
        let table = RichProbeRegistry.find("table") |> Option.value_exn;
        let { value, _ }: Sample.t = Live.sample(0, 0, t);
        let t =
          drawer_does(id, ToggleRenderer(table.init_model(Exp, value)), t);
        check(bool, "opened by it", true, model_of(id, t).drawer_mode);
        as_drawn("the table", id, t);
        let t = Live.click(1 + reserved(id, t), 0, t);
        let info = info_of(id, t);
        check(
          option(int),
          "it shows none",
          None,
          Option.value_exn(info.dynamics).line.index,
        );
        as_drawn("one row for that", id, t);
        check(int, "one row", 1, reserved(id, t));
        let t = drawer_does(id, SetDrawerMode(false), t);
        check(
          bool,
          "no longer picked",
          true,
          Option.is_none(model_of(id, t).active_renderer),
        );
      },
    ),
    test_case(
      "the drawer names the entries that only the type labels",
      `Quick,
      () => {
        let t =
          Live.load(
            {|let p : (width=Int, height=Int) = (1, 2) in
let f : (width=Int, height=Int) -> Int = fun q ->
  q.width
in
(p, f((3, 4)))|},
          );
        let drawn = row => {
          let u = ProjectorInfo.utility_hidden;
          let { value, _ }: Sample.t = Live.sample(row, 0, t);
          ValueOutline.(summary(u, tree(u, value), 80));
        };
        check(string, "of a let", "(width = 1, height = 2)", drawn(0));
        check(string, "of an argument", "(width = 3, height = 4)", drawn(1));
      },
    ),
    test_case(
      "an edit that makes an entry of the probed line keeps the folds",
      `Quick,
      () => {
        let manual = t =>
          switch (cell_zipper(t.Live.cell).refractors.manuals) {
          | [(id, _)] => id
          | _ => fail("expected one probe")
          };
        let t =
          Live.load(
            "let f(x) =\n  (^^probe(p==x), 2)\nin\nf([(name = \"mint\", tags = [\"herb\"], water = 5), (name = \"sage\", tags = [], water = 1)])",
          );
        let before = manual(t);
        let t =
          t
          |> drawer_does(before, SetDrawerMode(true))
          |> drawer_does(before, SetFold(record, true))
          |> drawer_does(before, SetFold(tags, true))
          /* delete the second `=` */
          |> Live.caret_to(1, 6)
          |> Live.act(Destruct(Local(Left, ByChar)));
        let id = manual(t);
        check(bool, "on the value", false, Id.equal(before, id));
        same_folds("at once", both, id, t);
        as_drawn("before the run", id, t);
        let t = Live.finish(t);
        same_folds("after the run", both, id, t);
        as_drawn("the value", id, t);
        check(bool, "opened", true, reserved(id, t) > 1);
      },
    ),
    test_case(
      "a run that moves the focus to the caret's call: the rows follow at once",
      `Quick,
      () => {
        let t =
          Live.load(
            {|let count(bed) =
  bed
in
let a = count([]) in
let g(x) =
  let c = count([(name = "mint", tags = ["herb"], water = 5), (name = "sage", tags = [], water = 1)]) in
  x * 1
in
let d = if g(1) < 5 then count([]) else [] in
(a, d)|},
          )
          /* the last call, which the edit ends */
          |> Live.click(1, 2)
          |> Live.caret_to(6, 7);
        let (id, t) = opened(t);
        as_drawn("the last call", id, t);
        let rows = reserved(id, t);
        let t = t |> Live.act(Insert("0")) |> Live.finish;
        as_drawn("the call in g", id, t);
        check(bool, "with more rows", true, reserved(id, t) > rows);
      },
    ),
  ],
);
