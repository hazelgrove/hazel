open Haz3lcore;
open Language;
module Q = PageStatics;
module Code = Web.CodeWithStatics;

let settings = {
  ...CoreSettings.on,
  assist: true,
};
let calculate = (~is_edited, ~statics_mode, model) =>
  Code.Update.calculate(
    ~settings,
    ~is_edited,
    ~statics_mode,
    ~stitch=Fn.id,
    ~dynamics=Dynamics.Map.empty,
    ~is_dynamic_term=false,
    model,
  );

let model = text =>
  Test_Editing.parse_zipper(text)
  |> Editor.Model.mk(~root=Exp)
  |> Code.Model.mk;

let revisions = () => {
  let missing = Id.mk();
  let answer = (st: CachedStatics.t) => Q.lookup(missing, Q.of_cache(st));
  let initial = model("1¦");
  let defer = calculate(~is_edited=true, ~statics_mode=Defer);
  let waiting = defer(initial);
  let other = defer(initial);
  let arrived = calculate(~is_edited=false, ~statics_mode=Force, waiting);
  let command =
    CachedStatics.up_to_date(waiting.editor.state.zipper, waiting.statics);
  switch (
    answer(initial.statics),
    answer(waiting.statics),
    answer(other.statics),
    answer(arrived.statics),
    answer(command),
  ) {
  | (NotAsked, Pending(a), Pending(b), Current(c, None), Current(d, None)) =>
    Alcotest.(check(bool, "independent edits", true, !Int.equal(a, b)));
    Alcotest.(check(int, "timer", a, c));
    Alcotest.(check(int, "command", a, d));
  | _ => Alcotest.fail("unasked, waiting, or checked absence confused")
  };
};

module Edits = Test_EditSequence;

let require = (property, ok) =>
  if (!ok) {
    Edits.wrong("types", property, "the page and a fresh check differ");
  };

let current = (revision, answer) =>
  switch ((answer: Q.answer(_))) {
  | Current(r, result) when Int.equal(r, revision) => result
  | _ => Edits.wrong("types", "revision", "missing or wrong current answer")
  };

/* No question about a waiting program can read the preceding check. */
let waits = (page: Code.Model.t, id) => {
  let source = Q.of_cache(page.statics);
  let waiting = (answer: Q.answer(_)) =>
    switch (answer) {
    | Pending(r) => Int.equal(r, page.statics.requested)
    | Current(_)
    | NotAsked => false
    };
  require("waiting lookup", waiting(Q.lookup(id, source)));
  require("waiting type", waiting(Q.ty_of(id, source)));
  require("waiting binding", waiting(Q.binding(source, id)));
  require("waiting sites", waiting(Q.sites(source, id)));
  require("waiting projection", waiting(Q.projection(source, id)));
  require("waiting parent", waiting(Q.parent(source, id)));
  require("waiting entry", waiting(Q.entry_value(source, id)));
  require("waiting analysis", waiting(Q.analysis(source)));
  require("waiting term", waiting(Q.term(source)));
  require("waiting elaboration", waiting(Q.elaboration(source)));
  require("waiting completion", waiting(Q.completion(source)));
  require("waiting problems", waiting(Q.problems(source)));
};

/* A pending inspector must not present old information even for an unchanged id. */
let inspector_waits = (page: Code.Model.t) => {
  let cursor = Code.Model.get_cursor_info(page);
  require("waiting cursor", Option.is_none(cursor.info));
  require("waiting inspector", Option.is_none(cursor.inspected));
  require("waiting entry", Option.is_none(cursor.entry_value));
  require("waiting errors", List.is_empty(cursor.error_ids));
  require(
    "waiting implied hole",
    Option.is_none(
      ImpliedHole.at_caret(~statics=page.statics, page.editor.state.zipper),
    ),
  );
};

let detail = info => (
  Info.id_of(info),
  Info.cls_of(info),
  Info.sort_of(info),
  List.map(Info.marks_of(info), ~f=Mark.Variants.to_name),
  Info.warnings_of(info),
  Info.ancestors_of(info),
);

/* Compare the written term and its scope, without comparing closures in builtins. */
let same_local = (a, b) =>
  Poly.equal(detail(a), detail(b))
  && Option.equal(Equality.syntactic.any, Info.any_of(a), Info.any_of(b))
  && List.equal(
       (x, y) => Id.equal(Ctx.get_id(x), Ctx.get_id(y)),
       Info.ctx_of(a).entries,
       Info.ctx_of(b).entries,
     );

type reference = {
  term: Exp.t,
  info_map: Statics.Map.t,
  elaborated: Exp.t,
};

/* The term, type, and elaboration at each written id match a new check. */
let local_answers = (checked: reference, page: CachedStatics.t, id) => {
  let s = Q.of_cache(page);
  let found = current(page.requested, Q.lookup(id, s));
  let expected = Statics.Map.lookup(id, checked.info_map);
  require("local information", Option.equal(same_local, found, expected));
  require(
    "type",
    Option.equal(
      Equality.syntactic.typ,
      current(page.requested, Q.ty_of(id, s)),
      Statics.Map.ty_of(id, checked.info_map),
    ),
  );
  require(
    "projection",
    Option.equal(
      Equality.syntactic.exp,
      current(page.requested, Q.projection(s, id)),
      Exp.find_by_id(id, checked.elaborated),
    ),
  );
};

/* The parent and the value under a label come from the current written term. */
let enclosing = (checked: reference, page: CachedStatics.t, id) => {
  let source = Q.of_cache(page);
  let parent = Statics.Map.parent_term_of(checked.info_map, id);
  let expected =
    Option.bind(
      Statics.Map.lookup(id, checked.info_map),
      ~f=Info.parent_id_of,
    );
  require(
    "parent",
    Option.equal(
      Id.equal,
      current(page.requested, Q.parent(source, id)),
      expected,
    ),
  );
  require(
    "enclosing syntax",
    Option.equal(
      Equality.syntactic.any,
      current(page.requested, Q.parent_term_of(source, id)),
      parent,
    ),
  );
  require(
    "entry value",
    Option.equal(
      Equality.syntactic.any,
      current(page.requested, Q.entry_value(source, id)),
      Option.bind(parent, ~f=Any.value_at_label(id)),
    ),
  );
};

/* A jump and the other highlighted names must agree with the current scope. */
let names = (checked: reference, page: CachedStatics.t, id) => {
  let map = checked.info_map;
  let s = Q.of_cache(page);
  let expected = Statics.Map.lookup(id, map);
  require(
    "binding",
    Option.equal(
      Id.equal,
      current(page.requested, Q.binding(s, id)),
      Option.bind(expected, ~f=Statics.Map.binding_site_of(map)),
    ),
  );
  require(
    "highlighted names",
    List.equal(
      Id.equal,
      current(page.requested, Q.sites(s, id)),
      Option.value_map(
        expected,
        ~default=[],
        ~f=Statics.Map.var_highlight_ids(map),
      ),
    ),
  );
};

/* Every recorded member highlights the same group except itself. A
   projection can stand for its label and a builtin can be off the page. */
let same_group = (page: CachedStatics.t, id) => {
  let source = Q.of_cache(page);
  let others = id => current(page.requested, Q.sites(source, id));
  let group = id => [id, ...others(id)] |> List.sort(~compare=Id.compare);
  let peers = others(id);
  require("omit the indicated name", !List.mem(peers, id, ~equal=Id.equal));
  let recorded = Id.Map.mem(page.info_map);
  Option.iter(
    List.find(peers, ~f=recorded),
    ~f=other => {
      let members = group(other);
      require(
        "all peers in one group",
        Int.equal(List.length(members), List.length(peers) + 1)
        && List.for_all(peers, ~f=peer =>
             List.mem(members, peer, ~equal=Id.equal)
           ),
      );
      List.iter(members, ~f=site =>
        if (recorded(site)) {
          require(
            "same group from every member",
            List.equal(Id.equal, members, group(site)),
          );
        }
      );
    },
  );
};

/* Errors and warnings retain the checker's order and multiplicity. */
let problems = (checked: reference, page: CachedStatics.t) => {
  let p = current(page.requested, Q.problems(Q.of_cache(page)));
  require(
    "errors",
    List.equal(Id.equal, p.errors, Statics.Map.error_ids(checked.info_map)),
  );
  require(
    "warnings",
    List.equal(
      Id.equal,
      p.warnings,
      Statics.Map.warning_ids(checked.info_map),
    ),
  );
};

/* Check the editor's semantic input without consulting the page's answer
   or the whole-program memo. Histories use the standalone expression editor. */
let check_now = (page: Code.Model.t) => {
  let z = page.editor.state.zipper;
  let term = MakeTerm.from_zip_for_sem(z, ~root=page.editor.root).term;
  let (info_map, elaborated) =
    Statics.mk_uncached((
      Typ.temp(Unknown(SynSwitch)),
      Builtins.ctx_init(Some(Int)),
      term,
      CachedStatics.probe_ids_of_zipper(z),
    ));
  {
    term,
    info_map,
    elaborated,
  };
};

let ids = (page: Code.Model.t) => [
  Id.mk(),
  ...Segment.IDs.all(MakeTerm.semantic_source(page.editor.state.zipper)),
];

/* The source, completion and elaboration describe the same program. */
let program = (checked: reference, page: Code.Model.t) => {
  let source = Q.of_cache(page.statics);
  require(
    "source",
    Equality.syntactic.exp(
      current(page.statics.requested, Q.term(source)),
      checked.term,
    ),
  );
  require(
    "elaboration",
    Equality.syntactic.exp(
      current(page.statics.requested, Q.elaboration(source)),
      checked.elaborated,
    ),
  );
  let snapshot = current(page.statics.requested, Q.completion(source));
  require(
    "completion describes this source",
    Option.exists(snapshot, ~f=s =>
      Poly.equal(
        s.source,
        MakeTerm.semantic_source(page.editor.state.zipper),
      )
    ),
  );
};

/* Every answer after an edit, undo or redo agrees with a fresh check. */
let agreement = (page: Code.Model.t) => {
  let checked = check_now(page);
  program(checked, page);
  problems(checked, page.statics);
  List.iter(
    ids(page),
    ~f=id => {
      local_answers(checked, page.statics, id);
      enclosing(checked, page.statics, id);
      names(checked, page.statics, id);
      same_group(page.statics, id);
    },
  );
};

let prepare = m => {
  Code.StaticsDebounce.force_on_next := true;
  Web.History.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited=true,
    ~dynamics=false,
    Edits.elaborating(m),
  );
};

let observe = ((), _, _, _, m: Web.History.Model.t) => {
  let page = Web.Page.Update.get_editor(m.current);
  if (Option.is_some(page.statics.catch_up)) {
    List.iter(ids(page), ~f=waits(page));
    inspector_waits(page);
    let statics =
      CachedStatics.up_to_date(page.editor.state.zipper, page.statics);
    require(
      "command finishes this request",
      Int.equal(statics.revision, page.statics.requested),
    );
    agreement({
      ...page,
      statics,
    });
  } else {
    agreement(page);
  };
};

/* The first paste establishes a real check. Later keys can outrun it. */
let during_typing = () => {
  let first = ref(true);
  _ => {
    let now = first^;
    first := false;
    now;
  };
};

let text = m =>
  Printer.of_segment(MakeTerm.semantic_source(Edits.zipper(m)));

/* Both the offer and its absence survive a real rename and a trip through history. */
let renamed = (keys, expected, ()) =>
  Test_ItemDrawing.with_debounce(() => {
    let observe_key = (before, key, clipboard, after) => {
      observe((), before, key, clipboard, after);
      switch ((key: Edits.key)) {
      | Tab =>
        Alcotest.(
          check(
            string,
            "actual rename",
            "let m = (lemon=1, x=2) in m.le",
            text(before),
          )
        );
        require(
          "Tab arrived during the pause",
          Option.is_some(
            Web.Page.Update.get_editor(before.current).statics.catch_up,
          ),
        );
        Alcotest.(
          check(string, "Tab uses the current offer", expected, text(after))
        );
      | Undo =>
        require(
          "undo changed the source",
          !String.equal(text(after), expected),
        )
      | Redo =>
        Alcotest.(
          check(string, "redo restored the source", expected, text(after))
        )
      | Edit(_)
      | PasteClipboard => ()
      };
    };
    Edits.run(
      ~prepare,
      ~now=during_typing(),
      ~attempt=_ => (),
      ~observe=observe_key,
      keys @ [Edits.Undo, Redo],
    );
  });

let key = (action, page) => {
  let ui = {
    ...Web.Settings.Model.init,
    core: settings,
  };
  Web.CodeEditable.Update.update(~settings=ui, action, page).model;
};

let load = text =>
  calculate(~is_edited=true, ~statics_mode=Force, model(text));
let type_later = (ch, page) =>
  key(Perform(Insert(ch)), page)
  |> calculate(~is_edited=true, ~statics_mode=Defer);

/* Opening the menu checks the text without moving the caret. */
let menu_offer = () => {
  let edited = load("let abc=1 in a¦") |> type_later("b");
  require("waiting for a check", CachedStatics.outdated(edited.statics));
  let closed = edited |> key(ContextMenu(Open)) |> key(ContextMenu(Close));
  require(
    "menu finished the check",
    !CachedStatics.outdated(closed.statics),
  );
  require("still waiting for an offer", closed.editor.pending_edit);
  let accepted = key(TAB, closed);
  Alcotest.(
    check(
      string,
      "Tab after the menu",
      "let abc=1 in abc",
      Printer.of_segment(
        MakeTerm.semantic_source(accepted.editor.state.zipper),
      ),
    )
  );
};

/* A restored snapshot can outlive its timer. */
let missed_timer = () =>
  Test_ItemDrawing.with_debounce(() => {
    let waiting = load("let abc=1 in a¦") |> type_later("b");
    require("saved a pending edit", CachedStatics.outdated(waiting.statics));
    Code.StaticsDebounce.force_on_next := true;
    let tick =
      Code.StaticsDebounce.consume(~is_edited=false, ~schedule_refresh=() =>
        ()
      );
    ignore(calculate(~is_edited=false, ~statics_mode=tick, waiting));
    require("timer consumed", !Code.StaticsDebounce.pending());
    let restored = calculate(~is_edited=false, ~statics_mode=Normal, waiting);
    require(
      "restored check finished",
      !CachedStatics.outdated(restored.statics),
    );
    Alcotest.(
      check(
        int,
        "saved request",
        waiting.statics.requested,
        restored.statics.revision,
      )
    );
    agreement(restored);
  });

/* The two reads of a nontrivial program must be independent. */
let independent = () => {
  let page = load("let a=1 in a¦");
  let checked = check_now(page);
  require(
    "independent check",
    !phys_equal(page.statics.info_map, checked.info_map)
    && !phys_equal(page.statics.elaborated, checked.elaborated),
  );
};

/* The label in the tuple type and its projection highlight each other. */
let labels = () => {
  let page = load("1:(a=Int)..a¦");
  let s = Q.of_cache(page.statics);
  let highlighted =
    List.filter(ids(page), ~f=id =>
      switch (Q.optional(Q.lookup(id, s))) {
      | Some(InfoLabel(_)) =>
        !List.is_empty(current(page.statics.requested, Q.sites(s, id)))
      | _ => false
      }
    );
  Alcotest.(check(int, "both labels", 2, List.length(highlighted)));
  agreement(page);
};

/* While the table waits, show the written rows without an error banner. */
let waiting_view = (projected: Code.Model.t, waiting: Code.Model.t) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let info = (page: Code.Model.t) => {
    let p = Id.Map.data(page.editor.syntax.projectors) |> List.hd_exn;
    ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=false,
      p,
      ~sample_focus=Sample.Focus.init,
      ~statics=Q.of_cache(page.statics),
      ~dynamics=Dynamics.Map.empty,
    );
  };
  let exp =
    Option.value_exn(
      current(projected.statics.revision, info(projected).elaborated),
    );
  let view_seg: ProjectorBase.View.seg =
      (
        ~background as _=?,
        ~classes as _=?,
        ~text_only as _=?,
        ~bare as _=?,
        _,
        seg,
      ) =>
    Virtual_dom.Vdom.Node.text(Printer.of_segment(seg));
  let view = Test_TableCore.view(~view_seg, exp, info(waiting));
  let node = H.unsafe_convert_exn(view.inline);
  Alcotest.(check(bool, "waiting view", false, view.error));
  Alcotest.(
    check(string, "only written rows", "[(1,2)]", H.inner_text(node))
  );
};

/* A table can get its column names only from the surrounding type. */
let waiting_table = () => {
  let projected =
    load("let t : [(x=Int,y=Int)] = [(1,2)]¦ in t")
    |> key(Perform(Project(SetIndicated(Specific(Table)))))
    |> calculate(~is_edited=true, ~statics_mode=Force);
  let clear = (stage, page: Code.Model.t) => {
    let syntax = page.editor.syntax;
    Alcotest.(check(int, "one table", 1, Id.Map.length(syntax.projectors)));
    Alcotest.(check(int, stage, 0, Id.Map.length(syntax.projector_errors)));
  };
  clear("checked", projected);
  let waiting = projected |> key(Perform(Move(End))) |> type_later(" ");
  require("table pending", CachedStatics.outdated(waiting.statics));
  clear("waiting", waiting);
  waiting_view(projected, waiting);
  clear(
    "refreshed",
    calculate(~is_edited=false, ~statics_mode=Force, waiting),
  );
};

/* A timer may fill the offer for the last edit, never one dismissed by a move. */
let late_offer = () => {
  let waiting = load("let m = (length=1,x=2) in m.l¦") |> type_later("e");
  let arrive = calculate(~is_edited=false, ~statics_mode=Force);
  let offer = (page: Code.Model.t) =>
    TyDi.get_unparsed_buffer(page.editor.state.zipper);
  let moved = key(Perform(Move(Local(Left, ByChar))), waiting);
  Alcotest.(
    check(
      option(string),
      "replacement after the pause",
      Some("ngth"),
      offer(arrive(waiting)),
    )
  );
  Alcotest.(
    check(option(string), "move cancels", None, offer(arrive(moved)))
  );
  let accepted = key(TAB, waiting);
  let text =
    Printer.of_segment(
      MakeTerm.semantic_source(accepted.editor.state.zipper),
    );
  Alcotest.(
    check(
      bool,
      "Tab on a valid prefix",
      true,
      String.is_suffix(text, ~suffix="m.length"),
    )
  );
};

let histories =
  Edits.law(
    ~prepare,
    ~quick=1,
    ~count=60,
    ~cases=Edits.histories_of(~max_blocks=1, ()),
    ~slow_cases=Edits.histories_of(~max_blocks=6, ()),
    ~kinds=["types"],
    ~start=observe,
    ~now=
      key =>
        switch (key) {
        | Edit(Paste(_)) => true
        | _ => false
        },
    "Each answer after an edit, undo or redo agrees with a fresh check",
  )
  |> List.map(~f=((name, speed, run)) =>
       (name, speed, () => Test_ItemDrawing.with_debounce(run))
     );

let tests = (
  "PageStatics",
  [
    Alcotest.test_case(
      "A missing id across a deferred edit",
      `Quick,
      revisions,
    ),
    Alcotest.test_case(
      "Rename and Tab without an offer",
      `Quick,
      renamed(Edits.rename_field @ [Tab], "let m = (lemon=1, x=2) in m.le"),
    ),
    Alcotest.test_case(
      "Rename, retype and Tab before refresh",
      `Quick,
      renamed(Edits.retype_field, "let m = (lemon=1, x=2) in m.lemon"),
    ),
    Alcotest.test_case(
      "The last edit owns the offer until a move",
      `Quick,
      late_offer,
    ),
    Alcotest.test_case(
      "Tab after opening and closing the menu",
      `Quick,
      menu_offer,
    ),
    Alcotest.test_case(
      "Restore an edit after its timer",
      `Quick,
      missed_timer,
    ),
    Alcotest.test_case("Independent check", `Quick, independent),
    Alcotest.test_case("Project a label from a tuple type", `Quick, labels),
    Alcotest.test_case("Table awaiting column names", `Quick, waiting_table),
    ...histories,
  ],
);
