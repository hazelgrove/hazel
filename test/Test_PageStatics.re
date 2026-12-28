open Haz3lcore;
open Language;
module Fuzz = Test_RoundtripFuzz;
module Code = Web.CodeWithStatics;
module Q = PageStatics;

let require = (what, ok) =>
  if (!ok) {
    QCheck.Test.fail_report(what);
  };

let current = (revision, answer) =>
  switch ((answer: Q.answer(_))) {
  | Current(r, value) when Int.equal(r, revision) => value
  | _ => QCheck.Test.fail_report("missing or wrong revision")
  };

/* F2 keeps exactly one name more than highlighting, the one indicated. */
let same_names = (ids, peers) =>
  !List.contains_dup(peers, ~compare=Id.compare)
  && List.for_all(peers, ~f=Id.Set.mem(ids))
  && List.length(Id.Set.to_list(ids)) == List.length(peers)
  + 1;

/* Compare answers with the checker and check the group of names from
   every member. Include ids that are neither binders nor uses. */
let agreement = (~root, z) => {
  let s =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~root,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      z,
    );
  let source = Q.of_cache(s);
  let map = s.info_map;
  let p = current(s.revision, Q.problems(source));
  require(
    "errors",
    List.equal(Id.equal, p.errors, Statics.Map.error_ids(map)),
  );
  require(
    "warnings",
    List.equal(Id.equal, p.warnings, Statics.Map.warning_ids(map)),
  );
  let at = id => {
    let direct = Statics.Map.lookup(id, map);
    let found = current(s.revision, Q.lookup(id, source));
    let facts = info => (
      Info.id_of(info),
      Info.cls_of(info),
      Info.sort_of(info),
      Info.is_error(info),
      Info.is_warning(info),
    );
    require(
      "term",
      Poly.equal(Option.map(found, ~f=facts), Option.map(direct, ~f=facts)),
    );
    require(
      "type",
      Option.equal(
        Typ.equal_with_annotations,
        current(s.revision, Q.ty_of(id, source)),
        Statics.Map.ty_of(id, map),
      ),
    );
    require(
      "binding",
      Option.equal(
        Id.equal,
        current(s.revision, Q.binding(source, id)),
        Option.bind(direct, ~f=Statics.Map.binding_site_of(map)),
      ),
    );
    /* Membership is symmetric. Start at a recorded name, since the
       caret on a projection can be an alias for its label, and a
       builtin binding can live outside this program. */
    let others = id => current(s.revision, Q.sites(source, id));
    let group = id => [id, ...others(id)] |> List.sort(~compare=Id.compare);
    let peers = others(id);
    let direct_site = Option.bind(direct, ~f=Statics.Map.symbol_id(map));
    let answer_site =
      Option.bind(found, ~f=info =>
        current(s.revision, Q.symbol(source, info))
      );
    require(
      "rename target",
      Option.equal(Id.equal, direct_site, answer_site),
    );
    switch (direct_site) {
    | None => require("no highlights without a name", List.is_empty(peers))
    | Some(site) =>
      let ids = current(s.revision, Q.occurrences(source, site));
      require(
        "rename includes every linked occurrence",
        Id.Set.equal(ids, Statics.Map.ids_referencing_binding(map, site)),
      );
      require(
        "rename includes the binder and exactly one more name than highlighting",
        Id.Set.mem(ids, site) && same_names(ids, peers),
      );
    };
    require(
      "never highlight the indicated id",
      !List.mem(peers, id, ~equal=Id.equal),
    );
    Option.iter(
      List.find(peers, ~f=Id.Map.mem(map)),
      ~f=other => {
        let members = group(other);
        require(
          "all the other sites form one group",
          List.length(members) == List.length(peers)
          + 1
          && List.for_all(peers, ~f=peer =>
               List.mem(members, peer, ~equal=Id.equal)
             ),
        );
        List.iter(members, ~f=site =>
          if (Id.Map.mem(map, site)) {
            require(
              "the same group from every member",
              List.equal(Id.equal, members, group(site)),
            );
          }
        );
      },
    );
    require(
      "projection",
      Option.equal(
        Exp.fast_equal_with_annotations,
        current(s.revision, Q.projection(source, id)),
        Exp.find_by_id(id, s.elaborated),
      ),
    );
  };
  List.iter(Id.Map.keys(map), ~f=at);
  at(Id.mk());
};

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
    ~run=Unsettled,
    ~is_dynamic_term=false,
    model,
  );

/* Only checker problems wait. Holes and local projector errors can be
   reported from the pieces even before the check. */
let panel = (~syntax, statics) => {
  let rows =
    ProblemCollection.make_problem_context(
      ~display_warnings=true,
      ~syntax,
      ~statics,
    );
  List.map(
    rows.syntax_error_ids @ rows.static_error_ids @ rows.warning_ids,
    ~f=fst,
  );
};
let shown = (model: Code.Model.t) => {
  let cursor = Code.Model.get_cursor_info(model);
  let z = model.editor.state.zipper;
  require(
    "drawn segment includes the current suggestion",
    Poly.compare(model.editor.syntax.segment, Zipper.unselect_and_zip(z))
    == 0,
  );
  let s = Q.of_cache(model.statics);
  let detail =
    Option.map(~f=info =>
      (
        Info.id_of(info),
        Info.cls_of(info),
        Info.is_error(info),
        Info.is_warning(info),
      )
    );
  let id = Indicated.site(z);
  (
    detail(cursor.info),
    detail(cursor.inspected),
    detail(cursor.entry_value),
    cursor.checking,
    detail(
      ImpliedHole.at_caret(
        ~root=model.editor.root,
        ~statics=model.statics,
        z,
      ),
    ),
    Option.bind(Indicated.index(z), ~f=id =>
      Option.bind(Q.optional(Q.parent(s, id)), ~f=id =>
        Q.optional(Q.definition_body(s, id))
      )
    ),
    Q.marks(s),
    panel(~syntax=model.editor.syntax, model.statics),
    Indicated.binding(z, s),
    Option.value_map(id, ~default=[], ~f=id => Q.display_sites(s, id)),
    TyDi.get_unparsed_buffer(z),
  );
};

/* A deferred check keeps exactly the old rows still in this editor
   outside the changed pieces. A late reply has no such permission. */
let retained_rows = (~syntax, ~previous, st: CachedStatics.t) =>
  switch (st.touched) {
  | None => []
  | Some(ids) =>
    panel(~syntax, previous)
    |> List.filter(~f=id => !CachedStatics.Touched.mem(ids, id))
  };

/* Compare an explicit negative lookup too when the caret has no term. */
let same_after_refresh = (~id, arrived, now) => {
  let answer = (query, st: CachedStatics.t) =>
    current(st.requested, query(Q.of_cache(st)));
  let projection = source => Q.projection(source, id);
  let ty = source => Q.ty_of(id, source);
  require(
    "projection after refresh",
    Option.equal(
      Exp.fast_equal_with_annotations,
      answer(projection, arrived),
      answer(projection, now),
    ),
  );
  require(
    "type after refresh",
    Option.equal(Typ.equal, answer(ty, arrived), answer(ty, now)),
  );
};

/* A real deferred edit has the old evidence and the new zipper. Changes
   of probe ids can force an immediate check, so also deliver the old
   response explicitly against the new request. */
let delayed = (~root, previous, z) => {
  let model = Code.Model.mk(~statics=previous, Editor.Model.mk(~root, z));
  let now = calculate(~is_edited=true, ~statics_mode=Force, model);
  let waiting = calculate(~is_edited=true, ~statics_mode=Defer, model);
  let arrived = calculate(~is_edited=false, ~statics_mode=Force, waiting);
  let late = {
    ...previous,
    requested: now.statics.requested,
  };
  let blank = (st: CachedStatics.t) => {
    let source = Q.of_cache(st);
    let id =
      Option.value(Indicated.site(z), ~default=Exp.rep_id(previous.term));
    let hidden = (answer: Q.answer(_)) =>
      switch (answer) {
      | Pending(r) => Int.equal(r, st.requested)
      | Current(_)
      | Not_asked => false
      };
    let cursor =
      Code.Model.get_cursor_info({
        ...model,
        statics: st,
      });
    require(
      "old cursor or marks",
      Option.is_none(cursor.info)
      && Option.is_none(cursor.inspected)
      && Option.is_none(cursor.entry_value)
      && Option.is_some(cursor.checking)
      && List.is_empty(Q.marks(source).errors)
      && List.is_empty(Q.marks(source).warnings)
      && List.equal(
           Id.equal,
           retained_rows(~syntax=waiting.editor.syntax, ~previous, st),
           panel(~syntax=waiting.editor.syntax, st),
         )
      && Option.is_none(ImpliedHole.at_caret(~root, ~statics=st, z)),
    );
    require(
      "old answer",
      hidden(Q.completion(source))
      && hidden(Q.lookup(id, source))
      && hidden(Q.sites(source, id))
      && hidden(Q.occurrences(source, id))
      && hidden(Q.binding(source, id))
      && hidden(Q.problems(source))
      && hidden(Q.projection(source, id)),
    );
  };
  blank(late);
  if (CachedStatics.outdated(waiting.statics)) {
    blank(waiting.statics);
    ignore(
      current(
        waiting.statics.requested,
        Q.problems(Q.of_cache(arrived.statics)),
      ),
    );
  };
  if (!Poly.equal(shown(arrived), shown(now))) {
    QCheck.Test.fail_reportf(
      "display differs at %s in %S",
      Sort.show(root),
      Printer.of_segment(now.editor.syntax.segment),
    );
  };
  same_after_refresh(
    ~id=Option.value_or_thunk(Indicated.site(z), ~default=Id.mk),
    arrived.statics,
    now.statics,
  );
  now.statics;
};

let page_programs = (~root) => {
  let table = rows =>
    "let r : [(a=Int, b=Int)] = "
    ++ rows
    ++ (Sort.equal(root, Mod) ? "; r" : " in r");
  Array.append(
    Fuzz.item_programs(~root),
    [|table("[(1, 2)]"), table("^^fold([(1, 2)])")|],
  );
};

let cases =
  Fuzz.edits(
    ~steps=QuickAndSlow.is_quick_run ? 1 : 5,
    QCheck.int_bound(
      QuickAndSlow.is_quick_run
        ? 6 : Array.length(page_programs(~root=Exp)) - 1,
    ),
  );
/* A wide edit can type a whole definition. Exercise one key per draw
   in the quick run and preserve whole sequences in the full laws. */
let page_edit = n =>
  QuickAndSlow.is_quick_run ? [Fuzz.wide_action_of(n)] : Fuzz.wide_edit(n);

let through_edits = (check, (start, left, actions)) => {
  List.iter(
    [Sort.Exp, Mod],
    ~f=root => {
      let observe = check(~root);
      let programs = page_programs(~root);
      ignore(
        Fuzz.edited(
          ~root,
          ~load=Test_IncrementalLaw.load,
          ~observe=(_, z) => observe(z),
          programs,
          ~edit=page_edit,
          (start mod Array.length(programs), left, actions),
        ),
      );
    },
  );
  true;
};

/* The selection can survive a change of typing context. Both contexts
   have a completion for "le", but only one offers "length". */
let tab = () => {
  let offer = label => {
    let z =
      Test_Editing.parse_zipper("let m = (" ++ label ++ "=1,x=2) in m.le¦");
    calculate(
      ~is_edited=true,
      ~statics_mode=Force,
      Code.Model.mk(Editor.Model.mk(~root=Exp, z)),
    );
  };
  let old = offer("length");
  let fresh = offer("lemon");
  let z = fresh.editor.state.zipper;
  let stale = {
    ...z,
    selection: old.editor.state.zipper.selection,
  };
  let accept = zipper =>
    Perform.go(
      ~root=Exp,
      ~settings,
      ~statics=fresh.statics,
      ~syntax=fresh.editor.syntax,
      Buffer(Accept),
      {
        zipper,
        col_target: None,
      },
    );
  Alcotest.(
    check(
      option(string),
      "old offer",
      Some("ngth"),
      TyDi.get_unparsed_buffer(stale),
    )
  );
  Alcotest.(
    check(
      option(string),
      "new offer",
      Some("mon"),
      TyDi.get_unparsed_buffer(z),
    )
  );
  require("current Tab", Result.is_ok(accept(z)));
  require("stale Tab", Result.is_error(accept(stale)));
};

/* Tab can arrive in the same burst as the 'e'. It must do what it
   would have done if the check had finished between the two keys. */
let fast_tab = () => {
  let ui = {
    ...Web.Settings.Model.init,
    core: settings,
  };
  let key = (action, model) =>
    Web.CodeEditable.Update.update(~settings=ui, action, model).model;
  let start =
    Test_Editing.parse_zipper("let m = (length=1,x=2) in m.l¦")
    |> Editor.Model.mk(~root=Exp)
    |> Code.Model.mk
    |> calculate(~is_edited=true, ~statics_mode=Force);
  let typed = key(Perform(Insert("e")), start);
  let commit = mode => {
    let model = calculate(~is_edited=true, ~statics_mode=mode, typed);
    let result = key(TAB, model);
    Printer.of_segment(MakeTerm.semantic_source(result.editor.state.zipper));
  };
  let preview = calculate(~is_edited=true, ~statics_mode=Defer, typed);
  Alcotest.(
    check(
      option(string),
      "visible before Tab",
      Some("ngth"),
      TyDi.get_unparsed_buffer(preview.editor.state.zipper),
    )
  );
  let immediate = commit(Force);
  require(
    "accepted length",
    String.is_suffix(immediate, ~suffix="m.length"),
  );
  Alcotest.(check(string, "Tab during debounce", immediate, commit(Defer)));
};

/* The check comes without a key: the suggestion that it allows has to come
   with it. */
let late_offer = () => {
  let offered = (model: Code.Model.t) =>
    TyDi.get_unparsed_buffer(model.editor.state.zipper);
  let waiting =
    Test_Editing.parse_zipper("let m = (length=1,x=2) in m.le¦")
    |> Editor.Model.mk(~root=Exp)
    |> Code.Model.mk(
         ~statics={
           ...CachedStatics.empty,
           requested: CachedStatics.fresh_revision(),
         },
       )
    |> calculate(~is_edited=true, ~statics_mode=Defer);
  Alcotest.(check(option(string), "while waiting", None, offered(waiting)));
  let arrived = calculate(~is_edited=false, ~statics_mode=Force, waiting);
  Alcotest.(
    check(option(string), "with the check", Some("ngth"), offered(arrived))
  );
};

/* The result of a run can arrive when an edit is waiting for its check. If
   the edit means nothing, as a space does, no other run follows: what the
   result brings must be complete. */
let theorem_context = () => {
  module Live = Test_Evaluator_ProbeFocus.Live;
  let autoprobe_mode = AutoProbe.Off;
  let has_a = (t: Live.t) =>
    switch (Id.Map.data(t.cell.result.theorems.thm_map)) {
    | [{ ctx, _ }] =>
      Option.is_some(
        Ctx.lookup_var(Util.Calc.get_saved(Ctx.empty, ctx), "a"),
      )
    | _ => Alcotest.fail("expected one theorem")
    };
  let t =
    Live.load(~autoprobe_mode, "let a = 1 in\ntheorem t = a == a in\na + 2");
  Alcotest.(check(bool, "at first", true, has_a(t)));
  let t =
    t
    |> Live.caret_to(2, 5)
    |> Live.act(~autoprobe_mode, Insert("3"))
    |> Live.act(~autoprobe_mode, ~statics_mode=Defer, Insert(" "))
    |> Live.finish(~autoprobe_mode);
  Alcotest.(check(bool, "while the check waits", true, has_a(t)));
  let t =
    Live.calculate(~autoprobe_mode, ~statics_mode=Force, ~is_edited=false, t);
  Alcotest.(check(bool, "after the check", true, has_a(t)));
};

let awaiting_edit = (~root=Sort.Exp, code) => {
  let start =
    Test_Editing.caret_at(~root, code)
    |> Editor.Model.mk(~root)
    |> Code.Model.mk
    |> calculate(~is_edited=true, ~statics_mode=Force);
  let edit = (m: Code.Model.t) =>
    Web.CodeEditable.Update.update(
      ~settings={
        ...Web.Settings.Model.init,
        core: settings,
      },
      Perform(Insert("a")),
      m,
    ).
      model
    |> calculate(~is_edited=true, ~statics_mode=Defer);
  (start, edit(edit(start)));
};
/* Edit either of two unbound names. Exactly the other one stays marked. */
let sibling_marks = (~root, edit, keep) => {
  let source = Fuzz.programs_with_tests(~root)[1];
  let (start, waiting) =
    awaiting_edit(
      ~root,
      String.substr_replace_first(source, ~pattern=edit, ~with_=edit ++ "¦"),
    );
  let tile = name =>
    Test_Editing.find_tiles_by_label(
      [name],
      Zipper.zip(start.editor.state.zipper),
    )
    |> List.hd_exn
    |> Tile.to_piece
    |> Piece.id;
  let original = start.statics.error_ids;
  require(
    "both unbound names are errors",
    List.length(original) == 2
    && List.mem(original, tile(edit), ~equal=Id.equal)
    && List.mem(original, tile(keep), ~equal=Id.equal),
  );
  let source = Q.of_cache(waiting.statics);
  require(
    "only the other error stays marked",
    Q.pending(source)
    && List.equal(Id.equal, Q.display_marks(source).errors, [tile(keep)]),
  );
};
let calm_marks = () => {
  let (two, changed) = awaiting_edit("let x = (other, bad¦) in x");
  require(
    "a sibling in the edited definition stays marked",
    List.length(two.statics.error_ids) == 2
    && List.length(Q.display_marks(Q.of_cache(changed.statics)).errors) == 1,
  );
  let (start, waiting) =
    awaiting_edit("let y : Int = true in let b : Int = false¦ in b + y");
  let source = Q.of_cache(waiting.statics);
  let marks = Q.display_marks(source);
  require(
    "two errors originally",
    List.length(start.statics.error_ids) == 2,
  );
  require(
    "only the untouched definition stays marked",
    Q.pending(source)
    && List.length(marks.errors) == 1
    && List.equal(
         Id.equal,
         panel(~syntax=waiting.editor.syntax, waiting.statics),
         marks.errors,
       )
    && List.is_empty(Q.marks(source).errors),
  );
};
/* A module's header and each member have independent decoration. */
let module_marks = () => {
  let (start, waiting) =
    awaiting_edit("module M¦ = { let x : Int = true; let y = 2 } in M.y");
  let id = Option.value_exn(Indicated.site(start.editor.state.zipper));
  let source = Q.of_cache(waiting.statics);
  require(
    "module originally highlighted",
    !List.is_empty(Q.display_sites(Q.of_cache(start.statics), id)),
  );
  require(
    "hide changed module name",
    List.is_empty(Q.display_sites(source, id)),
  );
  require(
    "keep its member's error",
    List.length(Q.display_marks(source).errors) == 1,
  );
  /* Replace the entire module while the edit to its name is waiting.
     The old first piece is the same, but now x must disappear too. */
  let removed = {
    ...waiting.statics,
    touched: Q.touched(~root=Exp, Zipper.init(), waiting.statics),
  };
  require(
    "removing the whole module hides its member's error",
    List.is_empty(Q.display_marks(Q.of_cache(removed)).errors),
  );
};
let moved_offer = () => {
  let ui = {
    ...Web.Settings.Model.init,
    core: settings,
  };
  let key = (action, m) =>
    Web.CodeEditable.Update.update(~settings=ui, action, m).model;
  let moved =
    Test_Editing.parse_zipper("let length = 1 in le + 2¦ + ?")
    |> Editor.Model.mk(~root=Exp)
    |> Code.Model.mk
    |> calculate(~is_edited=true, ~statics_mode=Force)
    |> key(Perform(Insert("3")))
    |> calculate(~is_edited=true, ~statics_mode=Defer)
    |> key(Perform(Test_Editing.move_point(~col=20, ())))
    |> calculate(~is_edited=false, ~statics_mode=Defer);
  let arrived = calculate(~is_edited=false, ~statics_mode=Force, moved);
  Alcotest.(
    check(
      option(string),
      "no offer after moving",
      None,
      TyDi.get_unparsed_buffer(arrived.editor.state.zipper),
    )
  );
  let tabbed = key(TAB, moved);
  let text = (m: Code.Model.t) =>
    Printer.of_segment(MakeTerm.semantic_source(m.editor.state.zipper));
  Alcotest.(
    check(string, "no invisible acceptance", text(moved), text(tabbed))
  );
};
let pending_inspector = () => {
  let check = (code, expected) => {
    let m =
      Test_Editing.parse_zipper(code)
      |> Editor.Model.mk(~root=Exp)
      |> Code.Model.mk
      |> calculate(~is_edited=true, ~statics_mode=Defer);
    let cursor =
      Code.Model.get_cursor_info(m) |> Web.Cursor.map(_ => assert(false));
    let shown =
      Web.CursorInspector.view(
        ~globals=
          Web.Globals.Model.init(~settings=Web.Settings.Model.init, ()),
        cursor,
      )
      |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
      |> Virtual_dom_test_helpers.Node_helpers.inner_text;
    require(
      shown,
      String.is_substring(shown, ~substring=expected)
      && !String.is_substring(shown, ~substring="Whitespace"),
    );
  };
  check("let x = 1 in x¦", "Variable reference");
  check("123¦", "Number literal");
  check("let m = (length=1,x=2) in m.le¦", "Label");
};
/* One evaluation is already in flight when a new edit defers checking.
   Run the same edit both ways. Deliver the result before or after a move
   to another word, and sometimes move back. */
let tails =
  QuickAndSlow.is_quick_run ? [|""|] : Fuzz.item_programs(~root=Exp);
let interleaved = {
  module Live = Test_Evaluator_ProbeFocus.Live;
  let act = Live.act(~autoprobe_mode=Off);
  let finish = Live.finish(~autoprobe_mode=Off);
  let code = tail => {
    let views = "(^^probe_drawer(length), ^^table([(x=1,y=2)]), ^^livelit(^slider(50)))";
    "let length = 1 in\nlet miss = le in\n"
    ++ (
      String.is_empty(tail)
        ? views : "let views = " ++ views ++ " in\n" ++ tail
    );
  };
  let point = (row, col) => Action.Move(Point(Live.point(row, col), None));
  let started =
    Array.map(tails, ~f=tail =>
      lazy(
        Live.load(
          ~autoprobe_mode=Off,
          ~parse=
            PersistentZipper.parse_text(~root=Exp, ~source="delayed check"),
          code(tail),
        )
        |> act(point(0, 14))
        |> act(Insert("2"))
      )
    );
  ((i, (digit, moves, deliver_first))) => {
    let start = Lazy.force(started[i]);
    let before = {
      ...start,
      queued: ref(start.queued^),
    };
    let syntax = (t: Live.t) => t.cell.editor.editor.syntax;
    let same_layout = (a, b) =>
      Id.Map.equal(Poly.equal, syntax(a).shape_map, syntax(b).shape_map)
      && Id.Map.equal(
           Int.equal,
           syntax(a).refractor_rows,
           syntax(b).refractor_rows,
         );
    let marks = (t: Live.t) =>
      Q.display_marks(Q.of_cache(t.cell.editor.statics));
    require("open drawer", !Id.Map.is_empty(syntax(before).refractor_rows));
    require(
      "table and livelit",
      Id.Map.length(syntax(before).shape_map) >= 2,
    );
    require("marked definitions", !List.is_empty(marks(before).errors));
    require("result in flight", !List.is_empty(before.queued^));
    let progress = (t: Live.t) =>
      Web.EvalResult.Model.pending_eval_ids(
        ~statics=Q.of_cache(t.cell.editor.statics),
        t.cell.result,
      );
    require("show the current run", !Id.Map.is_empty(progress(before)));
    let edit = (t: Live.t, mode) =>
      act(~statics_mode=mode, Insert(Int.to_string(digit)), t);
    let move = t =>
      switch (moves) {
      | 0 => t
      | 1 => act(point(1, 13), t)
      | _ => t |> act(point(1, 13)) |> act(point(0, 16))
      };
    let immediate =
      edit(
        {
          ...before,
          queued: ref([]),
        },
        Force,
      )
      |> move;
    let stable = (t: Live.t) => {
      let q = Q.of_cache(t.cell.editor.statics);
      require("pending", Q.pending(q));
      require(
        "no progress from the previous program",
        Id.Map.is_empty(progress(t)),
      );
      require("layout while waiting", same_layout(before, t));
      require("untouched marks", Poly.equal(marks(before), marks(t)));
      List.iter(marks(t).errors, ~f=id =>
        require(
          "no command evidence",
          Option.is_none(Q.optional(Q.lookup(id, q)))
          && Option.is_none(Q.optional(Q.binding(q, id))),
        )
      );
      t;
    };
    let waiting = edit(before, Defer) |> stable;
    /* A run without samples (for example an interrupted run) can also
       arrive while waiting. Do not collapse the drawer in that frame. */
    ignore(
      Live.time_out(
        ~autoprobe_mode=Off,
        {
          ...waiting,
          queued: ref(waiting.queued^),
        },
      )
      |> stable,
    );
    let waiting =
      deliver_first
        ? waiting |> finish |> stable |> move |> stable
        : waiting |> move |> stable |> finish |> stable;
    let arrived =
      Live.calculate(
        ~autoprobe_mode=Off,
        ~is_edited=false,
        ~statics_mode=Force,
        waiting,
      );
    require("same layout after arrival", same_layout(arrived, immediate));
    require(
      "arrival after a move or result",
      Poly.equal(shown(arrived.cell.editor), shown(immediate.cell.editor)),
    );
    true;
  };
};

/* A vanished or re-spelled token cannot keep its old decoration.
   Compare the two sources directly, independently of the item diff. */
let removed_tokens_are_hidden = (before, after, touched) => {
  let single =
    EditingPrelude.find_tiles(tile =>
      Option.is_some(Tile.single_token(tile))
    );
  let tokens = single(after);
  List.iter(
    single(before),
    ~f=old => {
      let kept =
        List.exists(tokens, ~f=t =>
          Id.equal(old.id, t.id) && Tile.has_label(t, Tile.label(old))
        );
      if (!kept) {
        require(
          "hide the old spelling " ++ String.concat(Tile.label(old)),
          Option.exists(touched, ~f=set =>
            CachedStatics.Touched.mem(set, old.id)
          ),
        );
      };
    },
  );
};

/* While several edits await one check, the hidden ids must be the
   union of the ids each edit hides relative to that check. */
let accumulated = (~root) => {
  let waiting = ref(None);
  z =>
    switch (waiting^) {
    | None =>
      waiting :=
        Some(
          CachedStatics.init(
            ~settings,
            ~root,
            ~stitch=Fn.id,
            ~is_dynamic_term=false,
            z,
          ),
        )
    | Some(st) =>
      let checked =
        Segment.IDs.all(Option.value_exn(st.completion).source)
        |> List.dedup_and_sort(~compare=Id.compare);
      let keys = set =>
        List.filter(checked, ~f=id =>
          Option.exists(set, ~f=t => CachedStatics.Touched.mem(t, id))
        );
      let previous = keys(st.touched);
      let touched = Q.touched(~root, z, st);
      removed_tokens_are_hidden(
        Option.value_exn(st.completion).source,
        MakeTerm.semantic_source(z),
        touched,
      );
      let alone =
        Q.touched(
          ~root,
          z,
          {
            ...st,
            touched: None,
          },
        );
      require(
        "hidden ids across an edit sequence",
        List.equal(
          Id.equal,
          keys(touched),
          List.dedup_and_sort(previous @ keys(alone), ~compare=Id.compare),
        ),
      );
      require(
        "previous decorations unchanged",
        List.equal(Id.equal, previous, keys(st.touched)),
      );
      waiting :=
        Some({
          ...st,
          touched,
        });
    };
};
/* A stack is a collection of views of one answer. Read the problems at
   their actual outline rows, the marks in each open pane, and the F2
   field both at the caret and on a declaration away from it. */
let readers = (model: Code.Model.t) => {
  open Web;
  let { editor, statics, _ }: CodeWithStatics.Model.t = model;
  let { syntax, root, _ }: Haz3lcore.Editor.t = editor;
  let entries = Outline.build(~root, Outline.create(), syntax.segment);
  let paths = EntryPath.update(EntryPath.empty, entries);
  let problems =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: None,
          sources: [
            {
              syntax,
              statics,
            },
          ],
        },
      ],
    );
  let evaluation = EvalResult.Model.init;
  let marks =
    OutlineTree.request(
      ~program=CompletionQuery.engine_seg(~syntax, editor.state.zipper),
      ~paths,
      ~problems,
      ~statics,
      ~evaluation,
      OutlineTree.empty,
    );
  let rec flatten = rows =>
    List.concat_map(rows, ~f=(e: Outline.entry) =>
      [e, ...flatten(e.children)]
    );
  let rows = flatten(entries);
  let counts =
    List.map(rows, ~f=e =>
      (
        OutlineTree.errors(marks, ~folded=false, e),
        OutlineTree.errors(marks, ~folded=true, e),
      )
    );
  let field = row => RenameField.start(row, editor, statics);
  let row =
    List.find_map(rows, ~f=(e: Outline.entry) =>
      switch (e.kind) {
      | Value
      | Function
      | Type => Some(e.id)
      | _ => None
      }
    );
  let stack =
    CellStack.restore(List.map(entries, ~f=(e: Outline.entry) => e.id));
  let panes =
    CellStack.refresh(
      stack,
      {
        editor: model,
        result: evaluation,
      },
    ).
      panes;
  let cells =
    List.map(
      panes,
      ~f=((id, p: CodeWithStatics.Model.t)) => {
        let info = Q.of_cache(p.statics);
        (
          id,
          Q.display_marks(info),
          panel(~syntax=p.editor.syntax, p.statics),
        );
      },
    );
  (counts, cells, field(None), Option.map(row, ~f=id => field(Some(id))));
};

/* The page sometimes asks for extra candidates to place probes. A
   normal question must cover every other reader without that help. */
type purpose =
  | Ordinary
  | Probing;

let ask = (purpose, previous, editor) => {
  let q = PageReply.question(editor);
  switch (purpose) {
  | Ordinary => {
      ...q,
      previous,
    }
  | Probing => {
      ...q,
      previous,
      check_only: true,
      probe_sites: Some([]),
    }
  };
};

/* Check both terminal messages. Arbitrary edits can make a loop, so
   stop evaluation after a slice. The check is compared even then. */
let check_replies = (~purpose, ~request_id, messages) => {
  let checks = ref([]);
  let results = ref(0);
  List.iter(messages, ~f=(m: WorkerServer.ServerMessage.t) =>
    switch (m) {
    | Checked({ request_id: id, key: "", reply: Some(reply) })
        when id == request_id =>
      checks := [reply, ...checks^]
    | Result(r) when r.request_id == request_id =>
      incr(results);
      require(
        "the result belongs to the question",
        switch (purpose, r.response, r.value_answer) {
        | (Probing, [], None)
        | (Ordinary, [("", Ok(_))], Some(_))
        | (Ordinary, [("", Error(Timeout))], None) => true
        | (Ordinary, [("", Error(e))], _) =>
          QCheck.Test.fail_report(ProgramResult.show_error(e))
        | _ => false
        },
      );
    | Checked(_)
    | Result(_)
    | NeedFull(_) => QCheck.Test.fail_report("wrong revision or key")
    | Ack(_)
    | Stream(_)
    | Checking(_)
    | Coverage(_) => ()
    }
  );
  require("one result", results^ == 1);
  switch (checks^) {
  | [reply] => reply
  | _ => QCheck.Test.fail_report("expected one type answer")
  };
};

/* Ctx.entries is already in the reader's scope order. Only the
   allocator's identities in freshly instantiated types may differ. */
let same_entry = (a: Ctx.entry, b: Ctx.entry) =>
  phys_equal(a, b)
  || (
    switch (a, b) {
    | (VarEntry(x), VarEntry(y))
    | (ConstructorEntry(x), ConstructorEntry(y)) =>
      Typ.equal_with_annotations(x.typ, y.typ)
      && Option.equal(Typ.equal_with_annotations, x.stands_for, y.stands_for)
      && Poly.equal(
           {
             ...x,
             typ: y.typ,
             stands_for: y.stands_for,
           },
           y,
         )
    | (
        TVarEntry({ kind: Singleton(t), _ } as x),
        TVarEntry({ kind: Singleton(u), _ } as y),
      ) =>
      Typ.equal_with_annotations(t, u)
      && Poly.equal(
           {
             ...x,
             kind: y.kind,
           },
           y,
         )
    | _ => Poly.equal(a, b)
    }
  );

let same_scope = (x, y) => {
  let (a, b) = (Info.ctx_of(x), Info.ctx_of(y));
  Poly.equal(Info.cls_of(x), Info.cls_of(y))
  && Id.equal(Info.id_of(x), Info.id_of(y))
  && Sort.equal(Info.sort_of(x), Info.sort_of(y))
  && Poly.equal(a.use_mode, b.use_mode)
  && a.size == b.size
  && List.equal(same_entry, a.entries, b.entries);
};

/* Ask by the caret's site, including negative answers, independently
   of which details the worker happened to send. */
let indicated_answers = (~z, ~request_id, local, remote) =>
  Option.iter(
    Indicated.site(z),
    ~f=id => {
      require(
        "highlight group at the caret",
        List.equal(
          Id.equal,
          Q.display_sites(local, id),
          current(request_id, Q.sites(remote, id)),
        ),
      );
      require(
        "definition at the caret",
        Option.equal(
          Id.equal,
          Q.optional(Q.binding(local, id)),
          current(request_id, Q.binding(remote, id)),
        ),
      );
      require(
        "scope at the caret",
        Option.equal(
          same_scope,
          Q.optional(Q.lookup(id, local)),
          current(request_id, Q.lookup(id, remote)),
        ),
      );
    },
  );

/* Both probe commands must leave the same targets, focus and selection
   as a full check, including when the selection has no syntax root. */
let same_toggles = (~syntax, z, local, remote) => {
  let compare = (name, action) => {
    let toggle = statics => ProbePerform.go(~statics, ~syntax, action, z);
    let expected = toggle(local);
    let actual = toggle(remote);
    require(
      name,
      Refractors.equal(expected.refractors, actual.refractors)
      && Selection.equal(expected.selection, actual.selection),
    );
  };
  compare("type probe toggle", ToggleStatics);
  compare("value probe toggle", ToggleManual);
};

/* Ask the live probe placement code about both maps. */
let probe_answers = (~purpose, ~z, now: Code.Model.t, statics) => {
  let probes = st => {
    let info_map = Q.of_cache(st);
    let current = AutoProbePerform.current_toplevel_def(info_map, z);
    let rows =
      Option.map(current, ~f=id =>
        (
          ProbePerform.function_sugar_param_anchors(info_map, id),
          ProbeTargets.ids_from_term(
            ~syntax=now.editor.syntax,
            ~info_map,
            id,
          ),
        )
      );
    let indicated =
      Option.map(Indicated.index(z), ~f=id =>
        ProbeTargets.target_subterm_ids(id, info_map)
      );
    (current, rows, indicated);
  };
  switch (purpose) {
  | Probing =>
    require(
      "probe and parameter anchors and lines",
      Poly.equal(probes(statics), probes(now.statics)),
    );
    same_toggles(
      ~syntax=now.editor.syntax,
      z,
      Q.of_cache(now.statics),
      Q.of_cache(statics),
    );
  | Ordinary => ()
  };
  require(
    "exact leaves waiting for evaluation",
    Id.Map.equal(
      Unit.equal,
      Q.pending_eval_ids(Q.of_cache(statics)),
      switch (purpose) {
      | Ordinary => EvalWorklist.pending_ids(now.statics.info_map)
      | Probing => Id.Map.empty
      },
    ),
  );
};
/* Compare what the open editor, its cells, outline and rename field read. */
let reader_answers = (now, arrived) => {
  let (counts, cells, caret, row) = readers(now);
  let (counts2, cells2, caret2, row2) = readers(arrived);
  require("outline error counts", Poly.equal(counts, counts2));
  require("cell marks", Poly.equal(cells, cells2));
  require("F2 at caret", Poly.equal(caret, caret2));
  require("F2 on row", Poly.equal(row, row2));
};

/* A borrowed space has a context, never a term of its own. */
let selected_details = (now: Code.Model.t, statics: CachedStatics.t, remote) => {
  let cursor = Code.Model.get_cursor_info(now);
  Id.Map.iteri(statics.info_map, ~f=(~key, ~data) =>
    switch (data) {
    | Info.Secondary(_) =>
      require(
        "borrowed context is not a term",
        switch (Q.lookup(key, remote)) {
        | Not_asked => true
        | _ => false
        },
      );
      require(
        "virtual cursor scope",
        Option.equal(same_scope, cursor.info, Some(data)),
      );
    | _ =>
      require(
        "ancestors of a selected detail",
        Option.exists(Statics.Map.lookup(key, now.statics.info_map), ~f=info =>
          List.equal(
            Id.equal,
            Info.all_ancestors_of(info),
            Info.all_ancestors_of(data),
          )
        ),
      )
    }
  );
};

/* Ask the checker about this particular detail, even if a second
   term owns the lookup at its representative id. */
let detail_type = info => {
  let id = Info.id_of(info);
  Statics.Map.ty_of(id, Id.Map.singleton(id, info));
};
let same_typed_detail = (a, b) =>
  same_scope(a, b)
  && Option.equal(
       Typ.equal_with_annotations,
       detail_type(a),
       detail_type(b),
     );

/* The expression under the cursor and its representative need not
   have the same sort. In the unfinished binder let {;##h = 1 the
   indicated expression can have a pattern as its representative.
   Compare each reader with itself on the other check, and each lookup
   with the lookup at that same address. */
let cursor_answers = (~request_id, now, arrived, local, remote) => {
  let cursor = Code.Model.get_cursor_info(now);
  let actual = Code.Model.get_cursor_info(arrived);
  let compare = (name, expected, found) => {
    require(
      "typed scope of " ++ name,
      Option.equal(same_typed_detail, expected, found),
    );
    switch (expected) {
    | Some(Secondary(_))
    | None => ()
    | Some(info) =>
      let id = Info.id_of(info);
      require(
        "typed scope at the representative of " ++ name,
        Option.equal(
          same_typed_detail,
          Q.optional(Q.lookup(id, local)),
          current(request_id, Q.lookup(id, remote)),
        ),
      );
      require(
        "type at the representative of " ++ name,
        Option.equal(
          Typ.equal,
          Q.optional(Q.ty_of(id, local)),
          current(request_id, Q.ty_of(id, remote)),
        ),
      );
    };
  };
  compare("indicated term", cursor.info, actual.info);
  compare("inspected term", cursor.inspected, actual.inspected);
  compare("entry value", cursor.entry_value, actual.entry_value);
};

/* Check token colours, including every highlighted name. */
let colours = (~z, ~source, ~request_id, local, remote) => {
  let refined = info_map =>
    List.map(Segment.IDs.all(source), ~f=id =>
      Q.refine_sort(~info_map, ~id, Drv(Exp))
    );
  require(
    "derivation token colours",
    Poly.equal(refined(local), refined(remote)),
  );
  List.iter(
    Option.value_map(Indicated.site(z), ~default=[], ~f=id =>
      Q.display_sites(local, id)
    ),
    ~f=id =>
    require(
      "highlight sort",
      Option.equal(
        Sort.equal,
        Q.optional(Q.sort(local, id)),
        current(request_id, Q.sort(remote, id)),
      ),
    )
  );
};

let menu = (z, info_map) =>
  Web.ContextMenu.get_all_items(
    ~takes=Web.CellEditor.Update.takes(Editable),
    ~info_map,
    z,
  );

/* A menu or a keyboard command can project either the selection or
   the indicated expression, including the one inside a projector. */
let projection_answers = (~z, ~request_id, now: Code.Model.t, local, remote) => {
  require("context menu", Poly.equal(menu(z, local), menu(z, remote)));
  /* The keyboard can also ask at a member without a menu row. */
  Option.iter(Indicated.index(z), ~f=id =>
    require(
      "type probe available at the same piece",
      Bool.equal(
        ProbePerform.can_statics(id, local),
        ProbePerform.can_statics(id, remote),
      ),
    )
  );
  /* Both the selection menu and existing projectors read projections. */
  let same_projection = id =>
    require(
      "projected expression",
      Option.equal(
        Exp.fast_equal_with_annotations,
        current(now.statics.revision, Q.projection(local, id)),
        current(request_id, Q.projection(remote, id)),
      ),
    );
  if (!Selection.is_empty(z.selection) && !Selection.is_buffer(z.selection)) {
    Option.iter(
      Segment.root_id_opt(z.selection.content),
      ~f=same_projection,
    );
  };
  Option.iter(Indicated.site(z), ~f=id =>
    Option.iter(
      Q.optional(Q.lookup_exp(id, local)),
      ~f=info => {
        let raw =
          switch (info.user_term.term) {
          | Projector(_, inner) => inner
          | _ => info.user_term
          };
        /* A selection is not required. If the command can only start
           with elaboration, it must get the actual elaborated expression. */
        let table = elaborated =>
          ProjectorPerform.init_model(Table, Exp(raw), ~elaborated);
        if (Option.is_none(table(Q.empty)) && Option.is_some(table(local))) {
          same_projection(Exp.rep_id(raw));
        };
      },
    )
  );
  Id.Map.iter(now.editor.syntax.projectors, ~f=p =>
    Option.iter(ProjectorInfo.projection_id(p), ~f=same_projection)
  );
};

/* Even a field the current view does not display must survive a
   difference. Compare one and the same full answer to avoid fresh ids. */
let exact_difference = (base, question, checked) =>
  Option.iter(
    base,
    ~f=((_, previous) as before) => {
      let full = PageReply.answer(~base=previous, question, checked);
      let patch = PageReply.difference(before, full) |> Test_EditReplay.copy;
      let expanded =
        Option.value_exn(PageReply.expand(Some(before), patch));
      /* Map trees can have different shapes for the same bindings.
         Compare the public data of both complete answers. */
      require(
        "every field survives a difference",
        Poly.equal(
          PageReply.sexp_of_t(full),
          PageReply.sexp_of_t(expanded),
        ),
      );
    },
  );

let delivered =
    (
      ~purpose,
      ~send: WorkerProgram.t => unit,
      ~on_patch,
      ~take_posted,
      ~root,
      ~base,
      ~previous,
      z,
    ) => {
  let model = Code.Model.mk(Editor.Model.mk(~root, z));
  let now = calculate(~is_edited=true, ~statics_mode=Force, model);
  let request_id = Web.WorkerClient.new_request_id();
  let source = CompletionQuery.engine_seg(~syntax=model.editor.syntax, z);
  let pending =
    switch (previous^) {
    | None =>
      PageReply.waiting(~request_id, ~root, ~source, CachedStatics.empty)
    | Some((before, checked, sparse)) =>
      let pending =
        PageReply.waiting(
          ~previous=before,
          ~request_id,
          ~root,
          ~source,
          sparse,
        );
      let local: CachedStatics.t = {
        ...checked,
        requested: request_id,
        revision: 0,
        touched: Q.touched(~root, z, checked),
      };
      require(
        "worker and local decoration while waiting",
        Poly.equal(
          Q.display_marks(Q.of_cache(local)),
          Q.display_marks(Q.of_cache(pending)),
        ),
      );
      pending;
    };
  let waiting =
    calculate(
      ~is_edited=true,
      ~statics_mode=Remote,
      {
        ...model,
        statics: pending,
      },
    );
  require(
    "no pending problems for commands",
    switch (Q.problems(Q.of_cache(waiting.statics))) {
    | Pending(n) => n == request_id
    | Current(_)
    | Not_asked => false
    },
  );
  let input =
    WorkerProgram.input(~settings, ~ana=None, ~pinned=None, now.statics);
  let question = ask(purpose, Option.map(base^, ~f=fst), waiting.editor);
  send({
    request_id,
    batch: [
      (
        "",
        {
          input: {
            ...input,
            question: Some(question),
          },
          previous: None,
          prev: IncrEval.empty,
        },
      ),
    ],
  });
  ignore(Test_WorkerServer.Loop.drain());
  let reply = check_replies(~purpose, ~request_id, take_posted());
  exact_difference(base^, question, now.statics);
  if (Option.is_some(base^)) {
    on_patch(request_id, reply);
    require("missing base", Option.is_none(PageReply.expand(None, reply)));
    require(
      "wrong base",
      Option.is_none(PageReply.expand(Some((request_id, reply)), reply)),
    );
  };
  let reply = Option.value_exn(PageReply.expand(base^, reply));
  base := Some((request_id, reply));
  let receive = PageReply.receive(~request_id, reply);
  let late = {
    ...waiting.statics,
    requested: request_id + 1,
  };
  require("displaced", phys_equal(receive(late), late));
  let statics = receive(waiting.statics);
  require("duplicate", phys_equal(receive(statics), statics));
  previous := Some((source, now.statics, statics));
  probe_answers(~purpose, ~z, now, statics);
  let arrived =
    calculate(
      ~is_edited=false,
      ~statics_mode=Remote,
      {
        ...waiting,
        statics,
      },
    );
  require("worker display", Poly.equal(shown(now), shown(arrived)));
  reader_answers(now, arrived);
  let local = Q.of_cache(now.statics);
  let remote = Q.of_cache(arrived.statics);
  indicated_answers(~z, ~request_id, local, remote);
  selected_details(now, statics, remote);
  cursor_answers(~request_id, now, arrived, local, remote);
  colours(~z, ~source, ~request_id, local, remote);
  projection_answers(~z, ~request_id, now, local, remote);
};

/* Send real source changes after the first question. Both sender and
   receiver must move on to the edit before answering its readers. */
let with_questions = (~on_patch=(_, _) => (), purpose, f) =>
  Test_WorkerServer.Loop.with_wire(
    ~step_limit=5000,
    (~send, ~take_posted) => {
      let copies = ref(WorkerProgram.empty);
      let post = request => {
        let (next, w) = WorkerProgram.post(copies^, request);
        copies := next;
        send(w);
      };
      f((~root) =>
        delivered(
          ~purpose,
          ~on_patch,
          ~send=post,
          ~take_posted,
          ~root,
          ~base=ref(None),
          ~previous=ref(None),
        )
      );
    },
  );

let answer_edits = (purpose, inputs) => {
  with_questions(purpose, check => ignore(through_edits(check, inputs)));
  true;
};

/* In an unfinished binder the indicated expression can share its
   representative with a pattern. Ask about both, including the comment. */
let unfinished_binder = () => {
  let root = Sort.Mod;
  let initial = Test_Editing.caret_at(~root, "let ¦h = 1");
  let key = Test_Editing.act_exn(~root, ~statics=CachedStatics.empty);
  let z =
    List.fold(["{", ";", "#"], ~init=initial, ~f=(z, s) =>
      key(z, Insert(s))
    );
  require(
    "a piece indicated inside the binder",
    Option.is_some(Indicated.site(z)),
  );
  with_questions(Probing, check => check(~root, z));
};

/* What the page reads of the worker's answer to its own question */
let answered = (~root=Sort.Exp, ~purpose=Ordinary, z) => {
  let st =
    CachedStatics.init(
      ~settings,
      ~root,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      z,
    );
  let reply =
    PageReply.answer(ask(purpose, None, Editor.Model.mk(~root, z)), st);
  let remote =
    PageReply.receive(
      ~request_id=st.revision,
      reply,
      {
        ...CachedStatics.empty,
        requested: st.revision,
      },
    );
  (Q.of_cache(st), Q.of_cache(remote));
};

/* Type probes must reach the member value through each intervening entry,
   before a probe has asked for any details at the value itself. */
let member_probe = () => {
  let root = Sort.Mod;
  let offered_at = z => {
    let id = Option.value_exn(Indicated.index(z));
    let (local, remote) = answered(~root, z);
    let offered = source => ProbePerform.can_statics(id, source);
    Alcotest.(check(bool))("a type probe fits", true, offered(local));
    Alcotest.(check(bool))("the worker offers it", true, offered(remote));
  };
  let key = Test_Editing.act_exn(~root, ~statics=CachedStatics.empty);
  let slider =
    key(Test_Editing.caret_at(~root, "let¦ y = 1"), Paste("^^slider(42)"));
  offered_at(key(slider, Insert("=")));
  offered_at(Test_Editing.caret_at(~root, "let x =¦ 1"));
};

/* Table needs the column names supplied by the type, both when it
   replaces a fold and when nothing is projected yet. */
let installed_table = (z, elaborated) => {
  let syntax = Editor.Model.mk(~root=Exp, z).syntax;
  let result =
    ProjectorPerform.go(
      syntax.term_data,
      SetIndicated(Specific(Table)),
      z,
      syntax.projector_list,
      ProjectorPerform.refractor_list(z),
      ~elaborated,
      ~root=Exp,
    );
  switch (result) {
  | Ok(after) =>
    switch (
      Id.Map.to_alist(Editor.Model.mk(~root=Exp, after).syntax.projectors)
    ) {
    | [(_, { kind: Table, syntax, model, _ })] => (
        Piece.unparenthesize(syntax),
        model,
      )
    | _ => Alcotest.fail("expected one Table")
    }
  | Error(_) => Alcotest.fail("could not project Table")
  };
};
let indicated_table_projector = () => {
  let key = Test_Editing.act_exn(~root=Exp, ~statics=CachedStatics.empty);
  let check = z => {
    let (local, remote) = answered(z);
    require("Table menu", Poly.equal(menu(z, local), menu(z, remote)));
    require(
      "same table and original syntax",
      Poly.equal(installed_table(z, local), installed_table(z, remote)),
    );
  };
  check(
    Test_Editing.parse_zipper("let r : [(a=Int, b=Int)] = ¦[(1, 2)] in r"),
  );
  let folded =
    key(
      Test_Editing.caret_at(~root=Exp, "let r : [(a=Int, b=Int)] = ¦ in r"),
      Paste("^^fold([(1, 2)])"),
    );
  check(folded);
  check(key(folded, Select(Term(Current))));
};

/* Check the returned patch on the real wire against a cold check. */
let small_followup = (name, before, after) => {
  let size = ref(None);
  let on_patch = (request_id, reply) => {
    let message =
      WorkerServer.Active.encode_response(
        Checked({
          key: "",
          request_id,
          reply: Some(reply),
        }),
      );
    size :=
      Some(
        WorkerServer.Active.size_response(message) |> Byte_units.bytes_int_exn,
      );
  };
  with_questions(
    ~on_patch,
    Probing,
    check => {
      let ask = check(~root=Exp);
      ask(before);
      ask(after);
    },
  );
  let bytes = Option.value_exn(size^);
  require(Printf.sprintf("%s sent %d bytes", name, bytes), bytes <= 1200);
};

/* A repeated question must give the same table as a new check,
   without resending its unchanged rows. */
let table_reply = () => {
  let z =
    Test_Editing.caret_at(
      ~root=Exp,
      "let r : [(a=Int, b=Int)] = ¦["
      ++ String.concat(~sep=",", List.init(8, ~f=_ => "(1,2)"))
      ++ "] in r",
    );
  small_followup("unchanged table", z, z);
};

/* Entering a gap inside a list never requested by the page should
   not send all its rows. Reusing them after a space is a separate case. */
let list_gap = () => {
  let n = 16;
  let text =
    "(¦7, [\n"
    ++ String.concat(~sep=",\n", List.init(n, ~f=_ => "1"))
    ++ " \n])";
  let key = Test_Editing.act_exn(~root=Exp, ~statics=CachedStatics.empty);
  let before = Test_Editing.caret_at(~root=Exp, text);
  let after = key(before, Test_Editing.move_point(~row=n, ~col=2, ()));
  let q = PageReply.question(Editor.Model.mk(~root=Exp, after));
  let (local, _) = answered(after);
  let id = Option.value_exn(q.ancestor);
  require(
    "inside the list",
    switch (Q.optional(Q.lookup_exp(id, local))) {
    | Some({ user_term: { term: ListLit(_), _ }, _ }) => true
    | _ => false
    },
  );
  small_followup("new list gap", before, after);
};

/* Extend twice over let headers. Both directions of the same
   selection must put the probe on the same term as a fresh check. */
let probe_nonconvex_selection = () => {
  let key = Test_Editing.act_exn(~root=Exp, ~statics=CachedStatics.empty);
  let extend = z => key(z, Select(Resize(Local(Right, ByToken))));
  let z =
    Test_Editing.parse_zipper("¦let x = 1 in let y = 2 in y")
    |> extend
    |> extend;
  require(
    "nonempty selection without a syntax root",
    !Selection.is_empty(z.selection)
    && Option.is_none(Segment.root_id_opt(z.selection.content)),
  );
  List.iter(
    [z, Zipper.toggle_focus(z)],
    ~f=z => {
      let syntax = Editor.Model.mk(~root=Exp, z).syntax;
      let (local, remote) = answered(~purpose=Probing, z);
      let expected =
        ProbePerform.go(~statics=local, ~syntax, ToggleStatics, z);
      require(
        "one type probe",
        List.length(expected.refractors.manuals) == 1,
      );
      same_toggles(~syntax, z, local, remote);
    },
  );
};

let coverage = () => {
  let z = Test_Editing.parse_zipper("let x = 1 in x¦");
  let id = Id.mk();
  let question = PageReply.question(Editor.Model.mk(~root=Exp, z));
  let st =
    CachedStatics.init(
      ~settings,
      ~root=Exp,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      z,
    );
  let read = q =>
    Q.of_cache(
      PageReply.receive(
        ~request_id=1,
        PageReply.answer(q, st),
        {
          ...CachedStatics.empty,
          requested: 1,
          revision: 0,
        },
      ),
    );
  let remote = read(question);
  let missed = a =>
    switch (a) {
    | Q.Not_asked => true
    | Current(_)
    | Pending(_) => false
    };
  require(
    "omitted reads",
    missed(Q.lookup(id, remote))
    && missed(Q.parent(remote, id))
    && missed(Q.binding(remote, id))
    && missed(Q.sites(remote, id))
    && missed(Q.projection(remote, id))
    && missed(Q.sort(remote, id))
    && missed(Q.occurrences(remote, id))
    && missed(Q.completion(remote)),
  );
  let asked =
    read({
      ...question,
      nearby: [id],
      projections: [id],
    });
  require(
    "explicit negatives",
    Option.is_none(current(1, Q.lookup(id, asked)))
    && Option.is_none(current(1, Q.projection(asked, id))),
  );
};
let derivation_colours = () => {
  let z = Test_Editing.parse_zipper("let j = of_jdmt a |- b end in ¦j");
  let (local, remote) = answered(z);
  let sorts = info_map =>
    List.map(Segment.IDs.all(Zipper.unselect_and_zip(z)), ~f=id =>
      Sort.show(Q.refine_sort(~info_map, ~id, Drv(Exp)))
    );
  Alcotest.(check(list(string)))(
    "the sort of every token",
    sorts(local),
    sorts(remote),
  );
  Alcotest.(check(bool))(
    "some token is refined",
    true,
    List.exists(sorts(local), ~f=s =>
      !String.equal(s, Sort.show(Drv(Exp)))
    ),
  );
};

/* Auto Probe follows the caret out of a function whose sample has the focus.
   The focus stays, as the line is only no longer probed. */
let focus_left_behind = () => {
  let z =
    Test_Editing.parse_zipper("let f = fun x -> x + 1 in\nlet g = 2 in\ng¦");
  let find = is_it => {
    let (local, _) = answered(z);
    List.find_exn(Segment.IDs.all(Zipper.unselect_and_zip(z)), ~f=id =>
      Option.exists(Q.optional(Q.lookup_exp(id, local)), ~f=info =>
        is_it(info.user_term)
      )
    );
  };
  let line = find(e => Exp.fast_equal(e, AtOnce.exp("x + 1")));
  let anchor = find(e => Exp.fast_equal(e, AtOnce.exp("2")));
  let z =
    Zipper.update_refractors(z, r =>
      {
        ...r,
        sample_focus: {
          ...r.sample_focus,
          probe: Some(line),
        },
        autoprobe_target: [anchor],
        pending_probe_cursor:
          Some({
            ids: [line],
            kind: If_lost,
          }),
      }
    );
  let (local, remote) = answered(z);
  let focus = info_map =>
    ProbeFocus.resolve_pending_probe_cursor(
      ~run=Finished(Id.Map.empty),
      ~autoprobe_mode=Caret,
      ~dynamics=Dynamics.Map.empty,
      ~info_map,
      z,
    ).
      refractors.
      sample_focus.
      probe;
  Alcotest.(check(bool))(
    "the page's own check keeps it",
    true,
    Option.equal(Id.equal, Some(line), focus(local)),
  );
  Alcotest.(check(bool))(
    "the worker's answer keeps it",
    true,
    Option.equal(Id.equal, Some(line), focus(remote)),
  );
  Alcotest.(check(bool))(
    "the last anchor is still there",
    true,
    Option.is_some(Q.optional(Q.lookup(anchor, remote))),
  );
};

let tests = (
  "PageStatics",
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "late and duplicate replies agree with a local check",
    /* One change exercises a full answer and a patch at both roots. */
    cases,
    answer_edits(Probing),
  )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "untouched decorations survive a sequence of deferred edits",
      cases,
      through_edits(accumulated),
    )
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      "answers agree with direct reads at both roots",
      cases,
      through_edits((~root, z) => agreement(~root, z)),
    )
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      "commands wait and the display catches up after an edit",
      cases,
      through_edits((~root) => {
        let before = ref(None);
        z =>
          before :=
            Some(
              switch (before^) {
              | None =>
                CachedStatics.init(
                  ~settings,
                  ~root,
                  ~stitch=Fn.id,
                  ~is_dynamic_term=false,
                  z,
                )
              | Some(previous) => delayed(~root, previous, z)
              },
            );
      }),
    )
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=36,
      "edits with moves and arriving results",
      QCheck.(
        pair(
          int_bound(Array.length(tails) - 1),
          triple(int_bound(9), int_bound(2), bool),
        )
      ),
      interleaved,
    )
  @ [
    Alcotest.test_case("missing and negative answers", `Quick, coverage),
    Alcotest.test_case("derivation colours", `Quick, derivation_colours),
    Alcotest.test_case(
      "focus on a line that Auto Probe has left",
      `Quick,
      focus_left_behind,
    ),
    Alcotest.test_case("syntax while waiting", `Quick, pending_inspector),
    Alcotest.test_case("keep untouched marks", `Quick, calm_marks),
    Alcotest.test_case("module and member marks", `Quick, module_marks),
    Alcotest.test_case("Tab rechecks the offered suffix", `Quick, tab),
    Alcotest.test_case("no completion on moving away", `Quick, moved_offer),
    Alcotest.test_case("Tab during debounce", `Quick, fast_tab),
    Alcotest.test_case(
      "the suggestion comes with the check",
      `Quick,
      late_offer,
    ),
    Alcotest.test_case(
      "a result during debounce keeps the theorem's context",
      `Quick,
      theorem_context,
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "ordinary questions and their edits supply every page reader",
      cases,
      answer_edits(Ordinary),
    )
  @ [
    Alcotest.test_case("only the other member keeps its error", `Quick, () =>
      List.iter(
        [Sort.Exp, Mod],
        ~f=root => {
          sibling_marks(~root, "bad", "missing");
          sibling_marks(~root, "missing", "bad");
        },
      )
    ),
    Alcotest.test_case(
      "the two sites in an unfinished binder",
      `Quick,
      unfinished_binder,
    ),
    Alcotest.test_case("type probe on a module member", `Quick, member_probe),
    Alcotest.test_case(
      "table projector at the caret without a selection",
      `Quick,
      indicated_table_projector,
    ),
    Alcotest.test_case("unchanged table rows", `Quick, table_reply),
    Alcotest.test_case(
      "probe a non-convex selection",
      `Quick,
      probe_nonconvex_selection,
    ),
    Alcotest.test_case("jump to a gap inside a list", `Quick, list_gap),
  ],
);
