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

/* Compare with the checker and the old highlighting convention, including
   the selected label of a projected type. Use all ids, not just binders. */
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
    let here = current(s.revision, Q.here(source, id));
    require(
      "term",
      switch (direct, here) {
      | (None, None) => true
      | (Some(info), Some(h)) =>
        Poly.equal(Info.cls_of(info), h.cls)
        && Sort.equal(Info.sort_of(info), h.sort)
        && Bool.equal(Info.is_error(info), h.error)
        && Bool.equal(Info.is_warning(info), h.warning)
        && Option.equal(
             Typ.equal_with_annotations,
             Statics.Map.ty_of(id, map),
             h.ty,
           )
      | _ => false
      },
    );
    require(
      "binding",
      Option.equal(
        Id.equal,
        current(s.revision, Q.binding(source, id)),
        Option.bind(direct, ~f=Statics.Map.binding_site_of(map)),
      ),
    );
    let expected =
      Option.value_map(
        direct,
        ~default=[],
        ~f=info => {
          let indicated =
            switch (info) {
            | InfoTyp({
                user_term: { term: ProdProjection(_, label), _ },
                _,
              }) =>
              Label.rep_id(label)
            | _ => Info.id_of(info)
            };
          List.filter(Statics.Map.var_highlight_ids(map, info), ~f=other =>
            !Id.equal(other, indicated)
          );
        },
      );
    require(
      "other sites",
      List.equal(
        Id.equal,
        current(s.revision, Q.sites(source, id)),
        expected,
      ),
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
    detail(
      ImpliedHole.at_caret(
        ~root=model.editor.root,
        ~statics=model.statics,
        z,
      ),
    ),
    Option.bind(Indicated.index(z), ~f=id =>
      Option.bind(Q.parent(s, id), ~f=Q.definition_body(s))
    ),
    cursor.error_ids,
    Q.marks(s),
    panel(~syntax=model.editor.syntax, model.statics),
    Indicated.binding(z, s),
    Option.value_map(id, ~default=[], ~f=id => Q.items(Q.sites(s, id))),
    TyDi.get_unparsed_buffer(z),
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
      | Current(_) => false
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
      && List.is_empty(cursor.error_ids)
      && List.is_empty(Q.marks(source).warnings)
      && List.is_empty(panel(~syntax=waiting.editor.syntax, st))
      && Option.is_none(ImpliedHole.at_caret(~root, ~statics=st, z)),
    );
    require(
      "old answer",
      hidden(Q.completion(st))
      && hidden(Q.here(source, id))
      && hidden(Q.sites(source, id))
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
  Option.iter(
    Indicated.site(z),
    ~f=id => {
      let at = (model: Code.Model.t) => Q.of_cache(model.statics);
      let projected = m => Q.optional(Q.projection(at(m), id));
      require(
        "projection after refresh",
        Option.equal(Exp.fast_equal, projected(arrived), projected(now)),
      );
      require(
        "type after refresh",
        Option.equal(
          Typ.equal,
          Q.ty_of(id, at(arrived)),
          Q.ty_of(id, at(now)),
        ),
      );
    },
  );
  now.statics;
};

let cases =
  Fuzz.edits(
    ~steps=5,
    QCheck.int_bound(Array.length(Fuzz.item_programs(~root=Exp)) - 1),
  );
let through_edits = (check, inputs) => {
  List.iter(
    [Sort.Exp, Mod],
    ~f=root => {
      let observe = check(~root);
      ignore(
        Fuzz.edited(
          ~root,
          ~observe=(_, z) => observe(z),
          Fuzz.item_programs(~root),
          ~edit=n => [Fuzz.wide_action_of(n)],
          inputs,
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
  let immediate = commit(Force);
  require(
    "accepted length",
    String.is_suffix(immediate, ~suffix="m.length"),
  );
  Alcotest.(check(string, "Tab during debounce", immediate, commit(Defer)));
};

/* Deliver a real wire answer twice, then out of order against a different
   request. Compare the drawn page with one that never used a worker. */
let delivered = (~root, ~base, z) => {
  let model = Code.Model.mk(Editor.Model.mk(~root, z));
  let now = calculate(~is_edited=true, ~statics_mode=Force, model);
  let waiting = calculate(~is_edited=true, ~statics_mode=Defer, model);
  let request_id = waiting.statics.requested;
  let input =
    WorkerProgram.input(~settings, ~ana=None, ~pinned=None, now.statics);
  let cache =
    WorkerProgram.check_program(
      ~last=CachedStatics.empty,
      {
        input,
        previous: None,
        prev: IncrEval.empty,
      },
    );
  let reply =
    PageReply.answer(
      {
        ...PageReply.question(waiting.editor),
        probe_sites: Some([]),
      },
      cache,
    );
  let full = reply;
  let reply =
    Option.value_map(base^, ~default=full, ~f=previous =>
      PageReply.difference(previous, full)
    );
  let wire =
    WorkerServer.Active.encode_response(
      Checked({
        key: "",
        request_id,
        reply: Some(reply),
      }),
    );
  switch (WorkerServer.Active.decode_response(wire)) {
  | Checked({ request_id, reply: Some(reply), _ }) =>
    if (Option.is_some(base^)) {
      require(
        "missing base",
        Option.is_none(PageReply.expand(None, reply)),
      );
      require(
        "wrong base",
        Option.is_none(PageReply.expand(Some((request_id, full)), reply)),
      );
    };
    let reply = Option.value_exn(PageReply.expand(base^, reply));
    require(
      "all selected details after a patch",
      Poly.compare(full, reply) == 0,
    );
    base := Some((request_id, reply));
    let receive = PageReply.receive(~request_id, reply);
    let late = {
      ...waiting.statics,
      requested: request_id + 1,
    };
    require("displaced", phys_equal(receive(late), late));
    let statics = receive(waiting.statics);
    require("duplicate", phys_equal(receive(statics), statics));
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
    require(
      "probe and parameter anchors and lines",
      Poly.equal(probes(statics), probes(now.statics)),
    );
    let arrived =
      calculate(
        ~is_edited=false,
        ~statics_mode=Normal,
        {
          ...waiting,
          statics,
        },
      );
    require("worker display", Poly.equal(shown(now), shown(arrived)));
    let local = Q.of_cache(now.statics);
    let remote = Q.of_cache(arrived.statics);
    let cursor = Code.Model.get_cursor_info(now);
    List.iter(
      List.filter_opt([cursor.info, cursor.inspected, cursor.entry_value]),
      ~f=info => {
        let id = Info.id_of(info);
        require(
          "type shown at the cursor",
          Option.equal(Typ.equal, Q.ty_of(id, local), Q.ty_of(id, remote)),
        );
      },
    );
    List.iter(
      Option.value_map(Indicated.site(z), ~default=[], ~f=id =>
        Q.items(Q.sites(local, id))
      ),
      ~f=id =>
      require(
        "highlight sort",
        Option.equal(Sort.equal, Q.sort(local, id), Q.sort(remote, id)),
      )
    );
    Id.Map.iter(now.editor.syntax.projectors, ~f=p =>
      Option.iter(ProjectorInfo.projection_id(p), ~f=id =>
        require(
          "projected expression",
          Option.equal(
            Exp.fast_equal,
            Q.optional(Q.projection(local, id)),
            Q.optional(Q.projection(remote, id)),
          ),
        )
      )
    );
  | _ => QCheck.Test.fail_report("lost reply")
  };
};

let tests = (
  "PageStatics",
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "late and duplicate replies agree with a local check",
    cases,
    through_edits((~root) => delivered(~root, ~base=ref(None))),
  )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "answers agree with direct reads at both roots",
      cases,
      through_edits((~root, z) => agreement(~root, z)),
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "only current answers reach the page after an edit",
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
  @ [
    Alcotest.test_case("Tab rechecks the offered suffix", `Quick, tab),
    Alcotest.test_case("Tab during debounce", `Quick, fast_tab),
  ],
);
