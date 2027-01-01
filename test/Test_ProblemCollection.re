open Alcotest;
open Poly;

module ProblemCollection = Haz3lcore.ProblemCollection;

let editor_of_src = (src: string) =>
  switch (Haz3lcore.Parser.to_zipper(~root=Exp, src)) {
  | Some(z) => Haz3lcore.Editor.Model.mk(z, ~root=Exp)
  | None => fail("Failed to parse: " ++ src)
  };

let statics_of_editor = (editor: Haz3lcore.Editor.Model.t) =>
  Haz3lcore.CachedStatics.init(
    ~settings=Language.CoreSettings.on,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    ~root=Exp,
    editor.state.zipper,
  );

let from_string_exn =
    (s: string)
    : (ProblemCollection.problem_context, list(ProblemCollection.problem)) => {
  let editor = editor_of_src(s);
  let statics = statics_of_editor(editor);
  let ctx =
    ProblemCollection.make_problem_context(
      ~display_warnings=true,
      ~statics,
      ~runtime_errors=Language.Id.Map.empty,
      ~syntax=editor.syntax,
    );
  (ctx, ProblemCollection.collect_all_problems(ctx));
};

let count_by_category = (cat: ProblemCollection.problem_category, problems) =>
  List.count(problems, ~f=(p: ProblemCollection.problem) =>
    p.category == cat
  );

let has_structural =
    (desc: string, problems: list(ProblemCollection.problem)) =>
  List.exists(
    ~f=
      (p: ProblemCollection.problem) =>
        switch (p.source) {
        | Structural(d) => String.equal(d, desc)
        | FromInfo(_)
        | FromProjector(_) => false
        },
    problems,
  );

let has_multihole_error = (problems: list(ProblemCollection.problem)) =>
  List.exists(
    ~f=
      (p: ProblemCollection.problem) =>
        switch (p.source) {
        | FromInfo(ci) =>
          List.exists(
            ~f=
              m =>
                switch (m) {
                | Language.Mark.IsMulti => true
                | _ => false
                },
            Language.Info.marks_of(ci),
          )
        | _ => false
        },
    problems,
  );

let clean_program = () => {
  let (_, problems) = from_string_exn("let x = 1 in x + 2");
  check(int, "no problems", 0, List.length(problems));
};

let juxtaposed_literals = () => {
  let (_, problems) = from_string_exn("1 2");
  check(
    bool,
    "has missing operator",
    true,
    has_structural("Missing operator", problems),
  );
  check(
    bool,
    "syntax category count > 0",
    true,
    count_by_category(Syntax, problems) > 0,
  );
};

/* A constructor that needs an argument, used as a pattern without one
   (issue 1547), is a static error, not a syntax error. */
let ctr_pat_missing_arg = () => {
  let (_, problems) =
    from_string_exn(
      "type T = +A + B(Int) in case (A : T) | B => 1 | _ => 2 end",
    );
  check(
    bool,
    "reports CtrPatMissingArg",
    true,
    List.exists(
      ~f=
        (p: ProblemCollection.problem) =>
          switch (p.source) {
          | FromInfo(ci) =>
            List.exists(
              ~f=
                m =>
                  Test_Statics_Prelude.equal_mark(
                    m,
                    Language.Mark.CtrPatMissingArg("B"),
                  ),
              Language.Info.marks_of(ci),
            )
          | Structural(_)
          | FromProjector(_) => false
          },
      problems,
    ),
  );
  check(int, "no syntax errors", 0, count_by_category(Syntax, problems));
  check(
    bool,
    "has static errors",
    true,
    count_by_category(Static, problems) > 0,
  );
};

let type_mismatch = () => {
  let (_, problems) = from_string_exn("1 + true");
  check(
    bool,
    "has static errors",
    true,
    count_by_category(Static, problems) > 0,
  );
};

let incomplete_tile = () => {
  let (_, problems) = from_string_exn("if true then 1");
  check(
    bool,
    "has incomplete syntax error",
    true,
    count_by_category(Syntax, problems) > 0,
  );
};

let trailing_unbound_var = () => {
  let (_, problems) = from_string_exn("1\nf");
  check(
    bool,
    "has syntax errors",
    true,
    count_by_category(Syntax, problems) > 0,
  );
  check(
    bool,
    "has multihole error for broken expression",
    true,
    has_multihole_error(problems),
  );
};

let trailing_var_after_let = () => {
  let (_, problems) = from_string_exn("let x = 1 in x\nf");
  check(bool, "has errors for trailing f", true, !List.is_empty(problems));
  check(bool, "has multihole error", true, has_multihole_error(problems));
};

/* A syntax error that is an item of a module is listed as what it is, and not
   as a static error of a module expression, with or without the `;` before it */
let syntax_error_as_module_item = ((src, wrong)) => {
  let (_, problems) = from_string_exn(src);
  check(int, src ++ ": static", 0, count_by_category(Static, problems));
  check(
    list(string),
    src ++ ": syntax",
    [wrong],
    List.filter_map(problems, ~f=(p: ProblemCollection.problem) =>
      switch (p.category, p.source) {
      | (Syntax, FromInfo(ci)) => Some(Language.Info.cls_label(ci))
      | (_, FromInfo(_) | Structural(_) | FromProjector(_)) => None
      }
    ),
  );
};

/* ---------- Helpers for source/collection tests ---------- */

let source_from_string = (s: string): ProblemCollection.editor_source => {
  let editor = editor_of_src(s);
  let statics = statics_of_editor(editor);
  {
    statics,
    runtime_errors: Language.Id.Map.empty,
    syntax: editor.syntax,
  };
};

let total_count =
    (counts: list((ProblemCollection.problem_category, int))): int =>
  List.sum((module Int), counts, ~f=snd);

/* ---------- nearest_measured_id tests ---------- */

let nearest_measured_id_self = () => {
  /* When the id is itself in measured, nearest_measured_id should return
     it without walking ancestors. */
  let (ctx, _) = from_string_exn("1 + true");
  /* Pick any id known to be in the segment & measured. */
  let any_piece_id =
    switch (ctx.segment) {
    | [p, ..._] => Haz3lcore.Piece.id(p)
    | [] => fail("empty segment")
    };
  let resolved = ctx.nearest_measured_id(any_piece_id);
  check(
    bool,
    "id present in measured resolves to itself",
    true,
    resolved == Some(any_piece_id),
  );
};

let nearest_measured_id_invalid = () => {
  /* Id.invalid is in neither measured nor info_map; ancestor walk yields
     nothing. */
  let (ctx, _) = from_string_exn("1");
  check(
    bool,
    "unknown id resolves to None",
    true,
    ctx.nearest_measured_id(Haz3lcore.Id.invalid) == None,
  );
};

let nearest_measured_id_inside_fold = () => {
  /* Walk an Exp tree and return the id of the first Int literal matching
     `n`. Mirrors ProofHacks.find_exp_id. */
  module M = {
    exception Found(Language.Exp.t);
  };
  let find_int_id = (n: int, exp: Language.Exp.t): option(Haz3lcore.Id.t) => {
    let target = Bigint.of_int(n);
    switch (
      Language.Exp.map_term(
        ~f_exp=
          (cont, exp) =>
            switch (Language.Exp.term_of(exp)) {
            | Atom(Int(m)) when Bigint.equal(m, target) =>
              raise(M.Found(exp))
            | _ => cont(exp)
            },
        exp,
      )
    ) {
    | exception (M.Found(e)) => Some(Language.Exp.rep_id(e))
    | _ => None
    };
  };

  let src = {|let a = ^^fold(1 +
2 +
3 +
4) in a|};
  let editor = editor_of_src(src);
  let statics = statics_of_editor(editor);
  let ctx =
    ProblemCollection.make_problem_context(
      ~display_warnings=true,
      ~statics,
      ~runtime_errors=Language.Id.Map.empty,
      ~syntax=editor.syntax,
    );

  /* Find the inner literal `3`, on its own line of the folded body. */
  let exp =
    Haz3lcore.MakeTerm.from_zip_for_sem(editor.state.zipper, ~root=Exp).term;
  let inner_id =
    switch (find_int_id(3, exp)) {
    | Some(id) => id
    | None => fail("inner literal 3 not found in Exp tree")
    };
  check(
    bool,
    "inner literal id is absent from measured",
    true,
    Haz3lcore.Measured.find_by_id(inner_id, ctx.measured) == None,
  );
  let resolved =
    switch (ctx.nearest_measured_id(inner_id)) {
    | Some(id) => id
    | None => fail("nearest_measured_id returned None for inner id")
    };
  /* Look the resolved id up in the Exp tree and assert the node there
     is a Fold projector. */
  let resolved_exp =
    switch (Language.ProofHacks.find_exp_id(resolved, exp)) {
    | Some(e) => e
    | None => fail("resolved id not found in Exp tree")
    };
  check(
    bool,
    "resolved exp is a Fold projector",
    true,
    switch (Language.Exp.term_of(resolved_exp)) {
    | Projector({ kind: Fold, _ }, _) => true
    | _ => false
    },
  );
};

/* A static error in syntax a fold projector hides is listed under its own
   id, and resolves to a position the editor can go to: the projector. */
let static_error_inside_fold = () => {
  let (ctx, problems) = from_string_exn({|let a = ^^fold(1 + "s") in a|});
  let statics =
    List.filter(
      ~f=(p: ProblemCollection.problem) => p.category == Static,
      problems,
    );
  check(int, "one static problem", 1, List.length(statics));
  check(
    bool,
    "resolves to a term with a position",
    true,
    List.for_all(
      ~f=
        (p: ProblemCollection.problem) =>
          switch (ctx.nearest_measured_id(p.id)) {
          | Some(id) =>
            Haz3lcore.Measured.find_opt_by_id(id, ctx.measured) != None
          | None => false
          },
      statics,
    ),
  );
};

let tuples = (editor: Haz3lcore.Editor.Model.t) => {
  let exp =
    Haz3lcore.MakeTerm.from_zip_for_sem(editor.state.zipper, ~root=Exp).term;
  let found = ref([]);
  let _ =
    Language.Exp.map_term(
      ~f_exp=
        (cont, e) => {
          switch (Language.Exp.term_of(e)) {
          | Parens({ term: Tuple(_), _ } as tuple) =>
            found :=
              [
                (Language.Exp.rep_id(e), Language.Exp.rep_id(tuple)),
                ...found^,
              ]
          | _ => ()
          };
          cont(e);
        },
      exp,
    );
  List.rev(found^);
};

/* The parentheses directly around a marked tuple are drawn with its mark. */
let tuple_mark_drawn_over_parens = (src: string, ()) => {
  let editor = editor_of_src(src);
  let statics = statics_of_editor(editor);
  let (parens_id, tuple_id) = List.hd_exn(tuples(editor));
  check(
    list(string),
    "marked",
    [Haz3lcore.Id.to_string(tuple_id)],
    List.map(~f=Haz3lcore.Id.to_string, statics.error_ids),
  );
  let drawn =
    Haz3lcore.ErrorSites.drawn(
      ~info_map=statics.info_map,
      ~measured=editor.syntax.measured,
      statics.error_ids,
    );
  check(
    bool,
    "drawn on the tuple and its parentheses",
    true,
    List.mem(drawn, tuple_id, ~equal=Haz3lcore.Id.equal)
    && List.mem(drawn, parens_id, ~equal=Haz3lcore.Id.equal)
    && List.length(drawn) == 2,
  );
};

/* An error inside a fold, directly or inside a fold it folds, is shown at
   a projector the editor draws: the one ProjectorView marks with it. */
let error_inside_fold_located_at_projector = (src: string, ()) => {
  let editor = editor_of_src(src);
  let statics = statics_of_editor(editor);
  switch (statics.error_ids) {
  | [error] =>
    let shown =
      Haz3lcore.ErrorSites.located(
        ~info_map=statics.info_map,
        ~measured=editor.syntax.measured,
        error,
      );
    check(
      bool,
      "shown at a drawn projector",
      true,
      switch (shown) {
      | Some(id) =>
        Haz3lcore.Id.Map.mem(editor.syntax.projectors, id)
        && Haz3lcore.Measured.find_opt_by_id(id, editor.syntax.measured)
        != None
      | None => false
      },
    );
  | errors =>
    fail(Printf.sprintf("expected one error, got %d", List.length(errors)))
  };
};

/* The error ids of [src], split by whether they are measured, with the
   nodes Arms.Errors draws for an id under the given settings. */
let error_arms = (src: string) => {
  let editor = editor_of_src(src);
  let statics = statics_of_editor(editor);
  let (measured_ids, unmeasured_ids) =
    List.partition_tf(statics.error_ids, ~f=id =>
      Haz3lcore.Measured.find_by_id(id, editor.syntax.measured) != None
    );
  let nodes = (~is_warning, ~simple_indication, id) =>
    Web.Arms.Errors.nodes_of_id(
      ~is_warning,
      ~simple_indication,
      ~font_metrics=Web.FontMetrics.init,
      ~syntax=editor.syntax,
      ~completion=Web.Arms.lazy_completion(editor.state.zipper),
      id,
    );
  (measured_ids, unmeasured_ids, nodes);
};

/* Check [f] under every error colour and indication style. */
let each_error_style = f =>
  List.iter([false, true], ~f=is_warning =>
    List.iter([false, true], ~f=simple_indication =>
      f(~is_warning, ~simple_indication)
    )
  );

/* a measured error draws an arm (the control for the test below) */
let error_arms_measured = () => {
  let (measured_ids, _, nodes) = error_arms("let g = f in 1");
  check(bool, "a measured error id", true, measured_ids != []);
  each_error_style((~is_warning, ~simple_indication) =>
    List.iter(measured_ids, ~f=id =>
      check(
        bool,
        "a measured error draws nodes",
        true,
        nodes(~is_warning, ~simple_indication, id) != [],
      )
    )
  );
};

/* an error inside a fold has no measurements */
let error_arms_inside_fold = () => {
  let (_, unmeasured_ids, nodes) = error_arms("let g = ^^fold(f) in 1");
  check(bool, "an error id is not measured", true, unmeasured_ids != []);
  each_error_style((~is_warning, ~simple_indication) =>
    List.iter(unmeasured_ids, ~f=id =>
      check(
        int,
        "an unmeasured error draws no nodes",
        0,
        List.length(nodes(~is_warning, ~simple_indication, id)),
      )
    )
  );
};

/* The nodes Arms.term draws for each semicolon tile of [src]. */
let semi_arms = (src: string) => {
  let editor = editor_of_src(src);
  let semis =
    Haz3lcore.Id.Map.data(editor.syntax.term_data)
    |> List.filter_map(~f=(d: Haz3lcore.TermData.data) =>
         switch (d.root_piece) {
         | Tile(t) => Haz3lcore.Tile.is_semi(t) ? Some(t) : None
         | Grout(_)
         | Projector(_)
         | Secondary(_) => None
         }
       );
  check(bool, "a semicolon term", true, semis != []);
  List.map(semis, ~f=t =>
    Web.Arms.term(
      ~syntax=editor.syntax,
      ~font_metrics=Web.FontMetrics.init,
      t,
    )
  );
};

/* a module's semicolon draws its shard (the control for the test below) */
let semi_arm_measured = () =>
  List.iter(semi_arms("module M = {let x = 1; let y = 2} in 1"), ~f=nodes =>
    check(bool, "a measured semicolon draws nodes", true, nodes != [])
  );

/* a module's semicolon inside a fold has no measurements either */
let semi_arm_inside_fold = () =>
  List.iter(
    semi_arms("let a = ^^fold(module M = {let x = 1; let y = 2} in 1) in a"),
    ~f=nodes =>
    check(
      int,
      "an unmeasured semicolon draws no nodes",
      0,
      List.length(nodes),
    )
  );

/* ---------- ProblemCollection.make tests ---------- */

let sidebar_rows = (~cursor=Web.Cursor.empty, collection, selector) => {
  Virtual_dom_test_helpers.Node_helpers.(
    Web.ProblemSidebar.view(
      ~globals=Web.Globals.Model.init(~settings=Web.Settings.Model.init, ()),
      ~cursor,
      ~collection,
    )
    |> unsafe_convert_exn
    |> select(~selector)
  );
};

/* The badge counts the rows the panel will list, even for shared editors. */
let badge_matches_rows = () => {
  let unused = source_from_string("let x = 1 in 2");
  let wrong = source_from_string("1 + true");
  let group = sources =>
    ProblemCollection.{
      label: None,
      sources,
    };
  List.iter(
    [true, false],
    ~f=display_warnings => {
      let (badge, panel) =
        ProblemCollection.prepare(
          ~display_warnings,
          [group([unused, wrong]), group([wrong, unused])],
        );
      check(bool, "count before locating", false, Lazy.is_val(panel));
      let count = cat => List.Assoc.find_exn(badge, cat, ~equal=Poly.equal);
      check(int, "one static error", 1, count(Static));
      check(int, "show unused", display_warnings ? 1 : 0, count(Warning));
      let listed = sidebar_rows(Lazy.force(panel), ".problem-row");
      check(
        int,
        "badge counts the listed rows",
        List.length(listed),
        total_count(badge),
      );
    },
  );
};

let make_empty_inputs = () => {
  let coll = ProblemCollection.make(~display_warnings=true, []);
  check(int, "no groups", 0, List.length(coll.groups));
  check(int, "all aggregated counts zero", 0, total_count(coll.counts));
};

/* Every static error is listed once, however many share one fold. */
let make_counts_each_error_in_a_fold = () => {
  let src =
    source_from_string(
      {|let a = ^^fold((1 + "s", 2 + "t")) in a + ^^fold(true)|},
    );
  let coll =
    ProblemCollection.make(
      ~display_warnings=false,
      [
        {
          label: None,
          sources: [src],
        },
      ],
    );
  check(
    int,
    "static problems",
    List.length(src.statics.error_ids),
    Option.value(
      List.Assoc.find(
        coll.counts,
        ProblemCollection.Static,
        ~equal=Poly.equal,
      ),
      ~default=0,
    ),
  );
};

let make_single_source_single_group = () => {
  /* One source with errors, one group around it. */
  let src = source_from_string("1 + true");
  let coll =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: Some("only"),
          sources: [src],
        },
      ],
    );
  check(int, "one group", 1, List.length(coll.groups));
  let g = List.hd_exn(coll.groups);
  check(bool, "single_source = true", true, g.single_source);
  check(bool, "label preserved", true, g.label == Some("only"));
  check(
    bool,
    "group has at least one static error",
    true,
    Option.value(
      List.Assoc.find(g.counts, ProblemCollection.Static, ~equal=Poly.equal),
      ~default=0,
    )
    > 0,
  );
  /* Aggregated counts equal the lone group's counts. */
  check(
    int,
    "aggregated total equals group total",
    total_count(g.counts),
    total_count(coll.counts),
  );
};

let make_multi_source_flag = () => {
  let src1 = source_from_string("1 + true");
  let src2 = source_from_string("let x = 1 in x");
  let coll =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: Some("multi"),
          sources: [src1, src2],
        },
      ],
    );
  check(int, "one group", 1, List.length(coll.groups));
  let g = List.hd_exn(coll.groups);
  check(bool, "single_source = false", false, g.single_source);
};

let make_first_wins_dedup_across_groups = () => {
  /* Same source in two groups: first claims all problems, second is
     empty. This is the load-bearing behavior for shared zippers like
     test_validation / user_tests. */
  let src = source_from_string("1 + true");
  let solo =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: Some("a"),
          sources: [src],
        },
      ],
    );
  let solo_total = total_count(List.hd_exn(solo.groups).counts);
  check(bool, "solo group has problems", true, solo_total > 0);
  let coll =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: Some("a"),
          sources: [src],
        },
        {
          label: Some("b"),
          sources: [src],
        },
      ],
    );
  check(int, "two groups", 2, List.length(coll.groups));
  let g_a = List.nth_exn(coll.groups, 0);
  let g_b = List.nth_exn(coll.groups, 1);
  check(
    int,
    "first group keeps all problems",
    solo_total,
    total_count(g_a.counts),
  );
  check(
    int,
    "second group is empty after dedup",
    0,
    total_count(g_b.counts),
  );
  /* Aggregated counts should not double-count. */
  check(
    int,
    "aggregated counts unaffected by duplicate group",
    solo_total,
    total_count(coll.counts),
  );
};

let make_aggregates_counts_across_groups = () => {
  /* Two distinct sources with distinct ids: counts sum across groups. */
  let src1 = source_from_string("1 + true");
  let src2 = source_from_string("if true then 1");
  let solo1 =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: Some("a"),
          sources: [src1],
        },
      ],
    );
  let solo2 =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: Some("b"),
          sources: [src2],
        },
      ],
    );
  let t1 = total_count(List.hd_exn(solo1.groups).counts);
  let t2 = total_count(List.hd_exn(solo2.groups).counts);
  let coll =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: Some("a"),
          sources: [src1],
        },
        {
          label: Some("b"),
          sources: [src2],
        },
      ],
    );
  check(
    int,
    "aggregated counts = sum of per-group totals",
    t1 + t2,
    total_count(coll.counts),
  );
};

let projector_error_collection = () => {
  /* Synthesize a projector error in the problem context and verify it
   * surfaces as a Projector-category problem. */
  let (ctx, _) = from_string_exn("1");
  let err: Haz3lcore.ProjectorBase.error = { message: "synthetic error" };
  let fake_id = Haz3lcore.Id.mk();
  let ctx_with_err = {
    ...ctx,
    projector_errors: [(fake_id, Language.ProjectorKind.Fold, err)],
  };
  let problems =
    Haz3lcore.ProblemCollection.collect_all_problems(ctx_with_err);
  check(
    int,
    "one projector-category problem",
    1,
    count_by_category(Projector, problems),
  );
  check(
    bool,
    "problem source is FromProjector",
    true,
    List.exists(
      ~f=
        (p: Haz3lcore.ProblemCollection.problem) =>
          switch (p.source) {
          | FromProjector(_, e) => String.equal(e.message, "synthetic error")
          | _ => false
          },
      problems,
    ),
  );
};

/* ---------- One error, one problem ----------

   Parentheses and projectors around a term with an error are not marked
   themselves, so however many wrap it, the error is listed once, and it
   resolves to a position the editor can go to. */

let static_problems = (src: string) => {
  let (ctx, problems) = from_string_exn(src);
  (
    ctx,
    List.filter(
      ~f=(p: ProblemCollection.problem) => p.category == Static,
      problems,
    ),
  );
};

let wrapped_error_listed_once = (src: string, ()) => {
  let (ctx, statics) = static_problems(src);
  check(int, "one static problem", 1, List.length(statics));
  check(
    bool,
    "resolves to a term with a position",
    true,
    List.for_all(
      ~f=
        (p: ProblemCollection.problem) =>
          switch (ctx.nearest_measured_id(p.id)) {
          | Some(id) =>
            Haz3lcore.Measured.find_opt_by_id(id, ctx.measured) != None
          | None => false
          },
      statics,
    ),
  );
};

/* The variable is listed, not the parentheses around it. */
let parens_list_the_marked_term = () =>
  switch (static_problems("(y)")) {
  | (
      _,
      [
        {
          source: FromInfo(InfoExp({ user_term: { term: Var(_), _ }, _ })),
          _,
        },
      ],
    ) =>
    ()
  | (_, statics) =>
    fail(
      Printf.sprintf(
        "expected one problem, on the variable; got %d",
        List.length(statics),
      ),
    )
  };

/* ---------- Mark.is_syntax_error ----------

   Exp, Pat, Label, Sig and MPat ask whether the top mark is a bad token or a
   multihole, so a higher-ranked static mark or a TypParseFailure hides
   them. Typ asks whether any mark is a bad token or a type parse failure,
   and does not count IsMulti. Every other sort never reports one. */

module Mark = Language.Mark;

let check_syntax_error =
    (sort: Language.Sort.t, marks: list(Mark.t), expected: bool) =>
  check(
    bool,
    Printf.sprintf(
      "%s [%s]",
      Language.Sort.show(sort),
      String.concat(~sep="; ", List.map(~f=Mark.show, marks)),
    ),
    expected,
    Mark.is_syntax_error(sort, marks),
  );

let highest_decides = (sort: Language.Sort.t, ()) => {
  check_syntax_error(sort, [], false);
  check_syntax_error(sort, [BadToken("?")], true);
  check_syntax_error(sort, [IsMulti], true);
  check_syntax_error(sort, [IsMulti, BadToken("?")], true);
  /* Redundant is declared before IsMulti, so it outranks the multihole. */
  check_syntax_error(sort, [Redundant, IsMulti], false);
  check_syntax_error(sort, [TypParseFailure], false);
  /* TypParseFailure outranks IsMulti, so it hides the multihole. */
  check_syntax_error(sort, [IsMulti, TypParseFailure], false);
  check_syntax_error(sort, [Redundant], false);
  check_syntax_error(sort, [CtrPatMissingArg("B")], false);
  check_syntax_error(sort, [CtrExtraArg("B")], false);
  /* A higher-ranked static error hides the bad token. */
  check_syntax_error(sort, [BadToken("?"), Free("x")], false);
};

let typ_syntax_error = () => {
  check_syntax_error(Typ, [], false);
  check_syntax_error(Typ, [BadToken("?")], true);
  check_syntax_error(Typ, [TypParseFailure], true);
  check_syntax_error(Typ, [IsMulti], false);
  check_syntax_error(Typ, [TypFreeTypeVariable("T")], false);
  /* Any position counts, not only the highest-ranked mark. */
  check_syntax_error(
    Typ,
    [TypFreeTypeVariable("T"), TypParseFailure],
    true,
  );
  check_syntax_error(Typ, [Free("x"), BadToken("?")], true);
};

let other_sorts_no_syntax_error = () =>
  List.iter(
    ~f=
      sort =>
        List.iter(
          ~f=marks => check_syntax_error(sort, marks, false),
          [[Mark.BadToken("?")], [Mark.IsMulti], [Mark.TypParseFailure]],
        ),
    List.map(~f=s => Language.Sort.Drv(s), Language.DrvSort.all)
    @ [Any, TPat, Rul, Mod],
  );

/* A broken item of a module or of a signature is listed once, as what it is,
   and leaves the items around it alone. */
let broken_item = ((src, wrong)) => {
  let (_, problems) = from_string_exn(src);
  check(
    list(pair(string, string)),
    src,
    wrong,
    List.map(problems, ~f=(p: ProblemCollection.problem) =>
      (
        ProblemCollection.show_problem_category(p.category),
        switch (p.source) {
        | FromInfo(ci) => Language.Info.cls_label(ci)
        | Structural(s) => s
        | FromProjector(_) => "projector"
        },
      )
    ),
  );
};

let broken_items_of_a_module =
  List.map(
    ~f=((item, wrong)) => ("{ let x = 1; " ++ item ++ " }", wrong),
    [
      ("1 @@ 2", [("Syntax", "Broken expression")]),
      ("1 @@ 2; let y = 3", [("Syntax", "Broken expression")]),
      ("1abc", [("Syntax", "Invalid expression")]),
      ("$; let y = 3", [("Syntax", "Invalid expression")]),
      ("?", []),
    ],
  );

let broken_items_of_a_signature =
  List.map(
    ~f=
      ((item, wrong)) =>
        ("let s : { let x : Int; " ++ item ++ " } = ? in s", wrong),
    [
      ("1 @@ 2", [("Syntax", "Broken signature item")]),
      ("1 @@ 2; let y : Int", [("Syntax", "Broken signature item")]),
      ("1abc", [("Syntax", "Invalid signature item")]),
      ("$; let y : Int", [("Syntax", "Invalid signature item")]),
      ("1 + 2", [("Syntax", "Broken signature item")]),
      /* A single misplaced term carries the mark itself, so a click
         leads to the offending piece, with the class of that piece. */
      ("[1]", [("Syntax", "List literal")]),
      ("(1, 2)", [("Syntax", "Tuple literal")]),
      ("if true then 1 else 2", [("Syntax", "If expression")]),
      (
        "1; 2",
        [
          ("Syntax", "Invalid signature item"),
          ("Syntax", "Invalid signature item"),
        ],
      ),
      ("?", []),
    ],
  );

let is_syntax_error_cases = [
  test_case("Broken items of a module", `Quick, () =>
    List.iter(~f=broken_item, broken_items_of_a_module)
  ),
  test_case("Broken items of a signature", `Quick, () =>
    List.iter(~f=broken_item, broken_items_of_a_signature)
  ),
  test_case("Syntax errors as items of a module", `Quick, () =>
    List.iter(
      ~f=syntax_error_as_module_item,
      [
        ("type S = { _ } in ()", "Invalid signature item"),
        ("{ let x = 1 1abc }", "Invalid expression"),
        ("{ let x = 1 1 @@ 2 }", "Broken expression"),
        ("{ let x = 1; 1 @@ 2 }", "Broken expression"),
        ("{ let x = 1; 1 @@ 2; let y = 3 }", "Broken expression"),
      ],
    )
  ),
  test_case(
    "A wildcard is valid syntax but cannot name a signature field",
    `Quick,
    () => {
      let (_, problems) = from_string_exn("type S = { let _ : Int } in ()");
      check(int, "static", 1, count_by_category(Static, problems));
      check(int, "syntax", 0, count_by_category(Syntax, problems));
    },
  ),
  test_case("Exp: highest mark decides", `Quick, highest_decides(Exp)),
  test_case("Pat: highest mark decides", `Quick, highest_decides(Pat)),
  test_case("Typ: any bad token or parse failure", `Quick, typ_syntax_error),
  test_case(
    "Other sorts never report a syntax error",
    `Quick,
    other_sorts_no_syntax_error,
  ),
];

let collect_cases = [
  test_case("Clean program has no errors", `Quick, clean_program),
  test_case("Juxtaposed literals", `Quick, juxtaposed_literals),
  test_case("Type mismatch", `Quick, type_mismatch),
  test_case(
    "Missing constructor argument in a pattern is a static error",
    `Quick,
    ctr_pat_missing_arg,
  ),
  test_case("Incomplete tile", `Quick, incomplete_tile),
  test_case("Trailing unbound var", `Quick, trailing_unbound_var),
  test_case("Trailing var after let", `Quick, trailing_var_after_let),
  test_case(
    "Projector errors surface as problems",
    `Quick,
    projector_error_collection,
  ),
  test_case(
    "Parentheses do not repeat an error",
    `Quick,
    wrapped_error_listed_once("(y)"),
  ),
  test_case(
    "Nested parentheses do not repeat an error",
    `Quick,
    wrapped_error_listed_once("(((y)))"),
  ),
  test_case(
    "Parentheses list the term they enclose",
    `Quick,
    parens_list_the_marked_term,
  ),
  test_case(
    "A fold does not repeat an error",
    `Quick,
    wrapped_error_listed_once("^^fold(y)"),
  ),
  test_case(
    "A fold over parentheses does not repeat an error",
    `Quick,
    wrapped_error_listed_once("^^fold((y))"),
  ),
  test_case(
    "Parentheses over a fold do not repeat an error",
    `Quick,
    wrapped_error_listed_once("(^^fold(y))"),
  ),
  test_case(
    "Parentheses under an annotation do not repeat an error",
    `Quick,
    wrapped_error_listed_once({|let x : Int = ((((("s"))))) in x|}),
  ),
  test_case("A wrong name in a signature is listed once", `Quick, () =>
    List.iter(
      ~f=
        p =>
          wrapped_error_listed_once(
            "type S = { let start : Int; let " ++ p ++ " } in 1",
            (),
          ),
      [
        "(even, odd) : Int",
        "((even, odd)) : Int",
        "((_) : Int) : Bool",
        "^^fold((even, odd)) : Int",
      ],
    )
  ),
];

/* In the definition, in a member and in the body, the tuple's
   nearest written ancestor is the parenthesis found in the term. */
let parens_of_an_item = () => {
  let z =
    AtOnce.zipper(
      "let a = (1, 2) in\nmodule M = {\n  let b = (3, 4)\n} in\n(a, M.b)",
    );
  let editor = Haz3lcore.Editor.Model.mk(z, ~root=Exp);
  let info_map = statics_of_editor(editor).info_map;
  let pairs = tuples(editor);
  check(int, "tuples in parentheses", 3, List.length(pairs));
  List.iter(
    pairs,
    ~f=((parens, id)) => {
      let info = Haz3lcore.Id.Map.find_exn(info_map, id);
      check(
        bool,
        "full ancestors",
        true,
        List.hd(Language.Info.ancestors_of(info)) == Some(parens),
      );
      check(
        bool,
        "nearest",
        true,
        Haz3lcore.ErrorSites.enclosing_parens(~info_map, id) == Some(parens),
      );
    },
  );
};

let nearest_measured_id_cases = [
  test_case(
    "tuple marks agree with the full ancestors",
    `Quick,
    parens_of_an_item,
  ),
  test_case(
    "nearest_measured_id returns self for measured id",
    `Quick,
    nearest_measured_id_self,
  ),
  test_case(
    "nearest_measured_id returns None for unknown id",
    `Quick,
    nearest_measured_id_invalid,
  ),
  test_case(
    "nearest_measured_id resolves ids inside a fold projector",
    `Quick,
    nearest_measured_id_inside_fold,
  ),
  test_case(
    "A static error inside a fold is listed at the projector",
    `Quick,
    static_error_inside_fold,
  ),
  test_case(
    "A tuple's mark is drawn over its parentheses",
    `Quick,
    tuple_mark_drawn_over_parens("let p : (Int, Int) = (1, 2, 3) in p"),
  ),
  test_case(
    "so is one checked under an implicit typfun (2955/F19)",
    `Quick,
    tuple_mark_drawn_over_parens("let p : (a, b) = (1, 2, 3) in p"),
  ),
  test_case(
    "An error inside a fold is shown at the projector",
    `Quick,
    error_inside_fold_located_at_projector({|let a = ^^fold(1 + "s") in a|}),
  ),
  test_case(
    "An error inside a nested fold is shown at the outer projector",
    `Quick,
    error_inside_fold_located_at_projector(
      {|let a = ^^fold(1 + ^^fold("s")) in a|},
    ),
  ),
  test_case(
    "a measured error draws an arm, with or without Simple Indication",
    `Quick,
    error_arms_measured,
  ),
  test_case(
    "an error inside a fold draws no arm, with or without Simple Indication",
    `Quick,
    error_arms_inside_fold,
  ),
  test_case("a measured module semicolon draws", `Quick, semi_arm_measured),
  test_case(
    "a module semicolon inside a fold draws no arm",
    `Quick,
    semi_arm_inside_fold,
  ),
];

let make_cases = [
  test_case("badge counts the listed rows", `Quick, badge_matches_rows),
  test_case("make: empty inputs", `Quick, make_empty_inputs),
  test_case(
    "make: counts each error inside one fold",
    `Quick,
    make_counts_each_error_in_a_fold,
  ),
  test_case(
    "make: single source produces single_source group",
    `Quick,
    make_single_source_single_group,
  ),
  test_case(
    "make: multi-source group has single_source=false",
    `Quick,
    make_multi_source_flag,
  ),
  test_case(
    "make: first-wins dedup across groups",
    `Quick,
    make_first_wins_dedup_across_groups,
  ),
  test_case(
    "make: aggregates counts across groups",
    `Quick,
    make_aggregates_counts_across_groups,
  ),
];

/* Where the caret stops, marked with |, when going from problem to problem as
   many times as there are marks in [expected]. The first stop is written
   first. */
let stops = (name, program, ~d, expected: list(string)) =>
  test_case(
    name,
    `Quick,
    () => {
      let start =
        Test_Editing.perform(
          editor_of_src(program).state.zipper,
          [
            Haz3lcore.Action.Move(
              switch (d) {
              | Util.Direction.Left => End
              | Right => Start
              },
            ),
          ],
        );
      let (_, shown) =
        List.fold_map(
          expected,
          ~init=start,
          ~f=(z, _) => {
            let z =
              Test_Editing.perform(
                z,
                [Haz3lcore.Action.Move(Goal(NextProblem(d)))],
              );
            (z, Haz3lcore.Printer.of_zipper(~caret="|", z));
          },
        );
      check(list(string), program, expected, shown);
    },
  );

/* No position indicates a + without spaces, so the caret goes beside it. After
   the last problem comes the first again. */
let stops_cases = [
  stops(
    "tight operators, to the right",
    "let t : (String, String) = (1+2, 3+4) in t",
    ~d=Right,
    [
      "let t : (String, String) = (1+|2, 3+4) in t",
      "let t : (String, String) = (1+2, 3+|4) in t",
      "let t : (String, String) = (1+|2, 3+4) in t",
    ],
  ),
  stops(
    "tight operators, to the left",
    "let t : (String, String) = (1+2, 3+4) in t",
    ~d=Left,
    [
      "let t : (String, String) = (1+2, 3+|4) in t",
      "let t : (String, String) = (1+|2, 3+4) in t",
      "let t : (String, String) = (1+2, 3+|4) in t",
    ],
  ),
  /* The call's error is at its closing parenthesis, after its argument's */
  stops(
    "a call and its argument, to the right",
    "let f : Int -> Int = ? in \"a\"++f(\"s\")",
    ~d=Right,
    [
      "let f : Int -> Int = ? in \"a\"++f(|\"s\")",
      "let f : Int -> Int = ? in \"a\"++f(\"s\")|",
      "let f : Int -> Int = ? in \"a\"++f(|\"s\")",
    ],
  ),
  stops(
    "a call and its argument, to the left",
    "let f : Int -> Int = ? in \"a\"++f(\"s\")",
    ~d=Left,
    [
      "let f : Int -> Int = ? in \"a\"++f(|\"s\")",
      "let f : Int -> Int = ? in \"a\"++f(\"s\")|",
      "let f : Int -> Int = ? in \"a\"++f(|\"s\")",
    ],
  ),
];

/* The sidebar marks the problem that the inspector shows at the caret */
let test_active_row = () =>
  List.iter(
    [
      ("let p = (a=1, b=2) in p.z|", 1),
      ("let p = (a=1, b=2) in p|.z", 0),
      ("1 + true|", 1),
      /* an error at a module's name */
      ("type S = { let x : Int; module x| : Int } in 1", 1),
    ],
    ~f=((marked, expected)) => {
      let col = String.index_exn(marked, '|');
      let z =
        Test_Editing.perform(
          editor_of_src(String.filter(marked, ~f=c => !Char.equal(c, '|'))).
            state.
            zipper,
          [Haz3lcore.Action.Move(Start)]
          @ List.init(col, ~f=_ =>
              Haz3lcore.Action.Move(Local(Right, ByChar))
            ),
        );
      let editor = Haz3lcore.Editor.Model.mk(z, ~root=Exp);
      let statics = statics_of_editor(editor);
      let collection =
        ProblemCollection.make(
          ~display_warnings=false,
          [
            {
              label: None,
              sources: [
                {
                  statics,
                  runtime_errors: Language.Id.Map.empty,
                  syntax: editor.syntax,
                },
              ],
            },
          ],
        );
      let active =
        sidebar_rows(
          ~cursor={
            ...Web.Cursor.empty,
            info: Haz3lcore.Indicated.ci_of(z, statics.info_map),
            inspected: Haz3lcore.Indicated.presented_ci(z, statics.info_map),
          },
          collection,
          ".problem-row.active",
        );
      check(int, marked, expected, List.length(active));
    },
  );

let single_source = (~display_warnings=true, source) =>
  ProblemCollection.make(
    ~display_warnings,
    [
      {
        label: None,
        sources: [source],
      },
    ],
  );

/* The status shown on each row of the sidebar for [code], or on each of the
   [rows] selected. */
let check_row_statuses = (~rows=".problem-row", code, expected) => {
  let collection = single_source(source_from_string(code));
  Virtual_dom_test_helpers.Node_helpers.(
    check(
      list(string),
      code,
      expected,
      sidebar_rows(collection, rows ++ " > .status")
      |> List.map(~f=node =>
           inner_text(node)
           |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
           |> String.split_on_chars(~on=[' ', '\n', '\t'])
           |> List.filter(~f=word => !String.is_empty(word))
           |> String.concat(~sep=" ")
         ),
    )
  );
};

let test_warning_message = () => {
  check_row_statuses("let x = 1 in 2", ["Warning: Variable x is unused."]);
};

let errors_of = (statics: Haz3lcore.CachedStatics.t) => {
  let eval_info =
    Test_Evaluator_Prelude.eval_info_with_probes(
      Test_Evaluator_Prelude.no_probes,
      statics.term,
      statics.info_map,
    );
  let (_, state) =
    Language.Evaluator.evaluate(
      ~eval_info,
      ~env=Language.Builtins.env_init,
      statics.elaborated,
    );
  Language.EvaluatorState.get_errors(state);
};

/* The worker's answer for a Prelude that a student can only read */
let student_prelude = () => {
  open Web;
  let settings = {
    ...Settings.Model.init,
    instructor_mode: false,
  };
  let model =
    TheoremExercise.blank_spec(~title="T", ~module_name="M")
    |> TheoremExerciseMode.Model.of_spec;
  let updated =
    TheoremExerciseMode.Update.update(
      ~settings,
      Prelude(ResultAction(UpdateResult(ResultFail(Timeout)))),
      model,
    );
  check(
    bool,
    "the answer is taken",
    true,
    switch (Util.Calc.get_value(updated.model.cells.prelude.result.result)) {
    | ResultFail(Timeout) => true
    | ResultFail(_)
    | ResultOk(_)
    | ResultPending(_) => false
    },
  );
};

/* A cell that runs another cell's code before its own, as an exercise's Setup
   runs that of its Prelude. What fails there is listed with the Prelude. */
let errors_in_another_cell = () => {
  let prelude = editor_of_src("let f = fun n -> 1 / n in ()");
  let prelude_statics = statics_of_editor(prelude);
  let check_cell = (name, stitch) => {
    let cell = editor_of_src("f(0)");
    let cell_statics =
      Haz3lcore.CachedStatics.init(
        ~settings=Language.CoreSettings.on,
        ~is_dynamic_term=false,
        ~stitch,
        ~root=Exp,
        cell.state.zipper,
      );
    let group = (label, editor: Haz3lcore.Editor.t, statics) =>
      ProblemCollection.{
        label: Some(label),
        sources: [
          {
            statics,
            runtime_errors: errors_of(statics),
            syntax: editor.syntax,
          },
        ],
      };
    let { groups, _ }: ProblemCollection.problem_collection =
      ProblemCollection.make(
        ~display_warnings=false,
        [
          group("Prelude", prelude, prelude_statics),
          group(name, cell, cell_statics),
        ],
      );
    check(
      list(pair(option(string), int)),
      "where the error is listed",
      [(Some("Prelude"), 1), (Some(name), 0)],
      List.map(groups, ~f=(g: ProblemCollection.problem_group) =>
        (
          g.label,
          List.Assoc.find(
            g.counts,
            ProblemCollection.Runtime,
            ~equal=Poly.equal,
          )
          |> Option.value(~default=0),
        )
      ),
    );
  };

  check_cell("Setup", Web.EditorUtil.append_exp(prelude_statics.term));
  check_cell("Theorem", theorem =>
    Web.TheoremExerciseMode.stitch(
      ~prelude=prelude_statics.term,
      ~lemmas=Test_Evaluator_Prelude.parse_exp("()"),
      ~theorem,
    )
    |> snd
  );
};

/* What the evaluator says went wrong is listed at the place in the program,
   also if the result does not show it. */
let runtime_errors = () => {
  let check_list = (src, expected) => {
    let editor = editor_of_src(src);
    let statics = statics_of_editor(editor);
    let runtime_errors = errors_of(statics);
    let ctx =
      ProblemCollection.make_problem_context(
        ~display_warnings=true,
        ~statics,
        ~runtime_errors,
        ~syntax=editor.syntax,
      );
    let listed =
      ProblemCollection.collect_all_problems(ctx)
      |> List.filter_map(~f=(p: ProblemCollection.problem) =>
           switch (p.category, p.source) {
           | (Runtime, Structural(message)) =>
             let at = Language.Statics.Map.lookup_exp(p.id, statics.info_map);
             Some((
               Option.value_map(at, ~default="", ~f=info =>
                 Test_Statics_ElabTypes.text(info.user_term)
               ),
               message,
             ));
           | (Runtime, FromInfo(_) | FromProjector(_)) =>
             fail("a runtime error without its message")
           | (Syntax | Hole | Static | Warning | Projector, _) => None
           }
         );
    check(
      list(pair(string, string)),
      src,
      List.sort(expected, ~compare=Poly.compare),
      List.sort(listed, ~compare=Poly.compare),
    );
  };
  let zero = "Division by zero has no result";
  check_list("1 / 0", [("1 / 0", zero)]);
  check_list(
    "head([])",
    [("head([])", "An empty list has no head or tail")],
  );
  check_list(
    "nth([1], 5)",
    [("nth([1], 5)", "This index is outside the list")],
  );
  check_list("let head = fun xs -> undefined in head([])", []);
  check_list("[1 / 0, 2 / 0]", [("1 / 0", zero), ("2 / 0", zero)]);
  check_list("let x = 1 / 0 in 2", [("1 / 0", zero)]);
  check_list("test 1 / 0 == 1 end", [("1 / 0", zero)]);
  check_list("^^fold(1 / 0)", [("1 / 0", zero)]);
  /* Once, however often it is run */
  check_list(
    "let f = fun n -> 1 / n in (f(0), f(1), f(0))",
    [("1 / n", zero)],
  );
  /* At the call that failed, not at the one that passes it on */
  check_list("fst((int_mod(1, 0), 2))", [("int_mod(1, 0)", zero)]);
  /* At the call in the program, if it is in the code of the library */
  check_list(
    "fold_left([1, 0], int_divide, 1)",
    [("fold_left([1, 0], int_divide, 1)", zero)],
  );
  check_list("1 / 2", []);
  check_list("? / 0", []);
  check_list("if false then 1 / 0 else 2", []);
};

/* Each call has its own report at the source id, even if both calls
   look alike and neither result reaches the end of the program. */
let both_sites_report = (((left, first), (right, second))) => {
  open Language;
  let src = "let _ = " ++ left ++ " in let _ = " ++ right ++ " in 0";
  let statics = statics_of_editor(editor_of_src(src));
  switch (statics.term.term) {
  | Let(_, a, { term: Let(_, b, _), _ }) =>
    let expected =
      Id.Map.of_alist_exn([
        (Exp.rep_id(a), first),
        (Exp.rep_id(b), second),
      ]);
    Id.Map.equal(InvalidOperationError.equal, expected, errors_of(statics));
  /* Only the two generated let bindings supply the two source sites. */
  | _ => fail(src)
  };
};

let reporting_law = {
  let calls = QCheck.make(~print=fst, Programs.pick(Programs.failed_calls));
  QuickAndSlow.law(
    ~quick=3,
    ~count=50,
    "Each discarded call reports its own reason at its source",
    QCheck.pair(calls, calls),
    both_sites_report,
  );
};

let jumps = (collection, flat) => {
  let settings = Web.Settings.Model.init;
  let sidebar = settings.sidebar;
  let settings = {
    ...settings,
    sidebar: {
      ...sidebar,
      problems: {
        ...sidebar.problems,
        flat,
      },
    },
  };
  let targets = ref([]);
  let globals =
    Web.Globals.Model.{
      ...init(~settings, ()),
      inject_global: action => {
        switch (action) {
        | JumpToTile(id) => targets := [id, ...targets^]
        /* Any other action violates the row-jump invariant. */
        | _ => fail("a problem row jumps to its term")
        };
        Ui_effect.Ignore;
      },
    };
  open Virtual_dom_test_helpers.Node_helpers;
  Web.ProblemSidebar.view(~globals, ~cursor=Web.Cursor.empty, ~collection)
  |> unsafe_convert_exn
  |> select(~selector=".problem-row")
  |> List.iter(~f=row => User_actions.click_on(row));
  List.rev(targets^);
};

/* Grouped rows follow source order within a category. Flat rows follow
   source order across categories too. Each click goes to that row's term. */
let row_order = () => {
  let source = source_from_string("let x = missing in absent");
  let collection = single_source(source);
  let id = token =>
    Test_HighlightProjector.tile(token, source.syntax.segment)
    |> Option.value_exn
    |> Haz3lcore.Piece.id;
  let jumps = jumps(collection);
  let sites =
    list(
      testable(
        Fmt.using(Haz3lcore.Id.to_string, Fmt.string),
        Haz3lcore.Id.equal,
      ),
    );
  check(
    sites,
    "grouped",
    [id("missing"), id("absent"), id("x")],
    jumps(false),
  );
  check(
    sites,
    "flat",
    [id("x"), id("missing"), id("absent")],
    jumps(true),
  );
};

let with_elaboration =
    (statics: Haz3lcore.CachedStatics.t, editor: Haz3lcore.Editor.Model.t) => {
  Haz3lcore.(
    CachedSyntax.mk(
      ~info_map=statics.info_map,
      ~dyn_map=Language.Dynamics.Map.empty,
      ~show_implicit_quantifiers=false,
      ~elaborated=Some(statics.elaborated),
      editor.state.zipper,
    )
  );
};

/* A table that fails after elaboration has a row as well as an inline error. */
let table_error = () => {
  open Haz3lcore;
  let editor = editor_of_src("^^table([(a=1)]) : [(b=Int)]");
  let statics = statics_of_editor(editor);
  let syntax = with_elaboration(statics, editor);
  let collection =
    single_source(
      ~display_warnings=false,
      {
        statics,
        syntax,
        runtime_errors: Language.Id.Map.empty,
      },
    );
  let messages =
    List.map(
      Id.Map.data(syntax.projector_errors), ~f=(e: ProjectorBase.error) =>
      e.message
    );
  check(int, "one table error", 1, List.length(messages));
  open Virtual_dom_test_helpers.Node_helpers;
  let rows_for = (~flat) => {
    let settings = Web.Settings.Model.init;
    let sidebar = settings.sidebar;
    let settings = {
      ...settings,
      sidebar: {
        ...sidebar,
        problems: {
          ...sidebar.problems,
          flat,
        },
      },
    };
    let panel =
      Web.ProblemSidebar.view(
        ~globals=Web.Globals.Model.init(~settings, ()),
        ~cursor=Web.Cursor.empty,
        ~collection,
      )
      |> unsafe_convert_exn;
    select(
      panel,
      ~selector=".problem-row.projector-error > .problem-description",
    )
    |> List.map(~f=inner_text);
  };
  check(
    list(string),
    "the table's error survives grouping",
    messages,
    rows_for(~flat=false),
  );
  check(
    list(string),
    "the table's error appears in flat layout",
    messages,
    rows_for(~flat=true),
  );
  check(
    option(int),
    "the badge counts it",
    Some(1),
    List.Assoc.find(collection.counts, Projector, ~equal=Poly.equal),
  );
};

let tests = [
  (
    "ProblemCollection.ActiveRow",
    [
      test_case("the order of row targets", `Quick, row_order),
      test_case("the table error after elaboration", `Quick, table_error),
      test_case("the warning message", `Quick, test_warning_message),
      test_case("the inspected problem", `Quick, test_active_row),
    ],
  ),
  (
    "ProblemCollection.Runtime",
    reporting_law
    @ [
      test_case("what the evaluator reports", `Quick, runtime_errors),
      test_case("in another cell's code", `Quick, errors_in_another_cell),
      test_case(
        "a student's Prelude gets its result",
        `Quick,
        student_prelude,
      ),
    ],
  ),
  ("ProblemCollection.Stops", stops_cases),
  ("ProblemCollection.Collect", collect_cases),
  ("ProblemCollection.NearestMeasuredId", nearest_measured_id_cases),
  ("ProblemCollection.Make", make_cases),
  ("ProblemCollection.IsSyntaxError", is_syntax_error_cases),
];
