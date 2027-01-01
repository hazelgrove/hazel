open Stdlib;
open Alcotest;
open Haz3lcore;
open Language;

/* The ⇓ toggle's probe: one drawer probe on the program's last
   expression, re-anchored as that expression changes */

let zipper = (src: string): Zipper.t =>
  switch (Parser.to_zipper(~root=Exp, src)) {
  | Some(z) => z
  | None => Alcotest.fail("untypeable: " ++ src)
  };

let analysed = (z: Zipper.t) => {
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  (
    info_map,
    CachedSyntax.mk(
      ~show_implicit_quantifiers=false,
      ~info_map,
      ~dyn_map=Id.Map.empty,
      z,
    ),
  );
};

let text = (syntax: CachedSyntax.t, id: Id.t): string =>
  switch (TermData.segment(id, syntax.term_data)) {
  | Some(seg) => Printer.of_segment(~holes="?", seg) |> String.trim
  | None => "<no segment>"
  };

let tail_text = (src: string): string => {
  let (_, syntax) = analysed(zipper(src));
  switch (AutoProbePerform.tail_id(syntax)) {
  | Some(id) => text(syntax, id)
  | None => "<none>"
  };
};

let update = (~on, z: Zipper.t): Zipper.t => {
  let (info_map, syntax) = analysed(z);
  AutoProbePerform.update_tail(~on, ~syntax, ~info_map, z);
};

let run = z => {
  let s =
    CachedStatics.init_from_term(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~probe_ids=CachedStatics.probe_ids_of_zipper(z),
      MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
    );
  let eval_info =
    EvalInfo.of_info_map(
      ~pinned=None,
      ~probe_all=false,
      ~targets=s.targets,
      s.info_map,
    );
  (s, Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, s.elaborated));
};

let evaluate = z => {
  let (_, (value, state)) = run(z);
  (value, EvaluatorState.get_probes(state));
};

/* the rows [z]'s drawers reserve under the code */
let with_samples = z => {
  let (info_map, syntax) = analysed(z);
  let (_, probes) = evaluate(z);
  (
    info_map,
    probes,
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=false,
      z,
      info_map,
      probes,
      syntax,
    ),
  );
};
let reserved = z => {
  let (_, _, syntax) = with_samples(z);
  syntax.refractor_rows;
};

/* by the predicate the views use */
let is_program_value = (z: Zipper.t, id: Id.t): bool =>
  switch (Id.Map.find(CachedSyntax.refractor_entries(z.refractors), id)) {
  | Some(e) =>
    ProjectorInfo.is_program_value(
      ~tail=z.refractors.tail_target,
      id,
      e.kind,
      e.model,
    )
  | None => false
  };

/* ⇓ on over a program, with its tail */
let tail_on = (src: string): (Zipper.t, Id.t) => {
  let z = update(~on=true, zipper(src));
  (z, Option.get(z.refractors.tail_target));
};

/* a pin or step-into makes the ⇓ probe a manual probe */
let promoted = (): (Zipper.t, Id.t) => {
  let (z, tail) = tail_on("let x = 1 in\nx + 1");
  let (info_map, syntax) = analysed(z);
  (
    ProbePerform.promote_to_manual(tail, z)
    |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map),
    tail,
  );
};

/* a manual probe already on the last expression, then ⇓ on */
let manual_first = (): (Zipper.t, Id.t) => {
  let z = update(~on=true, zipper("let x = 1 in\n^^probe(x + 1)"));
  (z, Option.get(AutoProbePerform.tail_id(snd(analysed(z)))));
};

let finds_tail = () => {
  check(string, "a bare expression", "1 + 2", tail_text("1 + 2"));
  check(
    string,
    "past lets",
    "f(x)",
    tail_text("let x = 1 in\nlet f = fun y -> y in\nf(x)"),
  );
  check(
    string,
    "past a type and a test",
    "(a, b)",
    tail_text(
      "type t = Int in\nlet a = 1 in\ntest a == 1 end;\nlet b = 2 in\n(a, b)",
    ),
  );
  check(
    string,
    "past a filter",
    "x + 1",
    tail_text("hide $e in\nlet x = 1 in\nx + 1"),
  );
};

/* on: a drawer probe at the tail; off: gone */
let toggles = () => {
  let z = zipper("let x = 1 in\nx + 1");
  let on = update(~on=true, z);
  let tail = on.refractors.tail_target;
  check(bool, "anchored", true, tail != None);
  let entry =
    Option.bind(tail, id => Id.Map.find(on.refractors.multis.ephemerals, id));
  check(
    bool,
    "a drawer",
    true,
    switch (entry) {
    | Some(e) => e.model == ProbeProj.tail_model
    | None => false
    },
  );
  check(
    bool,
    "probed",
    true,
    Id.Map.mem(CachedStatics.probe_ids_of_zipper(on), Option.get(tail)),
  );
  let off = update(~on=false, on);
  check(bool, "unanchored", true, off.refractors.tail_target == None);
  check(
    bool,
    "removed",
    false,
    Id.Map.mem(off.refractors.multis.ephemerals, Option.get(tail)),
  );
};

/* The manual probe wins even when it is added after the program drawer. */
let toggle_existing = press => {
  let (z, id) = tail_on("1");
  let toggle = z => press(id, z) |> update(~on=true);
  let manual = toggle(z);
  check(
    bool,
    "there is a manual probe",
    true,
    List.mem_assoc(id, manual.refractors.manuals),
  );
  check(
    bool,
    "only one entry",
    false,
    Id.Map.mem(manual.refractors.multis.ephemerals, id),
  );
  check(bool, "manual control", false, is_program_value(manual, id));
  let back = toggle(manual);
  check(bool, "back under the program", true, is_program_value(back, id));
  check(
    bool,
    "can open it again",
    true,
    List.mem_assoc(id, toggle(back).refractors.manuals),
  );
};

/* a steady program keeps its entry (and the drawer state in it) */
let steady = () => {
  let z = update(~on=true, zipper("let x = 1 in\nx + 1"));
  let again = update(~on=true, z);
  check(
    bool,
    "same ephemerals",
    true,
    again.refractors.multis.ephemerals === z.refractors.multis.ephemerals,
  );
};

/* a manual probe on the last expression wins over the tail's: it stays
   an ordinary probe, and the tail still names its term */
let manual_wins = () => {
  let (z, last) = manual_first();
  check(
    bool,
    "a manual probe",
    true,
    List.mem_assoc(last, z.refractors.manuals),
  );
  check(bool, "the tail", true, z.refractors.tail_target == Some(last));
  check(
    bool,
    "no ephemeral beside it",
    false,
    Id.Map.mem(z.refractors.multis.ephemerals, last),
  );
  check(bool, "not the program value", false, is_program_value(z, last));
  check(bool, "steady", true, update(~on=true, z) === z);
};

/* the ⇓ probe stays itself once made manual; ⇓ off makes it a drawer
   probe of its own, and ⇓ on takes it back */
let promoted_stays = () => {
  let (z, tail) = promoted();
  let again = update(~on=true, z);
  check(bool, "still the ⇓ probe", true, is_program_value(again, tail));
  check(bool, "steady", true, again === z);
  let off = update(~on=false, z);
  check(bool, "off: not", false, is_program_value(off, tail));
  check(
    bool,
    "a drawer probe of its own",
    true,
    List.assoc_opt(tail, off.refractors.manuals)
    |> Option.map((e: Refractors.entry) => e.model)
    == Some(ProbeProj.tail_model),
  );
  check(
    bool,
    "on again: the ⇓ probe",
    true,
    is_program_value(update(~on=true, off), tail),
  );
};

/* a ⇓ probe entry made afresh (an auto-probe anchor on the last
   expression let go, say) still opens as a drawer */
let remade_drawer = () => {
  let (z, tail) = tail_on("let x = 1 in\nx + 1");
  let (info_map, syntax) = analysed(z);
  let z =
    ProbePerform.rm_multi(~drill=false, ~info_map, tail, z)
    |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map);
  check(
    bool,
    "a drawer",
    true,
    Id.Map.find(z.refractors.multis.ephemerals, tail)
    == Some(Refractors.mk_entry(~model=ProbeProj.tail_model, Probe)),
  );
};

/* the ⇓ probe's projector is told so, whichever way it's held */
let projector_flag = () => {
  let data = (~visible=?, (z: Zipper.t, id: Id.t)) => {
    let (info_map, syntax) = analysed(z);
    Web.RefractorView.mk_data(
      ~refractors=CachedSyntax.refractor_entries(z.refractors),
      ~syntax,
      ~indicated=None,
      ~statics=info_map,
      ~dynamics=Dynamics.Map.empty,
      ~sample_focus=z.refractors.sample_focus,
      ~editor_active=false,
      ~read_only=false,
      ~tail=z.refractors.tail_target,
      ~visible?,
      (),
    )
    |> List.find_opt((d: Web.ProjectorView.Model.projector_data) =>
         d.p.id == id
       );
  };
  let flag = site => Option.get(data(site)).info.program_value;
  let below = site => {
    let rows =
      Web.Globals.VisibleRows.{
        first: 3,
        last: 5,
      };
    Option.is_some(data(~visible=rows, site));
  };
  check(bool, "the ⇓ probe", true, flag(tail_on("let x = 1 in\nx + 1")));
  check(bool, "made manual", true, flag(promoted()));
  check(bool, "a manual probe already there", false, flag(manual_first()));
  check(
    bool,
    "the value can extend below the source",
    true,
    below(promoted()),
  );
  check(
    bool,
    "a regular probe stays on its own line",
    false,
    below(manual_first()),
  );
};

/* the ⇓ probe draws no arms on the code, whichever way it's held */
let no_arms = () => {
  let arms = ((z: Zipper.t, _)): int => {
    let (_, syntax) = analysed(z);
    Web.Arms.Refractors.of_zipper(
      ~font_metrics=Web.FontMetrics.init,
      ~syntax,
      ~completion=Web.Arms.lazy_completion(z),
      z,
    )
    |> List.length;
  };
  check(int, "the ⇓ probe", 0, arms(tail_on("let x = 1 in\nx + 1")));
  check(int, "made manual", 0, arms(promoted()));
  check(
    bool,
    "a manual probe already there",
    true,
    arms(manual_first()) > 0,
  );
};

/* In the simplified style the indicated term has one arm. The ⇓ probe
   draws none of its own, so the term keeps the arm it has without it. */
let simple_arm = () => {
  let arm = (z: Zipper.t) => {
    let (_, syntax) = analysed(z);
    Web.Arms.Indicated.term(
      ~simple_indication=true,
      ~font_metrics=Web.FontMetrics.init,
      ~syntax,
      ~completion=Web.Arms.lazy_completion(z),
      z,
    )
    |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
    |> Virtual_dom_test_helpers.Node_helpers.select(
         ~selector=".indication path",
       )
    |> List.length;
  };
  let src = "let x = 1 in\nx";
  let plain = arm(zipper(src));
  let (on, tail) = tail_on(src);
  check(bool, "an arm without ⇓", true, plain > 0);
  check(int, "the same with ⇓", plain, arm(on));
  check(
    int,
    "made manual",
    plain,
    arm(ProbePerform.promote_to_manual(tail, on)),
  );
  check(
    int,
    "a manual probe draws its own",
    0,
    arm(zipper("let x = 1 in\n^^probe(x)")),
  );
};

/* the program's drawer is drawn after the program and reserves no rows,
   so toggling ⇓ never moves the code */
let reserves_nothing = () => {
  let z = update(~on=true, zipper("let x = 1 in\nx + 1"));
  check(bool, "no rows", true, Id.Map.is_empty(reserved(z)));
};

/* a pin or step-into makes the ⇓ probe a manual probe; its drawer stays
   after the program, so still no rows */
let promoted_reserves_nothing = () => {
  let (z, tail) = promoted();
  check(
    bool,
    "a manual probe",
    true,
    List.mem_assoc(tail, z.refractors.manuals),
  );
  check(
    bool,
    "no ephemeral beside it",
    false,
    Id.Map.mem(z.refractors.multis.ephemerals, tail),
  );
  check(bool, "no rows", true, Id.Map.is_empty(reserved(z)));
};

/* its rows come back when it stops being the ⇓ probe, though no
   refractor entry changed */
let rows_follow_role = () => {
  let (z, _) = promoted();
  let (info_map, probes, syntax) = with_samples(z);
  check(
    bool,
    "none as the ⇓ probe",
    true,
    Id.Map.is_empty(syntax.refractor_rows),
  );
  let off = update(~on=false, z);
  let syntax =
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=false,
      ~elaborated=None,
      off,
      info_map,
      probes,
      syntax,
    );
  check(
    bool,
    "its own once ⇓ is off",
    false,
    Id.Map.is_empty(syntax.refractor_rows),
  );
};

/* a drawer's rows go under its term's last line, not under its operator:
   `1 +` / `2` gets no blank line between */
let rows_under_last_line = () => {
  let z = zipper("1 +\n2");
  let (_, syntax) = analysed(z);
  let plus = Option.get(AutoProbePerform.tail_id(syntax));
  let key = CachedSyntax.rows_key(plus, syntax.term_data);
  check(bool, "not the operator", true, key != plus);
  let seg = Zipper.unselect_and_zip(z);
  let row_of_2 = rows => {
    let m = Measured.of_segment(seg, Id.Map.empty, rows);
    switch (Measured.find_by_id(key, m)) {
    | Some(mm) => mm.origin.row
    | None => Alcotest.fail("no 2")
    };
  };
  check(int, "2 on the next line", 1, row_of_2(Id.Map.singleton(key, 1)));
  check(
    int,
    "keyed by the operator, a blank line",
    2,
    row_of_2(Id.Map.singleton(plus, 1)),
  );
};

/* `x + 1` and its `1` end on one tile: the taller of their drawers counts,
   whichever comes first */
let rows_shared_end = () => {
  let z = zipper("let x = 1 in\nx + 1");
  let (_, syntax) = analysed(z);
  let whole = Option.get(AutoProbePerform.tail_id(syntax));
  let last = CachedSyntax.rows_key(whole, syntax.term_data);
  let rows = stepped => {
    let entry = Refractors.mk_entry(~model=ProbeProj.tail_model, Probe);
    let z =
      Zipper.update_refractors(z, r =>
        {
          ...r,
          manuals: [(whole, entry), (last, entry)],
          stepping:
            Some({
              probe_id: stepped,
              stack: [],
              opened: None,
            }),
        }
      );
    let (_, _, s) = with_samples(z);
    let drawers =
      CachedSyntax.live_drawers(
        [(Steps(Option.get(z.refractors.stepping)), 7)],
        s.drawers,
      );
    Id.Map.find(
      CachedSyntax.with_drawers(z, drawers, s).refractor_rows,
      last,
    );
  };
  check(option(int), "the whole's", Some(7), rows(whole));
  check(option(int), "its last operand's", Some(7), rows(last));
};

/* Evaluating without any probes gives the value shown by the tail sample. */
let agrees = src => {
  let (value, _) = evaluate(zipper(src));
  let (z, id) = tail_on(src);
  let (_, probes) = evaluate(z);
  switch (Id.Map.find(probes, id)) {
  | Some([sample]) => Exp.fast_equal(value, sample.value)
  | _ => false
  };
};

/* A slide can outlive its parse in MakeTerm's small-program cache.
   Looking up its last value must leave every more recent parse alone. */
let retained_tail = () => {
  let (_, syntax) = analysed(zipper("let x = 1 in x"));
  /* Fill all 64 slots (MakeTerm.memo_by_size) with the other cells. */
  let segments = Test_MakeTerm.small_segments(64);
  let hot = List.map(MakeTerm.go, segments);
  let id = Option.get(AutoProbePerform.tail_id(syntax));
  check(string, "the last expression", "x", text(syntax, id));
  /* Filling the cache with one extra parse would evict the oldest.
     Read newest first so a miss cannot evict another unchecked entry. */
  let hits =
    List.fold_left2(
      (n, seg, saved) =>
        n + (Core.phys_equal(MakeTerm.go(seg), saved) ? 1 : 0),
      0,
      List.rev(segments),
      List.rev(hot),
    );
  check(int, "recent parses retained", List.length(segments), hits);
};

let tests = (
  "TailProbe",
  [
    test_case(
      "finding the last value never re-parses the slide",
      `Quick,
      retained_tail,
    ),
    test_case("Ctrl+E three times over the visible value of 1", `Quick, () =>
      toggle_existing((_, z) =>
        Test_Editing.perform(z, [Probe(ToggleManual)])
      )
    ),
    test_case("toggle over the visible value of 1", `Quick, () =>
      toggle_existing((id, z) => {
        let (info_map, syntax) = analysed(z);
        ProbePerform.toggle_manual(~syntax, id, ~info_map, z);
      })
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=80,
      "the tail sample is the evaluated program",
      Test_RoundtripFuzz.drawer_programs,
      agrees,
    )
  @ [
    test_case(
      "the program's drawer reserves no rows",
      `Quick,
      reserves_nothing,
    ),
    test_case(
      "a promoted program drawer reserves no rows",
      `Quick,
      promoted_reserves_nothing,
    ),
    test_case("rows follow the ⇓ role", `Quick, rows_follow_role),
    test_case(
      "drawer rows under the last line",
      `Quick,
      rows_under_last_line,
    ),
    test_case("drawers ending on one tile", `Quick, rows_shared_end),
    test_case("the last expression", `Quick, finds_tail),
    test_case("on and off", `Quick, toggles),
    test_case("steady", `Quick, steady),
    test_case("a manual probe wins", `Quick, manual_wins),
    test_case("made manual, still the ⇓ probe", `Quick, promoted_stays),
    test_case("a remade entry is a drawer", `Quick, remade_drawer),
    test_case("its projector is told", `Quick, projector_flag),
    test_case("no arms on the code", `Quick, no_arms),
    test_case("the last term's own arm", `Quick, simple_arm),
  ],
);
