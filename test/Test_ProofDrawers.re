open Stdlib;
open Alcotest;
open Haz3lcore;
open Language;

/* A drawer under each top-level theorem, holding its proof */

let calc = (~on=true, ~edited=true, ce) =>
  Web.CellEditor.Update.calculate(
    ~settings=CoreSettings.on,
    ~drawers=on,
    ~is_edited=edited,
    ~statics_mode=Force,
    ~queue_worker=None,
    ~stitch=x => x,
    ce,
  );

let cell = src =>
  Web.CellEditor.Model.mk(
    Editor.Model.mk(~root=Exp, Test_TailProbe.zipper(src)),
  )
  |> calc;
let rows = (ce: Web.CellEditor.Model.t) =>
  ce.editor.editor.syntax.refractor_rows;

let placed = (src, n, ()) => {
  let ce = cell(src);
  let ids = Util.Calc.get_saved([], ce.result.theorems.thms);
  check(int, "all recorded", n, List.length(ids));
  check(int, "one drawer each", n, Id.Map.length(rows(ce)));
  let probes =
    CachedStatics.probe_ids_of_zipper(ce.editor.editor.state.zipper);
  List.iter(
    id => {
      check(bool, "under the theorem", true, Id.Map.mem(rows(ce), id));
      check(bool, "never sampled", false, Id.Map.mem(probes, id));
    },
    ids,
  );
  check(
    bool,
    "steady",
    true,
    Id.Map.equal(Int.equal, rows(ce), rows(calc(ce))),
  );
  check(bool, "off", true, Id.Map.is_empty(rows(calc(~on=false, ce))));
};

/* a probe on the theorem itself takes nothing from its proof */
let probed = () => {
  let ce = cell("theorem a = 1 + 1 == 2 in\nlet x = 5 in\nx");
  let id = List.hd(Util.Calc.get_saved([], ce.result.theorems.thms));
  let zipper =
    Zipper.update_refractors(ce.editor.editor.state.zipper, r =>
      {
        ...r,
        manuals: [(id, Refractors.mk_entry(Probe))],
      }
    );
  let with_probe =
    calc({
      ...ce,
      editor: {
        ...ce.editor,
        editor: {
          ...ce.editor.editor,
          state: {
            ...ce.editor.editor.state,
            zipper,
          },
        },
      },
    });
  check(
    option(int),
    "its rows",
    Id.Map.find(rows(ce), id),
    Id.Map.find(rows(with_probe), id),
  );
};

/* A selection names its theorem even if the list changes order. */
let step_focus = () => {
  let ce = cell("theorem a = 1 == 1 in\ntheorem b = 2 == 2 in\n1");
  let model = ce.result.theorems;
  let ids = Util.Calc.get_saved([], model.thms);
  let id = List.hd(ids);
  let focused = thms =>
    Web.Theorems.Focus.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~focus=(id, Web.StepperBase.Here()),
      {
        ...model,
        thms: Calculated(thms),
      },
    );
  check(
    bool,
    "a step in the same proof",
    true,
    Option.is_some(focused(List.rev(ids)).editor),
  );
  check(
    bool,
    "none after removal",
    true,
    Option.is_none(focused(List.tl(ids)).editor),
  );
};

let step = (id, c) =>
  Web.CellEditor.Update.update(
    ~settings=Web.Settings.Model.init,
    ResultAction(TheoremsAction(TheoremUpdate(id, StepForward(0)))),
    c,
  ).
    model
  |> calc(~edited=false);

/* The first call supplies the one proof. Its step must survive the next
   calculation even when later calls bound x to a different value. */
let step_at_first_call = (src, expected) => {
  let c = cell(src);
  let id = List.hd(Util.Calc.get_saved([], c.result.theorems.thms));
  let root = (c: Web.CellEditor.Model.t) =>
    Id.Map.find_exn(c.result.theorems.thm_map, id).stepper_view.root;
  let stepped = step(id, c);
  let check_step = c => {
    let next =
      Option.map(
        (step: Web.StepperBase.step_model) =>
          QCheck_Util.show_core_exp(Util.Calc.get_saved_exc(step.expr)),
        root(c).next_step,
      );
    check(option(string), src, Some(expected), next);
  };
  check_step(stepped);
  let idle = calc(~edited=false, stepped);
  check_step(idle);
  check(
    bool,
    "an idle frame reuses the proof analysis",
    true,
    Core.phys_equal(
      Util.Calc.get_saved_exc(root(stepped).editor_info_map),
      Util.Calc.get_saved_exc(root(idle).editor_info_map),
    ),
  );
};

/* Exactly one call of f satisfies its theorem. */
let opposite_calls =
  QCheck.Gen.map(
    ((n, ops, holds)) => {
      let goal = "x == " ++ string_of_int(holds ? n : n + 1);
      (Test_RoundtripFuzz.call_twice(~goal, n, ops), string_of_bool(holds));
    },
    Test_RoundtripFuzz.drawer_call_inputs,
  );

/* Compare with the first argument, independently of the recorded environments. */
let first_goal = ((src, expected)) => {
  step_at_first_call(src, expected);
  true;
};

let tests = (
  "ProofDrawers",
  [
    test_case(
      "a drawer under each theorem",
      `Quick,
      placed(
        "theorem a = 1 + 1 == 2 in\nlet x = 5 in\ntheorem b = x == 5 in\nx",
        2,
      ),
    ),
    test_case(
      "a module member",
      `Quick,
      placed(
        "module M = { theorem a = 1 + 1 == 2 in 1; let x = 2 } in M.x",
        1,
      ),
    ),
    test_case(
      "a theorem in a function called twice",
      `Quick,
      placed("let f = fun x -> theorem a = 1 == 1 in x in\nf(1) + f(2)", 1),
    ),
    test_case("the proof step keeps the first call's argument", `Quick, () =>
      step_at_first_call(
        "let f = fun x -> theorem t = x == x in x in (f(1), f(2))",
        "true",
      )
    ),
    test_case("the first call can disprove the goal", `Quick, () =>
      step_at_first_call(
        "let f = fun x -> theorem t = x == 1 in x in (f(2), f(1))",
        "false",
      )
    ),
    test_case("one call proves its own goal", `Quick, () =>
      step_at_first_call(
        "let f = fun x -> theorem t = x == 1 in x in f(1)",
        "true",
      )
    ),
    test_case(
      "proofs sharing a line reserve their combined height",
      `Quick,
      () => {
        let two = cell("theorem a = 1 == 1 in theorem b = 2 == 2 in\n1");
        let split = cell("theorem a = 1 == 1 in\ntheorem b = 2 == 2 in\n1");
        let height = ce =>
          Id.Map.fold(rows(ce), ~init=0, ~f=(~key as _, ~data, h) =>
            h + data
          );
        check(int, "one line", 1, Id.Map.length(rows(two)));
        check(int, "both proofs", height(split), height(two));
      },
    ),
    test_case("a probe on a theorem", `Quick, probed),
    test_case("a proof step takes focus", `Quick, step_focus),
    test_case(
      "a probe drawer sharing a line with a proof stays mounted when scrolled past",
      `Quick,
      () => {
        let ce = cell("theorem a = 1 == 1 in ^^probe(42)");
        let z = ce.editor.editor.state.zipper;
        let probe_id = fst(List.hd(z.refractors.manuals));
        let drawer_model =
          ProbeProj.sexp_of_probe_model({
            active_renderer: None,
            drawer_mode: true,
            bare: false,
            auto_rich: false,
            rich_off: false,
          })
          |> Sexplib.Sexp.to_string;
        let z =
          Zipper.update_refractors(z, r =>
            {
              ...r,
              manuals: [
                (probe_id, Refractors.mk_entry(~model=drawer_model, Probe)),
              ],
            }
          );
        let ce =
          calc({
            ...ce,
            editor: {
              ...ce.editor,
              editor: {
                ...ce.editor.editor,
                state: {
                  ...ce.editor.editor.state,
                  zipper: z,
                },
              },
            },
          });
        let data =
          Web.RefractorView.mk_data(
            ~refractors=
              CachedSyntax.refractor_entries(
                ce.editor.editor.state.zipper.refractors,
              ),
            ~syntax=ce.editor.editor.syntax,
            ~indicated=None,
            ~statics=ce.editor.statics.info_map,
            ~dynamics=Web.EvalResult.Model.dynamics(ce.result),
            ~sample_focus=
              ce.editor.editor.state.zipper.refractors.sample_focus,
            ~editor_active=true,
            ~visible=
              Web.Globals.VisibleRows.{
                first: 10,
                last: 20,
              },
            ~refractor_rows=ce.editor.editor.syntax.refractor_rows,
            (),
          );
        check(
          bool,
          "shared probe drawer stays mounted past its own row range",
          true,
          List.exists(
            (d: Web.ProjectorView.Model.projector_data) =>
              Id.equal(d.p.id, probe_id),
            data,
          ),
        );
      },
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=24,
      "a proof step uses the first call and survives the next frame",
      QCheck.make(~print=fst, opposite_calls),
      first_goal,
    ),
);
