open Stdlib;
open Alcotest;
open Haz3lcore;
open Language;

/* A drawer under each top-level theorem, holding its proof */

let zipper = (src: string): Zipper.t =>
  switch (Parser.to_zipper(~root=Exp, src)) {
  | Some(z) => z
  | None => Alcotest.fail("untypeable: " ++ src)
  };

let calc = (~on=true, ce) =>
  Web.CellEditor.Update.calculate(
    ~settings=CoreSettings.on,
    ~drawers=on,
    ~is_edited=true,
    ~statics_mode=Force,
    ~queue_worker=None,
    ~stitch=x => x,
    ce,
  );

let cell = src =>
  Web.CellEditor.Model.mk(Editor.Model.mk(~root=Exp, zipper(src))) |> calc;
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
  ],
);
