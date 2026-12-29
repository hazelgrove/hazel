/* Independent tests prepared for #3559 on origin/finish/modules-solid.
   Checks MakeTerm agreement, Measured agreement, ProjectorView cache agreement,
   and the two #3559 probe/refractor faults still present on modules-solid
   (16025e5e8f and f538a24be0). Left out of test/haz3ltest.re until #3559 lands. */
open Alcotest;
open Haz3lcore;
open Poly;

module Nodes = Virtual_dom_test_helpers.Node_helpers;
module M = Measured;
module PV = Web.ProjectorView;

let same = (x, y) => compare(x, y) == 0;

let require = (what, holds) =>
  if (!holds) {
    fail(what);
  };

let parse_exn = (src: string): Zipper.t =>
  Parser.to_zipper(~root=Exp, src)
  |> Option.value_or_thunk(~default=() => fail("failed to parse: " ++ src));

let records_agree = (name: string, a: MakeTerm.t, b: MakeTerm.t): unit => {
  require(name ++ ": term", same(a.term, b.term));
  require(name ++ ": terms", Id.Map.equal(same, a.terms, b.terms));
  require(
    name ++ ": term_data",
    Id.Map.equal(same, a.term_data, b.term_data),
  );
  require(
    name ++ ": projectors",
    Id.Map.equal(same, a.projectors, b.projectors),
  );
  require(
    name ++ ": projector_list",
    same(a.projector_list, b.projector_list),
  );
};

let layout_agrees = (name: string, expected: M.t, measured: M.t): unit => {
  require(
    name ++ ": total_rows",
    M.total_rows(expected) == M.total_rows(measured),
  );
  require(
    name ++ ": piece_rows",
    same(expected.piece_rows, measured.piece_rows),
  );
  require(
    name ++ ": line_numbers",
    same(M.line_numbers(expected), M.line_numbers(measured)),
  );
  require(
    name ++ ": tiles",
    Id.Map.equal(same, expected.tiles, measured.tiles),
  );
  require(
    name ++ ": grout",
    Id.Map.equal(same, expected.grout, measured.grout),
  );
  require(
    name ++ ": secondary",
    Id.Map.equal(same, expected.secondary, measured.secondary),
  );
  require(
    name ++ ": projectors",
    Id.Map.equal(same, expected.projectors, measured.projectors),
  );
  require(
    name ++ ": rows",
    Util.IntMap.equal(same, expected.rows, measured.rows),
  );
};

let make_term_and_measured_agree = () => {
  let src = "let a = 1 in\nlet b = a + 2 in\nlet c = b * 3 in\nc";
  let z = parse_exn(src);
  let (mt, snap) = MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp);
  let whole = MakeTerm.go_impl(snap.completed);
  records_agree("whole vs completed", whole, mt);
  let syntax = CachedSyntax.init(z);
  let seg = Zipper.unselect_and_zip(z);
  let m_prog = M.of_program_segment(seg, syntax.shape_map, Id.Map.empty);
  let m_seg = M.of_segment(seg, syntax.shape_map, Id.Map.empty);
  layout_agrees("program vs segment measurement", m_seg, m_prog);
};

let projector_view_cache_agrees = () => {
  let sliders = "let a = ^^slider(42) in\nlet b = ^^slider(64) in\na";
  let z = parse_exn(sliders);
  let syntax = CachedSyntax.init(z);
  let data =
    PV.Model.mk(
      ~syntax,
      ~indicated=None,
      ~statics=Id.Map.empty,
      ~dynamics=Id.Map.empty,
      ~sample_focus=Language.Sample.Focus.init,
      ~editor_active=true,
      ~elaborated=None,
      ~error_ids=[],
      ~warning_ids=[],
    );
  let render = () =>
    Virtual_dom.Vdom.Node.div(
      PV.all(
        _ => Ui_effect.Ignore,
        Ui_effect.Ignore,
        ~globals=Web.Globals.Model.init(),
        data,
        syntax.projector_list,
      ),
    )
    |> Nodes.unsafe_convert_exn
    |> Nodes.to_string_html;
  PV.ViewCache.clear();
  let fresh = render();
  let warm = render();
  check(string, "warm projector cache matches fresh", fresh, warm);
};

/* #3559 fault 16025e5e8f: adding a manual probe at an id with an ephemeral
   automatic probe must retire the ephemeral entry immediately. */
let manual_retires_ephemeral = () => {
  let z = parse_exn("let x = 1 + 2 in x");
  let syntax = CachedSyntax.init(z);
  let id =
    switch (Id.Map.keys(syntax.term_data)) {
    | [id, ..._] => id
    | [] => fail("expected at least one term id")
    };
  let dummy = Refractors.mk_entry(ProjectorCore.Kind.Probe);
  let z_with_eph = {
    ...z,
    refractors: {
      ...z.refractors,
      multis: {
        ...z.refractors.multis,
        ephemerals: Id.Map.singleton(id, dummy),
      },
    },
  };
  let z_after = Zipper.add_manual(id, ProjectorCore.Kind.Probe, z_with_eph);
  check(
    bool,
    "ephemeral retired when manual added at same id",
    false,
    Id.Map.mem(z_after.refractors.multis.ephemerals, id),
  );
};

/* #3559 fault f538a24be0: CachedStatics.probe_ids_of_zipper must include only
   value probes, not Statics (type display) manual refractors. */
let probe_ids_excludes_statics = () => {
  let z = parse_exn("let x = 1 + 2 in x");
  let syntax = CachedSyntax.init(z);
  let id =
    switch (Id.Map.keys(syntax.term_data)) {
    | [id, ..._] => id
    | [] => fail("expected at least one term id")
    };
  let z_with_type_probe =
    Zipper.add_manual(id, ProjectorCore.Kind.Statics, z);
  check(
    bool,
    "Statics manual is not a value probe target",
    false,
    Id.Map.mem(CachedStatics.probe_ids_of_zipper(z_with_type_probe), id),
  );
};

let tests = (
  "IncrementalSyntax",
  [
    test_case(
      "MakeTerm and Measured agree",
      `Quick,
      make_term_and_measured_agree,
    ),
    test_case(
      "ProjectorView warm cache agrees with fresh",
      `Quick,
      projector_view_cache_agrees,
    ),
    test_case(
      "manual probe retires ephemeral (16025e5e8f)",
      `Quick,
      manual_retires_ephemeral,
    ),
    test_case(
      "probe_ids_of_zipper excludes Statics (f538a24be0)",
      `Quick,
      probe_ids_excludes_statics,
    ),
  ],
);
