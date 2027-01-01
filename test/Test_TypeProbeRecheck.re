/* Type probes neither recheck nor re-evaluate the program; value probes do. */
open Alcotest;
open Haz3lcore;
open Language;
module S = Test_StaticsSideProbe;

let probe_ids = (z: Zipper.t): int =>
  CachedStatics.probe_ids_of_zipper(z) |> Id.Map.length;

let here = (z: Zipper.t): Id.t => Info.id_of(S.indicated_info(z));

let set = (want): Action.t =>
  Probe(SetStatics([(here(S.zipper()), Slicer.Ana, want)]));

let put = (sides: list(TypeProj.side), z: Zipper.t): Zipper.t =>
  ProbePerform.put_statics(here(z), List.map(sides, ~f=TypeProj.mk), z);

let tests = (
  "TypeProbeRecheck",
  [
    test_case("adding and removing a type probe is no edit", `Quick, () =>
      check(
        list(bool),
        "edits",
        [false, false, false, false],
        List.map(
          [
            set(Some((true, []))),
            set(None),
            Probe(ToggleStaticsSide(Has)),
            Probe(CycleStatics),
          ],
          ~f=Action.is_edit,
        ),
      )
    ),
    test_case("a type probe can still be undone", `Quick, () =>
      check(
        bool,
        "historic",
        true,
        Action.is_historic(set(Some((true, [])))),
      )
    ),
    test_case("a value probe is an edit", `Quick, () =>
      check(bool, "edit", true, Action.is_edit(Probe(ToggleManual)))
    ),
    test_case("only probes of runtime values reach statics", `Quick, () =>
      check(
        list(int),
        "probe ids",
        [0, 0, 1],
        List.map(
          [[TypeProj.Self], [Expected, Self], [Expected, Dynamic]],
          ~f=sides =>
          probe_ids(put(sides, S.zipper()))
        ),
      )
    ),
    test_case(
      "statics is the same with and without a type probe",
      `Quick,
      () => {
        let z = S.zipper();
        check(
          bool,
          "same targets",
          true,
          Id.Map.equal(
            Sample.equal_capture_spec,
            S.statics_of(z).targets,
            S.statics_of(put([Expected], z)).targets,
          ),
        );
      },
    ),
  ],
);
