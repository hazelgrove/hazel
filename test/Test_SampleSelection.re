open Alcotest;
open Language;
open Poly;

/* Call frames, how two calls lie to each other, empty lines, the samples that
 * the drawer shows, and the ids of samples. */

/* --- Helpers --- */

/* Make a stack frame. name defaults to None (as cursor/step-into constructs) */
let frame = (~name=None, id: Id.t): CallStack.frame => {
  id,
  name,
  fn_def_id: None,
};

/* Make a named stack frame (as evaluator produces) */
let named_frame = (id: Id.t, name: string): CallStack.frame => {
  id,
  name: Some(name),
  fn_def_id: None,
};

/* Fixed IDs for readable tests */
let id_a = Id.mk();
let id_b = Id.mk();
let id_c = Id.mk();
let id_d = Id.mk();
let id_e = Id.mk();
let id_f = Id.mk();
/* Make a minimal sample with the given call stack */
let mk_sample =
    (~seq=0, ~step_start=0, ~step_end=0, stack: CallStack.t): Sample.t => {
  id: Hashtbl.hash((stack, Id.invalid)),
  syntax_id: Id.invalid,
  value: IdTagged.FreshGrammar.Exp.empty_hole(),
  env: Sample.Env.empty,
  call_stack: stack,
  args: None,
  frame: None,
  time: 0.0,
  seq,
  origin: Probe,
  step_start,
  step_end,
};

/* --- Test: equal_stack_frame ignores name --- */

let equality_tests = [
  test_case(
    "equal_stack_frame: same id, different names",
    `Quick,
    () => {
      let f1 = frame(id_a);
      let f2 = named_frame(id_a, "foo");
      check(bool, "should be equal", true, CallStack.equal_frame(f1, f2));
    },
  ),
  test_case(
    "equal_stack_frame: different ids, same name",
    `Quick,
    () => {
      let f1 = named_frame(id_a, "foo");
      let f2 = named_frame(id_b, "foo");
      check(
        bool,
        "should not be equal",
        false,
        CallStack.equal_frame(f1, f2),
      );
    },
  ),
  test_case(
    "equal_call_stack: None vs Some names",
    `Quick,
    () => {
      /* This is the exact scenario that caused the step-into regression:
       * cursor constructs frames with name=None, evaluator produces name=Some */
      let cursor_stack = [frame(id_a), frame(id_b)];
      let eval_stack = [named_frame(id_a, "f"), named_frame(id_b, "g")];
      check(
        bool,
        "should be equal (id-only comparison)",
        true,
        CallStack.equal(cursor_stack, eval_stack),
      );
    },
  ),
];

let relation_tests = [
  test_case(
    "relative_level",
    `Quick,
    () => {
      let level = testable(Fmt.nop, Poly.equal);
      List.iter(
        [
          ("the same call", [id_b, id_a], [id_b, id_a], Sample.Focus.Same),
          ("the top level", [], [], Sample.Focus.Same),
          ("around it", [id_c, id_b, id_a], [id_a], Sample.Focus.Above(2)),
          ("beneath it", [id_a], [id_b, id_a], Sample.Focus.Below(1)),
          ("elsewhere", [id_b, id_a], [id_c, id_a], Sample.Focus.Unrelated),
          /* recursion */
          (
            "beneath, of the same id",
            [id_a],
            [id_a, id_a],
            Sample.Focus.Below(1),
          ),
        ],
        ~f=(
             (name, here, call, expected): (
               string,
               list(Id.t),
               list(Id.t),
               Sample.Focus.relative_level,
             ),
           ) =>
        check(level, name, expected, Sample.Focus.relative_level(here, call))
      );
    },
  ),
];

/* --- Test: is_same_call --- */

let is_same_call_tests = [
  test_case(
    "is_same_call: same outermost frame",
    `Quick,
    () => {
      let s1 = mk_sample([frame(id_b), frame(id_a)]);
      let s2 = mk_sample([frame(id_c), frame(id_a)]);
      check(
        bool,
        "same outermost call",
        true,
        Sample.Selection.is_same_call(s1, s2),
      );
    },
  ),
  test_case(
    "is_same_call: different outermost frame",
    `Quick,
    () => {
      let s1 = mk_sample([frame(id_b), frame(id_a)]);
      let s2 = mk_sample([frame(id_c), frame(id_d)]);
      check(
        bool,
        "different outermost call",
        false,
        Sample.Selection.is_same_call(s1, s2),
      );
    },
  ),
  test_case(
    "is_same_call: ignores function names",
    `Quick,
    () => {
      let s1 = mk_sample([named_frame(id_a, "f")]);
      let s2 = mk_sample([named_frame(id_a, "g")]);
      check(
        bool,
        "same id different names",
        true,
        Sample.Selection.is_same_call(s1, s2),
      );
    },
  ),
];

/* --- Test: empty_status --- */

let empty_status_tests = [
  test_case(
    "get_empty_status: samples shown",
    `Quick,
    () => {
      let status =
        Sample.Selection.get_empty_status(~num_total=5, ~num_shown=2);
      check(bool, "should be None (samples visible)", true, status == None);
    },
  ),
  test_case(
    "get_empty_status: hidden by pin",
    `Quick,
    () => {
      let status =
        Sample.Selection.get_empty_status(~num_total=0, ~num_shown=0);
      check(
        bool,
        "should be HiddenByPin",
        true,
        status == Some(Sample.Selection.HiddenByPin),
      );
    },
  ),
  test_case(
    "get_empty_status: not aligned",
    `Quick,
    () => {
      let status =
        Sample.Selection.get_empty_status(~num_total=5, ~num_shown=0);
      check(
        bool,
        "should be NotAligned",
        true,
        status == Some(Sample.Selection.NotAligned),
      );
    },
  ),
];

/* --- Test: Sample.mk content-derived id stability --- */

let mk_id_stability_tests = [
  test_case(
    "Sample.mk: id is stable for fixed inputs and matches Stdlib.Hashtbl.hash_param",
    `Quick,
    () => {
      let syntax_id = Id.v("11111111-2222-4333-8444-555555555555");
      let f1 =
        named_frame(Id.v("aaaaaaaa-bbbb-4ccc-8ddd-eeeeeeeeeeee"), "fact");
      let f2: CallStack.frame = {
        id: Id.v("01234567-89ab-4cde-8f01-23456789abcd"),
        name: None,
        fn_def_id: Some(Id.v("fedcba98-7654-4321-8fed-cba987654321")),
      };
      let dummy_val = IdTagged.FreshGrammar.Exp.empty_hole();
      let mk_id = (stack: CallStack.t) =>
        Sample.mk(
          ~step_start=0,
          ~step_end=1,
          syntax_id,
          dummy_val,
          Environment.empty,
          stack,
          Sample.empty_capture_spec,
        ).
          id;
      let cases = [
        ("empty stack", [], 101466619),
        ("single named frame", [f1], 904555577),
        ("nested frames", [f2, f1], 474929837),
      ];
      let actuals =
        List.map(
          ~f=
            ((label, stack, _)) => {
              let actual = mk_id(stack);
              let stdlib_hash =
                Stdlib.Hashtbl.hash_param(
                  64,
                  256,
                  (List.length(stack), syntax_id, stack),
                );
              check(
                int,
                label ++ ": matches Stdlib.Hashtbl.hash_param",
                stdlib_hash,
                actual,
              );
              (label, actual);
            },
          cases,
        );
      check(
        list(pair(string, int)),
        "pinned Sample.mk ids",
        List.map(~f=((label, _, id)) => (label, id), cases),
        actuals,
      );
    },
  ),
];

/* --- ProbeProj.many_samples: the samples side by side in the drawer --- */

let many_samples_tests = {
  let int_exp = (n: int): Exp.t =>
    switch (Haz3lcore.Parser.to_term(string_of_int(n), ~root=Sort.Exp)) {
    | Some(e) => e
    | None => failwith("parse")
    };
  /* Samples at distinct sequence points, each with its own value; they
     share the (empty) call stack, so none is filtered out */
  let sample_with = (n: int): Sample.t => {
    ...mk_sample(~seq=n, ~step_start=n, ~step_end=n, []),
    id: n,
    value: int_exp(n),
  };
  let info_of = (~dynamics=true, n: int): Haz3lcore.ProjectorBase.info => {
    id: Id.invalid,
    syntax: [],
    statics: None,
    dynamics: {
      let samples = List.init(n, ~f=i => sample_with(i + 1));
      let shown =
        Shown.of_run(
          Sample.Focus.init,
          Id.Map.singleton(Id.invalid, samples),
        );
      Shown.line(Id.invalid, shown)
      |> Option.filter(~f=_ => dynamics)
      |> Option.map(~f=(line): Dynamics.Info.t =>
           {
             samples,
             line,
             shown,
           }
         );
    },
    elaborated: None,
    program_value: false,
    utility: Haz3lcore.ProjectorInfo.utility_shown,
  };
  let many = {
    ...Haz3lcore.ProbeProj.Settings.init,
    window: Many,
  };
  let single = {
    ...Haz3lcore.ProbeProj.Settings.init,
    window: Single,
  };
  let values = (~settings=many, info) =>
    Haz3lcore.ProbeProj.many_samples(~settings, info)
    |> Option.map(~f=List.map(~f=(s: Sample.t) => Exp.show(s.value)));
  [
    test_case("many_samples: Single mode is None", `Quick, () =>
      check(
        option(list(string)),
        "single",
        None,
        values(~settings=single, info_of(3)),
      )
    ),
    test_case("many_samples: no dynamics is None", `Quick, () => {
      check(
        option(list(string)),
        "no dynamics",
        None,
        values(info_of(~dynamics=false, 3)),
      )
    }),
    test_case(
      "many_samples: fewer than two samples is None",
      `Quick,
      () => {
        check(option(list(string)), "zero", None, values(info_of(0)));
        check(option(list(string)), "one", None, values(info_of(1)));
      },
    ),
    test_case(
      "many_samples: two or more samples give every value",
      `Quick,
      () => {
        check(
          int,
          "two",
          2,
          Option.value_exn(values(info_of(2))) |> List.length,
        );
        let got = Option.value_exn(values(info_of(3)));
        check(
          list(string),
          "all values present",
          List.sort(
            ~compare=String.compare,
            List.map([1, 2, 3], ~f=n => Exp.show(int_exp(n))),
          ),
          List.sort(~compare=String.compare, got),
        );
      },
    ),
    test_case(
      "many_samples: the window holds at most max_samples",
      `Quick,
      () => {
        let n = Sample.Window.max_samples(Many);
        check(
          int,
          "at the cap",
          n,
          Option.value_exn(values(info_of(n))) |> List.length,
        );
        check(
          int,
          "over the cap",
          n,
          Option.value_exn(values(info_of(n + 5))) |> List.length,
        );
      },
    ),
  ];
};

let cursor_clss_tests = {
  module S = Haz3lcore.ProbeProj.Settings;
  let base_settings: S.settings = {
    ...S.init,
    sample_base: Calls,
    before_cutoff: Some(1),
    after_cutoff: Some(1),
    caller_cutoff: Some(0),
    callee_cutoff: Some(0),
  };
  let mk_shown = (~here=[], ~clicked=None, ~steps=None, ()): Shown.t => {
    ...Shown.of_run(Sample.Focus.init, Id.Map.empty),
    here,
    clicked,
    steps,
  };
  let mk_s = (~step_start=0, ~step_end=0, ~frame=None, stack): Sample.t => {
    ...mk_sample(~step_start, ~step_end, stack),
    frame,
  };
  [
    test_case(
      "cursor_clss: depth classes and cutoffs",
      `Quick,
      () => {
        let shown = mk_shown(~here=[id_b, id_a], ());
        let clss = stack =>
          Haz3lcore.ProbeProj.cursor_clss(
            ~settings={
              ...base_settings,
              sample_base: Simple,
            },
            shown,
            mk_s(stack),
          );
        check(
          list(string),
          "same call",
          ["focus", "depth-same"],
          clss([frame(id_b), frame(id_a)]),
        );
        check(
          list(string),
          "below within before_cutoff",
          ["off-focus", "depth-below", "depth-1"],
          clss([frame(id_c), frame(id_b), frame(id_a)]),
        );
        check(
          list(string),
          "below beyond before_cutoff",
          ["off-focus"],
          clss([frame(id_d), frame(id_c), frame(id_b), frame(id_a)]),
        );
        check(
          list(string),
          "above within after_cutoff",
          ["off-focus", "depth-above", "depth-1"],
          clss([frame(id_a)]),
        );
        check(
          list(string),
          "above beyond after_cutoff",
          ["off-focus"],
          clss([]),
        );
        check(
          list(string),
          "unrelated call",
          ["off-focus"],
          clss([frame(id_e), frame(id_a)]),
        );
      },
    ),
    test_case(
      "cursor_clss: Calls mode colors with cutoffs",
      `Quick,
      () => {
        let shown =
          mk_shown(
            ~here=[id_c, id_b, id_a],
            ~clicked=Some([id_b, id_a]),
            (),
          );
        let color = (~settings=base_settings, sample) =>
          List.hd_exn(
            Haz3lcore.ProbeProj.cursor_clss(~settings, shown, sample),
          );
        /* is_here -> focus */
        check(
          string,
          "here",
          "focus",
          color(mk_s([frame(id_c), frame(id_b), frame(id_a)])),
        );
        /* above = Some(0): sample is result of here ([id_c, id_b, id_a]) */
        check(
          string,
          "result of here",
          "related-before",
          color(
            mk_s(~frame=Some(frame(id_c)), [frame(id_b), frame(id_a)]),
          ),
        );
        /* above = Some(1): result of caller ([id_b, id_a]); gated by caller_cutoff */
        let caller_sample = mk_s(~frame=Some(frame(id_b)), [frame(id_a)]);
        check(
          string,
          "caller with caller_cutoff=Some(0) falls through",
          "unrelated",
          color(caller_sample),
        );
        check(
          string,
          "caller with caller_cutoff=None",
          "related-before",
          color(
            ~settings={
              ...base_settings,
              caller_cutoff: None,
            },
            caller_sample,
          ),
        );
        /* below = Some(0) and Some(1) relative to clicked ([id_b, id_a]) */
        check(
          string,
          "in clicked call",
          "related-after",
          color(mk_s([frame(id_b), frame(id_a)])),
        );
        let deeper_in_clicked =
          mk_s([frame(id_d), frame(id_b), frame(id_a)]);
        check(
          string,
          "callee with callee_cutoff=Some(0) falls through",
          "unrelated",
          color(deeper_in_clicked),
        );
        check(
          string,
          "callee with callee_cutoff=None",
          "related-after",
          color(
            ~settings={
              ...base_settings,
              callee_cutoff: None,
            },
            deeper_in_clicked,
          ),
        );
        /* fallback tangent-before (Above within after_cutoff) and tangent-after (Below within before_cutoff) */
        let shown_no_click = mk_shown(~here=[id_b, id_a], ());
        let color_nc = sample =>
          List.hd_exn(
            Haz3lcore.ProbeProj.cursor_clss(
              ~settings=base_settings,
              shown_no_click,
              sample,
            ),
          );
        check(
          string,
          "tangent-before",
          "tangent-before",
          color_nc(mk_s([frame(id_a)])),
        );
        check(
          string,
          "tangent-after",
          "tangent-after",
          color_nc(mk_s([frame(id_c), frame(id_b), frame(id_a)])),
        );
      },
    ),
    test_case(
      "cursor_clss: StepRange and Hybrid modes",
      `Quick,
      () => {
        let shown = mk_shown(~here=[id_a], ~steps=Some((10, 20)), ());
        let color = (~mode, ~shown=shown, sample) =>
          List.hd_exn(
            Haz3lcore.ProbeProj.cursor_clss(
              ~settings={
                ...base_settings,
                sample_base: mode,
              },
              shown,
              sample,
            ),
          );
        check(
          string,
          "StepEqual",
          "focus",
          color(~mode=StepRange, mk_s(~step_start=10, ~step_end=20, [])),
        );
        check(
          string,
          "StepContains",
          "related-before",
          color(~mode=StepRange, mk_s(~step_start=5, ~step_end=25, [])),
        );
        check(
          string,
          "StepContainedWithin",
          "related-after",
          color(~mode=StepRange, mk_s(~step_start=12, ~step_end=18, [])),
        );
        check(
          string,
          "StepDisjointBefore",
          "tangent-before",
          color(~mode=StepRange, mk_s(~step_start=1, ~step_end=5, [])),
        );
        check(
          string,
          "StepDisjointAfter",
          "tangent-after",
          color(~mode=StepRange, mk_s(~step_start=25, ~step_end=30, [])),
        );
        check(
          string,
          "StepNoFocus",
          "unrelated",
          color(
            ~mode=StepRange,
            ~shown=mk_shown(~here=[id_a], ~steps=None, ()),
            mk_s(~step_start=1, ~step_end=5, []),
          ),
        );
        /* Hybrid: non-empty here -> focus even with disjoint steps;
           top-level empty call falls back to step range. */
        check(
          string,
          "Hybrid non-empty here",
          "focus",
          color(
            ~mode=Hybrid,
            mk_s(~step_start=1, ~step_end=5, [frame(id_a)]),
          ),
        );
        check(
          string,
          "Hybrid top-level falls back to StepRange",
          "tangent-before",
          color(
            ~mode=Hybrid,
            ~shown=mk_shown(~here=[], ~steps=Some((10, 20)), ()),
            mk_s(~step_start=1, ~step_end=5, []),
          ),
        );
      },
    ),
  ];
};

let tests = (
  "SampleSelection",
  List.concat([
    equality_tests,
    relation_tests,
    is_same_call_tests,
    empty_status_tests,
    many_samples_tests,
    mk_id_stability_tests,
    cursor_clss_tests,
  ]),
);
