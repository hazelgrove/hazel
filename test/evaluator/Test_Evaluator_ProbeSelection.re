open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Poly;

/* Probe sample-selection over real evaluator output (vs Test_SampleSelection's
 * hand-crafted unit data) — catches evaluator/selection mismatches. */

let get_probes_map = (code: string): Id.Map.t(list(Sample.t)) => {
  let (_term, elaborated, _info_map, targets) = parse_with_probes(code);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  EvaluatorState.get_probes(state);
};

let get_all_samples = (code: string): list(Sample.t) =>
  get_probes_map(code) |> Id.Map.bindings |> List.concat_map(~f=snd);

let partition_by_depth =
    (samples: list(Sample.t)): (list(Sample.t), list(Sample.t)) =>
  List.partition_tf(
    ~f=(s: Sample.t) => List.is_empty(s.call_stack),
    samples,
  );

let mk_cursor =
    (~pinned=None, ~indicated_call=None, stack: CallStack.t): Sample.Focus.t => {
  call_stack: stack,
  index: List.length(stack) - 1,
  pinned_stack: pinned,
  indicated_call,
  time: None,
  seq: 0,
  step_range: None,
  pending_focus: None,
  anchor: None,
  pinned_span: None,
};

/* Selection.select with ~below=PerLine: each line below the
 * sightline picks its own first related sample. The tests through this
 * helper cover that line-by-line reading, which the sidebar legend and the
 * unpinned ↑/↓ test still use; probe lines in the editor render with the
 * coordinated choice, covered by coordinated_below_tests. */
let run_select =
    (
      ~mode=Sample.Window.Single,
      ~ap_id=None,
      ~cursor: Sample.Focus.t,
      samples: list(Sample.t),
    )
    : (list(Sample.t), int) => {
  let (selected, _offset) =
    Sample.Selection.select(
      ~below=Sample.Selection.PerLine,
      ~mode,
      ~offset=0,
      ~ap_id,
      ~pinned=cursor.pinned_stack,
      ~cursor,
      samples,
    );
  (selected, List.length(samples));
};

let top_level_tests = [
  test_case(
    "Top-level cursor selects top-level sample",
    `Quick,
    () => {
      let samples =
        get_all_samples({|let f = fun x -> x + 1
in ^^probe(f(5))|});
      let cursor = mk_cursor([]);
      let (selected, _) = run_select(~cursor, samples);
      check(
        int,
        "should select 1 sample in single mode",
        1,
        List.length(selected),
      );
    },
  ),
  test_case(
    "Top-level cursor sees all samples in Many mode",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let f = fun x -> x
in ^^probe(f(1)); ^^probe(f(2)); ^^probe(f(3))|},
        );
      let cursor = mk_cursor([]);
      let (selected, _) = run_select(~mode=Many, ~cursor, samples);
      check(
        int,
        "should see all 3 samples in many mode",
        3,
        List.length(selected),
      );
    },
  ),
];

let step_into_tests = [
  test_case(
    "Step-into: inner samples visible after pin (regression)",
    `Quick,
    () => {
      /* Simulate: user is at ^^probe(f(5)), steps into f.
       * Inside f, there's ^^probe(x).
       * After step-into, cursor and pin are set to [(ap_id, None)].
       * The evaluator's samples for the inner probe have [(ap_id, Some("f"))].
       * Selection should find the matching sample despite None vs Some name. */
      let code = {|let f = fun x -> ^^probe(x)
in f(5)|};
      let samples = get_all_samples(code);
      switch (samples) {
      | [s] =>
        check(
          bool,
          "sample should have non-empty call stack",
          true,
          !List.is_empty(s.call_stack),
        );
        /* Simulate step-into: cursor has same stack but with None name */
        let cursor_stack =
          List.map(
            ~f=
              (f: CallStack.frame): CallStack.frame =>
                {
                  id: f.id,
                  name: None,
                  fn_def_id: None,
                },
            s.call_stack,
          );
        let cursor = mk_cursor(~pinned=Some(cursor_stack), cursor_stack);
        let (selected, _) = run_select(~cursor, samples);
        check(
          int,
          "should select the inner sample (was 0 before regression fix)",
          1,
          List.length(selected),
        );
      | _ =>
        fail(
          "Expected 1 sample, got "
          ++ Stdlib.string_of_int(List.length(samples)),
        )
      };
    },
  ),
  test_case(
    "Step-into: pin filters to correct call context",
    `Quick,
    () => {
      /* Two calls to f: f(1) and f(2), probe inside f.
       * After stepping into f(1), pin should show only f(1)'s sample. */
      let code = {|let f = fun x -> ^^probe(x)
in f(1); f(2)|};
      let samples = get_all_samples(code);
      check(
        int,
        "should have 2 samples (one per call)",
        2,
        List.length(samples),
      );
      /* Pick first sample's stack, simulate step-into with None names */
      let first = List.hd_exn(samples);
      let pin_stack =
        List.map(
          ~f=
            (f: CallStack.frame): CallStack.frame =>
              {
                id: f.id,
                name: None,
                fn_def_id: None,
              },
          first.call_stack,
        );
      let cursor = mk_cursor(~pinned=Some(pin_stack), pin_stack);
      let (selected, _) = run_select(~cursor, samples);
      check(int, "pin should filter to 1 sample", 1, List.length(selected));
    },
  ),
  test_case(
    "Step-into: nested calls visible at correct depth",
    `Quick,
    () => {
      /* f calls g: step into f(5), then see g's samples.
       * Samples inside g should have 2-deep call stacks.
       * Cursor at depth 1 (just f) should see g's samples as Below. */
      let code = {|let g = fun y -> ^^probe(y)
in let f = fun x -> g(x + 1)
in f(5)|};
      let samples = get_all_samples(code);
      switch (samples) {
      | [s] =>
        check(
          bool,
          "inner sample should have depth >= 1",
          true,
          List.length(s.call_stack) >= 1,
        );
        /* Cursor at the shallowest frame only */
        let outermost_frame = List.last_exn(s.call_stack);
        let shallow_stack = [
          {
            ...outermost_frame,
            name: None,
            fn_def_id: None,
          },
        ];
        let cursor = mk_cursor(~pinned=Some(shallow_stack), shallow_stack);
        /* In Many mode, the sample should be visible (it's Below cursor) */
        let (selected, _) = run_select(~mode=Many, ~cursor, samples);
        check(
          int,
          "deeper sample visible in many mode",
          1,
          List.length(selected),
        );
      | _ =>
        fail(
          "Expected 1 sample, got "
          ++ Stdlib.string_of_int(List.length(samples)),
        )
      };
    },
  ),
];

let pin_integration_tests = [
  test_case(
    "Pin at call A hides samples from call B",
    `Quick,
    () => {
      /* Two calls to f, probe inside f.
       * Pin at call A's stack should hide call B's samples. */
      let code = {|let f = fun x -> ^^probe(x)
in f(1); f(2)|};
      let samples = get_all_samples(code);
      check(int, "should have 2 samples", 2, List.length(samples));
      let (s1, s2) = (List.nth_exn(samples, 0), List.nth_exn(samples, 1));
      /* Pin to s1's context, with None names (as step-into would) */
      let pin_stack =
        List.map(
          ~f=
            (f: CallStack.frame): CallStack.frame =>
              {
                id: f.id,
                name: None,
                fn_def_id: None,
              },
          s1.call_stack,
        );
      let cursor = mk_cursor(~pinned=Some(pin_stack), pin_stack);
      let filtered =
        Sample.Selection.filter_by_pin(
          ~ap_id=None,
          ~pinned=Some(pin_stack),
          samples,
        );
      check(int, "pin should filter to 1 sample", 1, List.length(filtered));
      /* Verify it's s1, not s2 (by matching call stack) */
      let kept = List.hd_exn(filtered);
      check(
        bool,
        "kept sample should match s1's call stack",
        true,
        CallStack.equal(kept.call_stack, s1.call_stack),
      );
      check(
        bool,
        "kept sample should NOT match s2's call stack",
        false,
        CallStack.equal(kept.call_stack, s2.call_stack),
      );
      let (selected, _) = run_select(~cursor, samples);
      check(int, "select returns 1", 1, List.length(selected));
    },
  ),
  test_case(
    "No pin shows all samples from all calls",
    `Quick,
    () => {
      let code = {|let f = fun x -> ^^probe(x)
in f(1); f(2); f(3)|};
      let samples = get_all_samples(code);
      check(int, "should have 3 samples", 3, List.length(samples));
      let filtered =
        Sample.Selection.filter_by_pin(~ap_id=None, ~pinned=None, samples);
      check(int, "no pin keeps all samples", 3, List.length(filtered));
    },
  ),
];

let relation_integration_tests = [
  test_case(
    "Cursor.relation correctly classifies real samples",
    `Quick,
    () => {
      /* Probe at top level and inside function.
       * Top-level cursor: inner sample is Below, outer sample is Same. */
      let code = {|let f = fun x -> ^^probe(x)
in ^^probe(f(5))|};
      let samples = get_all_samples(code);
      let (top_samples, inner_samples) = partition_by_depth(samples);
      check(
        bool,
        "should have top-level and inner samples",
        true,
        !List.is_empty(top_samples) && !List.is_empty(inner_samples),
      );
      /* Top-level cursor should see top samples as Same/related */
      let cursor = mk_cursor([]);
      let top_sample = List.hd_exn(top_samples);
      let inner_sample = List.hd_exn(inner_samples);
      let top_rel =
        Sample.Focus.relation(
          ~trimmed=false,
          ~ap_id=None,
          cursor,
          top_sample,
        );
      let inner_rel =
        Sample.Focus.relation(
          ~trimmed=false,
          ~ap_id=None,
          cursor,
          inner_sample,
        );
      check(
        bool,
        "top sample is Same level as top cursor",
        true,
        top_rel.relative_level_to_cursor == Same,
      );
      check(
        bool,
        "inner sample is Below top cursor",
        true,
        switch (inner_rel.relative_level_to_cursor) {
        | Below(_) => true
        | _ => false
        },
      );
    },
  ),
  test_case(
    "Cursor at inner depth sees outer sample as Above",
    `Quick,
    () => {
      let code = {|let f = fun x -> ^^probe(x)
in f(5)|};
      let samples = get_all_samples(code);
      switch (samples) {
      | [s] =>
        /* Cursor at the inner call stack depth */
        let cursor = mk_cursor(s.call_stack);
        /* A hypothetical top-level sample */
        let top_sample: Sample.t = {
          ...s,
          call_stack: [],
        };
        let rel =
          Sample.Focus.relation(
            ~trimmed=false,
            ~ap_id=None,
            cursor,
            top_sample,
          );
        check(
          bool,
          "top sample is Above inner cursor",
          true,
          switch (rel.relative_level_to_cursor) {
          | Above(_) => true
          | _ => false
          },
        );
      | _ =>
        fail(
          "Expected 1 sample, got "
          ++ Stdlib.string_of_int(List.length(samples)),
        )
      };
    },
  ),
];

let mode_tests = [
  test_case(
    "Single mode: shows exactly 1 from multiple top-level samples",
    `Quick,
    () => {
      let code = {|let f = fun x -> x * 2
in ^^probe(f(1)); ^^probe(f(2)); ^^probe(f(3))|};
      let samples = get_all_samples(code);
      check(
        bool,
        "should have multiple samples",
        true,
        List.length(samples) >= 3,
      );
      let cursor = mk_cursor([]);
      let (selected, _) = run_select(~mode=Single, ~cursor, samples);
      check(int, "single mode shows 1", 1, List.length(selected));
    },
  ),
  test_case(
    "Many mode: shows all from multiple top-level samples",
    `Quick,
    () => {
      let code = {|let f = fun x -> x * 2
in ^^probe(f(1)); ^^probe(f(2)); ^^probe(f(3))|};
      let samples = get_all_samples(code);
      let n = List.length(samples);
      let cursor = mk_cursor([]);
      let (selected, _) = run_select(~mode=Many, ~cursor, samples);
      check(int, "many mode shows all", n, List.length(selected));
    },
  ),
];

let mk_cursor_at_index =
    (~pinned=None, ~indicated_call=None, ~index: int, stack: CallStack.t)
    : Sample.Focus.t => {
  call_stack: stack,
  index,
  pinned_stack: pinned,
  indicated_call,
  time: None,
  seq: 0,
  step_range: None,
  pending_focus: None,
  anchor: None,
  pinned_span: None,
};

let intent_preservation_tests = [
  test_case(
    "Intent preservation: inner selection preserved when clicking outer probe",
    `Quick,
    () => {
      /* Program: function called 3 times with probe inside.
       * When user selects inner sample 1, then clicks outer probe
       * (lowering cursor index), inner probe should still show sample 1. */
      let code = {|let f : (Int -> Int) = fun x -> ^^probe(x)
in [f(1), f(2), f(3)]|};
      let inner_samples = get_all_samples(code);
      check(
        int,
        "should have 3 samples (one per call)",
        3,
        List.length(inner_samples),
      );
      /* All samples should have non-empty call stacks (inside f) */
      check(
        bool,
        "all samples should have depth >= 1",
        true,
        List.for_all(
          ~f=(s: Sample.t) => List.length(s.call_stack) >= 1,
          inner_samples,
        ),
      );
      /* Simulate: user selected inner sample 1, then clicked outer probe.
       * Cursor has full stack from sample 1 but index lowered to outer level. */
      let sample_1 = List.nth_exn(inner_samples, 1);
      let outer_index = max(0, List.length(sample_1.call_stack) - 2);
      let cursor =
        mk_cursor_at_index(~index=outer_index, sample_1.call_stack);
      /* most_aligned_index should find sample 1, not 0 */
      let found_idx =
        Sample.Selection.most_aligned_index(
          ~below=Sample.Selection.PerLine,
          ~ap_id=None,
          cursor,
          inner_samples,
        );
      check(
        bool,
        "should preserve inner selection at index 1 (not reset to 0)",
        true,
        found_idx == Some(1),
      );
    },
  ),
  test_case(
    "Intent preservation: arrow navigation from preserved position",
    `Quick,
    () => {
      /* Same setup: verify that arrow navigation starts from the
       * preserved position, not from 0. */
      let code = {|let f : (Int -> Int) = fun x -> ^^probe(x)
in [f(10), f(20), f(30)]|};
      let inner_samples = get_all_samples(code);
      check(int, "should have 3 samples", 3, List.length(inner_samples));
      /* Select sample 2, lower index to outer level */
      let sample_2 = List.nth_exn(inner_samples, 2);
      let outer_index = max(0, List.length(sample_2.call_stack) - 2);
      let cursor =
        mk_cursor_at_index(~index=outer_index, sample_2.call_stack);
      let cursor_idx =
        Sample.Selection.most_aligned_index(
          ~below=Sample.Selection.PerLine,
          ~ap_id=None,
          cursor,
          inner_samples,
        );
      check(
        bool,
        "cursor should be at preserved position (index 2)",
        true,
        cursor_idx == Some(2),
      );
    },
  ),
];

/* Clicking a call probe aligns the inner probe to that call's sample, via
 * indicated_call (set from ap_id). */

let call_click_alignment_tests = [
  test_case(
    "Call-click: indicated_call from real app IDs aligns inner probe",
    `Quick,
    () => {
      let code = {|let f : (Int -> Int) = fun x -> ^^probe(x)
in ^^probe(f(1))
+ ^^probe(f(2))
+ ^^probe(f(3))|};
      let all_samples = get_all_samples(code);
      let (_call_samples, inner_samples) = partition_by_depth(all_samples);
      check(
        int,
        "should have 3 inner samples (one per call)",
        3,
        List.length(inner_samples),
      );
      /* Each inner sample has a 1-frame call stack. The frame ID is the
       * application site ID. Setting indicated_call to that ID should
       * cause most_aligned_index to find exactly that sample. */
      List.iteri(
        ~f=
          (i, inner_sample: Sample.t) => {
            check(
              bool,
              "inner sample should have 1-frame call stack",
              true,
              List.length(inner_sample.call_stack) == 1,
            );
            let app_id = List.hd_exn(inner_sample.call_stack).id;
            let cursor = mk_cursor(~indicated_call=Some(app_id), []);
            let result =
              Sample.Selection.most_aligned_index(
                ~below=Sample.Selection.PerLine,
                ~ap_id=None,
                cursor,
                inner_samples,
              );
            switch (result) {
            | Some(idx) =>
              let found = List.nth_exn(inner_samples, idx);
              check(
                bool,
                sprintf(
                  "sample %d: aligned sample should match clicked call",
                  i,
                ),
                true,
                List.hd_exn(found.call_stack).id == app_id,
              );
            | None =>
              fail(
                sprintf("sample %d: should find an aligned inner sample", i),
              )
            };
          },
        inner_samples,
      );
    },
  ),
  test_case(
    "Call-click: select Single returns correct sample with indicated_call",
    `Quick,
    () => {
      let code = {|let f : (Int -> Int) = fun x -> ^^probe(x)
in ^^probe(f(10))
+ ^^probe(f(20))
+ ^^probe(f(30))|};
      let all_samples = get_all_samples(code);
      let (_call_samples, inner_samples) = partition_by_depth(all_samples);
      check(
        int,
        "should have 3 inner samples",
        3,
        List.length(inner_samples),
      );
      /* Pick the second inner sample, set indicated_call to its app ID */
      let target = List.nth_exn(inner_samples, 1);
      let app_id = List.hd_exn(target.call_stack).id;
      let cursor = mk_cursor(~indicated_call=Some(app_id), []);
      let (selected, _) = run_select(~cursor, inner_samples);
      check(
        int,
        "Single mode should show 1 sample",
        1,
        List.length(selected),
      );
      switch (selected) {
      | [s] =>
        check(
          bool,
          "selected sample should match target call",
          true,
          List.hd_exn(s.call_stack).id == app_id,
        )
      | _ => fail("expected exactly 1 sample")
      };
    },
  ),
  test_case(
    "Call-click: without indicated_call, no call discrimination",
    `Quick,
    () => {
      /* Documents the limitation: without indicated_call, clicking
       * different call probes all show the same inner sample (first one). */
      let code = {|let f : (Int -> Int) = fun x -> ^^probe(x)
in ^^probe(f(1))
+ ^^probe(f(2))
+ ^^probe(f(3))|};
      let all_samples = get_all_samples(code);
      let (_call_samples, inner_samples) = partition_by_depth(all_samples);
      check(
        int,
        "should have 3 inner samples",
        3,
        List.length(inner_samples),
      );
      /* Cursor with NO indicated_call */
      let cursor = mk_cursor([]);
      let result =
        Sample.Selection.most_aligned_index(
          ~below=Sample.Selection.PerLine,
          ~ap_id=None,
          cursor,
          inner_samples,
        );
      /* Without indicated_call, falls to is_related → always index 0 */
      check(
        bool,
        "without indicated_call, always picks first",
        true,
        result == Some(0),
      );
    },
  ),
];

/* cur_var_ap must return Some(ap_id) when a probe wraps an application —
 * else indicated_call isn't set on click and the inner probe won't align. */

let cur_var_ap_tests = [
  test_case(
    "cur_var_ap: returns Some for probe wrapping Ap(Var)",
    `Quick,
    () => {
      let code = {|let f : (Int -> Int) = fun x -> x + 1
in ^^probe(f(2))|};
      let (_term, _elaborated, info_map, targets) = parse_with_probes(code);
      let probe_ids = Id.Map.bindings(targets) |> List.map(~f=fst);
      check(int, "should have 1 probe", 1, List.length(probe_ids));
      let probe_id = List.hd_exn(probe_ids);
      switch (Statics.Map.lookup(probe_id, info_map)) {
      | Some(info) =>
        let ap_id = Sample.Focus.cur_var_ap(info);
        check(
          bool,
          "cur_var_ap should return Some for probe on f(2)",
          true,
          Option.is_some(ap_id),
        );
      | None => fail("no statics for probe ID")
      };
    },
  ),
  test_case(
    "cur_var_ap: returns None for probe on variable",
    `Quick,
    () => {
      let code = {|let f : (Int -> Int) = fun x -> ^^probe(x) + 1
in f(2)|};
      let (_term, _elaborated, info_map, targets) = parse_with_probes(code);
      let probe_ids = Id.Map.bindings(targets) |> List.map(~f=fst);
      check(int, "should have 1 probe", 1, List.length(probe_ids));
      let probe_id = List.hd_exn(probe_ids);
      switch (Statics.Map.lookup(probe_id, info_map)) {
      | Some(info) =>
        let ap_id = Sample.Focus.cur_var_ap(info);
        check(
          bool,
          "cur_var_ap should return None for probe on variable x",
          true,
          ap_id == None,
        );
      | None => fail("no statics for probe ID")
      };
    },
  ),
  test_case(
    "cur_var_ap: app ID matches call stack frame ID from evaluator",
    `Quick,
    () => {
      /* The critical end-to-end test: verify that the ap_id from
       * cur_var_ap (which would become indicated_call via capture)
       * matches the call stack frame ID in the inner probe's samples. */
      let code = {|let f : (Int -> Int) = fun x -> ^^probe(x)
in ^^probe(f(42))|};
      let (term, _elaborated, info_map, targets) = parse_with_probes(code);
      let probe_ids = Id.Map.bindings(targets) |> List.map(~f=fst);
      check(int, "should have 2 probes", 2, List.length(probe_ids));
      /* Evaluate to get samples */
      let elaborated = elaborate(term);
      let (_, state) =
        Evaluator.evaluate(
          ~eval_info=EvalInfo.of_targets(targets),
          ~env=Builtins.env_init,
          elaborated,
        );
      let probes_map = EvaluatorState.get_probes(state);
      /* Find the call probe (wrapping f(42)) and inner probe (on x) */
      let call_probe_id =
        List.find_exn(probe_ids, ~f=id => {
          switch (Statics.Map.lookup(id, info_map)) {
          | Some(info) => Option.is_some(Sample.Focus.cur_var_ap(info))
          | None => false
          }
        });
      let inner_probe_id =
        List.find_exn(probe_ids, ~f=id => {
          switch (Statics.Map.lookup(id, info_map)) {
          | Some(info) => Sample.Focus.cur_var_ap(info) == None
          | None => false
          }
        });
      /* Get ap_id from call probe's statics */
      let ap_id =
        switch (Statics.Map.lookup(call_probe_id, info_map)) {
        | Some(info) => Sample.Focus.cur_var_ap(info)
        | None => None
        };
      check(
        bool,
        "call probe should have ap_id",
        true,
        Option.is_some(ap_id),
      );
      let ap_id = Option.value_exn(ap_id);
      let inner_samples =
        switch (Id.Map.find_opt(inner_probe_id, probes_map)) {
        | Some(samples) => samples
        | None => []
        };
      check(
        int,
        "inner probe should have 1 sample",
        1,
        List.length(inner_samples),
      );
      /* The inner sample's call stack frame ID should match ap_id */
      let inner_sample = List.hd_exn(inner_samples);
      check(
        bool,
        "inner sample should have 1-frame call stack",
        true,
        List.length(inner_sample.call_stack) == 1,
      );
      let frame_id = List.hd_exn(inner_sample.call_stack).id;
      check(
        bool,
        "call stack frame ID should match ap_id from cur_var_ap",
        true,
        frame_id == ap_id,
      );
    },
  ),
];

/* Repro: pinning one fold iteration must still narrow other probes to that
 * iteration, even though builtin fold_left's internal ap frames repeat per
 * iteration. */

let fold_pin_repro_tests = [
  test_case(
    "Pin on update call inside fold lambda narrows body probe",
    `Quick,
    () => {
      let code = {|let update = fun (m, a) -> ^^probe(m + a) in
let run = fun (m, xs) -> fold_left(xs, fun (m, a) -> ^^probe(update(m, a)), m) in
run(0, [1, 2, 3])|};
      let probes = get_probes_map(code) |> Id.Map.bindings;
      check(int, "should have 2 probes", 2, List.length(probes));
      /* The body probe's samples have the deeper stacks (inside update). */
      let depth = ((_, samples)) =>
        List.fold_left(
          ~f=(acc, s: Sample.t) => max(acc, List.length(s.call_stack)),
          ~init=0,
          samples,
        );
      let (call_probe, body_probe) =
        switch (
          List.sort(
            ~compare=(a, b) => compare(depth(a), depth(b)),
            probes,
          )
        ) {
        | [shallow, deep] => (shallow, deep)
        | _ => failwith("expected exactly two probes")
        };
      let (call_probe_id, call_samples) = call_probe;
      let (_, body_samples) = body_probe;
      check(int, "call probe has 3 samples", 3, List.length(call_samples));
      check(int, "body probe has 3 samples", 3, List.length(body_samples));
      /* Pin the middle iteration the way ProbeProj.pin_call does:
       * prepend the probed ap's syntax id to the sample's stack. */
      let target: Sample.t = List.nth_exn(call_samples, 1);
      let pin_stack: CallStack.t = [
        {
          id: call_probe_id,
          name: None,
          fn_def_id: None,
        },
        ...target.call_stack,
      ];
      let filtered =
        Sample.Selection.filter_by_pin(
          ~ap_id=None,
          ~pinned=Some(pin_stack),
          body_samples,
        );
      check(
        int,
        "pin narrows body probe to one iteration",
        1,
        List.length(filtered),
      );
      /* And it is the matching iteration: same value as the pinned call. */
      switch (filtered) {
      | [kept] =>
        check(
          bool,
          "kept body sample matches pinned iteration's value",
          true,
          DHExp.fast_equal(kept.value, target.value),
        )
      | _ => ()
      };
    },
  ),
];

/* Repro: pin liveness must be checked against the samples, not the statics
 * map — stacks through builtin frames (fold_left) carry ap ids absent from
 * user statics, so the old statics check dropped them. */

let dead_pin_tests = [
  test_case(
    "drop_dead_pin keeps a pin whose stack passes through builtin frames",
    `Quick,
    () => {
      let code = {|let update = fun (m, a) -> ^^probe(m + a) in
let run = fun (m, xs) -> fold_left(xs, fun (m, a) -> ^^probe(update(m, a)), m) in
run(0, [1, 2, 3])|};
      let dynamics = get_probes_map(code);
      let samples = dynamics |> Id.Map.bindings |> List.concat_map(~f=snd);
      /* Pick a deep sample: its stack passes through fold_left's internal
       * frames, which are absent from any user statics map. Pin it the way
       * pin_call does: prepend the probed ap's syntax id. */
      let sample =
        List.fold_left(
          ~f=
            (best: Sample.t, s: Sample.t) =>
              List.length(s.call_stack) > List.length(best.call_stack)
                ? s : best,
          ~init=List.hd_exn(samples),
          samples,
        );
      let pin_stack: CallStack.t = [
        {
          id: sample.syntax_id,
          name: None,
          fn_def_id: None,
        },
        ...sample.call_stack,
      ];
      let z =
        Haz3lcore.SampleFocusPerform.toggle_pin_call(
          Haz3lcore.Zipper.init(),
          pin_stack,
          None,
        );
      let z' = Haz3lcore.ProbeFocus.drop_dead_pin(~dynamics, z);
      check(
        bool,
        "pin through builtin frames survives",
        true,
        z'.refractors.sample_focus.pinned_stack != None,
      );
      /* Control: a stack rooted at a fresh id matches no sample (the call
       * site is gone) and must still be dropped. */
      let dead_stack: CallStack.t = [
        {
          id: Haz3lcore.Id.mk(),
          name: None,
          fn_def_id: None,
        },
        {
          id: Haz3lcore.Id.mk(),
          name: None,
          fn_def_id: None,
        },
      ];
      let z =
        Haz3lcore.SampleFocusPerform.toggle_pin_call(
          Haz3lcore.Zipper.init(),
          dead_stack,
          None,
        );
      let z' = Haz3lcore.ProbeFocus.drop_dead_pin(~dynamics, z);
      check(
        bool,
        "pin with a retired call site is dropped",
        true,
        z'.refractors.sample_focus.pinned_stack == None,
      );
      /* With no results at all, a pin is left alone (restored sessions). */
      let z =
        Haz3lcore.SampleFocusPerform.toggle_pin_call(
          Haz3lcore.Zipper.init(),
          dead_stack,
          None,
        );
      let z' = Haz3lcore.ProbeFocus.drop_dead_pin(~dynamics=Id.Map.empty, z);
      check(
        bool,
        "pin untouched when dynamics is empty",
        true,
        z'.refractors.sample_focus.pinned_stack != None,
      );
    },
  ),
];

/* Repro: sample ids must differ across fold iterations. Hashtbl.hash
 * truncates, so iterations sharing a long builtin-frame prefix once collided,
 * and the UI (which compares samples by id) merged them. */

let sample_id_tests = [
  test_case(
    "Sample ids are pairwise distinct across deep fold iterations",
    `Quick,
    () => {
      let code = {|let update = fun (m, a) -> ^^probe(m + a) in
let run = fun (m, xs) -> fold_left(xs, fun (m, a) -> ^^probe(update(m, a)), m) in
run(0, [1, 2, 3, 4, 5, 6, 7, 8])|};
      let samples = get_all_samples(code);
      check(int, "16 samples (8 per probe)", 16, List.length(samples));
      let ids = List.map(~f=(s: Sample.t) => s.id, samples);
      let distinct = List.dedup_and_sort(ids, ~compare);
      check(
        int,
        "all sample ids distinct",
        List.length(ids),
        List.length(distinct),
      );
    },
  ),
];

/* Isolated repro attempt for PR #2248's open bug: "in fact example,
 * pinning the 6 sample of fact(x-1) doesn't align other samples".
 * Exercises the Selection level only (filter_by_pin + select with the
 * post-pin cursor built the way capture's perspective-extension does);
 * the UI capture flow itself is not run here. Recursion makes all rec
 * frames share one id, so suffix matching degenerates to length — the
 * suspected wobble. */
/* Interval pin filtering on a NON-recursive chain (recursion masks the
 * breadcrumb rule because the chain ap IS the pinned probe there). */
let interval_breadcrumb_tests = [
  test_case(
    "Interval pin keeps ancestor call samples (breadcrumbs), drops non-call ancestors",
    `Quick,
    () => {
      let code = {|let f = fun x -> ^^probe(x + 1) in
let g = fun y -> ^^probe(f(y)) * 2 in
^^probe(g(10) + 100)|};
      let probes = get_probes_map(code) |> Id.Map.bindings;
      /* Identify probes by their sample values: f-body → 11 (depth 2),
       * f-call → 11 (depth 1), outer +100 → 122 (depth 0). */
      let depth_of = ((_, ss)) =>
        switch (ss) {
        | [s, ..._] => List.length((s: Sample.t).call_stack)
        | [] => (-1)
        };
      let sorted =
        List.sort(
          ~compare=(a, b) => compare(depth_of(a), depth_of(b)),
          probes,
        );
      switch (sorted) {
      | [(_, [outer]), (f_call_id, [f_call]), (_, [f_body])] =>
        let pin_stack: CallStack.t = [
          {
            id: f_call_id,
            name: None,
            fn_def_id: None,
          },
          ...f_call.call_stack,
        ];
        let interval = Some((f_call.step_start, f_call.step_end));
        let keep = (~ap_id, ss) =>
          Sample.Selection.filter_by_pin(
            ~ap_id,
            ~pinned=Some(pin_stack),
            ~pinned_interval=interval,
            ss,
          )
          |> List.length;
        check(
          int,
          "f-body sample kept (within pinned span)",
          1,
          keep(~ap_id=None, [f_body]),
        );
        /* outer probe is on `g(10) + 100`, a non-call expression whose
         * span contains the pin: call probes keep such breadcrumbs,
         * non-call probes do not. */
        check(
          int,
          "non-call ancestor dropped",
          0,
          keep(~ap_id=None, [outer]),
        );
        check(
          int,
          "call-probe ancestor kept (breadcrumb)",
          1,
          keep(~ap_id=Some(Id.mk()), [outer]),
        );
      | _ => fail("expected three single-sample probes")
      };
    },
  ),
];

/* Iterated calls (fold/map bodies) sample the same site repeatedly at
 * NON-recursive stacks. This is the study's realignment shape (values
 * flipping to a different iteration after edits) — recursion is not
 * involved. The anchor must select the exact clicked instance. */
let iteration_anchor_tests = [
  test_case(
    "Anchor selects the exact iteration, not the first at that stack",
    `Quick,
    () => {
      let samples =
        get_all_samples(
          {|let go = fun (m, a) -> ^^probe(m + a)
in fold_left([10, 20, 30], go, 0)|},
        );
      check(int, "three iteration samples", 3, List.length(samples));
      let by_step =
        List.sort(
          ~compare=
            (a: Sample.t, b: Sample.t) =>
              compare(a.step_start, b.step_start),
          samples,
        );
      let last = List.nth_exn(by_step, 2);
      let first = List.hd_exn(by_step);
      /* Iteration stacks are distinguishable within a run because
       * fold_left is recursive: each iteration is one frame deeper. The
       * frame ids are the library's own, the same in every run (see
       * Test_Evaluator_ProbeCallStack), but an edit that rebuilds a call
       * site changes stack ids. That is why the ref also carries
       * `opened` and why by_ref has a step fallback. */
      check(
        bool,
        "iteration stacks are distinguishable within a run (by depth)",
        false,
        CallStack.ids_of_stack(first.call_stack)
        == CallStack.ids_of_stack(last.call_stack),
      );
      let anchored = {
        ...mk_cursor(last.call_stack),
        anchor: Some(Sample.ref_of_sample(last)),
      };
      switch (
        Sample.Selection.most_aligned_index(
          ~below=Sample.Selection.PerLine,
          ~ap_id=None,
          anchored,
          by_step,
        )
      ) {
      | Some(i) =>
        check(
          int,
          "anchored cursor picks the clicked iteration (last, not first)",
          last.step_start,
          List.nth_exn(by_step, i).step_start,
        )
      | None => fail("anchored cursor found no sample")
      };
      /* Cross-run shape: same step timeline, frame ids that match
       * nothing. A ref whose stack ids match nothing must still recover
       * the exact iteration via its start step. */
      let stale_stack: CallStack.t =
        List.map(
          ~f=
            (f: CallStack.frame) =>
              {
                ...f,
                id: Id.mk(),
              },
          last.call_stack,
        );
      let stale_anchor = {
        ...mk_cursor(last.call_stack),
        anchor:
          Some({
            probe_id: last.syntax_id,
            stack: stale_stack,
            opened: Some(last.step_start),
          }),
      };
      switch (
        Sample.Selection.most_aligned_index(
          ~below=Sample.Selection.PerLine,
          ~ap_id=None,
          stale_anchor,
          by_step,
        )
      ) {
      | Some(i) =>
        check(
          int,
          "stale-stack anchor recovers the iteration by step",
          last.step_start,
          List.nth_exn(by_step, i).step_start,
        )
      | None => fail("stale-stack anchor found no sample")
      };
    },
  ),
];

let fact_pin_alignment_tests = [
  test_case(
    "Pinning a recursive-call sample aligns the body probe (fact)",
    `Quick,
    () => {
      let code = {|let fact = fun x -> if x < 2 then 1 else ^^probe(x) * ^^probe(fact(x - 1))
in fact(4)|};
      let probes = get_probes_map(code) |> Id.Map.bindings;
      /* The call probe sits on an Ap, so its samples carry args. */
      let (call_probes, body_probes) =
        List.partition_tf(
          ~f=
            ((_, ss)) =>
              List.exists(~f=(s: Sample.t) => Option.is_some(s.args), ss),
          probes,
        );
      let (call_id, call_samples) =
        switch (call_probes) {
        | [p] => p
        | _ => failwith("expected exactly one call probe")
        };
      let body_samples =
        switch (body_probes) {
        | [(_, ss)] => ss
        | _ => failwith("expected exactly one body probe")
        };
      let by_depth = (ss: list(Sample.t)) =>
        List.sort(
          ~compare=
            (a: Sample.t, b: Sample.t) =>
              compare(List.length(a.call_stack), List.length(b.call_stack)),
          ss,
        );
      let call_samples = by_depth(call_samples);
      let body_samples = by_depth(body_samples);
      check(int, "call probe: 3 samples", 3, List.length(call_samples));
      check(int, "body probe: 3 samples", 3, List.length(body_samples));
      /* The 6 sample (fact(3)'s value) is the shallowest call sample,
       * observed at the top invocation's stack. */
      let six = List.hd_exn(call_samples);
      check(int, "6 sample at depth 1", 1, List.length(six.call_stack));
      /* Pin it the way ProbeProj.pin_call does. */
      let pin_stack: CallStack.t = [
        {
          id: call_id,
          name: None,
          fn_def_id: None,
        },
        ...six.call_stack,
      ];
      /* Expected: the body probe aligns to x=3 — the unique body sample
       * whose stack depth equals the pinned depth (inside fact(3)). */
      let expect_aligned = (label, cursor) => {
        let (selected, _) =
          run_select(~mode=Sample.Window.Single, ~cursor, body_samples);
        switch (selected) {
        | [s] =>
          check(
            int,
            label ++ ": body probe shows the pinned invocation's sample",
            List.length(pin_stack),
            List.length(s.call_stack),
          )
        | ss =>
          fail(
            label
            ++ ": expected 1 selected body sample, got "
            ++ string_of_int(List.length(ss)),
          )
        };
      };
      /* Cursor as capture leaves it when the user has stepped into the
       * pinned frame (index at the extended head). */
      expect_aligned(
        "focused-in",
        mk_cursor(~pinned=Some(pin_stack), pin_stack),
      );
      /* Cursor as capture's perspective extension leaves it on a fresh
       * pin-click: extended frame present but ghosted (index at the
       * clicked sample's original depth). */
      expect_aligned(
        "ghosted-extension",
        mk_cursor_at_index(
          ~pinned=Some(pin_stack),
          ~index=List.length(six.call_stack) - 1,
          pin_stack,
        ),
      );
      /* FIXED (was PR #2248's open bug): with the pin stored as a span
       * REFERENCE (D1.2), the pinned call probe displays the pinned
       * sample itself — no stack-pattern matching, so the recursion
       * degeneracy (pinned sample's ap-extended stack id-identical to
       * the next level's raw stack) can no longer misalign it. The
       * cursor here mirrors what toggle_pin_call now stores: pinned_span
       * recovered by decomposing the pin stack. */
      let pinned_span: option(Sample.span_ref) =
        Some({
          probe_id: call_id,
          stack: six.call_stack,
          opened: Some(six.step_start),
        });
      let cursor = {
        ...mk_cursor(~pinned=Some(pin_stack), pin_stack),
        pinned_span,
      };
      let (selected, _) =
        run_select(
          ~mode=Sample.Window.Single,
          ~ap_id=Some(call_id),
          ~cursor,
          call_samples,
        );
      switch (selected) {
      | [s] =>
        check(
          int,
          "pinned call probe shows the pinned sample (depth 1)",
          1,
          List.length(s.call_stack),
        )
      | ss =>
        fail(
          "call probe: expected 1 selected, got "
          ++ string_of_int(List.length(ss)),
        )
      };
      /* Anchor-first: a cursor holding the clicked sample's reference
       * displays exactly that sample even when its coordinate
       * projections point elsewhere (deepest body sample here, with
       * top-level coordinates). */
      let deep_body = List.nth_exn(body_samples, 2);
      let anchored = {
        ...mk_cursor([]),
        anchor: Some(Sample.ref_of_sample(deep_body)),
      };
      switch (
        Sample.Selection.most_aligned_index(
          ~below=Sample.Selection.PerLine,
          ~ap_id=None,
          anchored,
          body_samples,
        )
      ) {
      | Some(i) =>
        check(
          bool,
          "anchored cursor selects the anchored sample by reference",
          true,
          Sample.ref_matches(
            Sample.ref_of_sample(deep_body),
            List.nth_exn(body_samples, i),
          ),
        )
      | None => fail("anchored cursor found no sample")
      };
      /* Interval pin filtering (D1 tail): with the pinned span's
       * interval resolved, other probes keep samples observed DURING
       * the pinned evaluation — total, no stack-id degeneracy. Pinning
       * the 6 sample (fact(3)'s whole extent) keeps x=3 and x=2
       * (fact(2) runs within fact(3)), drops x=4 (the caller). */
      let six_interval = Some((six.step_start, six.step_end));
      let by_interval =
        Sample.Selection.filter_by_pin(
          ~ap_id=None,
          ~pinned=Some(pin_stack),
          ~pinned_interval=six_interval,
          body_samples,
        );
      check(
        int,
        "call-pin interval keeps the two inner body samples",
        2,
        List.length(by_interval),
      );
      /* Pinning a LEAF sample (x=3 — a single instant) keeps only
       * samples within that instant: none of the call samples qualify.
       * The legacy id-suffix rule cannot express this (it would keep
       * everything at-or-below the leaf's call level) — this is the
       * pin-anything semantics. */
      let x3 = List.nth_exn(body_samples, 1);
      check(
        int,
        "x3 is the depth-2 body sample",
        2,
        List.length(x3.call_stack),
      );
      let leaf_filtered =
        Sample.Selection.filter_by_pin(
          ~ap_id=None,
          ~pinned=Some([]),
          ~pinned_interval=Some((x3.step_start, x3.step_end)),
          call_samples,
        );
      check(
        int,
        "leaf-pin keeps no call samples (nothing runs within an instant)",
        0,
        List.length(leaf_filtered),
      );
      /* Pinned alignment is history-free: even with a DEEP retained
       * sightline (the user clicked around deep recursion levels before
       * pinning — the live repro on the fact slide), a probe with no
       * direct ref aligns to the candidate closest to the pin's level,
       * not the deepest previously-visited one. Body candidates under
       * the pin are depths {2,3}; deep history must not select 3. */
      let deep_sightline: CallStack.t =
        List.nth_exn(body_samples, 2).call_stack;
      let history_cursor = {
        ...
          mk_cursor_at_index(
            ~pinned=Some(pin_stack),
            ~index=List.length(six.call_stack) - 1,
            deep_sightline,
          ),
        pinned_span,
      };
      let by_interval_cursor =
        Sample.Selection.most_aligned_index(
          ~below=Sample.Selection.PerLine,
          ~ap_id=None,
          history_cursor,
          by_interval,
        );
      switch (by_interval_cursor) {
      | Some(i) =>
        check(
          int,
          "pinned view ignores click history (picks pin-level sample)",
          List.length(pin_stack),
          List.length(List.nth_exn(by_interval, i).call_stack),
        )
      | None => fail("pinned history cursor found no sample")
      };
      /* Legacy-coordinate cursors (no ref stored) still take the tier
       * path; the reference is what fixes the display. */
      let (legacy_selected, _) =
        run_select(
          ~mode=Sample.Window.Single,
          ~ap_id=Some(call_id),
          ~cursor=mk_cursor(~pinned=Some(pin_stack), pin_stack),
          call_samples,
        );
      switch (legacy_selected) {
      | [s] =>
        check(
          int,
          "legacy tier path unchanged (depth 2, the old ambiguity)",
          2,
          List.length(s.call_stack),
        )
      | _ => fail("legacy: expected 1 selected")
      };
    },
  ),
];

/* Lines below the sightline show one call between them
 * (Selection.coordinated_below), not each line's own first sample, which
 * can come from different calls. */
let coordinated_pick =
    (~cursor, all, (id, samples): (Id.t, list(Sample.t)))
    : option(Sample.t) =>
  Sample.Selection.most_aligned_index(
    ~ap_id=None,
    ~below=Sample.Selection.below_of(~cursor, ~probe_id=id, all),
    cursor,
    samples,
  )
  |> Option.map(~f=List.nth_exn(samples));

let per_line_pick =
    (~cursor, (_, samples): (Id.t, list(Sample.t))): option(Sample.t) =>
  Sample.Selection.most_aligned_index(
    ~below=Sample.Selection.PerLine,
    ~ap_id=None,
    cursor,
    samples,
  )
  |> Option.map(~f=List.nth_exn(samples));

/* the probe whose samples number n (unique in each program below) */
let with_count = (n, all) =>
  Id.Map.bindings(all)
  |> List.filter(~f=((_, ss)) => List.length(ss) == n)
  |> List.hd_exn;

let same_call = (a: option(Sample.t), b: option(Sample.t)) =>
  switch (a, b) {
  | (Some(a), Some(b)) => CallStack.equal(a.call_stack, b.call_stack)
  | _ => false
  };

let running_sum = {|let running_sum = fun (nums: [Int]) ->
  let go: (Int, [Int]) -> [Int] = fun (total, xs) ->
    case ^^probe(xs)
    | [] => ^^probe([])
    | x :: rest => ^^probe((total + x) :: go(total + x, rest))
    end
  in go(0, nums)
in running_sum([1, 2, 3])|};

let classify = {|let classify = fun x ->
  if ^^probe(x < 0) then ^^probe("neg")
  else if ^^probe(x == 0) then ^^probe("zero")
  else ^^probe("pos")
in
let run = fun xs -> map(xs, classify) in
run([-1, 0, 5])|};

/* running_sum by recursion, with a map callback; probes on the parameter,
   both arms and the callback body */
let running_sum_map = {|let running_sum = fun (nums: [Int]) ->
  case ^^probe(nums)
  | [] => ^^probe([])
  | x :: rest =>
    ^^probe(x :: map(running_sum(rest), fun y ->
      ^^probe(x + y)
    ))
  end
in running_sum([1, 2, 3])|};

/* the innermost call's stack: the parameter sample with the longest stack */
let deepest = (ss: list(Sample.t)): Sample.t =>
  List.fold(ss, ~init=List.hd_exn(ss), ~f=(best: Sample.t, s: Sample.t) =>
    List.length(s.call_stack) > List.length(best.call_stack) ? s : best
  );

let coordinated_below_tests = [
  test_case(
    "Deep recursion: the outermost call is chosen, in time linear in depth",
    `Quick,
    () => {
      let timed = code => {
        let all = get_probes_map(code);
        let start = Stdlib.Sys.time();
        let chosen =
          Sample.Selection.coordinated_below(~root=[], ~path=[], all);
        (chosen, Stdlib.Sys.time() -. start);
      };
      let depth_of = (r: Sample.span_ref) => List.length(r.stack);
      /* tables keyed by whole stacks took over a minute here */
      let (chosen, seconds) =
        timed(
          "let go = fun n -> if ^^probe(n) == 0 then ^^probe(0) else ^^probe(1 + go(n - 1)) in go(400)",
        );
      check(
        list(int),
        "the parameter and the else branch, from go(400)",
        [1, 1],
        Id.Map.bindings(chosen) |> List.map(~f=((_, r)) => depth_of(r)),
      );
      check(bool, "recursion: under a second", true, seconds < 1.0);
      let (chosen, seconds) =
        timed(
          "let mk = fun n -> if n == 0 then [] else n :: mk(n - 1) in map(mk(400), fun x -> ^^probe(x + 1))",
        );
      check(int, "the callback's first call", 1, Id.Map.cardinal(chosen));
      check(bool, "map: under a second", true, seconds < 1.0);
    },
  ),
  test_case(
    "Focused on an inner recursive call, an outer call's lines do not show",
    `Quick,
    () => {
      let all = get_probes_map(running_sum_map);
      /* nums: 4 calls; [] arm: 1; cons arm: 3; callback body: 2 + 1 = 3 */
      let nums = with_count(4, all);
      /* the cons arm: three samples, each in a running_sum call only */
      let only_running_sum = (s: Sample.t) =>
        List.for_all(s.call_stack, ~f=(f: CallStack.frame) =>
          switch (f.name) {
          | Some(n) => String.is_prefix(n, ~prefix="running_sum")
          | None => false
          }
        );
      let cons =
        Id.Map.bindings(all)
        |> List.filter(~f=((_, ss)) =>
             List.length(ss) == 3 && List.for_all(ss, ~f=only_running_sum)
           )
        |> List.hd_exn;
      /* focus the innermost call, running_sum([]) */
      let cursor = mk_cursor(deepest(snd(nums)).call_stack);
      check(
        bool,
        "the cons arm did not run in running_sum([]): no sample",
        true,
        coordinated_pick(~cursor, all, cons) == None,
      );
      check(
        bool,
        "line by line, it showed the parent call's",
        true,
        per_line_pick(~cursor, cons) != None,
      );
    },
  ),
  test_case(
    "Moved back up a recursion, the callback shows the outer call's",
    `Quick,
    () => {
      let all = get_probes_map(running_sum_map);
      let nums = with_count(4, all);
      let nil = with_count(1, all);
      let inner = deepest(snd(nums));
      /* the path still runs down to running_sum([]); you are at the top */
      let cursor = {
        ...mk_cursor(inner.call_stack),
        index: 0,
      };
      let outer_len = 1;
      let callback =
        Id.Map.bindings(all)
        |> List.filter(~f=((id, ss)) =>
             List.length(ss) == 3 && !Id.equal(id, fst(nil))
           )
        |> List.map(~f=((id, ss)) =>
             (id, ss, coordinated_pick(~cursor, all, (id, ss)))
           );
      /* the callback body's pick sits in the outer call: exactly one
         running_sum frame on its stack */
      let picks =
        List.filter_map(callback, ~f=((_, _, pick)) => pick)
        |> List.filter(~f=(s: Sample.t) =>
             List.length(s.call_stack) > outer_len + 1
           );
      check(bool, "the callback body shows a value", true, picks != []);
      check(
        bool,
        "the [] arm (innermost call only): no sample",
        true,
        coordinated_pick(~cursor, all, nil) == None,
      );
    },
  ),
  test_case(
    "The first call is the first one run, not the shallowest",
    `Quick,
    () => {
      /* f runs first through g, then directly */
      let all =
        get_probes_map(
          {|let f = fun x -> ^^probe(x + 1) in
let g = fun y -> f(y) in
g(1);
f(10)|},
        );
      let body = with_count(2, all);
      check(
        int,
        "f(1) through g, two frames deep",
        2,
        List.length(
          Option.value_exn(
            coordinated_pick(~cursor=mk_cursor([]), all, body),
          ).
            call_stack,
        ),
      );
    },
  ),
  test_case(
    "Calls off the focus path stay out, even below where you are",
    `Quick,
    () => {
      let all = get_probes_map(classify);
      /* the path runs into the first classify call, but you are at its
         outer end (frames below the index, as after moving up) */
      let neg =
        Id.Map.bindings(all)
        |> List.filter(~f=((_, ss)) => List.length(ss) == 1)
        |> List.map(~f=((_, ss)) => List.hd_exn(ss))
        |> List.sort(~compare=(a: Sample.t, b: Sample.t) =>
             compare(List.length(a.call_stack), List.length(b.call_stack))
           )
        |> List.hd_exn;
      let path = mk_cursor(neg.call_stack);
      let cursor = {
        ...path,
        index: 0,
      };
      let eq = with_count(2, all);
      check(
        bool,
        "x == 0 ran only in other calls: no sample",
        true,
        coordinated_pick(~cursor, all, eq) == None,
      );
      check(
        bool,
        "line by line, it showed one of them",
        true,
        per_line_pick(~cursor, eq) != None,
      );
    },
  ),
  test_case(
    "Below the focus, an if's lines show one call (classify over map)",
    `Quick,
    () => {
      let all = get_probes_map(classify);
      let cursor = mk_cursor([]);
      /* x < 0 runs in all three calls, x == 0 in two, each result once */
      let lt = with_count(3, all);
      let eq = with_count(2, all);
      let first = coordinated_pick(~cursor, all, lt);
      check(
        int,
        "x < 0 shows the first call",
        List.fold(snd(lt), ~init=Int.max_value, ~f=(m, s: Sample.t) =>
          min(m, List.length(s.call_stack))
        ),
        List.length(Option.value_exn(first).call_stack),
      );
      check(
        bool,
        "x == 0 did not run in that call: no sample",
        true,
        coordinated_pick(~cursor, all, eq) == None,
      );
      let results =
        Id.Map.bindings(all)
        |> List.filter(~f=((_, ss)) => List.length(ss) == 1)
        |> List.filter_map(~f=coordinated_pick(~cursor, all));
      check(int, "one result line shows", 1, List.length(results));
      check(
        bool,
        "from the same call",
        true,
        same_call(Some(List.hd_exn(results)), first),
      );
      check(
        bool,
        "line by line, x == 0 showed a later call",
        true,
        per_line_pick(~cursor, eq) != None,
      );
    },
  ),
  test_case(
    "Below the focus, one call per function even when its lines are disjoint",
    `Quick,
    () => {
      /* only the two arms are probed: classify(-1) runs one, classify(5)
         the other, so no line is shared between the calls */
      let all =
        get_probes_map(
          {|let classify = fun x ->
  if x < 0 then ^^probe("neg") else ^^probe("pos")
in
let run = fun xs -> map(xs, classify) in
run([-1, 5])|},
        );
      let (neg, pos) =
        switch (
          Id.Map.bindings(all)
          |> List.sort(~compare=((_, a), (_, b)) =>
               compare(
                 List.hd_exn(a).Sample.step_start,
                 List.hd_exn(b).Sample.step_start,
               )
             )
        ) {
        | [neg, pos] => (neg, pos)
        | _ => failwith("expected two probes")
        };
      let cursor = mk_cursor([]);
      check(
        bool,
        "neg shows classify(-1), the first call",
        true,
        coordinated_pick(~cursor, all, neg) != None,
      );
      check(
        bool,
        "pos ran only in classify(5): no sample",
        true,
        coordinated_pick(~cursor, all, pos) == None,
      );
      /* moved up from classify(5) to the top: the path remembers it, so
         classify's lines show that call, and neg (not reached) shows none */
      let pos_stack = List.hd_exn(snd(pos)).call_stack;
      let cursor = {
        ...mk_cursor(pos_stack),
        index: 0,
      };
      check(
        bool,
        "remembered classify(5): pos shows its sample",
        true,
        coordinated_pick(~cursor, all, pos) != None,
      );
      check(
        bool,
        "remembered classify(5): neg shows none",
        true,
        coordinated_pick(~cursor, all, neg) == None,
      );
    },
  ),
  test_case(
    "Mutual recursion: each function's lines show one call",
    `Quick,
    () => {
      /* is_even(4) -> is_odd(3) -> is_even(2) -> is_odd(1) -> is_even(0) */
      let all =
        get_probes_map(
          {|let (is_even, is_odd) : (Int -> Bool, Int -> Bool) = (
  fun n -> if ^^probe(n) == 0 then true else is_odd(n - 1),
  fun n -> if ^^probe(n + 0) == 0 then false else is_even(n - 1)
) in
is_even(4)|},
        );
      let even = with_count(3, all);
      let odd = with_count(2, all);
      let depth = (pick: option(Sample.t)) =>
        List.length(Option.value_exn(pick).call_stack);
      let cursor = mk_cursor([]);
      check(
        int,
        "is_even: its first call, is_even(4)",
        1,
        depth(coordinated_pick(~cursor, all, even)),
      );
      check(
        int,
        "is_odd: the call is_even(4) makes, is_odd(3)",
        2,
        depth(coordinated_pick(~cursor, all, odd)),
      );
      /* focused on is_odd(1): is_even's lines show is_even(2), the deeper
         call on the path, not is_even(4) above it or is_even(0) below */
      let cursor = mk_cursor(deepest(snd(odd)).call_stack);
      check(
        int,
        "focused on is_odd(1): is_odd shows it",
        4,
        depth(coordinated_pick(~cursor, all, odd)),
      );
      check(
        int,
        "focused on is_odd(1): is_even shows is_even(2)",
        3,
        depth(coordinated_pick(~cursor, all, even)),
      );
    },
  ),
  test_case(
    "A recursive helper's lines show its outermost call (running sum)",
    `Quick,
    () => {
      let all = get_probes_map(running_sum);
      let cursor = mk_cursor([]);
      let xs = with_count(4, all);
      let cons = with_count(3, all);
      let nil = with_count(1, all);
      let xs_pick = coordinated_pick(~cursor, all, xs);
      check(
        int,
        "xs: the outermost go call",
        List.fold(snd(xs), ~init=Int.max_value, ~f=(m, s: Sample.t) =>
          min(m, List.length(s.call_stack))
        ),
        List.length(Option.value_exn(xs_pick).call_stack),
      );
      check(
        bool,
        "the cons arm: the same call",
        true,
        same_call(coordinated_pick(~cursor, all, cons), xs_pick),
      );
      check(
        bool,
        "the [] arm did not run in that call: no sample",
        true,
        coordinated_pick(~cursor, all, nil) == None,
      );
    },
  ),
  test_case(
    "Focused on the outer call, the base case does not leak in (running sum)",
    `Quick,
    () => {
      let all = get_probes_map(running_sum);
      let xs = with_count(4, all);
      let nil = with_count(1, all);
      let outer =
        List.fold(
          snd(xs), ~init=None, ~f=(best: option(Sample.t), s: Sample.t) =>
          switch (best) {
          | Some(b)
              when List.length(b.call_stack) <= List.length(s.call_stack) => best
          | _ => Some(s)
          }
        )
        |> Option.value_exn;
      let cursor = mk_cursor(outer.call_stack);
      check(
        bool,
        "the [] arm: no sample in the focused call",
        true,
        coordinated_pick(~cursor, all, nil) == None,
      );
      check(
        bool,
        "line by line, it showed the innermost call's []",
        true,
        per_line_pick(~cursor, nil) != None,
      );
    },
  ),
];

let tests = (
  "Evaluator.ProbeSelection",
  List.concat([
    top_level_tests,
    step_into_tests,
    pin_integration_tests,
    relation_integration_tests,
    mode_tests,
    intent_preservation_tests,
    call_click_alignment_tests,
    cur_var_ap_tests,
    fold_pin_repro_tests,
    dead_pin_tests,
    sample_id_tests,
    fact_pin_alignment_tests,
    interval_breadcrumb_tests,
    iteration_anchor_tests,
    coordinated_below_tests,
  ]),
);
