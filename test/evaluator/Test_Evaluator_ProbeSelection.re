open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Poly;

/* What lines show (Shown) of real runs, whose samples are picked out by their
 * number and stacks. In the editor: Test_Evaluator_ProbeFocus. */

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
  get_probes_map(code) |> Id.Map.to_alist |> List.concat_map(~f=snd);

/* As after a click on a sample of this call, or a move with the focus bar */
let mk_focus = (~pinned=?, ~index=?, stack: CallStack.t): Sample.Focus.t => {
  calls: CallStack.ids_of_stack(stack),
  index: Option.value(index, ~default=List.length(stack) - 1),
  probe: None,
  pinned,
};

let line = (~focus, all, (id, _): (Id.t, list(Sample.t))): Shown.line =>
  Shown.of_run(focus, all) |> Shown.line(id) |> Option.value_exn;

let pick = (~focus, all, probe): option(Sample.t) => {
  let { samples, index, _ }: Shown.line = line(~focus, all, probe);
  Option.map(index, ~f=List.nth_exn(samples));
};

let call_of = (s: Sample.t): list(Id.t) =>
  Sample.call_of(s) |> Option.value_exn |> CallStack.ids_of_stack;

let call_tests = [
  test_case(
    "Only the samples of calls are of a call, whose lines have its frame",
    `Quick,
    () => {
      let all =
        get_probes_map(
          {|type T = + C(Int) in
let f : (Int -> Int) = fun x -> ^^probe(x) in
^^probe(C(7));
^^probe(f(42))|},
        );
      let one = f =>
        Id.Map.data(all) |> List.concat |> List.filter(~f) |> List.hd_exn;
      let inner = one(s => !List.is_empty(s.call_stack));
      let call = one(s => Option.is_some(s.frame));
      check(
        int,
        "one is",
        1,
        Id.Map.data(all)
        |> List.concat
        |> List.count(~f=s => Option.is_some(Sample.call_of(s))),
      );
      check(
        list(testable(Id.pp, Id.equal)),
        "f(42) is the call x is in",
        call_of(call),
        CallStack.ids_of_stack(inner.call_stack),
      );
    },
  ),
  test_case("There is nothing to step into in a constructor", `Quick, () =>
    List.iter(
      [
        "type T = + C(Int) in ^^probe(C(1))",
        "type T = + C(Int) in let f = C in ^^probe(f(1))",
        "let f : poly a -> a -> Option(a) = Some in ^^probe(f@<Int>(1))",
        /* A probe on it samples it once, however often it is called. */
        "type T = + C(Int) in let f = ^^probe(C) in (f(1), f(2), f(3))",
        "let f : poly a -> a -> Option(a) = ^^probe(Some) in (f@<Int>(1), f@<Bool>(true))",
        "let f : poly a -> a -> Option(a) = Some in ^^probe(f@<Int>)(1)",
      ],
      ~f=code =>
      switch (get_all_samples(code)) {
      | [s] =>
        check(
          pair(bool, bool),
          code,
          (true, true),
          (Option.is_none(s.args), Option.is_none(Sample.call_of(s))),
        )
      | samples => failf("%s: %d samples", code, List.length(samples))
      }
    )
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
      let probes_map = get_probes_map(code);
      let probes = Id.Map.to_alist(probes_map);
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
      let (_, call_samples) = call_probe;
      let (_, body_samples) = body_probe;
      check(int, "call probe has 3 samples", 3, List.length(call_samples));
      check(int, "body probe has 3 samples", 3, List.length(body_samples));
      /* Pin the middle iteration. */
      let target: Sample.t = List.nth_exn(call_samples, 1);
      let filtered =
        line(
          ~focus=mk_focus(~pinned=call_of(target), []),
          probes_map,
          body_probe,
        ).
          samples;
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
      let samples = dynamics |> Id.Map.to_alist |> List.concat_map(~f=snd);
      /* Pick a deep sample: its stack passes through fold_left's internal
       * frames, which are absent from any user statics map. */
      let sample =
        List.fold_left(
          ~f=
            (best: Sample.t, s: Sample.t) =>
              List.length(s.call_stack) > List.length(best.call_stack)
                ? s : best,
          ~init=List.hd_exn(samples),
          samples,
        );
      let z =
        Haz3lcore.SampleFocusPerform.toggle_pin_call(
          Haz3lcore.Zipper.init(),
          CallStack.ids_of_stack(sample.call_stack),
        );
      let z' = Haz3lcore.ProbeFocus.drop_dead_pin(~dynamics, z);
      check(
        bool,
        "pin through builtin frames survives",
        true,
        z'.refractors.sample_focus.pinned != None,
      );
      /* Control: a stack rooted at a fresh id matches no sample (the call
       * site is gone) and must still be dropped. */
      let z =
        Haz3lcore.SampleFocusPerform.toggle_pin_call(
          Haz3lcore.Zipper.init(),
          [Haz3lcore.Id.mk(), Haz3lcore.Id.mk()],
        );
      let z' = Haz3lcore.ProbeFocus.drop_dead_pin(~dynamics, z);
      check(
        bool,
        "pin with a retired call site is dropped",
        true,
        z'.refractors.sample_focus.pinned == None,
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

/* Which samples a pin leaves. */
let pin_tests = [
  test_case(
    "A pin keeps the calls whose evaluation contains it, and no other lines around",
    `Quick,
    () => {
      let code = {|let f = fun x -> ^^probe(x + 1) in
let g = fun y -> ^^probe(f(y)) * 2 in
let h = fun z -> ^^probe(g(z) + 100) in
^^probe(h(10))|};
      let all = get_probes_map(code);
      let sample = value =>
        Id.Map.to_alist(all)
        |> List.find_exn(~f=((_, ss)) =>
             List.equal(
               String.equal,
               [value],
               List.map(ss, ~f=(s: Sample.t) =>
                 Test_Evaluator_Probes.format_sample_value(s.value)
                 ++ (Option.is_some(s.frame) ? " of a call" : "")
               ),
             )
           );
      let f_call = List.hd_exn(snd(sample("11 of a call")));
      let focus = mk_focus(~pinned=call_of(f_call), []);
      List.iter(
        [
          ("11", 1),
          ("11 of a call", 1),
          /* g(z) + 100 contains the pinned call too, but is no call */
          ("122", 0),
          ("122 of a call", 1),
        ],
        ~f=((value, n)) =>
        check(
          int,
          value,
          n,
          List.length(line(~focus, all, sample(value)).samples),
        )
      );
    },
  ),
];

/* the probe whose samples number n (unique in each program below) */
let with_count = (n, all) =>
  Id.Map.to_alist(all)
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

let choice_tests = [
  test_case(
    "Beneath a call that is not shown nothing is, also if it came to no probe",
    `Quick,
    () => {
      let all =
        get_probes_map(
          {|let h = fun x -> ^^probe(x * 10) in
let g = fun x ->
  if x == 0
  then h(0)
  else
    let a = ^^probe(x + 1) in
    h(a)
in
let run = fun z ->
  let r1 = g(0) in
  let r2 = g(5) in
  r1 + r2
in
^^probe(run(0))|},
        );
      check(
        list(string),
        "h is shown in g(5), as g is",
        ["6", "60", "60"],
        Id.Map.to_alist(all)
        |> List.filter_map(~f=pick(~focus=Sample.Focus.init, all))
        |> List.map(~f=(s: Sample.t) =>
             Test_Evaluator_Probes.format_sample_value(s.value)
           )
        |> List.sort(~compare=String.compare),
      );
    },
  ),
  test_case(
    "Back in a call that came to no line, a deeper call of its function is not shown",
    `Quick,
    () => {
      let all =
        get_probes_map(
          "let f = fun n -> if n > 0 then f(n - 1) else ^^probe(n + 10) in ^^probe(f(1))",
        );
      let (line, sample) =
        Id.Map.to_alist(all)
        |> List.concat_map(~f=((id, ss)) => List.map(ss, ~f=s => (id, s)))
        |> List.find_exn(~f=((_, s: Sample.t)) =>
             List.length(s.call_stack) == 2
           );
      let shows = index => {
        let focus = mk_focus(~index, sample.call_stack);
        Option.is_some(pick(~focus, all, (line, [])));
      };
      check(bool, "in f(0)", true, shows(1));
      check(bool, "back in f(1), which called it", false, shows(0));
    },
  ),
  test_case(
    "Deep recursion: the outermost call is chosen, by one pass over the samples",
    `Quick,
    () => {
      /* At the top level, and at the end of the path, pinned or not. */
      let worked = (code, ~picks) => {
        let all = get_probes_map(code);
        let innermost = deepest(List.concat(Id.Map.data(all)));
        let before = Shown.work^;
        let pinned = CallStack.ids_of_stack(innermost.call_stack);
        List.iter(
          [
            mk_focus([]),
            mk_focus(innermost.call_stack),
            mk_focus(~pinned, innermost.call_stack),
          ],
          ~f=focus =>
          ignore(Shown.of_run(focus, all))
        );
        let depths =
          Id.Map.to_alist(all)
          |> List.filter_map(~f=pick(~focus=mk_focus([]), all))
          |> List.map(~f=(s: Sample.t) => List.length(s.call_stack));
        check(list(int), "the calls shown", picks, depths);
        Shown.work^ - before;
      };
      let go = n =>
        worked(
          sprintf(
            "let go = fun n -> if ^^probe(n) == 0 then ^^probe(0) else ^^probe(1 + go(n - 1)) in go(%d)",
            n,
          ),
          /* the parameter and the else branch, from the outermost */
          ~picks=[1, 1],
        );
      let map = n =>
        worked(
          sprintf(
            "let mk = fun n -> if n == 0 then [] else n :: mk(n - 1) in map(mk(%d), fun x -> ^^probe(x + 1))",
            n,
          ),
          /* the callback's first call */
          ~picks=[2],
        );
      List.iter(
        [("recursion", go), ("map", map)],
        ~f=((name, f)) => {
          let n = QuickAndSlow.is_quick_run ? 20 : 200;
          let (small, large) = (f(n), f(4 * n));
          check(
            bool,
            sprintf("%s: %d at %d, %d at %d", name, small, n, large, 4 * n),
            true,
            small > n && large < 5 * small,
          );
        },
      );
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
        Id.Map.to_alist(all)
        |> List.filter(~f=((_, ss)) =>
             List.length(ss) == 3 && List.for_all(ss, ~f=only_running_sum)
           )
        |> List.hd_exn;
      /* focus the innermost call, running_sum([]) */
      let focus = mk_focus(deepest(snd(nums)).call_stack);
      check(
        bool,
        "the cons arm did not run in running_sum([]): no sample",
        true,
        pick(~focus, all, cons) == None,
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
      let focus = {
        ...mk_focus(inner.call_stack),
        index: 0,
      };
      let ids = (s: Sample.t) => CallStack.ids_of_stack(s.call_stack);
      let (outer_call, inner_call) =
        switch (
          List.map(snd(nums), ~f=ids)
          |> List.sort(~compare=Comparable.lift(Int.compare, ~f=List.length))
        ) {
        | [outer, inner, ..._] => (outer, inner)
        | [_]
        | [] => fail("running_sum calls itself")
        };
      let is_beneath = (call, s) =>
        List.length(ids(s)) > List.length(call)
        && List.is_suffix(ids(s), ~suffix=call, ~equal=Id.equal);
      /* `x + y`: it runs in the callback, where `x :: map(...)` has as many
         samples, one of them in the outer call itself */
      let callback =
        Id.Map.to_alist(all)
        |> List.filter(~f=((_, ss)) =>
             List.length(ss) == 3
             && List.for_all(ss, ~f=is_beneath(outer_call))
           );
      switch (callback) {
      | [callback] =>
        let shown = pick(~focus, all, callback);
        check(
          bool,
          "the callback body shows a sample of the outer call",
          true,
          Option.exists(shown, ~f=is_beneath(outer_call)),
        );
        check(
          bool,
          "and not of the call that this one makes",
          false,
          Option.exists(shown, ~f=is_beneath(inner_call)),
        );
      | probes => failf("%d probes of the callback", List.length(probes))
      };
      check(
        bool,
        "the [] arm (innermost call only): no sample",
        true,
        pick(~focus, all, nil) == None,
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
          Option.value_exn(pick(~focus=mk_focus([]), all, body)).call_stack,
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
        Id.Map.to_alist(all)
        |> List.filter(~f=((_, ss)) => List.length(ss) == 1)
        |> List.map(~f=((_, ss)) => List.hd_exn(ss))
        |> List.sort(~compare=(a: Sample.t, b: Sample.t) =>
             compare(List.length(a.call_stack), List.length(b.call_stack))
           )
        |> List.hd_exn;
      let path = mk_focus(neg.call_stack);
      let focus = {
        ...path,
        index: 0,
      };
      let eq = with_count(2, all);
      check(
        bool,
        "x == 0 ran only in other calls: no sample",
        true,
        pick(~focus, all, eq) == None,
      );
    },
  ),
  test_case(
    "Below the focus, an if's lines show one call (classify over map)",
    `Quick,
    () => {
      let all = get_probes_map(classify);
      let focus = mk_focus([]);
      /* x < 0 runs in all three calls, x == 0 in two, each result once */
      let lt = with_count(3, all);
      let eq = with_count(2, all);
      let first = pick(~focus, all, lt);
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
        pick(~focus, all, eq) == None,
      );
      let results =
        Id.Map.to_alist(all)
        |> List.filter(~f=((_, ss)) => List.length(ss) == 1)
        |> List.filter_map(~f=pick(~focus, all));
      check(int, "one result line shows", 1, List.length(results));
      check(
        bool,
        "from the same call",
        true,
        same_call(Some(List.hd_exn(results)), first),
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
          Id.Map.to_alist(all)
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
      let focus = mk_focus([]);
      check(
        bool,
        "neg shows classify(-1), the first call",
        true,
        pick(~focus, all, neg) != None,
      );
      check(
        bool,
        "pos ran only in classify(5): no sample",
        true,
        pick(~focus, all, pos) == None,
      );
      /* moved up from classify(5) to the top: the path remembers it, so
         classify's lines show that call, and neg (not reached) shows none */
      let pos_stack = List.hd_exn(snd(pos)).call_stack;
      let focus = {
        ...mk_focus(pos_stack),
        index: 0,
      };
      check(
        bool,
        "remembered classify(5): pos shows its sample",
        true,
        pick(~focus, all, pos) != None,
      );
      check(
        bool,
        "remembered classify(5): neg shows none",
        true,
        pick(~focus, all, neg) == None,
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
      let focus = mk_focus([]);
      check(
        int,
        "is_even: its first call, is_even(4)",
        1,
        depth(pick(~focus, all, even)),
      );
      check(
        int,
        "is_odd: the call is_even(4) makes, is_odd(3)",
        2,
        depth(pick(~focus, all, odd)),
      );
      /* focused on is_odd(1): is_even's lines show is_even(2), the deeper
         call on the path, not is_even(4) above it or is_even(0) below */
      let focus = mk_focus(deepest(snd(odd)).call_stack);
      check(
        int,
        "focused on is_odd(1): is_odd shows it",
        4,
        depth(pick(~focus, all, odd)),
      );
      check(
        int,
        "focused on is_odd(1): is_even shows is_even(2)",
        3,
        depth(pick(~focus, all, even)),
      );
    },
  ),
  test_case(
    "A recursive helper's lines show its outermost call (running sum)",
    `Quick,
    () => {
      let all = get_probes_map(running_sum);
      let focus = mk_focus([]);
      let xs = with_count(4, all);
      let cons = with_count(3, all);
      let nil = with_count(1, all);
      let xs_pick = pick(~focus, all, xs);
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
        same_call(pick(~focus, all, cons), xs_pick),
      );
      check(
        bool,
        "the [] arm did not run in that call: no sample",
        true,
        pick(~focus, all, nil) == None,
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
      let focus = mk_focus(outer.call_stack);
      check(
        bool,
        "the [] arm: no sample in the focused call",
        true,
        pick(~focus, all, nil) == None,
      );
    },
  ),
];

let tests = (
  "Evaluator.ProbeSelection",
  List.concat([
    call_tests,
    fold_pin_repro_tests,
    dead_pin_tests,
    sample_id_tests,
    pin_tests,
    choice_tests,
  ]),
);
