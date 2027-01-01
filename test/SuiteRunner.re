/* Alcotest's fold_map_s calls the next case inside bind, even for a skip.
   On JavaScript that keeps the previous case on the stack. Always build
   a Bind, even for Done, so Trampoline.run takes the next step. */
module Steps = {
  open Language.Trampoline;
  type t('a) = Language.Trampoline.t('a);
  let return = Language.Trampoline.return;
  let bind = (step, next) => Bind(step, next);

  /* Run just the protected computation inside the handler's scope.
     Exceptions are an open type. Alcotest classifies them all, including
     skips, so pass each one to its handler unchanged. */
  let catch = (f, on_error) =>
    try(return(run(f()))) {
    | exn => on_error(exn)
    };
};

module Runner = Alcotest_engine.V1.Cli.Make(Alcotest.Unix_platform, Steps);

/* Set by run_node.sh when it splits the suite between processes. */
let shard =
  switch (SuiteShard.of_env(Stdlib.Sys.getenv_opt("HAZEL_TEST_SHARD"))) {
  | Ok(shard) => shard
  | Error(message) =>
    Stdlib.prerr_endline(message);
    Stdlib.exit(2);
  };

/* Whether any case was started. */
let ran_a_case = ref(false);

/* The processor time each case that ran took, latest first, for
   bench/test_times.py: Alcotest's report has no times. Processor time, as
   the shards and whatever else the machine does would stretch any other. */
let times = ref([]);

let cpu_seconds = () => {
  open Js_of_ocaml.Js;
  let usage =
    Unsafe.meth_call(Unsafe.pure_js_expr("process"), "cpuUsage", [||]);
  let field = name => float_of_number(Unsafe.get(usage, name));
  (field("user") +. field("system")) /. 1e6;
};

/* Keep bench/test_times.py's format. The study's companion file keys
   each case by its original index, even in a shard. */
let counters = [|
  Language.IdTagged.built,
  Language.TypWalk.work,
  Language.Trampoline.work,
  Haz3lcore.TypingWork.total,
  Haz3lcore.Segment.tiles_remolded,
  Haz3lcore.Segment.pieces_searched,
|];
let rows = ref([]);
let snapshot = () => Array.map(counters, ~f=r => r^);
let now = () => Util.JsUtil.precise_timestamp() /. 1000.0;

let note_run = (title, (name, speed, run)) => (
  name,
  speed,
  () => {
    ran_a_case := true;
    let start = snapshot();
    let wall = now();
    let before = cpu_seconds();
    Exn.protect(
      ~f=run,
      ~finally=() => {
        let cpu = cpu_seconds() -. before;
        let elapsed = now() -. wall;
        let diff = Array.mapi(snapshot(), ~f=(i, n) => n - start[i]);
        times := [(title, name, cpu), ...times^];
        rows :=
          [
            (title, snd(QuickAndSlow.here^), name, cpu, elapsed, diff),
            ...rows^,
          ];
      },
    );
  },
);

/* One line per case: its suite, its name and the seconds, separated by tabs. */
let write_times = file => {
  let plain = String.map(~f=c => Char.is_whitespace(c) ? ' ' : c);
  Stdlib.Out_channel.with_open_text(file ++ ".work", out =>
    List.iter(
      List.rev(rows^),
      ~f=((title, i, name, cpu, elapsed, diff)) => {
        Stdlib.Printf.fprintf(
          out,
          "%s\t%d\t%s\t%.9f\t%.9f",
          plain(title),
          i,
          plain(name),
          cpu,
          elapsed,
        );
        Array.iter(diff, ~f=n => Stdlib.Printf.fprintf(out, "\t%d", n));
        Stdlib.output_char(out, '\n');
      },
    )
  );
  Stdlib.Out_channel.with_open_text(file, out =>
    List.iter(List.rev(times^), ~f=((title, name, seconds)) =>
      Stdlib.Printf.fprintf(
        out,
        "%s\t%s\t%.4f\n",
        plain(title),
        plain(name),
        seconds,
      )
    )
  );
};

/* How to rerun each case that failed, latest first. */
let reruns = ref([]);

let note_failure = (title, (index, (name, speed, run))) => (
  name,
  speed,
  () => {
    QuickAndSlow.here := (title, index);
    try(run()) {
    | Alcotest_engine.V1.Core.Skip as exn => raise(exn)
    | QuickAndSlow.Missed_aim(command, message) =>
      reruns := [command, ...reruns^];
      Alcotest.fail(message);
    | exn =>
      let command =
        SuiteShard.rerun_command(
          ~getenv=Stdlib.Sys.getenv_opt,
          ~title,
          ~index,
        )
        ++ (QuickAndSlow.is_quick_run ? " -q" : "");
      /* Alcotest normally shows just the first failing case. Keep
         each law's replay with its command, outside the captured log. */
      switch (exn) {
      | QuickAndSlow.Counterexample(replay, message) =>
        reruns := [command ++ "\n" ++ replay, ...reruns^];
        Alcotest.fail(message);
      | _ =>
        reruns := [command, ...reruns^];
        raise(exn);
      };
    };
  },
);

let keep_shard = suites =>
  switch (shard) {
  | None =>
    List.map(suites, ~f=((title, cases)) =>
      (title, List.mapi(cases, ~f=(i, case) => (i, case)))
    )
  | Some(shard) => SuiteShard.select(shard, suites)
  };

let name = "HazelTests";

type t = list((string, list(Alcotest.test_case(unit))));

/* Study only, at this revision's original indices. One JS process runs
   these cases alongside the Wasm shards. With no partition selected every
   case still runs, including the ones that fail in a pure Wasm run. */
let needs_js = (title, index) =>
  switch (title) {
  /* Test_TypWalk.t installs a getter on an OCaml record. */
  | "TypWalk" => index >= 21 && index <= 341
  | "Map term" => index == 44
  | "Abbreviate" => index == 219
  /* A direct structuredClone of an OCaml block. */
  | "WorkerServer encodings" => index == 4
  /* The grading form's upper limit is a JS machine int. */
  | "GradingReport" => index == 0 || index == 1
  | _ => false
  };

let select_part = suites =>
  switch (Stdlib.Sys.getenv_opt("HAZEL_STUDY_PART")) {
  | None
  | Some("") => suites
  | Some(("js" | "portable") as part) =>
    let js = String.equal(part, "js");
    List.map(suites, ~f=((title, cases)) =>
      (
        title,
        List.filter(cases, ~f=((i, _)) =>
          Bool.equal(needs_js(title, i), js)
        ),
      )
    );
  | Some(_) => failwith("unknown HAZEL_STUDY_PART")
  };

let prepare = suites =>
  keep_shard(suites)
  |> select_part
  |> List.map(~f=((title, cases)) =>
       (
         title,
         List.map(cases, ~f=case =>
           note_run(title, note_failure(title, case))
         ),
       )
     );

/* Junit_alcotest.run_and_report fixes the runner to Alcotest.run.
   Its wrap_test records the same results with our runner. */
let run_and_report = suites => {
  let suite = Junit.Testsuite.make(~name, ());
  let results = ref([]);
  let record = result => results := [result, ...results^];
  let tests =
    List.map(
      suites,
      ~f=((title, cases)) => {
        let classname = name ++ "." ++ title;
        let wrap = case => {
          let (label, tags, run) =
            Junit_alcotest.wrap_test(~classname, record, case);
          (label, tags, () => Steps.return(run()));
        };
        (title, List.map(cases, ~f=wrap));
      },
    );
  /* Alcotest closes its Actions group as soon as it constructs the steps.
     Keep CI error reporting, but group the execution of those steps here. */
  let actions =
    List.for_all(["CI", "GITHUB_ACTIONS"], ~f=key =>
      Option.exists(Stdlib.Sys.getenv_opt(key), ~f=value =>
        String.equal(value, "true") || String.equal(value, "True")
      )
    );
  let ci = Option.some_if(actions, `Unknown);
  if (actions) {
    Alcotest_engine.Formatters.pr("::group::{%s}\n", name);
  };
  let status =
    switch (
      Runner.run(~ci?, ~and_exit=false, ~argv=Stdlib.Sys.argv, name, tests)
      |> Language.Trampoline.run
    ) {
    | () => 0
    | exception Runner.Test_error => 1
    };
  if (actions) {
    Alcotest_engine.Formatters.pr("::endgroup::\n");
  };
  (Junit.Testsuite.add_testcases(results^, suite), status);
};

let run = suites => {
  let run_suites = () => {
    let (suite, status) = run_and_report(suites);
    let report =
      /* Empty counts as unset, as in run_node.sh. */
      switch (Stdlib.Sys.getenv_opt("HAZEL_JUNIT_PATH")) {
      | None
      | Some("") => "junit_tests.xml"
      | Some(path) => path
      };
    /* A complete shard report includes its law counts. */
    QuickAndSlow.print_reports(QuickAndSlow.reports^);
    Junit.to_file(Junit.make([suite]), report);
    write_times(Stdlib.Filename.remove_extension(report) ++ ".times");
    if (!List.is_empty(reruns^)) {
      Stdlib.print_endline(
        Option.is_some(shard)
          ? "\nThe numbers above count this shard's cases only. To rerun a failure:"
          : "\nTo rerun a failure:",
      );
      List.iter(List.rev(reruns^), ~f=command =>
        Stdlib.print_endline("  " ++ command)
      );
    };
    Bisect.Runtime.write_coverage_data();

    /* As when ALCOTEST_TAGS disables every test. One shard may hold no case, or
       none its quick filter runs: merge_junit.js fails the run if no shard ran one. */
    if (! ran_a_case^ && Option.is_none(shard)) {
      Stdlib.prerr_endline("haz3ltest: no tests ran");
      Stdlib.exit(2);
    };

    /* Must be last: it exits with the status of the run reported above. If this
       function returned instead, Alcotest would run the suite a second time. */
    Stdlib.exit(status);
  };

  /* With and_exit=false Alcotest returns alike from a run, a list, help and
     arguments it rejects. So it is first asked with and_exit=true, where it exits
     with its own status, and given run_suites as an extra argument to evaluate:
     it does that last, and only for a command that runs tests, once it has
     accepted the arguments and the environment. */
  Alcotest.run_with_args(
    ~argv=Stdlib.Sys.argv,
    name,
    Cmdliner.Term.(const(run_suites) $ const()),
    suites,
  );
};
