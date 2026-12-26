open Junit_alcotest;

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

let note_run = (title, (name, speed, run)) => (
  name,
  speed,
  () => {
    ran_a_case := true;
    let before = cpu_seconds();
    Exn.protect(~f=run, ~finally=() =>
      times := [(title, name, cpu_seconds() -. before), ...times^]
    );
  },
);

/* One line per case: its suite, its name and the seconds, separated by tabs. */
let write_times = file => {
  let plain = String.map(~f=c => Char.is_whitespace(c) ? ' ' : c);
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

/* How to rerun each case that failed in this shard, latest first. */
let reruns = ref([]);

let note_failure = (title, (index, (name, speed, run))) => (
  name,
  speed,
  () =>
    try(run()) {
    | Alcotest_engine.V1.Core.Skip as exn => raise(exn)
    /* Any other exception is a failure, whatever its type: note how to rerun
       the case and re-raise it unchanged for Alcotest to report. */
    | exn =>
      reruns :=
        [
          SuiteShard.rerun_command(
            ~getenv=Stdlib.Sys.getenv_opt,
            ~title,
            ~index,
          ),
          ...reruns^,
        ];
      raise(exn);
    },
);

let keep_shard = suites =>
  switch (shard) {
  | None => suites
  | Some(shard) =>
    SuiteShard.select(shard, suites)
    |> List.map(~f=((title, cases)) =>
         (title, List.map(cases, ~f=note_failure(title)))
       )
  };

let name = "HazelTests";

type t = list((string, list(Alcotest.test_case(unit))));

let prepare = suites =>
  LawCases.select(name, suites)
  |> keep_shard
  |> List.map(~f=((title, cases)) =>
       (title, List.map(cases, ~f=note_run(title)))
     );

let run = suites => {
  let run_suites = () => {
    /* run_and_report always runs Alcotest with and_exit=false so it can produce a
       report, and hands the exit back as a function. ~and_exit=true makes that
       function exit with the test status rather than raise Test_error. */
    let (suite, exit_with_test_status) =
      run_and_report(~and_exit=true, ~argv=Stdlib.Sys.argv, name, suites);
    let report =
      /* Empty counts as unset, as in run_node.sh. */
      switch (Stdlib.Sys.getenv_opt("HAZEL_JUNIT_PATH")) {
      | None
      | Some("") => "junit_tests.xml"
      | Some(path) => path
      };
    Junit.to_file(Junit.make([suite]), report);
    write_times(Stdlib.Filename.remove_extension(report) ++ ".times");
    if (!List.is_empty(reruns^)) {
      Stdlib.print_endline(
        "\nThe numbers above count this shard's cases only. To rerun a failure:",
      );
      List.iter(List.rev(reruns^), ~f=command =>
        Stdlib.print_endline("  " ++ command)
      );
    };
    if (!List.is_empty(QuickAndSlow.reports^)) {
      Stdlib.print_newline();
      List.iter(List.rev(QuickAndSlow.reports^), ~f=Stdlib.print_endline);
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
    exit_with_test_status();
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
