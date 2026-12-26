open Cmdliner;
open Poly;

/* Read from stdin or file depending on argument */
let read_input = path => {
  Core.(
    switch (path) {
    | "-" => In_channel.input_all(In_channel.stdin)
    | file => In_channel.read_all(file)
    }
  );
};

/* Fast-first parsing shared with persistence load
   (PersistentZipper.parse_text); the difference is failure policy —
   a CLI caller wants a reported error (None → failwith below), where
   persistence loads an empty buffer rather than brick boot. */
let parse_to_zipper = (s: string): option(Haz3lcore.Zipper.t) =>
  Haz3lcore.(PersistentZipper.parse_text(~source="cli", ~root=Exp, s));

let parse_program = (s: string) =>
  switch (parse_to_zipper(s)) {
  | Some(z) => Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term
  | None => failwith("Failed to parse expression: " ++ s)
  };

let run_hazel = path => {
  let program = read_input(path);
  let parsed = parse_program(program);
  let evaluated = Run.evaluate(parsed);
  print_endline(Print.print(evaluated));
};

/* Code indentation is recomputed by the pretty printer; a multiline
   comment's continuation rows keep their place relative to its `#`. */
let strip_leading_whitespace = (s: string): string => {
  let lines =
    String.split(Haz3lcore.Token.trim_leading_code_whitespace(s), ~on='\n');
  let stripped = List.map(~f=String.rstrip, lines);
  String.concat(~sep="\n", stripped);
};

let format_hazel = (implicit_hole: string, width, path) => {
  let program = read_input(path) |> strip_leading_whitespace;
  /* Parse to a zipper (not just a segment) so we recover manual refractors
     produced by `^^probe(...)` / `^^statics(...)` triggers in the input.
     The refractors are then passed to Printer.of_segment so they round-trip
     back to their trigger syntax. Convex Grout renders as `implicit_hole`;
     concave Grout gets its own marker (an operator hole has no operand
     spelling), so a decode|format|encode pipe stays fast-parseable. */
  switch (parse_to_zipper(program)) {
  | None => failwith("Failed to parse: " ++ path)
  | Some(zipper) =>
    let segment =
      Haz3lcore.Zipper.unselect_and_zip(~erase_buffer=true, zipper);
    let pretty_seg = Haz3lcore.PrettySegment.prettify(~width, segment);
    let output =
      Haz3lcore.Printer.of_segment(
        ~holes=implicit_hole,
        ~concave_holes=Haz3lcore.Token.concave_hole_marker,
        ~refractors=zipper.refractors.manuals,
        pretty_seg,
      );
    print_endline(output);
  };
};

/* The exit status of a command that ran and found that the program fails.
   Cmdliner's own statuses cover misuse of the command line and crashes. */
let failed = 1;

/* Ends a failed command with its reason on one line of stderr. A message that
   quotes the program can span lines, and cmdliner would wrap a long one. */
let fail = (reason: string) => {
  prerr_endline(
    "hazel: " ++ String.concat(~sep=" ", String.split_lines(reason)),
  );
  Stdlib.exit(failed);
};

/* A program as `analyze` and `test` check it. */
type checked = {
  source: string,
  term: Language.Exp.t,
  elaborated: Language.Exp.t,
  info_map: Language.Statics.Map.t,
  measured: Haz3lcore.Measured.t,
  errors: list(Diagnostic.error),
};

let check_program = (path: string): checked => {
  let source =
    try(read_input(path)) {
    | Sys_error(message) => fail(message)
    };
  /* Parse to zipper to preserve structure for measurement */
  switch (parse_to_zipper(source)) {
  | None => fail(path ++ ": failed to parse")
  | Some(zipper) =>
    let segment =
      Haz3lcore.Zipper.unselect_and_zip(~erase_buffer=true, zipper);
    let term = Haz3lcore.MakeTerm.from_zip_for_sem(zipper, ~root=Exp).term;
    /* Positions are of the program as written, where projectors and probes
       are spelled out as their invocations. */
    let measured =
      Haz3lcore.Printer.measured_no_projectors(
        ~refractors=zipper.refractors.manuals,
        segment,
      );
    let (info_map, elaborated) = Run.statics_and_elab(term);
    let errors =
      Diagnostic.errors(~source, ~path, ~info_map, measured, segment);
    {
      source,
      term,
      elaborated,
      info_map,
      measured,
      errors,
    };
  };
};

let analyze_hazel = (show_warnings: bool, path: string): unit => {
  let { source, info_map, measured, errors, _ } = check_program(path);
  let formatted_errors =
    List.map(~f=(e: Diagnostic.error) => e.report, errors);

  /* A term is in the map under each of its ids, a large tuple under many, and
     is formatted once, for the one that stands for it (Map.error_ids). Two
     terms under one fold print the same text, and both are kept. */
  let formatted_warnings =
    show_warnings
      ? Util.Id.Map.fold(
          info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
          Util.Id.equal(id, Language.Info.id_of(info))
            ? Option.to_list(
                Diagnostic.format_warning_with_location(
                  ~source,
                  ~path,
                  ~info_map,
                  measured,
                  info,
                ),
              )
              @ acc
            : acc
        )
        |> List.sort(~compare=String.compare)
      : [];

  let print_diagnostics = (label, items) =>
    switch (items) {
    | [] => ()
    | _ =>
      let count = List.length(items);
      prerr_endline(
        "Found "
        ++ string_of_int(count)
        ++ " "
        ++ label
        ++ (count > 1 ? "s" : "")
        ++ ":",
      );
      prerr_endline("");
      List.iter(
        ~f=
          item => {
            prerr_endline(item);
            prerr_endline("");
          },
        items,
      );
    };

  switch (formatted_errors, formatted_warnings) {
  | ([], []) =>
    let msg =
      show_warnings
        ? "No static errors or warnings found." : "No static errors found.";
    print_endline(msg);
  | (errors, warnings) =>
    print_diagnostics("static error", errors);
    print_diagnostics("warning", warnings);
    /* Warnings alone do not fail the run; only errors set a non-zero exit
       code. This matches `cargo check` / `gcc -Wall` semantics and keeps
       `analyze -W` usable in CI without forcing every warning to be fatal. */
    if (errors != []) {
      fail("Static errors found");
    };
  };
};

/* Extract source text for a given ID from the source file */
let extract_source_text =
    (~source: string, ~measured: Haz3lcore.Measured.t, id: Util.Id.t)
    : option(string) => {
  switch (Haz3lcore.Measured.find_opt_by_id(id, measured)) {
  | Some({ origin, last }) =>
    let lines = Diagnostic.lines_of_string(source);
    if (origin.row >= 0 && origin.row < Array.length(lines)) {
      if (origin.row == last.row) {
        /* Single line - extract substring */
        Some(
          Diagnostic.slice_columns(lines[origin.row], origin.col, last.col),
        );
      } else {
        /* Multi-line - extract from origin to end of first line */
        Some(
          Diagnostic.suffix_from_column(lines[origin.row], origin.col)
          ++ "...",
        );
      };
    } else {
      None;
    };
  | None => None
  };
};

/* One line of the test listing. */
let format_test_line =
    (
      ~source: string,
      ~measured: Haz3lcore.Measured.t,
      ~status: string,
      ~hint: option(string)=?,
      id: Util.Id.t,
    )
    : string => {
  /* Get line number */
  let location =
    switch (Haz3lcore.Measured.find_opt_by_id(id, measured)) {
    | Some({ origin, _ }) => "line " ++ string_of_int(origin.row + 1)
    | None => "unknown location"
    };

  /* Format hint if present */
  let hint_str =
    switch (hint) {
    | Some(h) => ", \"" ++ h ++ "\""
    | None => ""
    };

  /* Get source text */
  let source_text =
    extract_source_text(~source, ~measured, id)
    |> Option.value(~default="<source unavailable>");

  status ++ " [" ++ location ++ hint_str ++ "]: " ++ source_text;
};

/* Format a single test result for display */
let format_test_result =
    (
      ~source: string,
      ~measured: Haz3lcore.Measured.t,
      ~verbose: bool,
      id: Util.Id.t,
      reports: list(Language.TestMap.instance_report),
    )
    : option(string) => {
  open Language;
  let status = TestMap.joint_status(reports);
  let hint =
    switch (reports) {
    | [{ hint, _ }, ..._] => hint
    | [] => None
    };

  /* Skip passing tests unless verbose */
  if (!verbose && status == TestStatus.Pass) {
    None;
  } else {
    let status_str =
      switch (status) {
      | Pass => "PASS"
      | Fail => "FAIL"
      | Indet => "INDET"
      };
    Some(
      format_test_line(~source, ~measured, ~status=status_str, ~hint?, id),
    );
  };
};

/* The tests written in a program, in no particular order. */
let rec written_tests = (term: Language.Exp.t): list(Util.Id.t) => {
  open Language;
  let ids = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          /* A filter's pattern is matched against the running program, not
             run, so a `test` in it is not a test of the program. */
          | Filter(_, body) =>
            ids := written_tests(body) @ ids^;
            e;
          | Test(_)
          | HintedTest(_) =>
            ids := [Exp.rep_id(e), ...ids^];
            continue(e);
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Deferral(_)
          | Undefined
          | Atom(_)
          | DrvQuote(_)
          | ListLit(_)
          | Constructor(_)
          | Fun(_)
          | TypFun(_)
          | Tuple(_)
          | LabelLit(_)
          | Dot(_)
          | LivelitName(_)
          | Var(_)
          | Let(_)
          | Theorem(_)
          | ProofObject(_)
          | Forall(_)
          | FixF(_)
          | TyAlias(_)
          | Use(_)
          | Ap(_)
          | TypAp(_)
          | DeferredAp(_)
          | If(_)
          | Seq(_)
          | Closure(_)
          | Parens(_)
          | Projector(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | TupleExtension(_)
          | Asc(_)
          | Module(_)
          | ModuleExp(_) => continue(e)
          },
      term,
    );
  ids^;
};

let and_more = (~one: string, ~many: string, rest: list('a)): string =>
  switch (List.length(rest)) {
  | 0 => ""
  | 1 => " (and 1 more " ++ one ++ ")"
  | n => " (and " ++ string_of_int(n) ++ " more " ++ many ++ ")"
  };

/* Run tests in a Hazel program and report results. It succeeds only if the
   program has no errors, has a test, and every test ran and passed. */
let test_hazel = (verbose: bool, path: string): unit => {
  open Language;
  let { source, term, elaborated, info_map, measured, errors } =
    check_program(path);
  let place = (origin: option(Util.Point.t)) =>
    switch (origin) {
    | Some(point) => Diagnostic.location(~path, point)
    | None => path
    };

  /* As a compiler does, run nothing of a program with errors: what it would
     report is not about the program as written. */
  switch (errors) {
  | [first, ...rest] =>
    fail(
      place(first.origin)
      ++ ": error: "
      ++ first.message
      ++ and_more(~one="error", ~many="errors", rest),
    )
  | [] => ()
  };

  let origin_of = id =>
    Haz3lcore.ErrorSites.located(~info_map, ~measured, id)
    |> Option.bind(~f=id => Haz3lcore.Measured.find_by_id(id, measured))
    |> Option.map(~f=(m: Haz3lcore.Measured.measurement) => m.origin);

  let results = Run.test_results(elaborated);
  let written =
    List.stable_sort(written_tests(term), ~compare=(a, b) =>
      compare(origin_of(a), origin_of(b))
    );
  let reports_of = id => TestMap.lookup(id, results.test_map);
  let never_ran =
    List.filter(~f=id => Option.is_none(reports_of(id)), written);

  /* Print summary */
  print_endline(
    "Test Results: "
    ++ (
      switch (never_ran) {
      | [] => TestResults.test_summary_str(results)
      | _ =>
        "Tests that never ran: "
        ++ string_of_int(List.length(never_ran))
        ++ " of "
        ++ string_of_int(List.length(written))
      }
    ),
  );
  print_endline("");

  /* Print test results */
  List.filter_map(
    ~f=
      ((id, reports)) =>
        format_test_result(~source, ~measured, ~verbose, id, reports),
    results.test_map,
  )
  @ List.map(
      ~f=format_test_line(~source, ~measured, ~status="NOT RUN"),
      never_ran,
    )
  |> List.iter(~f=line => print_endline(line));

  /* The tests written, and any that ran without being written here. */
  let tests =
    written
    @ List.filter(
        ~f=id => !List.mem(written, id, ~equal=Util.Id.equal),
        List.map(~f=fst, results.test_map),
      );
  let not_passed =
    List.filter_map(tests, ~f=id =>
      switch (Option.map(~f=TestMap.joint_status, reports_of(id))) {
      | None => Some((id, "test never ran"))
      | Some(Fail) => Some((id, "test failed"))
      | Some(Indet) => Some((id, "test is indeterminate"))
      | Some(Pass) => None
      }
    );
  switch (tests, not_passed) {
  | ([], _) => fail(path ++ ": no tests")
  | (_, []) => ()
  | (_, [(id, why), ...rest]) =>
    fail(
      place(origin_of(id))
      ++ ": "
      ++ why
      ++ and_more(~one="test did not pass", ~many="tests did not pass", rest),
    )
  };
};

/* Run program with probes and display results inline */
let probe_hazel = (auto: bool, many: bool, path: string): unit => {
  let program = read_input(path);
  switch (parse_to_zipper(program)) {
  | None => prerr_endline("Failed to parse program")
  | Some(zipper) =>
    /* Get the segment */
    let segment =
      Haz3lcore.Zipper.unselect_and_zip(~erase_buffer=true, zipper);

    /* Get term for evaluation */
    let make_term_result =
      Haz3lcore.MakeTerm.from_zip_for_sem(zipper, ~root=Exp);
    let term = make_term_result.term;
    open Language;

    /* Probe ids up front — statics needs them too, since instrumentation
       (e.g. the livelit view fold-in) happens during elaboration */
    let base_probe_ids = Haz3lcore.CachedStatics.probe_ids_of_zipper(zipper);

    /* Run statics to get info_map and the (instrumented) elaboration */
    let (info_map, elaborated) =
      Statics.mk(
        ~probe_ids=base_probe_ids,
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        term,
      );

    /* If --auto, compute auto-probe IDs */
    let auto_ids =
      if (auto) {
        /* Build syntax cache for MultiProbe */
        let syntax =
          Haz3lcore.CachedSyntax.mk(
            ~show_implicit_quantifiers=false,
            zipper,
            ~info_map,
            ~dyn_map=Id.Map.empty,
          );
        let root_id =
          Haz3lcore.Segment.root_id(
            Haz3lcore.Segment.skel(segment),
            segment,
          );

        switch (
          Haz3lcore.MultiProbe.ids_to_multiprobe(
            root_id,
            syntax.term_data,
            syntax.terms,
            syntax.measured,
            info_map,
          )
        ) {
        | Some(ids) =>
          List.fold_left(
            ~f=
              (acc, id_opt) =>
                switch (id_opt) {
                | Some(id) => Id.Map.set(acc, ~key=id, ~data=())
                | None => acc
                },
            ~init=Id.Map.empty,
            ids,
          )
        | None => Id.Map.empty
        };
      } else {
        Id.Map.empty;
      };

    /* Combine base (manual + projector) and auto probes */
    let probe_ids =
      Id.Map.merge_skewed(
        base_probe_ids, auto_ids, ~combine=(~key as _, _, _) =>
        ()
      );

    /* Build probe_map - tells evaluator which expressions to record */
    let sample_map =
      Haz3lcore.CachedStatics.compute_targets(
        ~settings=CoreSettings.on,
        ~term,
        ~info_map,
        ~probe_ids,
      );

    /* Evaluate the elaboration from the same statics run (it may carry
       probe instrumentation) to collect probe samples */
    let sample_map = {
      let (_, state) =
        Evaluator.evaluate(
          ~eval_info=EvalInfo.of_targets(sample_map),
          ~env=Builtins.env_init,
          elaborated,
        );
      EvaluatorState.get_probes(state);
    };

    /* Format output with probe values */
    let window: Sample.Window.mode =
      many ? Sample.Window.Many : Sample.Window.Single;

    /* For auto-probe, we need to pass the auto IDs as refractors for rendering */
    let refractors =
      if (auto) {
        /* Build a refractor list that includes auto IDs */
        let auto_entries =
          Id.Map.fold(auto_ids, ~init=[], ~f=(~key as id, ~data as (), acc) =>
            [(id, Haz3lcore.Refractors.mk_entry(Probe)), ...acc]
          );
        zipper.refractors.manuals @ auto_entries;
      } else {
        zipper.refractors.manuals;
      };

    let output =
      Haz3lcore.ProbeText.of_segment(
        ~window,
        ~probe_map=Sample.Map.finalize(sample_map),
        ~refractors,
        segment,
      );
    print_endline(output);
  };
};

/* Benchmark evaluation performance: parse+statics once, evaluate N times.
 * "Plain" is the non-incremental path (prev/eval_info empty, as used by the
 * CLI `run` and MVU apps); "Incr" is a cache-seeding incremental run
 * (eval_info populated, prev empty, as used by the web editor's first run). */
let bench_eval = (iterations: int, paths: list(string)): unit => {
  let now = () =>
    Js_of_ocaml.Js.Unsafe.global##.performance##now()##valueOf
    |> Js_of_ocaml.Js.float_of_number;
  printf("%-40s %8s %12s %12s\n", "File", "Iters", "Plain(ms)", "Incr(ms)");
  printf("%s\n", String.make(76, '-'));
  List.iter(
    ~f=
      path => {
        let program = read_input(path);
        let parsed = parse_program(program);
        let (elab, eval_info) = Run.elab_and_eval_info(parsed);
        ignore(Run.evaluate_elab(elab));
        let t0 = now();
        for (_ in 1 to iterations) {
          ignore(Run.evaluate_elab(elab));
        };
        let t1 = now();
        let plain = (t1 -. t0) /. float_of_int(iterations);
        ignore(Run.evaluate_elab_incr(~eval_info, elab));
        let t2 = now();
        for (_ in 1 to iterations) {
          ignore(Run.evaluate_elab_incr(~eval_info, elab));
        };
        let t3 = now();
        let incr = (t3 -. t2) /. float_of_int(iterations);
        printf("%-40s %8d %12.1f %12.1f\n", path, iterations, plain, incr);
      },
    paths,
  );
};

/* The exit statuses a command's help lists. `failure` says when it exits with
   `failed`, for the commands that can. */
let exits = (~failure: option(string)=?, ()): list(Cmd.Exit.info) =>
  [Cmd.Exit.info(Cmd.Exit.ok, ~doc="on success.")]
  @ (
    failure
    |> Option.map(~f=doc => Cmd.Exit.info(failed, ~doc))
    |> Option.to_list
  )
  @ [
    Cmd.Exit.info(Cmd.Exit.cli_error, ~doc="on a misused command line."),
    Cmd.Exit.info(Cmd.Exit.internal_error, ~doc="on an uncaught exception."),
  ];

/* Common arg: path or "-" for stdin */
let input_arg = {
  let doc = "Path to Hazel source file, or '-' to read from stdin.";
  Arg.(
    required & pos(0, some(string), None) & info([], ~docv="INPUT", ~doc)
  );
};

let run_cmd = {
  let doc = "Run a Hazel program.";
  let info = Cmd.info("run", ~doc, ~exits=exits());
  Cmd.v(info, Term.(const(run_hazel) $ input_arg));
};

let implicit_hole_arg = {
  let doc =
    "Character used to render implicit operand holes (convex Grout) in "
    ++ "output. Default is `¿` (U+00BF), a single non-identifier, "
    ++ "non-operator token that round-trips through `format` and is "
    ++ "recognised by `slide-encode` so Grout positions are recovered on "
    ++ "re-parse. Operator holes (concave Grout, between two operands) "
    ++ "always print as `⧖` (U+29D6).";
  Arg.(
    value
    & opt(string, Haz3lcore.MarkerParse.default_implicit_hole)
    & info(["implicit-hole"], ~docv="CHAR", ~doc)
  );
};

let format_cmd = {
  let doc = {|
    Pretty-prints Hazel code, inserting line breaks to fit within a target
    width. Preserves comments but replaces original whitespace with
    structured formatting.
  |};
  let width_arg = {
    let doc = "Target line width in columns (default: 80).";
    Arg.(value & opt(int, 80) & info(["w", "width"], ~doc));
  };
  let info = Cmd.info("format", ~doc, ~exits=exits());
  Cmd.v(
    info,
    Term.(const(format_hazel) $ implicit_hole_arg $ width_arg $ input_arg),
  );
};

let analyze_cmd = {
  let doc = "Perform static analysis on Hazel code.";
  let warnings_arg = {
    let doc = "Also report warnings (e.g. unused variables).";
    Arg.(value & flag & info(["W", "warnings"], ~doc));
  };
  let info =
    Cmd.info(
      "analyze",
      ~doc,
      ~exits=
        exits(
          ~failure=
            "if the program has a syntax or type error, or is unreadable.",
          (),
        ),
    );
  Cmd.v(info, Term.(const(analyze_hazel) $ warnings_arg $ input_arg));
};

let probe_cmd = {
  let doc = "Run a Hazel program and display probe values inline.";
  let auto_arg = {
    let doc = "Auto-probe all expressions (one per line).";
    Arg.(value & flag & info(["auto", "a"], ~doc));
  };
  let many_arg = {
    let doc = "Show multiple sample values per probe (many mode).";
    Arg.(value & flag & info(["many", "m"], ~doc));
  };
  let info = Cmd.info("probe", ~doc, ~exits=exits());
  Cmd.v(info, Term.(const(probe_hazel) $ auto_arg $ many_arg $ input_arg));
};

let test_cmd = {
  let doc = "Run tests in a Hazel program and report results.";
  let verbose_arg = {
    let doc = "Show all tests, not just failures.";
    Arg.(value & flag & info(["verbose", "v"], ~doc));
  };
  let failure =
    "if the program is unreadable, has a syntax or type error, has no tests, "
    ++ "or has a test that failed, is indeterminate or never ran. One line "
    ++ "on standard error says which.";
  let info = Cmd.info("test", ~doc, ~exits=exits(~failure, ()));
  Cmd.v(info, Term.(const(test_hazel) $ verbose_arg $ input_arg));
};

let tutorial_verify_cmd = {
  let doc = "Round-trip-check every Tutorial-mode slide: assert to_text is a fixed point of (of_text >> to_text) for each slide's impl and tests.";
  let verbose_arg = {
    let doc = "Print the before/after text for any mismatching slide.";
    Arg.(value & flag & info(["verbose", "v"], ~doc));
  };
  let info = Cmd.info("tutorial-verify", ~doc, ~exits=exits());
  Cmd.v(info, Term.(const(TutorialDecode.verify) $ verbose_arg));
};

let tutorial_decode_cmd = {
  let doc = "Decode Tutorial-mode slides to text. With no arg, writes all lessons to hazel-programs/tutorial-imported/. With a title substring, prints matching slides to stdout.";
  let filter_arg =
    Arg.(value & pos(0, some(string), None) & info([], ~docv="SUBSTR"));
  let info = Cmd.info("tutorial-decode", ~doc, ~exits=exits());
  Cmd.v(info, Term.(const(TutorialDecode.decode) $ filter_arg));
};

let output_arg = {
  let doc = "Path to write output to. If omitted, output is written to stdout.";
  Arg.(value & opt(some(string), None) & info(["output", "o"], ~doc));
};

let submission_arg = {
  let doc = "Path to a submission JSON file (exported from Hazel).";
  Arg.(
    required
    & pos(0, some(string), None)
    & info([], ~docv="SUBMISSION", ~doc)
  );
};

let grade_json_cmd = {
  let doc =
    "Grade a submission and emit the raw grading output as JSON. "
    ++ "The submission file is the JSON export produced by Hazel's export "
    ++ "feature (matching the schema of the in-app exercise store).";
  let info = Cmd.info("grade-json", ~doc, ~exits=exits());
  Cmd.v(info, Term.(const(Grade.grade_json) $ submission_arg $ output_arg));
};

let grade_report_cmd = {
  let doc =
    "Grade a submission and emit a human-readable text report. "
    ++ "For each exercise, prints the title, score, and summary. "
    ++ "Ends with a total across all exercises.";
  let info = Cmd.info("grade-report", ~doc, ~exits=exits());
  Cmd.v(
    info,
    Term.(const(Grade.grade_report) $ submission_arg $ output_arg),
  );
};

let bench_eval_cmd = {
  let doc = "Benchmark evaluation performance on one or more .hz files.";
  let iterations_arg = {
    let doc = "Number of iterations per file (default: 10).";
    Arg.(value & opt(int, 10) & info(["n", "iterations"], ~doc));
  };
  let files_arg = {
    let doc = "Hazel source files to benchmark.";
    Arg.(non_empty & pos_all(string, []) & info([], ~docv="FILES", ~doc));
  };
  let info = Cmd.info("bench-eval", ~doc, ~exits=exits());
  Cmd.v(info, Term.(const(bench_eval) $ iterations_arg $ files_arg));
};

/* Default to help if no subcommand is given */
let default_cmd = {
  let doc = "CLI tool for running and analyzing Hazel programs.";
  let failure = "if a command finds that the program fails: see its help.";
  let info = Cmd.info("hazel", ~doc, ~exits=exits(~failure, ()));
  Cmd.group(
    info,
    [
      run_cmd,
      format_cmd,
      analyze_cmd,
      probe_cmd,
      test_cmd,
      tutorial_verify_cmd,
      tutorial_decode_cmd,
      grade_json_cmd,
      grade_report_cmd,
      bench_eval_cmd,
    ],
  );
};

let () = exit(Cmd.eval(default_cmd));
