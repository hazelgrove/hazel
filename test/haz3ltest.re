open Junit_alcotest;

Stdlib.Printexc.register_printer(exn => {
  switch (exn) {
  | Language.EvaluatorError.Exception(msg) =>
    Some(Language.EvaluatorError.show(msg))
  /* Every other exception keeps the printer it has. */
  | _ => None
  }
});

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

let suites =
  keep_shard(
    [
      Test_LazyHydration.tests,
      Test_ExportAll.tests,
      Test_DerivationSelection.tests,
      Test_Undo.tests,
      Test_ResetExercise.tests,
      Test_FastParseCorpus.tests,
      Test_FastParse.tests,
      Test_MultilineComments.tests,
      Test_StringEnterProjector.tests,
      Test_MenhirFuzz.tests,
      Test_MenhirCorpus.tests,
      Test_ListUtil.tests,
      Test_Id.tests,
      Test_OptUtil.tests,
      Test_TmpBig.tests,
      Test_MapUtil.tests,
      Test_Atom.tests,
      Test_Operators.tests,
      Test_BuiltinsADT.tests,
      Test_Builtins_String.tests,
      Test_Builtins_Float.tests,
      Test_CsvUtil.tests,
      Test_Grammar.tests,
      Test_FormId.tests,
      Test_Abbreviate.tests,
      Test_LabeledTuple.tests,
      Test_MakeTerm.tests,
      Test_ParserPieces.tests,
      Test_LongSegments.tests,
      Test_Memo.tests,
      Test_Menhir.tests,
      Test_ProjectorEdits.tests,
      Test_Menhir.concave_marker_group,
      Test_Menhir.shrink_and_convert_group,
      Test_StringUtil.tests,
      Test_SuiteShard.tests,
      Test_TaskReferenceSplit.tests,
      Test_TutorialReferencePanel.tests,
      Test_HazelJson_JsonADT.tests,
      Test_PatternMatch.tests,
      Test_Equality.tests,
      Test_Printed.tests,
      Test_Substitution.tests,
      Test_TypHash.tests,
      Test_CodeScroll.tests,
    ]
    @ Test_Unicode.tests
    @ Test_WorkerServer.tests
    @ [Test_AgentPersist.tests, Test_AgentHardening.tests]
    @ Test_AgentTools.tests
    @ Test_AgentMultiTool.tests
    @ Test_AgentControlFlow.tests
    @ [Test_AgentUX.tests]
    @ Test_ExpToSegment.all
    @ Test_Typ.tests
    @ Test_Statics.tests
    @ [Test_CtxIndex.tests]
    @ Test_Elaboration.tests
    @ Test_Evaluator.tests
    @ Test_Editing.tests
    @ Test_TypToSegment.tests
    @ Test_Reassociate.tests
    @ Test_MultiProbe.tests
    @ [Test_SampleSelection.tests]
    @ Test_Indentation.tests
    @ Test_DynamicTypInfer.tests
    @ Test_CanonicalCompletion.tests
    @ Test_CompletionScoreboard.tests
    @ Test_CompletionVisualization.tests
    @ Test_QuiverDisplay.tests
    @ Test_TabDispatch.tests
    @ Test_ImpliedHole.tests
    @ Test_CaretPreserving.tests
    @ [Test_Coverage.tests, Test_CoverageLaws.tests, Test_Unboxing.tests]
    @ [Test_ExhaustiveEditorCore.tests]
    @ [Test_ExhaustiveLanguage.tests]
    @ Test_ProblemCollection.tests
    @ [Test_TermData.tests]
    @ [Test_CtorShadowing.tests]
    @ [Test_LivelitProj.tests]
    @ Test_Introduce.tests
    @ Test_ReparseDocSlides.tests
    @ Test_TextRoundtrip.tests
    @ Test_RoundtripFuzz.tests
    @ Test_LocalReformat.tests
    @ Test_MatchExp.tests
    @ [Test_ProofHacks.tests]
    @ Test_RefractorSerialization.tests
    @ [
      Test_TableCore.tests,
      Test_ProbeUiHelpers.tests,
      Test_StepperPasses.tests,
      Test_TableTransforms.tests,
      Test_RichProbeRegistry.tests,
      Test_ProbeDrawer.tests,
      Test_FloatingMenus.tests,
    ]
    @ Test_PrettyPrint.tests
    @ Test_TyDi.tests
    @ [Test_Move.tests]
    @ [Test_UnusedWarnings.tests]
    @ Test_Indication.tests
    @ Test_Autoprobe.tests
    @ [
      Test_VarHighlight.tests,
      Test_Highlight.tests,
      Test_Evaluator_ProbeNav.tests,
      Test_StepProvenance.tests,
      Test_ObsTraceShadow.tests,
      Test_ObsBench.tests,
      Test_Ascriptions.tests,
    ]
    @ [Test_GradingReport.tests]
    @ Test_SlidePath.tests
    @ Test_HazelDB.tests
    @ [Test_WorkerClient.tests]
    @ Test_Tutorial.tests
    @ Test_TutorialText.tests
    @ [Test_TutorialProbeSettings.tests]
    @ [Test_Derivation.tests]
    @ Test_DerivationCase.tests
    @ [Test_DerivationExercise.tests]
    @ [Test_ShardCrashRepro.tests]
    @ Test_PromptFactory.tests
    @ Test_ErrorPrint.tests
    @ [Test_CursorInspector.tests, Test_IncrEvalOverlay.tests]
    @ [Test_EvalResult.tests]
    @ Test_ShortcutConfiguration.tests
    @ Test_ColorConfiguration.tests
    @ Test_ConfigurationMode.tests
    @ Test_BrowserCheck.tests
    @ [Test_SettingsPanel.tests, Test_SidebarDefaults.tests]
    @ Test_ShortcutAction.tests
    @ Test_Color.tests
    @ [
      Test_CodeColors.tests,
      Test_ExplainThis.tests,
      Test_RefractorShift.tests,
    ],
  )
  |> List.map(~f=((title, cases)) =>
       (title, List.map(cases, ~f=note_run(title)))
     );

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
