open Junit_alcotest;

Stdlib.Printexc.register_printer(exn => {
  switch (exn) {
  | Language.EvaluatorError.Exception(msg) =>
    Some(Language.EvaluatorError.show(msg))
  | _ => None
  }
});

/* run_and_report always runs Alcotest with and_exit=false so it can produce a
   report, and hands the exit back as a function. ~and_exit=true makes that
   function exit with the test status rather than raise Test_error. */
let (suite, exit_with_test_status) =
  run_and_report(
    ~and_exit=true,
    ~argv=Stdlib.Sys.argv,
    "HazelTests",
    [
      Test_LazyHydration.tests,
      Test_Undo.tests,
      Test_FastParseCorpus.tests,
      Test_SlideReconcile.tests,
      Test_FastParse.tests,
      Test_MultilineComments.tests,
      Test_StringEnterProjector.tests,
      Test_MenhirFuzz.tests,
      Test_MenhirCorpus.tests,
      Test_ListUtil.tests,
      Test_Id.tests,
      Test_OptUtil.tests,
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
      Test_Memo.tests,
      Test_Menhir.tests,
      Test_Menhir.concave_marker_group,
      Test_Menhir.shrink_and_convert_group,
      Test_StringUtil.tests,
      Test_TaskReferenceSplit.tests,
      Test_TutorialReferencePanel.tests,
      Test_HazelJson_JsonADT.tests,
      Test_PatternMatch.tests,
      Test_Equality.tests,
      Test_Substitution.tests,
      Test_TypHash.tests,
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
    @ [Test_Coverage.tests, Test_Unboxing.tests]
    @ Test_ProblemCollection.tests
    @ [Test_TermData.tests]
    @ [Test_CtorShadowing.tests]
    @ [Test_LivelitProj.tests]
    @ Test_Introduce.tests
    @ Test_ReparseDocSlides.tests
    @ Test_TextRoundtrip.tests
    @ [Test_LoadPath.tests]
    @ [Test_ParseSegmented.tests]
    @ Test_RoundtripFuzz.tests
    @ Test_LocalReformat.tests
    @ Test_MatchExp.tests
    @ [Test_ProofHacks.tests]
    @ Test_RefractorSerialization.tests
    @ [
      Test_MVU.tests,
      Test_TableCore.tests,
      Test_StepperPasses.tests,
      Test_TableTransforms.tests,
      Test_RichProbeRegistry.tests,
    ]
    @ Test_UserLivelits.tests
    @ [Test_LivelitMembers.tests]
    @ [Test_CtxIndex.tests]
    @ [Test_ExpansionErrors.tests]
    @ [Test_TreeCare.tests]
    @ [Test_Either.tests]
    @ [Test_Parameters.tests]
    @ [Test_ResultView.tests]
    @ [Test_QuoteCoverage.tests]
    @ [Test_Unproject.tests]
    @ [Test_PaneLayout.tests]
    @ [Test_ElabSize.tests]
    @ [Test_StaticsDepth.tests]
    @ [Test_StaticsPasses.tests]
    @ [Test_TypHash.tests]
    @ [Test_ValueHash.tests]
    @ [Test_IdentityMemo.tests]
    @ [Test_ShareCodec.tests]
    @ [Test_CopyDescendants.tests]
    @ [
      Test_ContextInspector.tests,
      Test_FreeTypeHint.tests,
      Test_MemberLivelitReprint.tests,
    ]
    @ [Test_CallMemo.tests]
    @ [Test_IncrSlides.tests]
    @ [Test_IncompleteTiles.tests]
    @ [Test_OpenValues.tests]
    @ [Test_Quote.tests]
    @ [Test_Quote.macro_tests]
    @ [Test_Quote.unquote_tests]
    @ [Test_Quote.abs_tests]
    @ Test_PrettyPrint.tests
    @ Test_TyDi.tests
    @ [Test_Move.tests]
    @ [Test_UnusedWarnings.tests]
    @ Test_Indication.tests
    @ Test_Autoprobe.tests
    @ [
      Test_VarHighlight.tests,
      Test_Evaluator_ProbeNav.tests,
      Test_StepProvenance.tests,
      Test_ObsTraceShadow.tests,
      Test_ObsBench.tests,
      Test_Ascriptions.tests,
      Test_PerfBudgets.tests,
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
    @ [Test_CursorInspector.tests]
    @ Test_ShortcutConfiguration.tests
    @ Test_ColorConfiguration.tests
    @ Test_ConfigurationMode.tests
    @ [Test_ApplyWorkerMessages.tests]
    @ Test_BrowserCheck.tests
    @ [Test_SettingsPanel.tests]
    @ Test_ShortcutAction.tests
    @ Test_Color.tests
    @ [Test_ExplainThis.tests, Test_RefractorShift.tests]
    @ [Test_SubEditor.tests],
  );
Junit.to_file(Junit.make([suite]), "junit_tests.xml");
Bisect.Runtime.write_coverage_data();

/* Must be last, and is the only thing that turns a failing test into a non-zero
   exit status. */
exit_with_test_status();
