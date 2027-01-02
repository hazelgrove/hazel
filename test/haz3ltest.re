Stdlib.Printexc.register_printer(exn => {
  switch (exn) {
  | Language.EvaluatorError.Exception(msg) =>
    Some(Language.EvaluatorError.show(msg))
  /* Every other exception keeps the printer it has. */
  | _ => None
  }
});

let suites =
  SuiteRunner.prepare(
    [
      Test_LazyHydration.tests,
      Test_ExportAll.tests,
      Test_DerivationSelection.tests,
      Test_Undo.tests,
      Test_UndoDuringRun.tests,
      Test_LateResults.tests,
      Test_UndoLaw.tests,
      Test_ItemCompletionLaw.tests,
      Test_TypesByDefinition.tests,
      Test_DrawingLaw.tests,
      Test_DefinitionEdits.tests,
      Test_ItemDrawing.tests,
      Test_MemberCompletion.tests,
      Test_MemberLines.tests,
      Test_ProjectorView.tests,
      Test_IncrementalLaw.tests,
      Test_CompletionItems.tests,
      Test_CompletionBoundaries.tests,
      Test_EditSequence.tests,
      Test_HistoryLaw.tests,
      Test_TextField.tests,
      Test_CompletionLaw.tests,
      Test_LivePage.tests,
      Test_SaveLeft.tests,
      Test_ResetExercise.tests,
      Test_FastParseCorpus.tests,
      Test_SlideErrors.tests,
      Test_FastParse.tests,
      Test_SignatureTyping.tests,
      Test_MultilineComments.tests,
      Test_CommentAgreement.tests,
      Test_CommentEdits.tests,
      Test_StringEnterProjector.tests,
      Test_MenhirFuzz.tests,
      Test_MenhirCorpus.tests,
      Test_ListUtil.tests,
      Test_JoinList.tests,
      Test_Id.tests,
      Test_OptUtil.tests,
      Test_MapUtil.tests,
      Test_Atom.tests,
      Test_TupleEntry.tests,
      Test_Token.tests,
      Test_Exp.tests,
      Test_Operators.tests,
      Test_BuiltinsADT.tests,
      Test_Builtins_String.tests,
      Test_Builtins_Float.tests,
      Test_Builtins_Numbers.tests,
      Test_CsvUtil.tests,
      Test_Grammar.tests,
      Test_MapTerm.tests,
      Test_FormId.tests,
      Test_Form.tests,
      Test_MakeTerm.invalid_text_tests,
      Test_Abbreviate.tests,
      Test_AbbreviateCuts.tests,
      Test_LabeledTuple.tests,
      Test_MakeTerm.tests,
      Test_MakeTermForms.tests,
      Test_CardSyntax.tests,
      Test_SyntaxTest.tests,
      Test_ProbeProj.tests,
      Test_ParserPieces.tests,
      Test_ParserAgreement.tests,
      Test_OutlinePaths.tests,
      Test_EntryPath.tests,
      Test_Program.tests,
      Test_CellStack.tests,
      Test_Zoom.tests,
      Test_Memo.tests,
      Test_ResultLine.tests,
      Test_TailProbe.tests,
      Test_ProbeSteps.tests,
      Test_ProofDrawers.tests,
      Test_LiveDrawers.tests,
      Test_ExerciseDrawers.tests,
      Test_ProjectorEdits.tests,
      Test_ProjectorLaws.tests,
      Test_Menhir.concave_marker_group,
      Test_Menhir.shrink_and_convert_group,
      Test_StringUtil.tests,
      Test_SuiteShard.tests,
      Test_SuiteRunner.tests,
      Test_TaskReferenceSplit.tests,
      Test_TutorialReferencePanel.tests,
      Test_HazelJson_JsonADT.tests,
      Test_PatternMatch.tests,
      Test_Equality.tests,
      Test_Printed.tests,
      Test_DynamicType.tests,
      Test_Calc.tests,
      Test_Programs.tests,
      Test_Substitution.tests,
      Test_Environment.tests,
      Test_MapPieceIdentity.tests,
      Test_TypHash.tests,
      Test_TypWalk.tests,
      Test_DeepTypes.tests,
      Test_Part.tests,
      Test_NestedTypes.tests,
      Test_CodeScroll.tests,
      Test_CaretReveal.tests,
      Test_AfterLayout.tests,
      Test_Pointer.tests,
    ]
    @ Test_Menhir.tests
    @ Test_Unicode.tests
    @ Test_WorkerServer.tests
    @ [Test_AgentPersist.tests, Test_AgentHardening.tests]
    @ Test_AgentTools.tests
    @ [Test_AgentContract.tests]
    @ Test_AgentMultiTool.tests
    @ Test_AgentControlFlow.tests
    @ [Test_AgentUX.tests]
    @ Test_ExpToSegment.all
    @ [Test_ModulePrinting.tests]
    @ [Test_Parentheses.tests]
    @ [Test_TyVar.tests]
    @ [Test_PrintReadsBack.tests]
    @ Test_ReadBack.tests
    @ Test_ShownReadsBack.tests
    @ [Test_ModuleDisplay.tests]
    @ Test_Typ.tests
    @ Test_TypForms.tests
    @ Test_Mod.tests
    @ Test_Sig.tests
    @ Test_Statics.tests
    @ [Test_CtxIndex.tests]
    @ Test_Elaboration.tests
    @ Test_Evaluator.tests
    @ Test_Editing.tests
    @ Test_TypToSegment.tests
    @ [Test_TypeProj.tests]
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
    @ [Test_ArrowEscape.tests]
    @ [Test_SelectionEdits.tests]
    @ [Test_SelectionFocus.tests]
    @ Test_ImpliedHole.tests
    @ Test_CaretPreserving.tests
    @ Test_FormatReading.tests
    @ [Test_Coverage.tests, Test_CoverageLaws.tests, Test_Unboxing.tests]
    @ [Test_ExhaustiveEditorCore.tests]
    @ [Test_ExhaustiveLanguage.tests]
    @ Test_ProblemCollection.tests
    @ Test_LabelMarks.tests
    @ [Test_TermData.tests]
    @ [Test_CtorShadowing.tests]
    @ [Test_LivelitProj.tests]
    @ [Test_HazelDOM.tests]
    @ Test_Introduce.tests
    @ Test_ReparseDocSlides.tests
    @ Test_TextRoundtrip.tests
    @ Test_NegativeExponent.tests
    @ Test_RoundtripFuzz.tests
    @ [Test_EditorKeys.tests]
    @ Test_TypingOrder.tests
    @ Test_TypingJudge.tests
    @ Test_LocalReformat.tests
    @ Test_MatchExp.tests
    @ [Test_ProofHacks.tests, Test_ProofCtx.tests, Test_AlgebraCheck.tests]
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
    @ [Test_Move.tests, Test_Move.point_tests, Test_Movement.tests]
    @ [Test_UnusedWarnings.tests]
    @ Test_Indication.tests
    @ [Test_Arms.tests]
    @ Test_DefForm.tests
    @ Test_Autoprobe.tests
    @ [
      Test_VarHighlight.tests,
      Test_Highlight.tests,
      Test_Evaluator_ProbeNav.tests,
      Test_StepProvenance.tests,
      Test_ObsTraceShadow.tests,
      Test_ObsBench.tests,
      Test_Ascriptions.tests,
      Test_LabelSoundness.tests,
      Test_TypeSafety.tests,
      Test_LabeledFamilies.tests,
      Test_LabeledLiteral.tests,
    ]
    @ [Test_GradingReport.tests]
    @ Test_SlidePath.tests
    @ Test_HazelDB.tests
    @ [Test_WorkerClient.tests]
    @ Test_Tutorial.tests
    @ Test_TutorialText.tests
    @ Test_ExerciseText.tests
    @ [Test_TutorialProbeSettings.tests]
    @ [Test_ProbeDrawerMenu.tests]
    @ [Test_Derivation.tests, Test_DerivationRules.tests]
    @ Test_DerivationCase.tests
    @ [Test_DerivationExercise.tests]
    @ [Test_ShardCrashRepro.tests]
    @ Test_PromptFactory.tests
    @ Test_ErrorPrint.tests
    @ [
      Test_CursorInspector.tests,
      Test_ContextInspector.tests,
      Test_InspectorEdits.tests,
      Test_IncrEvalOverlay.tests,
    ]
    @ [
      Test_CheckboxProj.tests,
      Test_EvalResult.tests,
      Test_PendingCode.tests,
    ]
    @ [Test_TypeProjToggle.tests]
    @ Test_ShortcutConfiguration.tests
    @ Test_ColorConfiguration.tests
    @ Test_ConfigurationMode.tests
    @ Test_BrowserCheck.tests
    @ Test_LoadTimeline.tests
    @ [
      Test_Settings.tests,
      Test_SettingsPanel.tests,
      Test_SidebarDefaults.tests,
      Test_LineNumbers.tests,
    ]
    @ Test_ShortcutAction.tests
    @ Test_Color.tests
    @ Test_ColorProj.tests
    @ [
      Test_CodeColors.tests,
      Test_ExplainThis.tests,
      Test_ImplicitQuantificationDisplay.tests,
      Test_ImplicitQuantificationLaws.tests,
      Test_RefractorShift.tests,
      Test_HighlightProjector.tests,
    ],
  );

SuiteRunner.run(suites);
