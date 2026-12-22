let tests =
  [
    Test_Statics_Functions.tests,
    Test_Statics_FunctionSugar.tests,
    Test_Statics_Tuples.tests,
    Test_Statics_Lists.tests,
    Test_Statics_Let.tests,
    Test_Statics_Polymorphism.tests,
    Test_Statics_Sums.tests,
    Test_Statics_ParameterizedTypes.tests,
    Test_Statics_TypeFunctions.tests,
    Test_Statics_DeferredTypAp.tests,
    Test_Statics_Void.tests,
    Test_Statics_MultiHole.tests,
    Test_Statics_Types.tests,
    Test_Statics_Modules.tests,
    Test_Statics_TypeBinders.tests,
    Test_Ctx.tests,
    Test_Info.tests,
    Test_Mark.tests,
    Test_Statics_MemoKey.tests,
  ]
  @ Test_Statics_BuiltinsTupleOperations.tests
  @ [
    Test_Statics_Fixpoint.tests,
    Test_Statics_Properties.tests,
    Test_Statics_AlphaRenaming.tests,
    Test_Statics_TypeLoops.tests,
    Test_Statics_EmbeddedTypes.tests,
    Test_Statics_FamilyMeet.tests,
    Test_Statics_AliasConstructors.tests,
    Test_Statics_Parens.tests,
    Test_Statics_Settling.tests,
  ];
