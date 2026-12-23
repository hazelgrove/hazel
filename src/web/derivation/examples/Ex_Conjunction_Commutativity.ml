let exercise : DerivationExercise.spec =
  DerivationExercise.of_persistent
    {
      id = Haz3lcore.Id.v "1040866d-20f7-42e3-96c4-a9d9a4b239d3";
      title = "conjunction commutativity";
      module_name = "conjunction commutativity";
      prompt = "TODO: prompt";
      max_points = 10;
      prelude =
        {
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             b1120000-0000-4000-894f-7eb1f01610a1)(shape \
             Convex))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
          backup_text = "\194\191\n";
        };
      setup =
        {
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
             9b120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             9d120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 9c120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $ab))(sort Pat)))(Secondary((id \
             9e120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             a1120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             a0120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             a3120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             a2120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             a4120000-0000-4000-894f-7eb1f01610a1)(form(Tok A))(sort(Drv \
             Exp))))(Secondary((id \
             a5120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             a6120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             And))(sort(Drv Exp))))(Secondary((id \
             a8120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id a7120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             B))(sort(Drv Exp)))))))))(Secondary((id \
             aa120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             ad120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             b0120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Grout((id af120000-0000-4000-894f-7eb1f01610a1)(shape \
             Convex))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
          backup_text = "let $ab = of_ctx [A /\\ B] end in \194\191\n";
        };
      rule_set = PropositionalLogic;
      trees =
        [
          Node
            ( Just
                {
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         68120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         $ab))(sort(Drv Exp))))(Secondary((id \
                         69120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6a120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         6c120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6b120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         A))(sort(Drv Exp))))(Secondary((id \
                         6d120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6e120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         70120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6f120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         B))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "$ab |- A /\\ B\n";
                    };
                  rule = Some Assumption;
                },
              [] );
          Node
            ( Just
                {
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         86120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         []))(sort(Drv Exp))))(Secondary((id \
                         87120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         88120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         8a120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         89120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         8b120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         A))(sort(Drv Exp))))(Secondary((id \
                         8c120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         8d120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         8f120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         8e120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         B))(sort(Drv Exp)))))))))(Secondary((id \
                         91120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         92120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Impl))(sort(Drv Exp))))(Secondary((id \
                         94120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         93120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         95120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         B))(sort(Drv Exp))))(Secondary((id \
                         96120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         97120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         99120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         98120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         A))(sort(Drv Exp))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "[] |- (A /\\ B) ==> (B /\\ A)\n";
                    };
                  rule = Some Implies_I;
                },
              [
                Node
                  ( Just
                      {
                        jdmt =
                          {
                            zipper =
                              "((selection((focus Left)(content())(mode \
                               Normal)(anchor_caret Outer)(smart_rounded \
                               false)))(relatives((siblings(()((Tile((id \
                               7b120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               $ab))(sort(Drv Exp))))(Secondary((id \
                               7c120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               7d120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               7f120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               7e120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               B))(sort(Drv Exp))))(Secondary((id \
                               80120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               81120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               And))(sort(Drv Exp))))(Secondary((id \
                               83120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               82120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               A))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "$ab |- B /\\ A\n";
                          };
                        rule = Some And_I;
                      },
                    [
                      Node
                        ( Just
                            {
                              jdmt =
                                {
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     71120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     $ab))(sort(Drv Exp))))(Secondary((id \
                                     72120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     73120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     75120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     74120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     B))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text = "$ab |- B\n";
                                };
                              rule = Some And_E_R;
                            },
                          [ Node (Abbr (Some 0), []) ] );
                      Node
                        ( Just
                            {
                              jdmt =
                                {
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     76120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     $ab))(sort(Drv Exp))))(Secondary((id \
                                     77120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     78120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     7a120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     79120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     A))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text = "$ab |- A\n";
                                };
                              rule = Some And_E_L;
                            },
                          [ Node (Abbr (Some 0), []) ] );
                    ] );
              ] );
        ];
    }
