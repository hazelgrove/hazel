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
          format = 2;
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             1b170000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
             0)(written false))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
          backup_text = "\194\191\n";
        };
      setup =
        {
          format = 2;
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
             f0160000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             f3160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id f2160000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $ab))(sort Pat)))(Secondary((id \
             f6160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             fb160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             fa160000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             ff160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             fe160000-0000-4000-85c8-e572148bb40b)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             02170000-0000-4000-85c8-e572148bb40b)(form(Tok A))(sort(Drv \
             Exp))))(Secondary((id \
             04170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             06170000-0000-4000-85c8-e572148bb40b)(form(Compound \
             And))(sort(Drv Exp))))(Secondary((id \
             09170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 08170000-0000-4000-85c8-e572148bb40b)(form(Tok \
             B))(sort(Drv Exp)))))))))(Secondary((id \
             0e170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             13170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             18170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Grout((id 17170000-0000-4000-85c8-e572148bb40b)(shape \
             Convex)(spaces 0)(written false))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
          backup_text = "let $ab = of_ctx [A /\\ B] end in \194\191\n";
        };
      rule_set = PropositionalLogic;
      trees =
        [
          Node
            ( Just
                {
                  starter = None;
                  jdmt =
                    {
                      format = 2;
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         8c160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         $ab))(sort(Drv Exp))))(Secondary((id \
                         8e160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         90160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         93160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         92160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         A))(sort(Drv Exp))))(Secondary((id \
                         96160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         98160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         9b160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         9a160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         B))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "$ab |- A /\\ B\n";
                    };
                  rule = Some Assumption;
                },
              [] );
          Node
            ( Just
                {
                  starter = None;
                  jdmt =
                    {
                      format = 2;
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         c7160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         []))(sort(Drv Exp))))(Secondary((id \
                         c8160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ca160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         cd160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         cc160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         d0160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         A))(sort(Drv Exp))))(Secondary((id \
                         d2160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d4160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         d7160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d6160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         B))(sort(Drv Exp)))))))))(Secondary((id \
                         dc160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         de160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Impl))(sort(Drv Exp))))(Secondary((id \
                         e1160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e0160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         e4160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         B))(sort(Drv Exp))))(Secondary((id \
                         e6160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e8160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         eb160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ea160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         A))(sort(Drv Exp))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "[] |- (A /\\ B) ==> (B /\\ A)\n";
                    };
                  rule = Some Implies_I;
                },
              [
                Node
                  ( Just
                      {
                        starter = None;
                        jdmt =
                          {
                            format = 2;
                            zipper =
                              "((selection((focus Left)(content())(mode \
                               Normal)(anchor_caret Outer)(smart_rounded \
                               false)))(relatives((siblings(()((Tile((id \
                               b2160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               $ab))(sort(Drv Exp))))(Secondary((id \
                               b4160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b6160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               b9160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b8160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               B))(sort(Drv Exp))))(Secondary((id \
                               bc160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               be160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               And))(sort(Drv Exp))))(Secondary((id \
                               c1160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c0160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               A))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "$ab |- B /\\ A\n";
                          };
                        rule = Some And_I;
                      },
                    [
                      Node
                        ( Just
                            {
                              starter = None;
                              jdmt =
                                {
                                  format = 2;
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     9e160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     $ab))(sort(Drv Exp))))(Secondary((id \
                                     a0160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     a2160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     a5160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     a4160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     B))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text = "$ab |- B\n";
                                };
                              rule = Some And_E_R;
                            },
                          [ Node (Abbr (Some 0), []) ] );
                      Node
                        ( Just
                            {
                              starter = None;
                              jdmt =
                                {
                                  format = 2;
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     a8160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     $ab))(sort(Drv Exp))))(Secondary((id \
                                     aa160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     ac160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     af160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     ae160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     A))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text = "$ab |- A\n";
                                };
                              rule = Some And_E_L;
                            },
                          [ Node (Abbr (Some 0), []) ] );
                    ] );
              ] );
        ];
    }
