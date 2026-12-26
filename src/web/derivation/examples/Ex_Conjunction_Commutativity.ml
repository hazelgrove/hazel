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
             70130000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
             0))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
             -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
          backup_text = "\194\191\n";
        };
      setup =
        {
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
             45130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             48130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 47130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $ab))(sort Pat)))(Secondary((id \
             4b130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             50130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             4f130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             54130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             53130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             57130000-0000-4000-aa42-cff5f74dc95f)(form(Tok A))(sort(Drv \
             Exp))))(Secondary((id \
             59130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             5b130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             And))(sort(Drv Exp))))(Secondary((id \
             5e130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 5d130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             B))(sort(Drv Exp)))))))))(Secondary((id \
             63130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             68130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             6d130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Grout((id 6c130000-0000-4000-aa42-cff5f74dc95f)(shape \
             Convex)(spaces 0))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
             -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         e1120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         $ab))(sort(Drv Exp))))(Secondary((id \
                         e3120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e5120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         e8120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e7120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         A))(sort(Drv Exp))))(Secondary((id \
                         eb120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ed120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         f0120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ef120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         B))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         1c130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         []))(sort(Drv Exp))))(Secondary((id \
                         1d130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1f130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         22130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         21130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         25130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         A))(sort(Drv Exp))))(Secondary((id \
                         27130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         29130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         2c130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2b130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         B))(sort(Drv Exp)))))))))(Secondary((id \
                         31130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         33130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Impl))(sort(Drv Exp))))(Secondary((id \
                         36130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         35130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         39130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         B))(sort(Drv Exp))))(Secondary((id \
                         3b130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3d130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         And))(sort(Drv Exp))))(Secondary((id \
                         40130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3f130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         A))(sort(Drv Exp))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               07130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               $ab))(sort(Drv Exp))))(Secondary((id \
                               09130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               0b130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               0e130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               0d130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               B))(sort(Drv Exp))))(Secondary((id \
                               11130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               13130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               And))(sort(Drv Exp))))(Secondary((id \
                               16130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               15130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               A))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     f3120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     $ab))(sort(Drv Exp))))(Secondary((id \
                                     f5120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     f7120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     fa120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     f9120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     B))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     fd120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     $ab))(sort(Drv Exp))))(Secondary((id \
                                     ff120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     01130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     04130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     03130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     A))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text = "$ab |- A\n";
                                };
                              rule = Some And_E_L;
                            },
                          [ Node (Abbr (Some 0), []) ] );
                    ] );
              ] );
        ];
    }
