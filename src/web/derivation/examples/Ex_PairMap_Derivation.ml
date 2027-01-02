let exercise : DerivationExercise.spec =
  DerivationExercise.of_persistent
    {
      id = Haz3lcore.Id.v "bf42c3bf-f3aa-4e0e-b180-8df80e1aaa8f";
      title = "PairMap Derivation";
      module_name = "Ex_PairMap_Derivation";
      prompt =
        "Provide a derivation using the Bidirectional Type System rules of the \
         following judgement, which synthesizes a type for the pairNegate \
         function shown above as being defined by partially applying pairmap. \
         This derivation shows how type analysis allows us to avoid having to \
         annotate the function argument.";
      max_points = 10;
      prelude =
        {
          format = 2;
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded \
             false)))(relatives((siblings(()((Secondary((id \
             961a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Grout((id 951a0000-0000-4000-85c8-e572148bb40b)(shape \
             Convex)(spaces 0)(written false))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
          backup_text = " \194\191\n";
        };
      setup =
        {
          format = 2;
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
             ee190000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             f1190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id f0190000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $tau_pm))(sort Pat)))(Secondary((id \
             f4190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             f9190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             f8190000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfAlfaTyp))(shards(0 1))(children(((Secondary((id \
             fd190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             fc190000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             001a0000-0000-4000-85c8-e572148bb40b)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             021a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             041a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             071a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 061a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             0c1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             0e1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             111a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             101a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             141a0000-0000-4000-85c8-e572148bb40b)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             161a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             181a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Times))(sort(Drv Typ))))(Secondary((id \
             1b1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 1a1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             201a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             221a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             251a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             241a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             281a0000-0000-4000-85c8-e572148bb40b)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             2a1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             2c1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Times))(sort(Drv Typ))))(Secondary((id \
             2f1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 2e1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             341a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             391a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             3e1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
             3d1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             421a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 411a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $gamma_pm))(sort Pat)))(Secondary((id \
             451a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             4a1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             491a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             4e1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             4d1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             511a0000-0000-4000-85c8-e572148bb40b)(form(Tok pairmap))(sort(Drv \
             Exp))))(Secondary((id \
             531a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             551a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             581a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 571a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $tau_pm))(sort(Drv Typ)))))))))(Secondary((id \
             5d1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             621a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             671a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
             661a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             6b1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 6a1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $gamma_pmz))(sort Pat)))(Secondary((id \
             6e1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             731a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             721a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             771a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             761a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             7a1a0000-0000-4000-85c8-e572148bb40b)(form(Tok z))(sort(Drv \
             Exp))))(Tile((id \
             7c1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             7f1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 7e1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Tile((id \
             841a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             861a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $gamma_pm))(sort(Drv Exp))))(Secondary((id \
             881a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             8d1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             921a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Grout((id \
             911a0000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
             0)(written false))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
          backup_text =
            "let $tau_pm = of_alfa_typ (Bool -> Bool) -> (Bool * Bool) -> \
             (Bool * Bool) end in\n\
             let $gamma_pm = of_ctx [pairmap : $tau_pm] end in\n\
             let $gamma_pmz = of_ctx (z: Bool)::$gamma_pm end in\n\
             \194\191\n";
        };
      rule_set = ALFp;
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
                         3c190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                         3e190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         40190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         43190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         42190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         46190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         49190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         48190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         4c190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         51190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         50190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         55190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         54190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         58190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         5d190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         5c190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         False))(sort(Drv Exp))))(Secondary((id \
                         60190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         65190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         64190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         True))(sort(Drv Exp)))))))))(Secondary((id \
                         6c190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6e190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Lte))(sort(Drv Exp))))(Secondary((id \
                         71190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         70190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         74190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         76190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         78190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         7b190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         7a190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Bool))(sort(Drv Typ))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text =
                        "$gamma_pm |- (fun z -> if z then False else True) <= \
                         (Bool -> Bool)\n";
                    };
                  rule = Some A_Fun;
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
                               12190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               $gamma_pmz))(sort(Drv Exp))))(Secondary((id \
                               14190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               16190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               19190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               18190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               1c190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               If))(sort(Drv Exp))(shards(0 1 \
                               2))(children(((Secondary((id \
                               1f190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               1e190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               z))(sort(Drv Exp))))(Secondary((id \
                               22190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \")))))((Secondary((id \
                               27190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               26190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               False))(sort(Drv Exp))))(Secondary((id \
                               2a190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               2f190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               2e190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               True))(sort(Drv Exp)))))))))(Secondary((id \
                               34190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               36190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Lte))(sort(Drv Exp))))(Secondary((id \
                               39190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               38190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               Bool))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text =
                              "$gamma_pmz |- (if z then False else True) <= Bool\n";
                          };
                        rule = Some A_If;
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
                                     b8180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     ba180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     bc180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     bf180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     be180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     z))(sort(Drv Exp))))(Secondary((id \
                                     c2180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     c4180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     c7180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     c6180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text = "$gamma_pmz |- z <= Bool\n";
                                };
                              rule = Some A_Subsumption;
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
                                          "((selection((focus \
                                           Left)(content())(mode \
                                           Normal)(anchor_caret \
                                           Outer)(smart_rounded \
                                           false)))(relatives((siblings(()((Tile((id \
                                           a6180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           a8180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           aa180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           ad180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           ac180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           z))(sort(Drv Exp))))(Secondary((id \
                                           b0180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           b2180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           b5180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           b4180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                        backup_text =
                                          "$gamma_pmz |- z => Bool\n";
                                      };
                                    rule = Some S_Var;
                                  },
                                [] );
                          ] );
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
                                     dc180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     de180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     e0180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     e3180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     e2180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     False))(sort(Drv Exp))))(Secondary((id \
                                     e6180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     e8180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     eb180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     ea180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text = "$gamma_pmz |- False <= Bool\n";
                                };
                              rule = Some A_Subsumption;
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
                                          "((selection((focus \
                                           Left)(content())(mode \
                                           Normal)(anchor_caret \
                                           Outer)(smart_rounded \
                                           false)))(relatives((siblings(()((Tile((id \
                                           ca180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           cc180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           ce180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           d1180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           d0180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           False))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           d4180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           d6180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           d9180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           d8180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                        backup_text =
                                          "$gamma_pmz |- False => Bool\n";
                                      };
                                    rule = Some S_False;
                                  },
                                [] );
                          ] );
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
                                     00190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     02190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     04190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     07190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     06190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     True))(sort(Drv Exp))))(Secondary((id \
                                     0a190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     0c190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     0f190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     0e190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text = "$gamma_pmz |- True <= Bool\n";
                                };
                              rule = Some A_Subsumption;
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
                                          "((selection((focus \
                                           Left)(content())(mode \
                                           Normal)(anchor_caret \
                                           Outer)(smart_rounded \
                                           false)))(relatives((siblings(()((Tile((id \
                                           ee180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           f0180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           f2180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           f5180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           f4180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           True))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           f8180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           fa180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           fd180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           fc180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                        backup_text =
                                          "$gamma_pmz |- True => Bool\n";
                                      };
                                    rule = Some S_True;
                                  },
                                [] );
                          ] );
                    ] );
              ] );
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
                         92190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                         94190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         96190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         99190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         98190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         pairmap))(sort(Drv Exp))))(Secondary((id \
                         9c190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         9e190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         a0190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         a3190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a2190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         a6190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         ab190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         aa190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         af190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ae190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         b2190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         b7190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b6190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         False))(sort(Drv Exp))))(Secondary((id \
                         ba190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         bf190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         be190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         True))(sort(Drv Exp)))))))))(Secondary((id \
                         c6190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c8190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Syn))(sort(Drv Exp))))(Secondary((id \
                         cb190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ca190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         ce190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         d0190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d2190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Times))(sort(Drv Typ))))(Secondary((id \
                         d5190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d4190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Bool))(sort(Drv Typ)))))))))(Secondary((id \
                         da190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         dc190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         df190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         de190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         e2190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         e4190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e6190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Times))(sort(Drv Typ))))(Secondary((id \
                         e9190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e8190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Bool))(sort(Drv Typ))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text =
                        "$gamma_pm |- pairmap (fun z -> if z then False else \
                         True) => (Bool * Bool) -> (Bool * Bool)\n";
                    };
                  rule = Some S_Ap;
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
                               80190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                               82190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               84190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               87190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               86190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               pairmap))(sort(Drv Exp))))(Secondary((id \
                               8a190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               8c190000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Syn))(sort(Drv Exp))))(Secondary((id \
                               8f190000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               8e190000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               $tau_pm))(sort(Drv \
                               Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "$gamma_pm |- pairmap => $tau_pm\n";
                          };
                        rule = Some S_Var;
                      },
                    [] );
                Node (Abbr (Some 0), []);
              ] );
        ];
    }
