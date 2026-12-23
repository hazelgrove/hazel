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
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded \
             false)))(relatives((siblings(()((Secondary((id \
             7d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Grout((id 7c140000-0000-4000-894f-7eb1f01610a1)(shape \
             Convex))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
          backup_text = " \194\191\n";
        };
      setup =
        {
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
             27140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             29140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 28140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $tau_pm))(sort Pat)))(Secondary((id \
             2a140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             2d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             2c140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfAlfaTyp))(shards(0 1))(children(((Secondary((id \
             2f140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             2e140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             30140000-0000-4000-894f-7eb1f01610a1)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             31140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             32140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             34140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 33140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             36140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             37140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             39140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             38140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             3a140000-0000-4000-894f-7eb1f01610a1)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             3b140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             3c140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Times))(sort(Drv Typ))))(Secondary((id \
             3e140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 3d140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             40140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             41140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             43140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             42140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             44140000-0000-4000-894f-7eb1f01610a1)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             45140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             46140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Times))(sort(Drv Typ))))(Secondary((id \
             48140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 47140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             4a140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             4d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             50140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
             4f140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             52140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 51140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $gamma_pm))(sort Pat)))(Secondary((id \
             53140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             56140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             55140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             58140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             57140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             59140000-0000-4000-894f-7eb1f01610a1)(form(Tok pairmap))(sort(Drv \
             Exp))))(Secondary((id \
             5a140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             5b140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             5d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 5c140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $tau_pm))(sort(Drv Typ)))))))))(Secondary((id \
             5f140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             62140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             65140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
             64140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             67140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 66140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $gamma_pmz))(sort Pat)))(Secondary((id \
             68140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             6b140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             6a140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             6d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             6c140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             6e140000-0000-4000-894f-7eb1f01610a1)(form(Tok z))(sort(Drv \
             Exp))))(Tile((id \
             6f140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             71140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 70140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Tile((id \
             73140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             74140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $gamma_pm))(sort(Drv Exp))))(Secondary((id \
             75140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             78140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             7b140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Grout((id \
             7a140000-0000-4000-894f-7eb1f01610a1)(shape \
             Convex))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         cb130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                         cc130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         cd130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         cf130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ce130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         d0130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         d2130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d1130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         d3130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         d6130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d5130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         d8130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d7130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         d9130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         dd130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         dc130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         False))(sort(Drv Exp))))(Secondary((id \
                         de130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         e2130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e1130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         True))(sort(Drv Exp)))))))))(Secondary((id \
                         e4130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e5130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Lte))(sort(Drv Exp))))(Secondary((id \
                         e7130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e6130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         e8130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         e9130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ea130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         ed130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ec130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Bool))(sort(Drv Typ))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                        jdmt =
                          {
                            zipper =
                              "((selection((focus Left)(content())(mode \
                               Normal)(anchor_caret Outer)(smart_rounded \
                               false)))(relatives((siblings(()((Tile((id \
                               b4130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               $gamma_pmz))(sort(Drv Exp))))(Secondary((id \
                               b5130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b6130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               b8130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b7130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               b9130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               If))(sort(Drv Exp))(shards(0 1 \
                               2))(children(((Secondary((id \
                               bb130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ba130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               z))(sort(Drv Exp))))(Secondary((id \
                               bc130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \")))))((Secondary((id \
                               c0130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               bf130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               False))(sort(Drv Exp))))(Secondary((id \
                               c1130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               c5130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c4130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               True))(sort(Drv Exp)))))))))(Secondary((id \
                               c7130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c8130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Lte))(sort(Drv Exp))))(Secondary((id \
                               ca130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c9130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               Bool))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text =
                              "$gamma_pmz |- (if z then False else True) <= Bool\n";
                          };
                        rule = Some A_If;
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
                                     87130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     88130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     89130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     8b130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     8a130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     z))(sort(Drv Exp))))(Secondary((id \
                                     8c130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     8d130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     8f130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     8e130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text = "$gamma_pmz |- z <= Bool\n";
                                };
                              rule = Some A_Subsumption;
                            },
                          [
                            Node
                              ( Just
                                  {
                                    jdmt =
                                      {
                                        zipper =
                                          "((selection((focus \
                                           Left)(content())(mode \
                                           Normal)(anchor_caret \
                                           Outer)(smart_rounded \
                                           false)))(relatives((siblings(()((Tile((id \
                                           7e130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           7f130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           80130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           82130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           81130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           z))(sort(Drv Exp))))(Secondary((id \
                                           83130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           84130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           86130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           85130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                              jdmt =
                                {
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     99130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     9a130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     9b130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     9d130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     9c130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     False))(sort(Drv Exp))))(Secondary((id \
                                     9e130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     9f130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     a1130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     a0130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text = "$gamma_pmz |- False <= Bool\n";
                                };
                              rule = Some A_Subsumption;
                            },
                          [
                            Node
                              ( Just
                                  {
                                    jdmt =
                                      {
                                        zipper =
                                          "((selection((focus \
                                           Left)(content())(mode \
                                           Normal)(anchor_caret \
                                           Outer)(smart_rounded \
                                           false)))(relatives((siblings(()((Tile((id \
                                           90130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           91130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           92130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           94130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           93130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           False))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           95130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           96130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           98130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           97130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                              jdmt =
                                {
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     ab130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     ac130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     ad130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     af130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     ae130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     True))(sort(Drv Exp))))(Secondary((id \
                                     b0130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     b1130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     b3130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     b2130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text = "$gamma_pmz |- True <= Bool\n";
                                };
                              rule = Some A_Subsumption;
                            },
                          [
                            Node
                              ( Just
                                  {
                                    jdmt =
                                      {
                                        zipper =
                                          "((selection((focus \
                                           Left)(content())(mode \
                                           Normal)(anchor_caret \
                                           Outer)(smart_rounded \
                                           false)))(relatives((siblings(()((Tile((id \
                                           a2130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           a3130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           a4130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           a6130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           a5130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           True))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           a7130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           a8130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           aa130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           a9130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         f8130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                         f9130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fa130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         fc130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fb130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         pairmap))(sort(Drv Exp))))(Secondary((id \
                         fd130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fe130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         ff130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         01140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         00140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         02140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         05140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         04140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         07140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         06140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         08140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         0c140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0b140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         False))(sort(Drv Exp))))(Secondary((id \
                         0d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         11140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         10140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         True))(sort(Drv Exp)))))))))(Secondary((id \
                         13140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         14140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Syn))(sort(Drv Exp))))(Secondary((id \
                         16140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         15140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         17140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         18140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         19140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Times))(sort(Drv Typ))))(Secondary((id \
                         1b140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1a140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Bool))(sort(Drv Typ)))))))))(Secondary((id \
                         1d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1e140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         20140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1f140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         21140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         22140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         23140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Times))(sort(Drv Typ))))(Secondary((id \
                         25140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         24140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Bool))(sort(Drv Typ))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                        jdmt =
                          {
                            zipper =
                              "((selection((focus Left)(content())(mode \
                               Normal)(anchor_caret Outer)(smart_rounded \
                               false)))(relatives((siblings(()((Tile((id \
                               ef130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                               f0130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f1130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               f3130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f2130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               pairmap))(sort(Drv Exp))))(Secondary((id \
                               f4130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f5130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Syn))(sort(Drv Exp))))(Secondary((id \
                               f7130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f6130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               $tau_pm))(sort(Drv \
                               Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "$gamma_pm |- pairmap => $tau_pm\n";
                          };
                        rule = Some S_Var;
                      },
                    [] );
                Node (Abbr (Some 0), []);
              ] );
        ];
    }
