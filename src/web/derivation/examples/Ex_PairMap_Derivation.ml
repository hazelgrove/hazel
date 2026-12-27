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
             eb160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Grout((id ea160000-0000-4000-aa42-cff5f74dc95f)(shape \
             Convex)(spaces 0))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
             -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
          backup_text = " \194\191\n";
        };
      setup =
        {
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
             43160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             46160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 45160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $tau_pm))(sort Pat)))(Secondary((id \
             49160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             4e160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             4d160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfAlfaTyp))(shards(0 1))(children(((Secondary((id \
             52160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             51160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             55160000-0000-4000-aa42-cff5f74dc95f)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             57160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             59160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             5c160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 5b160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             61160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             63160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             66160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             65160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             69160000-0000-4000-aa42-cff5f74dc95f)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             6b160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             6d160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Times))(sort(Drv Typ))))(Secondary((id \
             70160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 6f160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             75160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             77160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeArrow))(sort(Drv Typ))))(Secondary((id \
             7a160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             79160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Parens))(sort(Drv Typ))(shards(0 1))(children(((Tile((id \
             7d160000-0000-4000-aa42-cff5f74dc95f)(form(Tok Bool))(sort(Drv \
             Typ))))(Secondary((id \
             7f160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             81160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Times))(sort(Drv Typ))))(Secondary((id \
             84160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 83160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Secondary((id \
             89160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             8e160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             93160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
             92160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             97160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 96160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $gamma_pm))(sort Pat)))(Secondary((id \
             9a160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             9f160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             9e160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             a3160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             a2160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             a6160000-0000-4000-aa42-cff5f74dc95f)(form(Tok pairmap))(sort(Drv \
             Exp))))(Secondary((id \
             a8160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             aa160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             ad160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id ac160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $tau_pm))(sort(Drv Typ)))))))))(Secondary((id \
             b2160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             b7160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             bc160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
             bb160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             c0160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id bf160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $gamma_pmz))(sort Pat)))(Secondary((id \
             c3160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             c8160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             c7160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             cc160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             cb160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             cf160000-0000-4000-aa42-cff5f74dc95f)(form(Tok z))(sort(Drv \
             Exp))))(Tile((id \
             d1160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             d4160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id d3160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             Bool))(sort(Drv Typ)))))))))(Tile((id \
             d9160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             db160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $gamma_pm))(sort(Drv Exp))))(Secondary((id \
             dd160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             e2160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             e7160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Grout((id \
             e6160000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
             0))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
             -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         91150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                         93150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         95150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         98150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         97150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         9b150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         9e150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         9d150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         a1150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         a6150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a5150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         aa150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a9150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         ad150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         b2150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b1150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         False))(sort(Drv Exp))))(Secondary((id \
                         b5150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         ba150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b9150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         True))(sort(Drv Exp)))))))))(Secondary((id \
                         c1150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c3150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Lte))(sort(Drv Exp))))(Secondary((id \
                         c6150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c5150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         c9150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         cb150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         cd150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         d0150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         cf150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Bool))(sort(Drv Typ))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               67150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               $gamma_pmz))(sort(Drv Exp))))(Secondary((id \
                               69150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               6b150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               6e150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               6d150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               71150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               If))(sort(Drv Exp))(shards(0 1 \
                               2))(children(((Secondary((id \
                               74150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               73150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               z))(sort(Drv Exp))))(Secondary((id \
                               77150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \")))))((Secondary((id \
                               7c150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               7b150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               False))(sort(Drv Exp))))(Secondary((id \
                               7f150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               84150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               83150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               True))(sort(Drv Exp)))))))))(Secondary((id \
                               89150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               8b150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Lte))(sort(Drv Exp))))(Secondary((id \
                               8e150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               8d150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               Bool))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     0d150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     0f150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     11150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     14150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     13150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     z))(sort(Drv Exp))))(Secondary((id \
                                     17150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     19150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     1c150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     1b150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                           fb140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           fd140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           ff140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           02150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           01150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           z))(sort(Drv Exp))))(Secondary((id \
                                           05150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           07150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           0a150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           09150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                           -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     31150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     33150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     35150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     38150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     37150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     False))(sort(Drv Exp))))(Secondary((id \
                                     3b150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     3d150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     40150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     3f150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                           1f150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           21150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           23150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           26150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           25150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           False))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           29150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           2b150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           2e150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           2d150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                           -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     55150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     $gamma_pmz))(sort(Drv \
                                     Exp))))(Secondary((id \
                                     57150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     59150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     5c150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     5b150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     True))(sort(Drv Exp))))(Secondary((id \
                                     5f150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     61150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Lte))(sort(Drv Exp))))(Secondary((id \
                                     64150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     63150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     Bool))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                           43150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           $gamma_pmz))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           45150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           47150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           4a150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           49150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           True))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           4d150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           4f150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Syn))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           52150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           51150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                           -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         e7150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                         e9150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         eb150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         ee150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ed150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         pairmap))(sort(Drv Exp))))(Secondary((id \
                         f1150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f3150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         f5150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         f8150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f7150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         fb150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         00160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ff150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         04160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         03160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         07160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         0c160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0b160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         False))(sort(Drv Exp))))(Secondary((id \
                         0f160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         14160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         13160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         True))(sort(Drv Exp)))))))))(Secondary((id \
                         1b160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1d160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Syn))(sort(Drv Exp))))(Secondary((id \
                         20160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1f160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         23160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         25160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         27160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Times))(sort(Drv Typ))))(Secondary((id \
                         2a160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         29160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Bool))(sort(Drv Typ)))))))))(Secondary((id \
                         2f160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         31160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         34160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         33160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Typ))(shards(0 \
                         1))(children(((Tile((id \
                         37160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Bool))(sort(Drv Typ))))(Secondary((id \
                         39160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3b160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Times))(sort(Drv Typ))))(Secondary((id \
                         3e160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3d160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Bool))(sort(Drv Typ))))))))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               d5150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               $gamma_pm))(sort(Drv Exp))))(Secondary((id \
                               d7150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               d9150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               dc150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               db150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               pairmap))(sort(Drv Exp))))(Secondary((id \
                               df150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e1150000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Syn))(sort(Drv Exp))))(Secondary((id \
                               e4150000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e3150000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               $tau_pm))(sort(Drv \
                               Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "$gamma_pm |- pairmap => $tau_pm\n";
                          };
                        rule = Some S_Var;
                      },
                    [] );
                Node (Abbr (Some 0), []);
              ] );
        ];
    }
