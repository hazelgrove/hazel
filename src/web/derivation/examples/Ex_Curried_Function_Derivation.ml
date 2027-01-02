let exercise : DerivationExercise.spec =
  DerivationExercise.of_persistent
    {
      id = Haz3lcore.Id.v "6877c1e5-4421-40c8-9da3-9b41f3e48a3d";
      title = "Curried Function Derivation";
      module_name = "Ex_Curried_Function_Derivation";
      prompt =
        "Provide a derivation of the following judgement, which establishes \
         that the curried \226\128\156min\226\128\157 function in ALFp has \
         type: Num \226\134\146 Num \226\134\146 Num";
      max_points = 10;
      prelude =
        {
          format = 2;
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             a5180000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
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
             49180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             4c180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 4b180000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $ctx_a))(sort Pat)))(Secondary((id \
             4f180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             54180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             53180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             58180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             57180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             5b180000-0000-4000-85c8-e572148bb40b)(form(Tok a))(sort(Drv \
             Exp))))(Secondary((id \
             5d180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             5f180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             62180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 61180000-0000-4000-85c8-e572148bb40b)(form(Tok \
             Num))(sort(Drv Typ)))))))))(Tile((id \
             67180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             6c180000-0000-4000-85c8-e572148bb40b)(form(Tok []))(sort(Drv \
             Exp))))(Secondary((id \
             6d180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             72180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             77180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
             76180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             7b180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 7a180000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $ctx_ab))(sort Pat)))(Secondary((id \
             7e180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             83180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             82180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             87180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             86180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             8a180000-0000-4000-85c8-e572148bb40b)(form(Tok b))(sort(Drv \
             Exp))))(Secondary((id \
             8c180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             8e180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             91180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 90180000-0000-4000-85c8-e572148bb40b)(form(Tok \
             Num))(sort(Drv Typ)))))))))(Tile((id \
             96180000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             98180000-0000-4000-85c8-e572148bb40b)(form(Tok $ctx_a))(sort(Drv \
             Exp))))(Secondary((id \
             9a180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             9f180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Grout((id a3180000-0000-4000-85c8-e572148bb40b)(shape \
             Convex)(spaces 0)(written false))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
          backup_text =
            "let $ctx_a = of_ctx (a : Num)::[] end in\n\
             let $ctx_ab = of_ctx (b : Num)::$ctx_a end in\194\191\n";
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
                         1c170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                         1e170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         20170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         23170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         22170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         26170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         28170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         2b170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2a170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "$ctx_ab |- a : Num\n";
                    };
                  rule = Some T_Var;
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
                         2e170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                         30170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         32170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         35170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         34170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         b))(sort(Drv Exp))))(Secondary((id \
                         38170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3a170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         3d170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3c170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "$ctx_ab |- b : Num\n";
                    };
                  rule = Some T_Var;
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
                         e0170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         UnaryEntail))(sort(Drv Exp))))(Secondary((id \
                         e4170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e3170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         e7170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         ea170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e9170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         a))(sort(Drv Pat))))(Secondary((id \
                         ed170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ef170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         f2170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f1170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         f5170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         fa170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f9170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         fe170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fd170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         b))(sort(Drv Pat))))(Secondary((id \
                         01180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         03180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         06180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         05180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         09180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         0e180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0d180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         12180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         11180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         15180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         17180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Lt))(sort(Drv Exp))))(Secondary((id \
                         1a180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         19180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         b))(sort(Drv Exp))))(Secondary((id \
                         1d180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         22180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         21180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         25180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         2a180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         29180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         b))(sort(Drv Exp)))))))))(Secondary((id \
                         31180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         33180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         36180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         35180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         39180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3b180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         3e180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3d180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         41180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         43180000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         46180000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         45180000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text =
                        "|- (fun a : Num -> fun b : Num -> if a < b then a \
                         else b) : Num -> Num -> Num\n";
                    };
                  rule = Some T_FunAnn;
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
                               90170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               $ctx_a))(sort(Drv Exp))))(Secondary((id \
                               92170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               94170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               97170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               96170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               9a170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               9d170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               9c170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               b))(sort(Drv Pat))))(Secondary((id \
                               a0170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               a2170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               TypeAsc))(sort(Drv Pat))))(Secondary((id \
                               a5170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               a4170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               Num))(sort(Drv Typ))))(Secondary((id \
                               a8170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               ad170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ac170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               If))(sort(Drv Exp))(shards(0 1 \
                               2))(children(((Secondary((id \
                               b1170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b0170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               a))(sort(Drv Exp))))(Secondary((id \
                               b4170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b6170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Lt))(sort(Drv Exp))))(Secondary((id \
                               b9170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b8170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               b))(sort(Drv Exp))))(Secondary((id \
                               bc170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \")))))((Secondary((id \
                               c1170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c0170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               a))(sort(Drv Exp))))(Secondary((id \
                               c4170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               c9170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c8170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               b))(sort(Drv Exp)))))))))(Secondary((id \
                               d0170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               d2170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               TypeAsc))(sort(Drv Exp))))(Secondary((id \
                               d5170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               d4170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               Num))(sort(Drv Typ))))(Secondary((id \
                               d8170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               da170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               TypeArrow))(sort(Drv Typ))))(Secondary((id \
                               dd170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               dc170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text =
                              "$ctx_a |- (fun b : Num -> if a < b then a else \
                               b) : Num -> Num\n";
                          };
                        rule = Some T_FunAnn;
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
                                     5e170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                                     60170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     62170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     65170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     64170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Parens))(sort(Drv Exp))(shards(0 \
                                     1))(children(((Tile((id \
                                     68170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     If))(sort(Drv Exp))(shards(0 1 \
                                     2))(children(((Secondary((id \
                                     6b170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     6a170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     a))(sort(Drv Exp))))(Secondary((id \
                                     6e170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     70170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Lt))(sort(Drv Exp))))(Secondary((id \
                                     73170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     72170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     b))(sort(Drv Exp))))(Secondary((id \
                                     76170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \")))))((Secondary((id \
                                     7b170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     7a170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     a))(sort(Drv Exp))))(Secondary((id \
                                     7e170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \")))))))))(Secondary((id \
                                     83170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     82170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     b))(sort(Drv Exp)))))))))(Secondary((id \
                                     88170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     8a170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     TypeAsc))(sort(Drv Exp))))(Secondary((id \
                                     8d170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     8c170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     Num))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text =
                                    "$ctx_ab |- (if a < b then a else b) : Num\n";
                                };
                              rule = Some T_If;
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
                                           40170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           $ctx_ab))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           42170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           44170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           47170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           46170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Parens))(sort(Drv Exp))(shards(0 \
                                           1))(children(((Tile((id \
                                           4a170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           a))(sort(Drv Exp))))(Secondary((id \
                                           4c170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           4e170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Lt))(sort(Drv Exp))))(Secondary((id \
                                           51170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           50170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           b))(sort(Drv \
                                           Exp)))))))))(Secondary((id \
                                           56170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           58170000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           TypeAsc))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           5b170000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           5a170000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                        backup_text =
                                          "$ctx_ab |- (a < b) : Bool\n";
                                      };
                                    rule = Some T_Lt;
                                  },
                                [
                                  Node (Abbr (Some 0), []);
                                  Node (Abbr (Some 1), []);
                                ] );
                            Node (Abbr (Some 0), []);
                            Node (Abbr (Some 1), []);
                          ] );
                    ] );
              ] );
        ];
    }
