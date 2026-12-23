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
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             7d130000-0000-4000-894f-7eb1f01610a1)(shape \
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
             4d130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             4f130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 4e130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $ctx_a))(sort Pat)))(Secondary((id \
             50130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             53130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             52130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             55130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             54130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             56130000-0000-4000-894f-7eb1f01610a1)(form(Tok a))(sort(Drv \
             Exp))))(Secondary((id \
             57130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             58130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             5a130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 59130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             Num))(sort(Drv Typ)))))))))(Tile((id \
             5c130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             5f130000-0000-4000-894f-7eb1f01610a1)(form(Tok []))(sort(Drv \
             Exp))))(Secondary((id \
             60130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             63130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             66130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
             65130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             68130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 67130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $ctx_ab))(sort Pat)))(Secondary((id \
             69130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             6c130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             6b130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             6e130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             6d130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             6f130000-0000-4000-894f-7eb1f01610a1)(form(Tok b))(sort(Drv \
             Exp))))(Secondary((id \
             70130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             71130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             73130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 72130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             Num))(sort(Drv Typ)))))))))(Tile((id \
             75130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             76130000-0000-4000-894f-7eb1f01610a1)(form(Tok $ctx_a))(sort(Drv \
             Exp))))(Secondary((id \
             77130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             7a130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Grout((id 7c130000-0000-4000-894f-7eb1f01610a1)(shape \
             Convex))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         b2120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                         b3120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b4120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         b6120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b5120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         b7120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b8120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         ba120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b9120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "$ctx_ab |- a : Num\n";
                    };
                  rule = Some T_Var;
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
                         bb120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                         bc120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         bd120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         bf120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         be120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         b))(sort(Drv Exp))))(Secondary((id \
                         c0120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c1120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         c3120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c2120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "$ctx_ab |- b : Num\n";
                    };
                  rule = Some T_Var;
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
                         17130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         UnaryEntail))(sort(Drv Exp))))(Secondary((id \
                         1a130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         19130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         1b130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         1d130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1c130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         a))(sort(Drv Pat))))(Secondary((id \
                         1e130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1f130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         21130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         20130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         22130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         25130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         24130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         27130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         26130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         b))(sort(Drv Pat))))(Secondary((id \
                         28130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         29130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         2b130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2a130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         2c130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         2f130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2e130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         31130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         30130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         32130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         33130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Lt))(sort(Drv Exp))))(Secondary((id \
                         35130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         34130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         b))(sort(Drv Exp))))(Secondary((id \
                         36130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         3a130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         39130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         3b130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         3f130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3e130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         b))(sort(Drv Exp)))))))))(Secondary((id \
                         41130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         42130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         44130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         43130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         45130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         46130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         48130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         47130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         49130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         4a130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         4c130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         4b130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                        jdmt =
                          {
                            zipper =
                              "((selection((focus Left)(content())(mode \
                               Normal)(anchor_caret Outer)(smart_rounded \
                               false)))(relatives((siblings(()((Tile((id \
                               ee120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               $ctx_a))(sort(Drv Exp))))(Secondary((id \
                               ef120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f0120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               f2120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f1120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               f3120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               f5120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f4120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               b))(sort(Drv Pat))))(Secondary((id \
                               f6120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f7120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               TypeAsc))(sort(Drv Pat))))(Secondary((id \
                               f9120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f8120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               Num))(sort(Drv Typ))))(Secondary((id \
                               fa120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               fd120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               fc120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               If))(sort(Drv Exp))(shards(0 1 \
                               2))(children(((Secondary((id \
                               ff120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               fe120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               a))(sort(Drv Exp))))(Secondary((id \
                               00130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               01130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Lt))(sort(Drv Exp))))(Secondary((id \
                               03130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               02130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               b))(sort(Drv Exp))))(Secondary((id \
                               04130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \")))))((Secondary((id \
                               08130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               07130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               a))(sort(Drv Exp))))(Secondary((id \
                               09130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               0d130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               0c130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               b))(sort(Drv Exp)))))))))(Secondary((id \
                               0f130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               10130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               TypeAsc))(sort(Drv Exp))))(Secondary((id \
                               12130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               11130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               Num))(sort(Drv Typ))))(Secondary((id \
                               13130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               14130000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               TypeArrow))(sort(Drv Typ))))(Secondary((id \
                               16130000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               15130000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                              jdmt =
                                {
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     d3120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                                     d4120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d5120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     d7120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d6120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Parens))(sort(Drv Exp))(shards(0 \
                                     1))(children(((Tile((id \
                                     d8120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     If))(sort(Drv Exp))(shards(0 1 \
                                     2))(children(((Secondary((id \
                                     da120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d9120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     a))(sort(Drv Exp))))(Secondary((id \
                                     db120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     dc120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Lt))(sort(Drv Exp))))(Secondary((id \
                                     de120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     dd120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     b))(sort(Drv Exp))))(Secondary((id \
                                     df120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \")))))((Secondary((id \
                                     e3120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     e2120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     a))(sort(Drv Exp))))(Secondary((id \
                                     e4120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \")))))))))(Secondary((id \
                                     e8120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     e7120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     b))(sort(Drv Exp)))))))))(Secondary((id \
                                     ea120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     eb120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     TypeAsc))(sort(Drv Exp))))(Secondary((id \
                                     ed120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     ec120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     Num))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text =
                                    "$ctx_ab |- (if a < b then a else b) : Num\n";
                                };
                              rule = Some T_If;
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
                                           c4120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           $ctx_ab))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           c5120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           c6120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           c8120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           c7120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Parens))(sort(Drv Exp))(shards(0 \
                                           1))(children(((Tile((id \
                                           c9120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           a))(sort(Drv Exp))))(Secondary((id \
                                           ca120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           cb120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Lt))(sort(Drv Exp))))(Secondary((id \
                                           cd120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           cc120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           b))(sort(Drv \
                                           Exp)))))))))(Secondary((id \
                                           cf120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           d0120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           TypeAsc))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           d2120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           d1120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
