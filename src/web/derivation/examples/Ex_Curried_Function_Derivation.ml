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
             fa140000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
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
             9e140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             a1140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id a0140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $ctx_a))(sort Pat)))(Secondary((id \
             a4140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             a9140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             a8140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             ad140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             ac140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             b0140000-0000-4000-aa42-cff5f74dc95f)(form(Tok a))(sort(Drv \
             Exp))))(Secondary((id \
             b2140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             b4140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             b7140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id b6140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             Num))(sort(Drv Typ)))))))))(Tile((id \
             bc140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             c1140000-0000-4000-aa42-cff5f74dc95f)(form(Tok []))(sort(Drv \
             Exp))))(Secondary((id \
             c2140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             c7140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             cc140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
             cb140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             d0140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id cf140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $ctx_ab))(sort Pat)))(Secondary((id \
             d3140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             d8140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             d7140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             dc140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             db140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             df140000-0000-4000-aa42-cff5f74dc95f)(form(Tok b))(sort(Drv \
             Exp))))(Secondary((id \
             e1140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             e3140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             e6140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id e5140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             Num))(sort(Drv Typ)))))))))(Tile((id \
             eb140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             ed140000-0000-4000-aa42-cff5f74dc95f)(form(Tok $ctx_a))(sort(Drv \
             Exp))))(Secondary((id \
             ef140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             f4140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Grout((id f8140000-0000-4000-aa42-cff5f74dc95f)(shape \
             Convex)(spaces 0))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
             -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         71130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                         73130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         75130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         78130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         77130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         7b130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         7d130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         80130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         7f130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         83130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                         85130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         87130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         8a130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         89130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         b))(sort(Drv Exp))))(Secondary((id \
                         8d130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         8f130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         92130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         91130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         35140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         UnaryEntail))(sort(Drv Exp))))(Secondary((id \
                         39140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         38140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         3c140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         3f140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3e140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         a))(sort(Drv Pat))))(Secondary((id \
                         42140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         44140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         47140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         46140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         4a140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         4f140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         4e140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         53140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         52140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         b))(sort(Drv Pat))))(Secondary((id \
                         56140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         58140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         5b140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         5a140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         5e140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         63140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         62140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         If))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         67140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         66140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         6a140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6c140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Lt))(sort(Drv Exp))))(Secondary((id \
                         6f140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6e140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         b))(sort(Drv Exp))))(Secondary((id \
                         72140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         77140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         76140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         a))(sort(Drv Exp))))(Secondary((id \
                         7a140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         7f140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         7e140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         b))(sort(Drv Exp)))))))))(Secondary((id \
                         86140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         88140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         8b140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         8a140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         8e140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         90140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         93140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         92140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Num))(sort(Drv Typ))))(Secondary((id \
                         96140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         98140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         9b140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         9a140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               e5130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               $ctx_a))(sort(Drv Exp))))(Secondary((id \
                               e7130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e9130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               ec130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               eb130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               ef130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               f2130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f1130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               b))(sort(Drv Pat))))(Secondary((id \
                               f5130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f7130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               TypeAsc))(sort(Drv Pat))))(Secondary((id \
                               fa130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f9130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               Num))(sort(Drv Typ))))(Secondary((id \
                               fd130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               02140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               01140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               If))(sort(Drv Exp))(shards(0 1 \
                               2))(children(((Secondary((id \
                               06140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               05140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               a))(sort(Drv Exp))))(Secondary((id \
                               09140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               0b140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Lt))(sort(Drv Exp))))(Secondary((id \
                               0e140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               0d140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               b))(sort(Drv Exp))))(Secondary((id \
                               11140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \")))))((Secondary((id \
                               16140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               15140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               a))(sort(Drv Exp))))(Secondary((id \
                               19140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               1e140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               1d140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               b))(sort(Drv Exp)))))))))(Secondary((id \
                               25140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               27140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               TypeAsc))(sort(Drv Exp))))(Secondary((id \
                               2a140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               29140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               Num))(sort(Drv Typ))))(Secondary((id \
                               2d140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               2f140000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               TypeArrow))(sort(Drv Typ))))(Secondary((id \
                               32140000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               31140000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               Num))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     b3130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     $ctx_ab))(sort(Drv Exp))))(Secondary((id \
                                     b5130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     b7130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Entail))(sort(Drv Exp))))(Secondary((id \
                                     ba130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     b9130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Parens))(sort(Drv Exp))(shards(0 \
                                     1))(children(((Tile((id \
                                     bd130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     If))(sort(Drv Exp))(shards(0 1 \
                                     2))(children(((Secondary((id \
                                     c0130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     bf130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     a))(sort(Drv Exp))))(Secondary((id \
                                     c3130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     c5130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Lt))(sort(Drv Exp))))(Secondary((id \
                                     c8130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     c7130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     b))(sort(Drv Exp))))(Secondary((id \
                                     cb130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \")))))((Secondary((id \
                                     d0130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     cf130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     a))(sort(Drv Exp))))(Secondary((id \
                                     d3130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \")))))))))(Secondary((id \
                                     d8130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d7130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     b))(sort(Drv Exp)))))))))(Secondary((id \
                                     dd130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     df130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     TypeAsc))(sort(Drv Exp))))(Secondary((id \
                                     e2130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     e1130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     Num))(sort(Drv \
                                     Typ)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                           95130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           $ctx_ab))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           97130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           99130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Entail))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           9c130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           9b130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Parens))(sort(Drv Exp))(shards(0 \
                                           1))(children(((Tile((id \
                                           9f130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           a))(sort(Drv Exp))))(Secondary((id \
                                           a1130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           a3130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Lt))(sort(Drv Exp))))(Secondary((id \
                                           a6130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           a5130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           b))(sort(Drv \
                                           Exp)))))))))(Secondary((id \
                                           ab130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           ad130000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           TypeAsc))(sort(Drv \
                                           Exp))))(Secondary((id \
                                           b0130000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           af130000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           Bool))(sort(Drv \
                                           Typ)))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                           -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
