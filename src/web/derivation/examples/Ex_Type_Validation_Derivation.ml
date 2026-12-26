let exercise : DerivationExercise.spec =
  DerivationExercise.of_persistent
    {
      id = Haz3lcore.Id.v "f73cdb5d-76b5-4675-82cd-b7ccf757dd27";
      title = "Type Validation Derivation";
      module_name = "Ex_Type_Validation_Derivation";
      prompt = "";
      max_points = 10;
      prelude =
        {
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             e2190000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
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
             89190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             8c190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 8b190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $delta))(sort Pat)))(Secondary((id \
             8f190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             94190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             93190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             98190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             97190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             9e190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Valid))(sort(Drv Exp))(shards(0 1))(children(((Secondary((id \
             a0190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 9f190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             A))(sort(Drv Typ))))(Secondary((id \
             a3190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))))))))))))(Secondary((id \
             aa190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             af190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             b4190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
             b3190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             b8190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id b7190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $delta'))(sort Pat)))(Secondary((id \
             bb190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             c0190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             bf190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             c4190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             c3190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             c7190000-0000-4000-aa42-cff5f74dc95f)(form(Tok x))(sort(Drv \
             Exp))))(Secondary((id \
             c9190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             cb190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             ce190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id cd190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             A))(sort(Drv Typ)))))))))(Tile((id \
             d3190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             d5190000-0000-4000-aa42-cff5f74dc95f)(form(Tok $delta))(sort(Drv \
             Exp))))(Secondary((id \
             d7190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             dc190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Grout((id e0190000-0000-4000-aa42-cff5f74dc95f)(shape \
             Convex)(spaces 0))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
             -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
          backup_text =
            "let $delta = of_ctx [valid A end] end in\n\
             let $delta' = of_ctx (x : A)::$delta end in\194\191\n";
        };
      rule_set = RecursiveALFA;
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
                         57190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         $delta))(sort(Drv Exp))))(Secondary((id \
                         59190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         5b190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         5e190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         5d190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         61190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         64190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         63190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         x))(sort(Drv Pat))))(Secondary((id \
                         67190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         69190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         6c190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6b190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         A))(sort(Drv Typ))))(Secondary((id \
                         6f190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         74190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         73190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         x))(sort(Drv Exp)))))))))(Secondary((id \
                         79190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         7b190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         7e190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         7d190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         A))(sort(Drv Typ))))(Secondary((id \
                         81190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         83190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         86190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         85190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         A))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "$delta |- (fun x : A -> x) : A -> A\n";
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
                               30190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               $delta))(sort(Drv Exp))))(Secondary((id \
                               32190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               34190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               37190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               3b190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Valid))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               3d190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               3c190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               A))(sort(Drv Typ))))(Secondary((id \
                               40190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "$delta |- valid A end\n";
                          };
                        rule = Some TV_TVar;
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
                               45190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               $delta'))(sort(Drv Exp))))(Secondary((id \
                               47190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               49190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               4c190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               4b190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               x))(sort(Drv Exp))))(Secondary((id \
                               4f190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               51190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               TypeAsc))(sort(Drv Exp))))(Secondary((id \
                               54190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               53190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               A))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "$delta' |- x : A\n";
                          };
                        rule = Some T_Var;
                      },
                    [] );
              ] );
        ];
    }
