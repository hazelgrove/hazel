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
             05160000-0000-4000-894f-7eb1f01610a1)(shape \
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
             d6150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             d8150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id d7150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $delta))(sort Pat)))(Secondary((id \
             d9150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             dc150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             db150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             de150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             dd150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             e1150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Valid))(sort(Drv Exp))(shards(0 1))(children(((Secondary((id \
             e3150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id e2150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             A))(sort(Drv Typ))))(Secondary((id \
             e4150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))))))))))))(Secondary((id \
             e8150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             eb150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             ee150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
             ed150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             f0150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id ef150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $delta'))(sort Pat)))(Secondary((id \
             f1150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             f4150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             f3150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             f6150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             f5150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             f7150000-0000-4000-894f-7eb1f01610a1)(form(Tok x))(sort(Drv \
             Exp))))(Secondary((id \
             f8150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             f9150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             fb150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id fa150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             A))(sort(Drv Typ)))))))))(Tile((id \
             fd150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             fe150000-0000-4000-894f-7eb1f01610a1)(form(Tok $delta))(sort(Drv \
             Exp))))(Secondary((id \
             ff150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             02160000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Grout((id 04160000-0000-4000-894f-7eb1f01610a1)(shape \
             Convex))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         bd150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         $delta))(sort(Drv Exp))))(Secondary((id \
                         be150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         bf150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         c1150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c0150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         c2150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         c4150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c3150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         x))(sort(Drv Pat))))(Secondary((id \
                         c5150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c6150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         c8150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c7150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         A))(sort(Drv Typ))))(Secondary((id \
                         c9150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         cc150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         cb150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         x))(sort(Drv Exp)))))))))(Secondary((id \
                         ce150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         cf150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         d1150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d0150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         A))(sort(Drv Typ))))(Secondary((id \
                         d2150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d3150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         d5150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d4150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         A))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               a8150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               $delta))(sort(Drv Exp))))(Secondary((id \
                               a9150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               aa150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               ac150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ae150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Valid))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               b0150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               af150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               A))(sort(Drv Typ))))(Secondary((id \
                               b1150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               b4150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               $delta'))(sort(Drv Exp))))(Secondary((id \
                               b5150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b6150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               b8150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b7150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               x))(sort(Drv Exp))))(Secondary((id \
                               b9150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ba150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               TypeAsc))(sort(Drv Exp))))(Secondary((id \
                               bc150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               bb150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               A))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "$delta' |- x : A\n";
                          };
                        rule = Some T_Var;
                      },
                    [] );
              ] );
        ];
    }
