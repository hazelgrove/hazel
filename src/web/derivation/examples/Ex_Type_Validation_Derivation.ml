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
          format = 2;
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             8d1d0000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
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
             341d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             371d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 361d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $delta))(sort Pat)))(Secondary((id \
             3a1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             3f1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             3e1d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             431d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             421d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             ListLit))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             491d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Valid))(sort(Drv Exp))(shards(0 1))(children(((Secondary((id \
             4b1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 4a1d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             A))(sort(Drv Typ))))(Secondary((id \
             4e1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))))))))))))(Secondary((id \
             551d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             5a1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             5f1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
             5e1d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             631d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 621d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $delta'))(sort Pat)))(Secondary((id \
             661d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             6b1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             6a1d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfCtx))(shards(0 1))(children(((Secondary((id \
             6f1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             6e1d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Parens))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
             721d0000-0000-4000-85c8-e572148bb40b)(form(Tok x))(sort(Drv \
             Exp))))(Secondary((id \
             741d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             761d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             TypeAsc))(sort(Drv Exp))))(Secondary((id \
             791d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 781d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             A))(sort(Drv Typ)))))))))(Tile((id \
             7e1d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Cons))(sort(Drv Exp))))(Tile((id \
             801d0000-0000-4000-85c8-e572148bb40b)(form(Tok $delta))(sort(Drv \
             Exp))))(Secondary((id \
             821d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             871d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Grout((id 8b1d0000-0000-4000-85c8-e572148bb40b)(shape \
             Convex)(spaces 0)(written false))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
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
                  starter = None;
                  jdmt =
                    {
                      format = 2;
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         021d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         $delta))(sort(Drv Exp))))(Secondary((id \
                         041d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         061d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Entail))(sort(Drv Exp))))(Secondary((id \
                         091d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         081d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         0c1d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         0f1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0e1d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         x))(sort(Drv Pat))))(Secondary((id \
                         121d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         141d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeAsc))(sort(Drv Pat))))(Secondary((id \
                         171d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         161d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         A))(sort(Drv Typ))))(Secondary((id \
                         1a1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         1f1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1e1d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         x))(sort(Drv Exp)))))))))(Secondary((id \
                         241d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         261d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeAsc))(sort(Drv Exp))))(Secondary((id \
                         291d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         281d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         A))(sort(Drv Typ))))(Secondary((id \
                         2c1d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2e1d0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         TypeArrow))(sort(Drv Typ))))(Secondary((id \
                         311d0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         301d0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         A))(sort(Drv Typ)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "$delta |- (fun x : A -> x) : A -> A\n";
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
                               db1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               $delta))(sort(Drv Exp))))(Secondary((id \
                               dd1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               df1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               e21c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e61c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Valid))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               e81c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e71c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               A))(sort(Drv Typ))))(Secondary((id \
                               eb1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "$delta |- valid A end\n";
                          };
                        rule = Some TV_TVar;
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
                               f01c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               $delta'))(sort(Drv Exp))))(Secondary((id \
                               f21c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f41c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Entail))(sort(Drv Exp))))(Secondary((id \
                               f71c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               f61c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               x))(sort(Drv Exp))))(Secondary((id \
                               fa1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               fc1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               TypeAsc))(sort(Drv Exp))))(Secondary((id \
                               ff1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               fe1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               A))(sort(Drv Typ)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "$delta' |- x : A\n";
                          };
                        rule = Some T_Var;
                      },
                    [] );
              ] );
        ];
    }
