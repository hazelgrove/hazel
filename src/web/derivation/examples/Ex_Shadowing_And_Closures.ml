let exercise : DerivationExercise.spec =
  DerivationExercise.of_persistent
    {
      id = Haz3lcore.Id.v "280ed584-a895-40ee-8292-8622b0aab321";
      title = "Shadowing and Closures";
      module_name = "Ex_Shadowing_And_Closures";
      prompt = "let us derive the judgement e_example \226\135\147 4.";
      max_points = 10;
      prelude =
        {
          format = 2;
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             da1c0000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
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
             191c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             1c1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 1b1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $e2))(sort Pat)))(Secondary((id \
             1f1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             241c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             231c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             281c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
             2a1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Secondary((id \
             2c1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             271c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             301c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 2f1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             y))(sort(Drv Pat))))(Secondary((id \
             331c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             381c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 371c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             y))(sort(Drv Exp))))(Secondary((id \
             3b1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             3d1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Minus))(sort(Drv Exp))))(Secondary((id \
             401c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 3f1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             3))(sort(Drv Exp))))(Secondary((id \
             431c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             481c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 471c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             f))(sort(Drv Exp))))(Tile((id \
             4b1c0000-0000-4000-85c8-e572148bb40b)(form(Compound Ap))(sort(Drv \
             Exp))(shards(0 1))(children(((Tile((id \
             4d1c0000-0000-4000-85c8-e572148bb40b)(form(Tok y))(sort(Drv \
             Exp)))))))))(Secondary((id \
             511c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             561c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             5b1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
             5a1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             5f1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 5e1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $e1))(sort Pat)))(Secondary((id \
             621c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             671c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             661c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             6b1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
             6d1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Secondary((id \
             6f1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             6a1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             731c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 721c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             f))(sort(Drv Pat))))(Secondary((id \
             761c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             7b1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             7a1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Fun))(sort(Drv Exp))(shards(0 1))(children(((Secondary((id \
             7f1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 7e1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             z))(sort(Drv Pat))))(Secondary((id \
             821c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             871c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 861c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             y))(sort(Drv Exp))))(Secondary((id \
             8a1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             8c1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Times))(sort(Drv Exp))))(Secondary((id \
             8f1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 8e1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             z))(sort(Drv Exp))))(Secondary((id \
             921c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             971c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id 961c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $e2))(sort(Drv Exp))))(Secondary((id \
             9a1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             9f1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             a41c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
             a31c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             a81c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id a71c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $e_example))(sort Pat)))(Secondary((id \
             ab1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             b01c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             af1c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             b41c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
             b61c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Secondary((id \
             b81c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id \
             b31c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             bc1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id bb1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             y))(sort(Drv Pat))))(Secondary((id \
             bf1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))((Secondary((id \
             c41c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id c31c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             4))(sort(Drv Exp))))(Secondary((id \
             c71c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             cc1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \"))))(Tile((id cb1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
             $e1))(sort(Drv Exp))))(Secondary((id \
             cf1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             d41c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
             \")))))))))(Grout((id d81c0000-0000-4000-85c8-e572148bb40b)(shape \
             Convex)(spaces 0)(written false))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
          backup_text =
            "let $e2 = of_alfa_exp\n\
            \  let y = y - 3 in f(y)\n\
             end in\n\
             let $e1 = of_alfa_exp\n\
            \  let f = fun z -> y * z in $e2\n\
             end in\n\
             let $e_example = of_alfa_exp\n\
            \  let y = 4 in $e1\n\
             end in\194\191\n";
        };
      rule_set = ALF;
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
                         a21a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         a41a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a61a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         a91a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a81a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "4 \\=/ 4\n";
                    };
                  rule = Some E_Val;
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
                               971a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               9a1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               991a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               9d1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "val 4 end\n";
                          };
                        rule = Some V_Num;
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
                         b71a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         1))(sort(Drv Exp))))(Secondary((id \
                         b91a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         bb1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         be1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         bd1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         1))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "1 \\=/ 1\n";
                    };
                  rule = Some E_Val;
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
                               ac1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               af1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ae1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               1))(sort(Drv Exp))))(Secondary((id \
                               b21a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "val 1 end\n";
                          };
                        rule = Some V_Num;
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
                         e01a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         e31a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e21a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         e61a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         eb1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ea1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         ee1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f01a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         f31a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f21a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         f61a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f81a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         fb1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fa1a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         ff1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fe1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         021b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         071b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         061b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         0a1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0c1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         0f1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0e1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "fun z -> 4 * z \\=/ fun z -> 4 * z\n";
                    };
                  rule = Some E_Val;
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
                               c11a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               c41a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c31a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               c81a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c71a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               z))(sort(Drv Pat))))(Secondary((id \
                               cb1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               d01a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               cf1a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               d31a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               d51a0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Times))(sort(Drv Exp))))(Secondary((id \
                               d81a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               d71a0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               z))(sort(Drv Exp))))(Secondary((id \
                               db1a0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "val fun z -> 4 * z end\n";
                          };
                        rule = Some V_Fun;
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
                         751b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         781b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         771b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         y))(sort(Drv Pat))))(Secondary((id \
                         7b1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         801b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         7f1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         831b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         851b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Minus))(sort(Drv Exp))))(Secondary((id \
                         881b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         871b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         3))(sort(Drv Exp))))(Secondary((id \
                         8b1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         901b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         8f1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         931b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         961b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         951b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         991b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         9e1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         9d1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         a11b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a31b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         a61b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a51b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Exp)))))))))(Tile((id \
                         ad1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         af1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         y))(sort(Drv Exp)))))))))(Secondary((id \
                         b31b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b51b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         b81b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b71b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text =
                        "let y = 4 - 3 in (fun z -> 4 * z)(y) \\=/ 4\n";
                    };
                  rule = Some E_Let;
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
                               271b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               291b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               2b1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Minus))(sort(Drv Exp))))(Secondary((id \
                               2e1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               2d1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               3))(sort(Drv Exp))))(Secondary((id \
                               311b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               331b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Eval))(sort(Drv Exp))))(Secondary((id \
                               361b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               351b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               1))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "4 - 3 \\=/ 1\n";
                          };
                        rule = Some E_Minus;
                      },
                    [
                      Node (Abbr (Some 0), []);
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
                                     1d1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     3))(sort(Drv Exp))))(Secondary((id \
                                     1f1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     211b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Eval))(sort(Drv Exp))))(Secondary((id \
                                     241b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     231b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     3))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text = "3 \\=/ 3\n";
                                };
                              rule = Some E_Val;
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
                                           121b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                           Val))(sort(Drv Exp))(shards(0 \
                                           1))(children(((Secondary((id \
                                           151b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           141b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                           3))(sort(Drv Exp))))(Secondary((id \
                                           181b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                           \"))))))))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                        backup_text = "val 3 end\n";
                                      };
                                    rule = Some V_Num;
                                  },
                                [] );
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
                               4b1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               4d1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               501b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               4f1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               z))(sort(Drv Pat))))(Secondary((id \
                               531b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               581b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               571b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               5b1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               5d1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Times))(sort(Drv Exp))))(Secondary((id \
                               601b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               5f1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               z))(sort(Drv Exp)))))))))(Tile((id \
                               671b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Ap))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               691b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               1))(sort(Drv Exp)))))))))(Secondary((id \
                               6d1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               6f1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                               Eval))(sort(Drv Exp))))(Secondary((id \
                               721b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                               \"))))(Tile((id \
                               711b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                               4))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                            backup_text = "(fun z -> 4 * z)(1) \\=/ 4\n";
                          };
                        rule = Some E_Ap;
                      },
                    [
                      Node (Abbr (Some 2), []);
                      Node (Abbr (Some 1), []);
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
                                     391b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     4))(sort(Drv Exp))))(Secondary((id \
                                     3b1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     3d1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Times))(sort(Drv Exp))))(Secondary((id \
                                     401b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     3f1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     1))(sort(Drv Exp))))(Secondary((id \
                                     431b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     451b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                                     Eval))(sort(Drv Exp))))(Secondary((id \
                                     481b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     471b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                                     4))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                                  backup_text = "4 * 1 \\=/ 4\n";
                                };
                              rule = Some E_Times;
                            },
                          [ Node (Abbr (Some 0), []); Node (Abbr (Some 1), []) ]
                        );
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
                         bb1b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         be1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         bd1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         f))(sort(Drv Pat))))(Secondary((id \
                         c11b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         c61b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c51b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         ca1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         c91b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         cd1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         d21b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d11b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         d51b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d71b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         da1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d91b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         dd1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         e21b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e11b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         e61b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e51b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         y))(sort(Drv Pat))))(Secondary((id \
                         e91b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         ee1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ed1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         f11b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f31b0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Minus))(sort(Drv Exp))))(Secondary((id \
                         f61b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f51b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         3))(sort(Drv Exp))))(Secondary((id \
                         f91b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         fe1b0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fd1b0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         f))(sort(Drv Exp))))(Tile((id \
                         011c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         031c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         y))(sort(Drv Exp)))))))))(Secondary((id \
                         071c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         091c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         0c1c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0b1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text =
                        "let f = fun z -> 4 * z in let y = 4 - 3 in f(y) \\=/ 4\n";
                    };
                  rule = Some E_Let;
                },
              [ Node (Abbr (Some 2), []); Node (Abbr (Some 3), []) ] );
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
                         0f1c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         $e_example))(sort(Drv Exp))))(Secondary((id \
                         111c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         131c0000-0000-4000-85c8-e572148bb40b)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         161c0000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                         \"))))(Tile((id \
                         151c0000-0000-4000-85c8-e572148bb40b)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                      backup_text = "$e_example \\=/ 4\n";
                    };
                  rule = Some E_Let;
                },
              [ Node (Abbr (Some 0), []); Node (Abbr (Some 4), []) ] );
        ];
    }
