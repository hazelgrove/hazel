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
          zipper =
            "((selection((focus Left)(content())(mode Normal)(anchor_caret \
             Outer)(smart_rounded false)))(relatives((siblings(()((Grout((id \
             a7150000-0000-4000-894f-7eb1f01610a1)(shape \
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
             42150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             44150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 43150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $e2))(sort Pat)))(Secondary((id \
             45150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             48150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             47150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             4a150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
             4b150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Secondary((id \
             4c150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             49150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             4e150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 4d150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             y))(sort(Drv Pat))))(Secondary((id \
             4f150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             52150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 51150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             y))(sort(Drv Exp))))(Secondary((id \
             53150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             54150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Minus))(sort(Drv Exp))))(Secondary((id \
             56150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 55150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             3))(sort(Drv Exp))))(Secondary((id \
             57150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             5b150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 5a150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             f))(sort(Drv Exp))))(Tile((id \
             5c150000-0000-4000-894f-7eb1f01610a1)(form(Compound Ap))(sort(Drv \
             Exp))(shards(0 1))(children(((Tile((id \
             5d150000-0000-4000-894f-7eb1f01610a1)(form(Tok y))(sort(Drv \
             Exp)))))))))(Secondary((id \
             5f150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             62150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             65150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
             64150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             67150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 66150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $e1))(sort Pat)))(Secondary((id \
             68150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             6b150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             6a150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             6d150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
             6e150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Secondary((id \
             6f150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             6c150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             71150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 70150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             f))(sort(Drv Pat))))(Secondary((id \
             72150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             75150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             74150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Fun))(sort(Drv Exp))(shards(0 1))(children(((Secondary((id \
             77150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 76150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             z))(sort(Drv Pat))))(Secondary((id \
             78150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             7b150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 7a150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             y))(sort(Drv Exp))))(Secondary((id \
             7c150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             7d150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Times))(sort(Drv Exp))))(Secondary((id \
             7f150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 7e150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             z))(sort(Drv Exp))))(Secondary((id \
             80150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             84150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 83150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $e2))(sort(Drv Exp))))(Secondary((id \
             85150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             88150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             8b150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
             8a150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             8d150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 8c150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $e_example))(sort Pat)))(Secondary((id \
             8e150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             91150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             90150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             93150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
             94150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Secondary((id \
             95150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id \
             92150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             97150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 96150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             y))(sort(Drv Pat))))(Secondary((id \
             98150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))((Secondary((id \
             9b150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 9a150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             4))(sort(Drv Exp))))(Secondary((id \
             9c150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             a0150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \"))))(Tile((id 9f150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
             $e1))(sort(Drv Exp))))(Secondary((id \
             a1150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             a4150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
             \")))))))))(Grout((id a6150000-0000-4000-894f-7eb1f01610a1)(shape \
             Convex))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
             -1)(pinned_stack())(indicated_call())(time())(seq \
             0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         84140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         85140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         86140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         88140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         87140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "4 \\=/ 4\n";
                    };
                  rule = Some E_Val;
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
                               7e140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               80140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               7f140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               81140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "val 4 end\n";
                          };
                        rule = Some V_Num;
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
                         8f140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         1))(sort(Drv Exp))))(Secondary((id \
                         90140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         91140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         93140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         92140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         1))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "1 \\=/ 1\n";
                    };
                  rule = Some E_Val;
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
                               89140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               8b140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               8a140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               1))(sort(Drv Exp))))(Secondary((id \
                               8c140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "val 1 end\n";
                          };
                        rule = Some V_Num;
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
                         a4140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         a6140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a5140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         a7140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         aa140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         a9140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         ab140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ac140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         ae140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ad140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         af140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b0140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         b2140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b1140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         b4140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b3140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         b5140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         b8140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         b7140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         b9140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ba140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         bc140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         bb140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "fun z -> 4 * z \\=/ fun z -> 4 * z\n";
                    };
                  rule = Some E_Val;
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
                               94140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               96140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               95140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               98140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               97140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               z))(sort(Drv Pat))))(Secondary((id \
                               99140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               9c140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               9b140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               9d140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               9e140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Times))(sort(Drv Exp))))(Secondary((id \
                               a0140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               9f140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               z))(sort(Drv Exp))))(Secondary((id \
                               a1140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "val fun z -> 4 * z end\n";
                          };
                        rule = Some V_Fun;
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
                         ee140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         f0140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ef140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         y))(sort(Drv Pat))))(Secondary((id \
                         f1140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         f4140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f3140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         f5140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f6140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Minus))(sort(Drv Exp))))(Secondary((id \
                         f8140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f7140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         3))(sort(Drv Exp))))(Secondary((id \
                         f9140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         fd140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fc140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         fe140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         00150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ff140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         01150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         04150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         03150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         05150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         06150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         08150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         07150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Exp)))))))))(Tile((id \
                         0a150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         0b150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         y))(sort(Drv Exp)))))))))(Secondary((id \
                         0d150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0e150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         10150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0f150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text =
                        "let y = 4 - 3 in (fun z -> 4 * z)(y) \\=/ 4\n";
                    };
                  rule = Some E_Let;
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
                               c8140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               c9140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ca140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Minus))(sort(Drv Exp))))(Secondary((id \
                               cc140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               cb140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               3))(sort(Drv Exp))))(Secondary((id \
                               cd140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ce140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Eval))(sort(Drv Exp))))(Secondary((id \
                               d0140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               cf140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               1))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                            backup_text = "4 - 3 \\=/ 1\n";
                          };
                        rule = Some E_Minus;
                      },
                    [
                      Node (Abbr (Some 0), []);
                      Node
                        ( Just
                            {
                              jdmt =
                                {
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     c3140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     3))(sort(Drv Exp))))(Secondary((id \
                                     c4140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     c5140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Eval))(sort(Drv Exp))))(Secondary((id \
                                     c7140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     c6140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     3))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                                  backup_text = "3 \\=/ 3\n";
                                };
                              rule = Some E_Val;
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
                                           bd140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                           Val))(sort(Drv Exp))(shards(0 \
                                           1))(children(((Secondary((id \
                                           bf140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           be140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                           3))(sort(Drv Exp))))(Secondary((id \
                                           c0140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                           \"))))))))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                           -1)(pinned_stack())(indicated_call())(time())(seq \
                                           0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                        jdmt =
                          {
                            zipper =
                              "((selection((focus Left)(content())(mode \
                               Normal)(anchor_caret Outer)(smart_rounded \
                               false)))(relatives((siblings(()((Tile((id \
                               da140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               db140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               dd140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               dc140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               z))(sort(Drv Pat))))(Secondary((id \
                               de140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               e1140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e0140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               e2140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e3140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Times))(sort(Drv Exp))))(Secondary((id \
                               e5140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               e4140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               z))(sort(Drv Exp)))))))))(Tile((id \
                               e7140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Ap))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               e8140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               1))(sort(Drv Exp)))))))))(Secondary((id \
                               ea140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               eb140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                               Eval))(sort(Drv Exp))))(Secondary((id \
                               ed140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ec140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                               4))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                               -1)(pinned_stack())(indicated_call())(time())(seq \
                               0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                              jdmt =
                                {
                                  zipper =
                                    "((selection((focus Left)(content())(mode \
                                     Normal)(anchor_caret Outer)(smart_rounded \
                                     false)))(relatives((siblings(()((Tile((id \
                                     d1140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     4))(sort(Drv Exp))))(Secondary((id \
                                     d2140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d3140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Times))(sort(Drv Exp))))(Secondary((id \
                                     d5140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d4140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     1))(sort(Drv Exp))))(Secondary((id \
                                     d6140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d7140000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                                     Eval))(sort(Drv Exp))))(Secondary((id \
                                     d9140000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     d8140000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                                     4))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                                     -1)(pinned_stack())(indicated_call())(time())(seq \
                                     0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         11150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         13150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         12150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         f))(sort(Drv Pat))))(Secondary((id \
                         14150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         17150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         16150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         19150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         18150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         1a150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         1d150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1c150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         1e150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1f150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         21150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         20150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         22150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         26150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         25150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         28150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         27150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         y))(sort(Drv Pat))))(Secondary((id \
                         29150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         2c150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2b150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         2d150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2e150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Minus))(sort(Drv Exp))))(Secondary((id \
                         30150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2f150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         3))(sort(Drv Exp))))(Secondary((id \
                         31150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         35150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         34150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         f))(sort(Drv Exp))))(Tile((id \
                         36150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         37150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         y))(sort(Drv Exp)))))))))(Secondary((id \
                         39150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3a150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         3c150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3b150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text =
                        "let f = fun z -> 4 * z in let y = 4 - 3 in f(y) \\=/ 4\n";
                    };
                  rule = Some E_Let;
                },
              [ Node (Abbr (Some 2), []); Node (Abbr (Some 3), []) ] );
          Node
            ( Just
                {
                  jdmt =
                    {
                      zipper =
                        "((selection((focus Left)(content())(mode \
                         Normal)(anchor_caret Outer)(smart_rounded \
                         false)))(relatives((siblings(()((Tile((id \
                         3d150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         $e_example))(sort(Drv Exp))))(Secondary((id \
                         3e150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3f150000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         41150000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                         \"))))(Tile((id \
                         40150000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                         -1)(pinned_stack())(indicated_call())(time())(seq \
                         0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "$e_example \\=/ 4\n";
                    };
                  rule = Some E_Let;
                },
              [ Node (Abbr (Some 0), []); Node (Abbr (Some 4), []) ] );
        ];
    }
