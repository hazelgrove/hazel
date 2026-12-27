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
             2f190000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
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
             6e180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             71180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 70180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $e2))(sort Pat)))(Secondary((id \
             74180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             79180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             78180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             7d180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
             7f180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Secondary((id \
             81180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             7c180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             85180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 84180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             y))(sort(Drv Pat))))(Secondary((id \
             88180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             8d180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 8c180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             y))(sort(Drv Exp))))(Secondary((id \
             90180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             92180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Minus))(sort(Drv Exp))))(Secondary((id \
             95180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 94180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             3))(sort(Drv Exp))))(Secondary((id \
             98180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             9d180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 9c180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             f))(sort(Drv Exp))))(Tile((id \
             a0180000-0000-4000-aa42-cff5f74dc95f)(form(Compound Ap))(sort(Drv \
             Exp))(shards(0 1))(children(((Tile((id \
             a2180000-0000-4000-aa42-cff5f74dc95f)(form(Tok y))(sort(Drv \
             Exp)))))))))(Secondary((id \
             a6180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             ab180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             b0180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
             af180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             b4180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id b3180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $e1))(sort Pat)))(Secondary((id \
             b7180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             bc180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             bb180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             c0180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
             c2180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Secondary((id \
             c4180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             bf180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             c8180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id c7180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             f))(sort(Drv Pat))))(Secondary((id \
             cb180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             d0180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             cf180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Fun))(sort(Drv Exp))(shards(0 1))(children(((Secondary((id \
             d4180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id d3180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             z))(sort(Drv Pat))))(Secondary((id \
             d7180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             dc180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id db180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             y))(sort(Drv Exp))))(Secondary((id \
             df180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             e1180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Times))(sort(Drv Exp))))(Secondary((id \
             e4180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id e3180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             z))(sort(Drv Exp))))(Secondary((id \
             e7180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             ec180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id eb180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $e2))(sort(Drv Exp))))(Secondary((id \
             ef180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             f4180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             f9180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
             f8180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(shards(0 1 2))(children(((Secondary((id \
             fd180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id fc180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $e_example))(sort Pat)))(Secondary((id \
             00190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             05190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             04190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             OfAlfaExp))(shards(0 1))(children(((Secondary((id \
             09190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
             0b190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Secondary((id \
             0d190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id \
             08190000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
             Let))(sort(Drv Exp))(shards(0 1 2))(children(((Secondary((id \
             11190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 10190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             y))(sort(Drv Pat))))(Secondary((id \
             14190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))((Secondary((id \
             19190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 18190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             4))(sort(Drv Exp))))(Secondary((id \
             1c190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Secondary((id \
             21190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \"))))(Tile((id 20190000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
             $e1))(sort(Drv Exp))))(Secondary((id \
             24190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
             29190000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
             \")))))))))(Grout((id 2d190000-0000-4000-aa42-cff5f74dc95f)(shape \
             Convex)(spaces 0))))))(ancestors())))(caret \
             Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
             -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         f7160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         f9160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fb160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         fe160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fd160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               ec160000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               ef160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ee160000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               f2160000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         0c170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         1))(sort(Drv Exp))))(Secondary((id \
                         0e170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         10170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         13170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         12170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         1))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               01170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               04170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               03170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               1))(sort(Drv Exp))))(Secondary((id \
                               07170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         35170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         38170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         37170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         3b170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         40170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3f170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         43170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         45170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         48170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         47170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         4b170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         4d170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         50170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         4f170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         54170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         53170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         57170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         5c170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         5b170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         5f170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         61170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         64170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         63170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               16170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Val))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               19170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               18170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               1d170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               1c170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               z))(sort(Drv Pat))))(Secondary((id \
                               20170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               25170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               24170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               28170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               2a170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Times))(sort(Drv Exp))))(Secondary((id \
                               2d170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               2c170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               z))(sort(Drv Exp))))(Secondary((id \
                               30170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))))))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         ca170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         cd170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         cc170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         y))(sort(Drv Pat))))(Secondary((id \
                         d0170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         d5170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         d4170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         d8170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         da170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Minus))(sort(Drv Exp))))(Secondary((id \
                         dd170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         dc170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         3))(sort(Drv Exp))))(Secondary((id \
                         e0170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         e5170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         e4170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Parens))(sort(Drv Exp))(shards(0 \
                         1))(children(((Tile((id \
                         e8170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         eb170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         ea170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         ee170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         f3170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f2170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         f6170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         f8170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         fb170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         fa170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Exp)))))))))(Tile((id \
                         02180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         04180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         y))(sort(Drv Exp)))))))))(Secondary((id \
                         08180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0a180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         0d180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         0c180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               7c170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               7e170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               80170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Minus))(sort(Drv Exp))))(Secondary((id \
                               83170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               82170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               3))(sort(Drv Exp))))(Secondary((id \
                               86170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               88170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Eval))(sort(Drv Exp))))(Secondary((id \
                               8b170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               8a170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               1))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     72170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     3))(sort(Drv Exp))))(Secondary((id \
                                     74170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     76170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Eval))(sort(Drv Exp))))(Secondary((id \
                                     79170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     78170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     3))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                           67170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                           Val))(sort(Drv Exp))(shards(0 \
                                           1))(children(((Secondary((id \
                                           6a170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))(Tile((id \
                                           69170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                           3))(sort(Drv Exp))))(Secondary((id \
                                           6d170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                           \"))))))))))))(ancestors())))(caret \
                                           Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                           -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                               a0170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Parens))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               a2170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Fun))(sort(Drv Exp))(shards(0 \
                               1))(children(((Secondary((id \
                               a5170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               a4170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               z))(sort(Drv Pat))))(Secondary((id \
                               a8170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \")))))))))(Secondary((id \
                               ad170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               ac170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               4))(sort(Drv Exp))))(Secondary((id \
                               b0170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b2170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Times))(sort(Drv Exp))))(Secondary((id \
                               b5170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               b4170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               z))(sort(Drv Exp)))))))))(Tile((id \
                               bc170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Ap))(sort(Drv Exp))(shards(0 \
                               1))(children(((Tile((id \
                               be170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               1))(sort(Drv Exp)))))))))(Secondary((id \
                               c2170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c4170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                               Eval))(sort(Drv Exp))))(Secondary((id \
                               c7170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                               \"))))(Tile((id \
                               c6170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                               4))(sort(Drv Exp)))))))(ancestors())))(caret \
                               Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                               -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                                     8e170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     4))(sort(Drv Exp))))(Secondary((id \
                                     90170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     92170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Times))(sort(Drv Exp))))(Secondary((id \
                                     95170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     94170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     1))(sort(Drv Exp))))(Secondary((id \
                                     98170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     9a170000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                                     Eval))(sort(Drv Exp))))(Secondary((id \
                                     9d170000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                                     \"))))(Tile((id \
                                     9c170000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                                     4))(sort(Drv \
                                     Exp)))))))(ancestors())))(caret \
                                     Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                                     -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         10180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         13180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         12180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         f))(sort(Drv Pat))))(Secondary((id \
                         16180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         1b180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1a180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Fun))(sort(Drv Exp))(shards(0 \
                         1))(children(((Secondary((id \
                         1f180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         1e180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Pat))))(Secondary((id \
                         22180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         27180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         26180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         2a180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2c180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Times))(sort(Drv Exp))))(Secondary((id \
                         2f180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         2e180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         z))(sort(Drv Exp))))(Secondary((id \
                         32180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         37180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         36180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Let))(sort(Drv Exp))(shards(0 1 \
                         2))(children(((Secondary((id \
                         3b180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         3a180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         y))(sort(Drv Pat))))(Secondary((id \
                         3e180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))((Secondary((id \
                         43180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         42180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp))))(Secondary((id \
                         46180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         48180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Minus))(sort(Drv Exp))))(Secondary((id \
                         4b180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         4a180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         3))(sort(Drv Exp))))(Secondary((id \
                         4e180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \")))))))))(Secondary((id \
                         53180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         52180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         f))(sort(Drv Exp))))(Tile((id \
                         56180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Ap))(sort(Drv Exp))(shards(0 1))(children(((Tile((id \
                         58180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         y))(sort(Drv Exp)))))))))(Secondary((id \
                         5c180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         5e180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         61180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         60180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                         64180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         $e_example))(sort(Drv Exp))))(Secondary((id \
                         66180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         68180000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                         Eval))(sort(Drv Exp))))(Secondary((id \
                         6b180000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                         \"))))(Tile((id \
                         6a180000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                         4))(sort(Drv Exp)))))))(ancestors())))(caret \
                         Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                         -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
                      backup_text = "$e_example \\=/ 4\n";
                    };
                  rule = Some E_Let;
                },
              [ Node (Abbr (Some 0), []); Node (Abbr (Some 4), []) ] );
        ];
    }
