let exercise : Exercise.t =
  Code
    (CodeExercise.of_persistent
       {
         id = Haz3lcore.Id.v "3335e34d-d211-4332-91e2-815e9e183885";
         title = "Oddly Recursive";
         module_name = "Ex_OddlyRecursive";
         prompt =
           "Write a recursive function that determines whether the given \
            integer is odd. \n\n\
            `odd(n)` is equivalent to `true` iff `n` is odd.";
         point_distribution =
           { test_validation = 1; mutation_testing = 1; impl_grading = 2 };
         prelude =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                95140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                a2140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id a1140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                not))(sort Pat)))(Secondary((id \
                a3140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                9d140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                a4140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id a0140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                a5140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                9e140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                a6140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 9f140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                a7140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                aa140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                ab140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                ac140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                97140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                a8140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 9c140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                a9140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                b1140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                b2140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                b3140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                b4140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                b5140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                98140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                ad140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 9b140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))))(Secondary((id \
                ae140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                af140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 9a140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                false))))(Secondary((id \
                b0140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                b6140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 99140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                true))))(Secondary((id \
                b7140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                b8140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Grout((id 96140000-0000-4000-85c8-e572148bb40b)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text =
               "let not : Bool -> Bool =\n\
               \  fun x ->\n\
               \    if x then false else true\n\
                in \194\191\n";
           };
         correct_impl =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                50140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                6d140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 6c140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                odd))(sort Pat)))(Tile((id \
                68140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeAsc))(sort Pat)))(Tile((id \
                6b140000-0000-4000-85c8-e572148bb40b)(form(Tok Int))(sort \
                Typ)))(Tile((id \
                69140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeArrow))(sort Typ)))(Tile((id \
                6a140000-0000-4000-85c8-e572148bb40b)(form(Tok Bool))(sort \
                Typ)))(Secondary((id \
                6e140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                71140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                72140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                73140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                52140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                6f140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 67140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                70140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                82140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                83140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                84140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                85140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                86140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                53140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                74140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 66140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))))(Secondary((id \
                75140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                64140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Lt))))(Secondary((id \
                76140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 65140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                0))))(Secondary((id \
                77140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                78140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                79140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                7a140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                7b140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                7c140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 63140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                odd))))(Tile((id \
                60140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                61140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                UnaryMinus))))(Tile((id \
                62140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x)))))))))(Secondary((id \
                7d140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                7e140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                7f140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                80140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                81140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                91140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                54140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                87140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 5f140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))))(Secondary((id \
                88140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                5d140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Equals))))(Secondary((id \
                89140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 5e140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                0))))(Secondary((id \
                8a140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                8b140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 5c140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                false))))(Secondary((id \
                8c140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                8d140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                8e140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                8f140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                90140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                92140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 5b140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                not))))(Tile((id \
                55140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                5a140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                odd))))(Tile((id \
                56140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                59140000-0000-4000-85c8-e572148bb40b)(form(Tok x))))(Tile((id \
                57140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Minus))))(Tile((id \
                58140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                1))))))))))))))(Secondary((id \
                93140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                94140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Grout((id 51140000-0000-4000-85c8-e572148bb40b)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text =
               "let odd:Int->Bool =\n\
               \  fun x ->\n\
               \    if x < 0\n\
               \    then odd(-x)\n\
               \    else if x == 0 then false\n\
               \    else not(odd(x-1))\n\
                in \194\191\n";
           };
         your_tests =
           {
             tests =
               {
                 zipper =
                   "((selection((focus Left)(content())(mode \
                    Normal)(anchor_caret Outer)(smart_rounded \
                    false)))(relatives((siblings(()((Tile((id \
                    46140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    4a140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    49140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    not))))(Tile((id \
                    47140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    48140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    false)))))))))(Secondary((id \
                    4b140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    3d140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    4e140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    40140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    4c140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    45140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    not))))(Tile((id \
                    41140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    44140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    not))))(Tile((id \
                    42140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    43140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    true))))))))))))))(Secondary((id \
                    4d140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    3e140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    4f140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Grout((id \
                    3f140000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                    0))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                 backup_text =
                   "test not(false) end;\ntest not(not(true)) end;\n\194\191\n";
               };
             required = 6;
             provided = 2;
           };
         your_impl =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                27140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                31140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 30140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                odd))(sort Pat)))(Tile((id \
                2c140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                32140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2f140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                33140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                2d140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                34140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2e140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                35140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                38140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                39140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                3a140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                29140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                36140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2b140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                n))(sort Pat)))(Secondary((id \
                37140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Grout((id \
                2a140000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                0)))(Secondary((id \
                3b140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                3c140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Grout((id 28140000-0000-4000-85c8-e572148bb40b)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text =
               "let odd: Int -> Bool =\n  fun n ->\194\191\nin \194\191\n";
           };
         hidden_bugs =
           [
             {
               impl =
                 {
                   zipper =
                     "((selection((focus Left)(content())(mode \
                      Normal)(anchor_caret Outer)(smart_rounded \
                      false)))(relatives((siblings(()((Tile((id \
                      af130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      b9130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b8130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      b4130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      ba130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b7130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      bb130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b5130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      bc130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b6130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      bd130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      c0130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      c1130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      c2130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b1130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      be130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b3130000-0000-4000-85c8-e572148bb40b)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      bf130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      c3130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b2130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      false))))(Secondary((id \
                      c4130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      c5130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Grout((id \
                      b0130000-0000-4000-85c8-e572148bb40b)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                   backup_text =
                     "let odd: Int -> Bool =\n  fun x -> false\nin \194\191\n";
                 };
               hint = "always returns false";
             };
             {
               impl =
                 {
                   zipper =
                     "((selection((focus Left)(content())(mode \
                      Normal)(anchor_caret Outer)(smart_rounded \
                      false)))(relatives((siblings(()((Tile((id \
                      c6130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      d0130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      cf130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      cb130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      d1130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ce130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      d2130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      cc130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      d3130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      cd130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      d4130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      d7130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      d8130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      d9130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c8130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      d5130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ca130000-0000-4000-85c8-e572148bb40b)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      d6130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      da130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c9130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      true))))(Secondary((id \
                      db130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      dc130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Grout((id \
                      c7130000-0000-4000-85c8-e572148bb40b)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                   backup_text =
                     "let odd: Int -> Bool =\n  fun x -> true\nin \194\191\n";
                 };
               hint = "always returns true";
             };
             {
               impl =
                 {
                   zipper =
                     "((selection((focus Left)(content())(mode \
                      Normal)(anchor_caret Outer)(smart_rounded \
                      false)))(relatives((siblings(()((Tile((id \
                      dd130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      fd130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      fc130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      f8130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      fe130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      fb130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      ff130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      f9130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      00140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      fa130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      01140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      04140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      05140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      06140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      df130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      02140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      f7130000-0000-4000-85c8-e572148bb40b)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      03140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      0f140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e0130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      07140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      f6130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      08140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      f4130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Lt))))(Secondary((id \
                      09140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      f5130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      0))))(Secondary((id \
                      0a140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      0b140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      f3130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      odd))))(Tile((id \
                      f0130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      f1130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      UnaryMinus))))(Tile((id \
                      f2130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x)))))))))(Secondary((id \
                      0c140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      0d140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      0e140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      18140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e1130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      10140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ef130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      11140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ed130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Equals))))(Secondary((id \
                      12140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ee130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      0))))(Secondary((id \
                      13140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      14140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ec130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      true))))(Secondary((id \
                      15140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      16140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      17140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      21140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e2130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      19140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      eb130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      1a140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e9130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Equals))))(Secondary((id \
                      1b140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ea130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      1))))(Secondary((id \
                      1c140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      1d140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e8130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      true))))(Secondary((id \
                      1e140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      1f140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      20140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      22140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e7130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      odd))))(Tile((id \
                      e3130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      e6130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      23140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e4130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Minus))))(Secondary((id \
                      24140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      e5130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      1)))))))))(Secondary((id \
                      25140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      26140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Grout((id \
                      de130000-0000-4000-85c8-e572148bb40b)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                   backup_text =
                     "let odd: Int -> Bool =\n\
                     \  fun x -> if x < 0 then odd(-x)\n\
                     \  else if x == 0 then true\n\
                     \  else if x == 1 then true\n\
                     \  else odd(x - 1) in\n\
                      \194\191\n";
                 };
               hint = "incorrect base case";
             };
           ];
         hidden_tests =
           {
             tests =
               {
                 zipper =
                   "((selection((focus Left)(content())(mode \
                    Normal)(anchor_caret Outer)(smart_rounded \
                    false)))(relatives((siblings(()((Tile((id \
                    98130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    9e130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    9d130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    not))))(Tile((id \
                    99130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    9c130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    odd))))(Tile((id \
                    9a130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    9b130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    0))))))))))))))(Secondary((id \
                    9f130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    7b130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    a2130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    94130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    a0130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    97130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    odd))))(Tile((id \
                    95130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    96130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    1)))))))))(Secondary((id \
                    a1130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    7c130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    a5130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    8e130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    a3130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    93130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    not))))(Tile((id \
                    8f130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    92130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    odd))))(Tile((id \
                    90130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    91130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    2))))))))))))))(Secondary((id \
                    a4130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    7d130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    a8130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    8a130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    a6130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    8d130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    odd))))(Tile((id \
                    8b130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    8c130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    3)))))))))(Secondary((id \
                    a7130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    7e130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    ab130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    84130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    a9130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    89130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    not))))(Tile((id \
                    85130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    88130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    odd))))(Tile((id \
                    86130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    87130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    42))))))))))))))(Secondary((id \
                    aa130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    7f130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    ae130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    80130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    ac130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    83130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    odd))))(Tile((id \
                    81130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    82130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    27)))))))))(Secondary((id \
                    ad130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))))))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                 backup_text =
                   "test not(odd(0)) end;\n\
                    test odd(1) end;\n\
                    test not(odd(2)) end;\n\
                    test odd(3) end;\n\
                    test not(odd(42)) end;\n\
                    test odd(27) end\n";
               };
             hints = [ "zero" ];
           };
         syntax_tests = [ ("odd is recursive", IsRecursive "odd") ];
       })
