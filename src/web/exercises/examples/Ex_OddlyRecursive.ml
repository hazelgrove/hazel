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
                6f100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                7c100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 7b100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                not))(sort Pat)))(Secondary((id \
                7d100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                77100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                7e100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 7a100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                7f100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                78100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                80100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 79100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                81100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                84100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                85100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                86100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                71100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                82100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 76100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                83100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                8b100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                8c100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                8d100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                8e100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                8f100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                72100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                87100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 75100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))))(Secondary((id \
                88100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                89100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 74100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                false))))(Secondary((id \
                8a100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                90100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 73100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                true))))(Secondary((id \
                91100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                92100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Grout((id 70100000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                2a100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                47100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 46100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                odd))(sort Pat)))(Tile((id \
                42100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeAsc))(sort Pat)))(Tile((id \
                45100000-0000-4000-894f-7eb1f01610a1)(form(Tok Int))(sort \
                Typ)))(Tile((id \
                43100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeArrow))(sort Typ)))(Tile((id \
                44100000-0000-4000-894f-7eb1f01610a1)(form(Tok Bool))(sort \
                Typ)))(Secondary((id \
                48100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                4b100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                4c100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                4d100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                2c100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                49100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 41100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                4a100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                5c100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                5d100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                5e100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                5f100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                60100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                2d100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                4e100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 40100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))))(Secondary((id \
                4f100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                3e100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Lt))))(Secondary((id \
                50100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 3f100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                0))))(Secondary((id \
                51100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                52100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                53100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                54100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                55100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                56100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 3d100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                odd))))(Tile((id \
                3a100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                3b100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                UnaryMinus))))(Tile((id \
                3c100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x)))))))))(Secondary((id \
                57100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                58100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                59100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                5a100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                5b100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                6b100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                2e100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                61100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 39100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))))(Secondary((id \
                62100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                37100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Equals))))(Secondary((id \
                63100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 38100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                0))))(Secondary((id \
                64100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                65100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 36100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                false))))(Secondary((id \
                66100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                67100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                68100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                69100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                6a100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                6c100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 35100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                not))))(Tile((id \
                2f100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                34100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                odd))))(Tile((id \
                30100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                33100000-0000-4000-894f-7eb1f01610a1)(form(Tok x))))(Tile((id \
                31100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Minus))))(Tile((id \
                32100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                1))))))))))))))(Secondary((id \
                6d100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                6e100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Grout((id 2b100000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                    20100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    24100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    23100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    not))))(Tile((id \
                    21100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    22100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    false)))))))))(Secondary((id \
                    25100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    17100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    28100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    1a100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    26100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    1f100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    not))))(Tile((id \
                    1b100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    1e100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    not))))(Tile((id \
                    1c100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    1d100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    true))))))))))))))(Secondary((id \
                    27100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    18100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    29100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Grout((id \
                    19100000-0000-4000-894f-7eb1f01610a1)(shape \
                    Convex))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                01100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                0b100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 0a100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                odd))(sort Pat)))(Tile((id \
                06100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                0c100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 09100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                0d100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                07100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                0e100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 08100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                0f100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                12100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                13100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                14100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                03100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                10100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 05100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                n))(sort Pat)))(Secondary((id \
                11100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Grout((id \
                04100000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex)))(Secondary((id \
                15100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                16100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Grout((id 02100000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      890f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      930f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      920f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      8e0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      940f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      910f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      950f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8f0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      960f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      900f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      970f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      9a0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      9b0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      9c0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8b0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      980f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8d0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      990f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      9d0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8c0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      false))))(Secondary((id \
                      9e0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      9f0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Grout((id \
                      8a0f0000-0000-4000-894f-7eb1f01610a1)(shape \
                      Convex))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      a00f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      aa0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      a90f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      a50f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      ab0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      a80f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      ac0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      a60f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      ad0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      a70f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      ae0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      b10f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      b20f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      b30f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      a20f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      af0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      a40f0000-0000-4000-894f-7eb1f01610a1)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      b00f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      b40f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      a30f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      true))))(Secondary((id \
                      b50f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      b60f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Grout((id \
                      a10f0000-0000-4000-894f-7eb1f01610a1)(shape \
                      Convex))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      b70f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      d70f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d60f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      d20f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      d80f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d50f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      d90f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d30f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      da0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d40f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      db0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      de0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      df0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      e00f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      b90f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      dc0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d10f0000-0000-4000-894f-7eb1f01610a1)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      dd0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      e90f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ba0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      e10f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d00f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      e20f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ce0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Lt))))(Secondary((id \
                      e30f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      cf0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      0))))(Secondary((id \
                      e40f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      e50f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      cd0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      odd))))(Tile((id \
                      ca0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      cb0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      UnaryMinus))))(Tile((id \
                      cc0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x)))))))))(Secondary((id \
                      e60f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      e70f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      e80f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      f20f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      bb0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      ea0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c90f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      eb0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c70f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Equals))))(Secondary((id \
                      ec0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c80f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      0))))(Secondary((id \
                      ed0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      ee0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c60f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      true))))(Secondary((id \
                      ef0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      f00f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      f10f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      fb0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      bc0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      f30f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c50f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      f40f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c30f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Equals))))(Secondary((id \
                      f50f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c40f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      1))))(Secondary((id \
                      f60f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      f70f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c20f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      true))))(Secondary((id \
                      f80f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      f90f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      fa0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      fc0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c10f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      odd))))(Tile((id \
                      bd0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      c00f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      fd0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      be0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Minus))))(Secondary((id \
                      fe0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      bf0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      1)))))))))(Secondary((id \
                      ff0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      00100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Grout((id \
                      b80f0000-0000-4000-894f-7eb1f01610a1)(shape \
                      Convex))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                    720f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    780f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    770f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    not))))(Tile((id \
                    730f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    760f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    odd))))(Tile((id \
                    740f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    750f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    0))))))))))))))(Secondary((id \
                    790f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    550f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    7c0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    6e0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    7a0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    710f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    odd))))(Tile((id \
                    6f0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    700f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    1)))))))))(Secondary((id \
                    7b0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    560f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    7f0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    680f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    7d0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    6d0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    not))))(Tile((id \
                    690f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    6c0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    odd))))(Tile((id \
                    6a0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    6b0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    2))))))))))))))(Secondary((id \
                    7e0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    570f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    820f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    640f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    800f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    670f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    odd))))(Tile((id \
                    650f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    660f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    3)))))))))(Secondary((id \
                    810f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    580f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    850f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    5e0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    830f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    630f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    not))))(Tile((id \
                    5f0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    620f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    odd))))(Tile((id \
                    600f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    610f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    42))))))))))))))(Secondary((id \
                    840f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    590f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    880f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    5a0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    860f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    5d0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    odd))))(Tile((id \
                    5b0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    5c0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    27)))))))))(Secondary((id \
                    870f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))))))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
