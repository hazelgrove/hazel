let exercise : Exercise.t =
  Code
    (CodeExercise.of_persistent
       {
         id = Haz3lcore.Id.v "12f5e34d-d211-4332-91e2-815e9e183885";
         title = "Recursive Fibonacci";
         module_name = "Ex_RecursiveFibonacci";
         prompt =
           "Write test cases for, and then implement, a function that \
            recursively determines the nth Fibonacci number. \n\
            `fib(n)` is equivalent to the `n`th Fibonacci number, assuming `n \
            >= 0`.";
         point_distribution =
           { test_validation = 1; mutation_testing = 1; impl_grading = 2 };
         prelude =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded \
                false)))(relatives((siblings(()((Grout((id \
                d9110000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text = "\194\191\n";
           };
         correct_impl =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                9e110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                b7110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id b6110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                fib))(sort Pat)))(Tile((id \
                b2110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                b8110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id b5110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                b9110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                b3110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                ba110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id b4110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                bb110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                be110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                bf110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                c0110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                a0110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                bc110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id b1110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                bd110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                cb110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                cc110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                cd110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                ce110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                cf110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                a1110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                c1110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id b0110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))))(Secondary((id \
                c2110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                ae110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Lt))))(Secondary((id \
                c3110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id af110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                2))))(Secondary((id \
                c4110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                c5110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id ad110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                1))))(Secondary((id \
                c6110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                c7110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                c8110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                c9110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                ca110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                d0110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id ac110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                fib))))(Tile((id \
                a8110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                ab110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))))(Secondary((id \
                d1110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                a9110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Minus))))(Secondary((id \
                d2110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id aa110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                1)))))))))(Secondary((id \
                d3110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                a2110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Plus))))(Secondary((id \
                d4110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id a7110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                fib))))(Tile((id \
                a3110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                a6110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                x))))(Secondary((id \
                d5110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                a4110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Minus))))(Secondary((id \
                d6110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id a5110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                2)))))))))(Secondary((id \
                d7110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                d8110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Grout((id 9f110000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text =
               "let fib: Int -> Int =\n\
               \  fun x ->\n\
               \    if x < 2 then 1\n\
               \    else fib(x - 1) + fib(x - 2)\n\
                in \194\191\n";
           };
         your_tests =
           {
             tests =
               {
                 zipper =
                   "((selection((focus Left)(content())(mode \
                    Normal)(anchor_caret Outer)(smart_rounded \
                    false)))(relatives((siblings(()((Grout((id \
                    9d110000-0000-4000-894f-7eb1f01610a1)(shape \
                    Convex))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                 backup_text = "\194\191\n";
               };
             required = 5;
             provided = 0;
           };
         your_impl =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                86110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                90110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 8f110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                fib))(sort Pat)))(Secondary((id \
                91110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                8b110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                92110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 8e110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                93110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                8c110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                94110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 8d110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                95110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                98110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                99110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                9a110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                88110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                96110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 8a110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                n))(sort Pat)))(Secondary((id \
                97110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Grout((id \
                89110000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex)))(Secondary((id \
                9b110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                9c110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Grout((id 87110000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text =
               "let fib : Int -> Int =\n  fun n ->\194\191\nin \194\191\n";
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
                      00110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      1e110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      1d110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      fib))(sort Pat)))(Tile((id \
                      19110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      1f110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      1c110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      20110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      1a110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      21110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      1b110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      22110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      25110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      26110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      27110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      02110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      23110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      18110000-0000-4000-894f-7eb1f01610a1)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      24110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      32110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      33110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      34110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      35110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      36110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      03110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      28110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      17110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      29110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      15110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Lt))))(Secondary((id \
                      2a110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      16110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      1))))(Secondary((id \
                      2b110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      2c110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      14110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      0))))(Secondary((id \
                      2d110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      2e110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      2f110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      30110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      31110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      41110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      04110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      37110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      13110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      38110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      11110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Lt))))(Secondary((id \
                      39110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      12110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      2))))(Secondary((id \
                      3a110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      3b110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      10110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      1))))(Secondary((id \
                      3c110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      3d110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      3e110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      3f110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      40110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      42110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0f110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      fib))))(Tile((id \
                      0b110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      0e110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      43110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0c110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Minus))))(Secondary((id \
                      44110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0d110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      1)))))))))(Secondary((id \
                      45110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      05110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Plus))))(Secondary((id \
                      46110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0a110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      fib))))(Tile((id \
                      06110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      09110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      47110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      07110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Minus))))(Secondary((id \
                      48110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      08110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      2)))))))))(Secondary((id \
                      49110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      4a110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Grout((id \
                      01110000-0000-4000-894f-7eb1f01610a1)(shape \
                      Convex))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                   backup_text =
                     "let fib: Int -> Int =\n\
                     \  fun x ->\n\
                     \    if x < 1 then 0\n\
                     \    else if x < 2 then 1\n\
                     \    else fib(x - 1) + fib(x - 2)\n\
                      in \194\191\n";
                 };
               hint = "incorrect base cases";
             };
             {
               impl =
                 {
                   zipper =
                     "((selection((focus Left)(content())(mode \
                      Normal)(anchor_caret Outer)(smart_rounded \
                      false)))(relatives((siblings(()((Tile((id \
                      4b110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      64110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      63110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      fib))(sort Pat)))(Tile((id \
                      5f110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      65110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      62110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      66110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      60110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      67110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      61110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      68110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      6b110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      6c110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      6d110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4d110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      69110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      5e110000-0000-4000-894f-7eb1f01610a1)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      6a110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      78110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      79110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      7a110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      7b110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      7c110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4e110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      6e110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      5d110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      6f110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      5b110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Lt))))(Secondary((id \
                      70110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      5c110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      2))))(Secondary((id \
                      71110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      72110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      5a110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      1))))(Secondary((id \
                      73110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                      74110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      75110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      76110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      77110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      7d110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      59110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      fib))))(Tile((id \
                      55110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      58110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      7e110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      56110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Minus))))(Secondary((id \
                      7f110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      57110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      2)))))))))(Secondary((id \
                      80110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4f110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Plus))))(Secondary((id \
                      81110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      54110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      fib))))(Tile((id \
                      50110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      53110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      x))))(Secondary((id \
                      82110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      51110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                      Minus))))(Secondary((id \
                      83110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Tile((id \
                      52110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                      2)))))))))(Secondary((id \
                      84110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      85110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                      \"))))(Grout((id \
                      4c110000-0000-4000-894f-7eb1f01610a1)(shape \
                      Convex))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                   backup_text =
                     "let fib: Int -> Int =\n\
                     \  fun x ->\n\
                     \    if x < 2 then 1\n\
                     \    else fib(x - 2) + fib(x - 2)\n\
                      in \194\191\n";
                 };
               hint = "incorrect recursion";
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
                    cd100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    d3100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    d2100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    d0100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    d1100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    0)))))))))(Secondary((id \
                    d4100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ce100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    d5100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    cf100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    1))))(Secondary((id \
                    d6100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    93100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    db100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    c7100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    d7100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    cc100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    ca100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    cb100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    1)))))))))(Secondary((id \
                    d8100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c8100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    d9100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c9100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    1))))(Secondary((id \
                    da100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    94100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    e0100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    c1100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    dc100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c6100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    c4100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    c5100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    2)))))))))(Secondary((id \
                    dd100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c2100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    de100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c3100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    2))))(Secondary((id \
                    df100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    95100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    e5100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    bb100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    e1100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c0100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    be100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    bf100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    3)))))))))(Secondary((id \
                    e2100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    bc100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    e3100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    bd100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    3))))(Secondary((id \
                    e4100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    96100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    ea100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    b5100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    e6100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ba100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    b8100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    b9100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    4)))))))))(Secondary((id \
                    e7100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    b6100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    e8100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    b7100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    5))))(Secondary((id \
                    e9100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    97100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    ef100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    af100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    eb100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    b4100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    b2100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    b3100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    5)))))))))(Secondary((id \
                    ec100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    b0100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    ed100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    b1100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    8))))(Secondary((id \
                    ee100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    98100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    f4100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    a9100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    f0100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ae100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    ac100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    ad100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    6)))))))))(Secondary((id \
                    f1100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    aa100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    f2100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ab100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    13))))(Secondary((id \
                    f3100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    99100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    f9100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    a3100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    f5100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    a8100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    a6100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    a7100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    7)))))))))(Secondary((id \
                    f6100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    a4100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    f7100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    a5100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    21))))(Secondary((id \
                    f8100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    9a100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    fe100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                    9d100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    fa100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    a2100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    fib))))(Tile((id \
                    a0100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    a1100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    8)))))))))(Secondary((id \
                    fb100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    9e100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    Equals))))(Secondary((id \
                    fc100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \"))))(Tile((id \
                    9f100000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                    34))))(Secondary((id \
                    fd100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    9b100000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                    CellJoin))))(Secondary((id \
                    ff100000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Grout((id \
                    9c100000-0000-4000-894f-7eb1f01610a1)(shape \
                    Convex))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                 backup_text =
                   "test fib(0) == 1 end;\n\
                    test fib(1) == 1 end;\n\
                    test fib(2) == 2 end;\n\
                    test fib(3) == 3 end;\n\
                    test fib(4) == 5 end;\n\
                    test fib(5) == 8 end;\n\
                    test fib(6) == 13 end;\n\
                    test fib(7) == 21 end;\n\
                    test fib(8) == 34 end;\n\
                    \194\191\n";
               };
             hints = [];
           };
         syntax_tests = [ ("fib is recursive", IsRecursive "fib") ];
       })
