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
                55120000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text = "\194\191\n";
           };
         correct_impl =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                1a120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                33120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 32120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                fib))(sort Pat)))(Tile((id \
                2e120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                34120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 31120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                35120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                2f120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                36120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 30120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                37120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                3a120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                3b120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                3c120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                1c120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                38120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 2d120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                39120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                47120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                48120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                49120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                4a120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                4b120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                1d120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                3d120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 2c120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))))(Secondary((id \
                3e120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                2a120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Lt))))(Secondary((id \
                3f120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 2b120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                2))))(Secondary((id \
                40120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                41120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 29120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                1))))(Secondary((id \
                42120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                43120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                44120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                45120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                46120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                4c120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 28120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                fib))))(Tile((id \
                24120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                27120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))))(Secondary((id \
                4d120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                25120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Minus))))(Secondary((id \
                4e120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 26120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                1)))))))))(Secondary((id \
                4f120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                1e120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Plus))))(Secondary((id \
                50120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 23120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                fib))))(Tile((id \
                1f120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                22120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))))(Secondary((id \
                51120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                20120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Minus))))(Secondary((id \
                52120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 21120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                2)))))))))(Secondary((id \
                53120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                54120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Grout((id 1b120000-0000-4000-aa42-cff5f74dc95f)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                    19120000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                    0))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                    -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                02120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                0c120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 0b120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                fib))(sort Pat)))(Secondary((id \
                0d120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                07120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                0e120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 0a120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                0f120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                08120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                10120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 09120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                11120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                14120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                15120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                16120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                04120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                12120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 06120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                n))(sort Pat)))(Secondary((id \
                13120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Grout((id \
                05120000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                0)))(Secondary((id \
                17120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                18120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Grout((id 03120000-0000-4000-aa42-cff5f74dc95f)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      7c110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      9a110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      99110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      fib))(sort Pat)))(Tile((id \
                      95110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      9b110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      98110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      9c110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      96110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      9d110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      97110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      9e110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      a1110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      a2110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      a3110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      7e110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      9f110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      94110000-0000-4000-aa42-cff5f74dc95f)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      a0110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      ae110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      af110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      b0110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      b1110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      b2110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      7f110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      a4110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      93110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      a5110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      91110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Lt))))(Secondary((id \
                      a6110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      92110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      1))))(Secondary((id \
                      a7110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      a8110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      90110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      0))))(Secondary((id \
                      a9110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      aa110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      ab110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      ac110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      ad110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      bd110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      80110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      b3110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8f110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      b4110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8d110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Lt))))(Secondary((id \
                      b5110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8e110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      2))))(Secondary((id \
                      b6110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      b7110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8c110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      1))))(Secondary((id \
                      b8110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      b9110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      ba110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      bb110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      bc110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      be110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      8b110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      fib))))(Tile((id \
                      87110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      8a110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      bf110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      88110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Minus))))(Secondary((id \
                      c0110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      89110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      1)))))))))(Secondary((id \
                      c1110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      81110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Plus))))(Secondary((id \
                      c2110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      86110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      fib))))(Tile((id \
                      82110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      85110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      c3110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      83110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Minus))))(Secondary((id \
                      c4110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      84110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      2)))))))))(Secondary((id \
                      c5110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      c6110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Grout((id \
                      7d110000-0000-4000-aa42-cff5f74dc95f)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                      -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      c7110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      e0110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      df110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      fib))(sort Pat)))(Tile((id \
                      db110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      e1110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      de110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      e2110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      dc110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      e3110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      dd110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      e4110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      e7110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      e8110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      e9110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      c9110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      e5110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      da110000-0000-4000-aa42-cff5f74dc95f)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      e6110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      f4110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      f5110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      f6110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      f7110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      f8110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ca110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      ea110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d9110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      eb110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d7110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Lt))))(Secondary((id \
                      ec110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d8110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      2))))(Secondary((id \
                      ed110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      ee110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d6110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      1))))(Secondary((id \
                      ef110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      f0110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      f1110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      f2110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      f3110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      f9110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d5110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      fib))))(Tile((id \
                      d1110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      d4110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      fa110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d2110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Minus))))(Secondary((id \
                      fb110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d3110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      2)))))))))(Secondary((id \
                      fc110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      cb110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Plus))))(Secondary((id \
                      fd110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      d0110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      fib))))(Tile((id \
                      cc110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      cf110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      fe110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      cd110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Minus))))(Secondary((id \
                      ff110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      ce110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      2)))))))))(Secondary((id \
                      00120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      01120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Grout((id \
                      c8110000-0000-4000-aa42-cff5f74dc95f)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                      -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                    49110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    4f110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    4e110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    4c110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    4d110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    0)))))))))(Secondary((id \
                    50110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    4a110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    51110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    4b110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    1))))(Secondary((id \
                    52110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    0f110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    57110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    43110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    53110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    48110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    46110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    47110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    1)))))))))(Secondary((id \
                    54110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    44110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    55110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    45110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    1))))(Secondary((id \
                    56110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    10110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    5c110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    3d110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    58110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    42110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    40110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    41110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    2)))))))))(Secondary((id \
                    59110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    3e110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    5a110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    3f110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    2))))(Secondary((id \
                    5b110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    11110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    61110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    37110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    5d110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    3c110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    3a110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    3b110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    3)))))))))(Secondary((id \
                    5e110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    38110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    5f110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    39110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    3))))(Secondary((id \
                    60110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    12110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    66110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    31110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    62110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    36110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    34110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    35110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    4)))))))))(Secondary((id \
                    63110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    32110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    64110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    33110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    5))))(Secondary((id \
                    65110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    13110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    6b110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    2b110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    67110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    30110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    2e110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    2f110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    5)))))))))(Secondary((id \
                    68110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    2c110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    69110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    2d110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    8))))(Secondary((id \
                    6a110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    14110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    70110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    25110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    6c110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    2a110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    28110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    29110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    6)))))))))(Secondary((id \
                    6d110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    26110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    6e110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    27110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    13))))(Secondary((id \
                    6f110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    15110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    75110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    1f110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    71110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    24110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    22110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    23110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    7)))))))))(Secondary((id \
                    72110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    20110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    73110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    21110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    21))))(Secondary((id \
                    74110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    16110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    7a110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    19110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    76110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    1e110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    fib))))(Tile((id \
                    1c110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    1d110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    8)))))))))(Secondary((id \
                    77110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    1a110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Equals))))(Secondary((id \
                    78110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    1b110000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    34))))(Secondary((id \
                    79110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    17110000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    7b110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Grout((id \
                    18110000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                    0))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                    -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
