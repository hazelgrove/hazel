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
                ff150000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text = "\194\191\n";
           };
         correct_impl =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                c4150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                dd150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id dc150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                fib))(sort Pat)))(Tile((id \
                d8150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                de150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id db150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                df150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                d9150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                e0150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id da150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                e1150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                e4150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                e5150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                e6150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                c6150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                e2150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id d7150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                e3150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                f1150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                f2150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                f3150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                f4150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                f5150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                c7150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                e7150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id d6150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))))(Secondary((id \
                e8150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                d4150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Lt))))(Secondary((id \
                e9150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id d5150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                2))))(Secondary((id \
                ea150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                eb150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id d3150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                1))))(Secondary((id \
                ec150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                ed150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                ee150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                ef150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                f0150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                f6150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id d2150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                fib))))(Tile((id \
                ce150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                d1150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))))(Secondary((id \
                f7150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                cf150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Minus))))(Secondary((id \
                f8150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id d0150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                1)))))))))(Secondary((id \
                f9150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                c8150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Plus))))(Secondary((id \
                fa150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id cd150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                fib))))(Tile((id \
                c9150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                cc150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                x))))(Secondary((id \
                fb150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                ca150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Minus))))(Secondary((id \
                fc150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id cb150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                2)))))))))(Secondary((id \
                fd150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                fe150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Grout((id c5150000-0000-4000-85c8-e572148bb40b)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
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
                    c3150000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                    0))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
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
                ac150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                b6150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id b5150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                fib))(sort Pat)))(Secondary((id \
                b7150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                b1150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                b8150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id b4150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                b9150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                b2150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                ba150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id b3150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                bb150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                be150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                bf150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                c0150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                ae150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                bc150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id b0150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                n))(sort Pat)))(Secondary((id \
                bd150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Grout((id \
                af150000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                0)))(Secondary((id \
                c1150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                c2150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Grout((id ad150000-0000-4000-85c8-e572148bb40b)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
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
                      26150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      44150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      43150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      fib))(sort Pat)))(Tile((id \
                      3f150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      45150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      42150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      46150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      40150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      47150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      41150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      48150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      4b150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      4c150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      4d150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      28150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      49150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3e150000-0000-4000-85c8-e572148bb40b)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      4a150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      58150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      59150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      5a150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      5b150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      5c150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      29150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      4e150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3d150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      4f150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3b150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Lt))))(Secondary((id \
                      50150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3c150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      1))))(Secondary((id \
                      51150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      52150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3a150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      0))))(Secondary((id \
                      53150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      54150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      55150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      56150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      57150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      67150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      2a150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      5d150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      39150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      5e150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      37150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Lt))))(Secondary((id \
                      5f150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      38150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      2))))(Secondary((id \
                      60150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      61150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      36150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      1))))(Secondary((id \
                      62150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      63150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      64150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      65150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      66150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      68150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      35150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      fib))))(Tile((id \
                      31150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      34150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      69150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      32150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Minus))))(Secondary((id \
                      6a150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      33150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      1)))))))))(Secondary((id \
                      6b150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      2b150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Plus))))(Secondary((id \
                      6c150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      30150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      fib))))(Tile((id \
                      2c150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      2f150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      6d150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      2d150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Minus))))(Secondary((id \
                      6e150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      2e150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      2)))))))))(Secondary((id \
                      6f150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      70150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Grout((id \
                      27150000-0000-4000-85c8-e572148bb40b)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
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
                      71150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      8a150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      89150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      fib))(sort Pat)))(Tile((id \
                      85150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      8b150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      88150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      8c150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      86150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      8d150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      87150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      8e150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      91150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      92150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      93150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      73150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      8f150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      84150000-0000-4000-85c8-e572148bb40b)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      90150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      9e150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      9f150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      a0150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      a1150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      a2150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      74150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      94150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      83150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      95150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      81150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Lt))))(Secondary((id \
                      96150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      82150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      2))))(Secondary((id \
                      97150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      98150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      80150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      1))))(Secondary((id \
                      99150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                      9a150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      9b150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      9c150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      9d150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      a3150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      7f150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      fib))))(Tile((id \
                      7b150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      7e150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      a4150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      7c150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Minus))))(Secondary((id \
                      a5150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      7d150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      2)))))))))(Secondary((id \
                      a6150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      75150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Plus))))(Secondary((id \
                      a7150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      7a150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      fib))))(Tile((id \
                      76150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      79150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      x))))(Secondary((id \
                      a8150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      77150000-0000-4000-85c8-e572148bb40b)(form(Compound \
                      Minus))))(Secondary((id \
                      a9150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Tile((id \
                      78150000-0000-4000-85c8-e572148bb40b)(form(Tok \
                      2)))))))))(Secondary((id \
                      aa150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      ab150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                      \"))))(Grout((id \
                      72150000-0000-4000-85c8-e572148bb40b)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                      -1)(pinned_stack())(indicated_call())(time())(seq \
                      0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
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
                    f3140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    f9140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    f8140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    f6140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    f7140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    0)))))))))(Secondary((id \
                    fa140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    f4140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    fb140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    f5140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    1))))(Secondary((id \
                    fc140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    b9140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    01150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    ed140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    fd140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    f2140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    f0140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    f1140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    1)))))))))(Secondary((id \
                    fe140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ee140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    ff140000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ef140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    1))))(Secondary((id \
                    00150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    ba140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    06150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    e7140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    02150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ec140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    ea140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    eb140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    2)))))))))(Secondary((id \
                    03150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e8140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    04150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e9140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    2))))(Secondary((id \
                    05150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    bb140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    0b150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    e1140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    07150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e6140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    e4140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    e5140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    3)))))))))(Secondary((id \
                    08150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e2140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    09150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e3140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    3))))(Secondary((id \
                    0a150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    bc140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    10150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    db140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    0c150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e0140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    de140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    df140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    4)))))))))(Secondary((id \
                    0d150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    dc140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    0e150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    dd140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    5))))(Secondary((id \
                    0f150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    bd140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    15150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    d5140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    11150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    da140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    d8140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    d9140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    5)))))))))(Secondary((id \
                    12150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    d6140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    13150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    d7140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    8))))(Secondary((id \
                    14150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    be140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    1a150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    cf140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    16150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    d4140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    d2140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    d3140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    6)))))))))(Secondary((id \
                    17150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    d0140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    18150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    d1140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    13))))(Secondary((id \
                    19150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    bf140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    1f150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    c9140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    1b150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ce140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    cc140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    cd140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    7)))))))))(Secondary((id \
                    1c150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ca140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    1d150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    cb140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    21))))(Secondary((id \
                    1e150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    c0140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    24150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                    c3140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    20150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c8140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    fib))))(Tile((id \
                    c6140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    c7140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    8)))))))))(Secondary((id \
                    21150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c4140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    Equals))))(Secondary((id \
                    22150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \"))))(Tile((id \
                    c5140000-0000-4000-85c8-e572148bb40b)(form(Tok \
                    34))))(Secondary((id \
                    23150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    c1140000-0000-4000-85c8-e572148bb40b)(form(Compound \
                    CellJoin))))(Secondary((id \
                    25150000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Grout((id \
                    c2140000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                    0))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                    -1)(pinned_stack())(indicated_call())(time())(seq \
                    0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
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
