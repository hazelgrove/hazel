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
                eb100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                f8100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id f7100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                not))(sort Pat)))(Secondary((id \
                f9100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                f3100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                fa100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id f6100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                fb100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                f4100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                fc100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id f5100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                fd100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                00110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                01110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                02110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                ed100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                fe100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id f2100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                ff100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                07110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                08110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                09110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                0a110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                0b110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                ee100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                03110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id f1100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))))(Secondary((id \
                04110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                05110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id f0100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                false))))(Secondary((id \
                06110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                0c110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id ef100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                true))))(Secondary((id \
                0d110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                0e110000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Grout((id ec100000-0000-4000-aa42-cff5f74dc95f)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                a6100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                c3100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id c2100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                odd))(sort Pat)))(Tile((id \
                be100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeAsc))(sort Pat)))(Tile((id \
                c1100000-0000-4000-aa42-cff5f74dc95f)(form(Tok Int))(sort \
                Typ)))(Tile((id \
                bf100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeArrow))(sort Typ)))(Tile((id \
                c0100000-0000-4000-aa42-cff5f74dc95f)(form(Tok Bool))(sort \
                Typ)))(Secondary((id \
                c4100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                c7100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                c8100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                c9100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                a8100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                c5100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id bd100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))(sort Pat)))(Secondary((id \
                c6100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                d8100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                d9100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                da100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                db100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                dc100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                a9100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                ca100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id bc100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))))(Secondary((id \
                cb100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                ba100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Lt))))(Secondary((id \
                cc100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id bb100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                0))))(Secondary((id \
                cd100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                ce100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                cf100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                d0100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                d1100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                d2100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id b9100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                odd))))(Tile((id \
                b6100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                b7100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                UnaryMinus))))(Tile((id \
                b8100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x)))))))))(Secondary((id \
                d3100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                d4100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                d5100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                d6100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                d7100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                e7100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                aa100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                If))(shards(0 1 2))(children(((Secondary((id \
                dd100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id b5100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                x))))(Secondary((id \
                de100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                b3100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Equals))))(Secondary((id \
                df100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id b4100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                0))))(Secondary((id \
                e0100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                e1100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id b2100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                false))))(Secondary((id \
                e2100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                e3100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                e4100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                e5100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                e6100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                e8100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id b1100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                not))))(Tile((id \
                ab100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                b0100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                odd))))(Tile((id \
                ac100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                af100000-0000-4000-aa42-cff5f74dc95f)(form(Tok x))))(Tile((id \
                ad100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Minus))))(Tile((id \
                ae100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                1))))))))))))))(Secondary((id \
                e9100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                ea100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Grout((id a7100000-0000-4000-aa42-cff5f74dc95f)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                    9c100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    a0100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    9f100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    not))))(Tile((id \
                    9d100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    9e100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    false)))))))))(Secondary((id \
                    a1100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    93100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    a4100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    96100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    a2100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    9b100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    not))))(Tile((id \
                    97100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    9a100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    not))))(Tile((id \
                    98100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    99100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    true))))))))))))))(Secondary((id \
                    a3100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    94100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    a5100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Grout((id \
                    95100000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                    0))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                    -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                7d100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                87100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 86100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                odd))(sort Pat)))(Tile((id \
                82100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeAsc))(sort Pat)))(Secondary((id \
                88100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 85100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Int))(sort Typ)))(Secondary((id \
                89100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                83100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeArrow))(sort Typ)))(Secondary((id \
                8a100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 84100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                Bool))(sort Typ)))(Secondary((id \
                8b100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                8e100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                8f100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                90100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                7f100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                8c100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 81100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                n))(sort Pat)))(Secondary((id \
                8d100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Grout((id \
                80100000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                0)))(Secondary((id \
                91100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                92100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Grout((id 7e100000-0000-4000-aa42-cff5f74dc95f)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      05100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      0f100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0e100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      0a100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      10100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0d100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      11100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0b100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      12100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      0c100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      13100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      16100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      17100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      18100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      07100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      14100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      09100000-0000-4000-aa42-cff5f74dc95f)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      15100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      19100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      08100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      false))))(Secondary((id \
                      1a100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      1b100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Grout((id \
                      06100000-0000-4000-aa42-cff5f74dc95f)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                      -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      1c100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      26100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      25100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      21100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      27100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      24100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      28100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      22100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      29100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      23100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      2a100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      2d100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      2e100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      2f100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      1e100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      2b100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      20100000-0000-4000-aa42-cff5f74dc95f)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      2c100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      30100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      1f100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      true))))(Secondary((id \
                      31100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                      32100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Grout((id \
                      1d100000-0000-4000-aa42-cff5f74dc95f)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                      -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                      33100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Let))(shards(0 1 2))(children(((Secondary((id \
                      53100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      52100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      odd))(sort Pat)))(Tile((id \
                      4e100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeAsc))(sort Pat)))(Secondary((id \
                      54100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      51100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Int))(sort Typ)))(Secondary((id \
                      55100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4f100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      TypeArrow))(sort Typ)))(Secondary((id \
                      56100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      50100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      Bool))(sort Typ)))(Secondary((id \
                      57100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      5a100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      5b100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      5c100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      35100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Fun))(shards(0 1))(children(((Secondary((id \
                      58100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4d100000-0000-4000-aa42-cff5f74dc95f)(form(Tok x))(sort \
                      Pat)))(Secondary((id \
                      59100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      65100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      36100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      5d100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4c100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      5e100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4a100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Lt))))(Secondary((id \
                      5f100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      4b100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      0))))(Secondary((id \
                      60100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      61100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      49100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      odd))))(Tile((id \
                      46100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      47100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      UnaryMinus))))(Tile((id \
                      48100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x)))))))))(Secondary((id \
                      62100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      63100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      64100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      6e100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      37100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      66100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      45100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      67100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      43100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Equals))))(Secondary((id \
                      68100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      44100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      0))))(Secondary((id \
                      69100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      6a100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      42100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      true))))(Secondary((id \
                      6b100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      6c100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      6d100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      77100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      38100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      If))(shards(0 1 2))(children(((Secondary((id \
                      6f100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      41100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      70100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3f100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Equals))))(Secondary((id \
                      71100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      40100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      1))))(Secondary((id \
                      72100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))((Secondary((id \
                      73100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3e100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      true))))(Secondary((id \
                      74100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                      75100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Secondary((id \
                      76100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      78100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3d100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      odd))))(Tile((id \
                      39100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Ap))(shards(0 1))(children(((Tile((id \
                      3c100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      x))))(Secondary((id \
                      79100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3a100000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                      Minus))))(Secondary((id \
                      7a100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \"))))(Tile((id \
                      3b100000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                      1)))))))))(Secondary((id \
                      7b100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                      \")))))))))(Secondary((id \
                      7c100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Grout((id \
                      34100000-0000-4000-aa42-cff5f74dc95f)(shape \
                      Convex)(spaces 0))))))(ancestors())))(caret \
                      Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                      -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                    ee0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    f40f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    f30f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    not))))(Tile((id \
                    ef0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    f20f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    odd))))(Tile((id \
                    f00f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    f10f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    0))))))))))))))(Secondary((id \
                    f50f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    d10f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    f80f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    ea0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    f60f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    ed0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    odd))))(Tile((id \
                    eb0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    ec0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    1)))))))))(Secondary((id \
                    f70f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    d20f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    fb0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    e40f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    f90f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e90f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    not))))(Tile((id \
                    e50f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    e80f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    odd))))(Tile((id \
                    e60f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    e70f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    2))))))))))))))(Secondary((id \
                    fa0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    d30f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    fe0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    e00f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    fc0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    e30f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    odd))))(Tile((id \
                    e10f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    e20f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    3)))))))))(Secondary((id \
                    fd0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    d40f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    01100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    da0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    ff0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    df0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    not))))(Tile((id \
                    db0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    de0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    odd))))(Tile((id \
                    dc0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    dd0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    42))))))))))))))(Secondary((id \
                    00100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \")))))))))(Tile((id \
                    d50f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    CellJoin))))(Secondary((id \
                    04100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                    d60f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Test))(shards(0 1))(children(((Secondary((id \
                    02100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))(Tile((id \
                    d90f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    odd))))(Tile((id \
                    d70f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                    Ap))(shards(0 1))(children(((Tile((id \
                    d80f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                    27)))))))))(Secondary((id \
                    03100000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                    \"))))))))))))(ancestors())))(caret \
                    Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                    -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
