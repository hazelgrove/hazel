let exercise : Exercise.t =
  Derivation
    (DerivationExercise.of_persistent
       {
         id = Haz3lcore.Id.v "2f0137e3-672e-47f8-8493-5a593e1959c3";
         title = "Evaluation Derivation";
         module_name = "Ex_EvaluationDerivation";
         prompt =
           "Derive the following judgement using the evaluation rules for ALF. \
            Substitution should be performed inline.";
         max_points = 10;
         prelude =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded \
                false)))(relatives((siblings(()((Grout((id \
                d00f0000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text = "\194\191\n";
           };
         setup =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded \
                false)))(relatives((siblings(()((Grout((id \
                cf0f0000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text = "\194\191\n";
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
                            770f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            Let))(sort(Drv Exp))(shards(0 1 \
                            2))(children(((Secondary((id \
                            7a0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            790f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            isNat))(sort(Drv Pat))))(Secondary((id \
                            7d0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \")))))((Secondary((id \
                            820f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            810f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            Fun))(sort(Drv Exp))(shards(0 \
                            1))(children(((Secondary((id \
                            860f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            850f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            a))(sort(Drv Pat))))(Secondary((id \
                            890f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            8e0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            8d0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            a))(sort(Drv Exp))))(Secondary((id \
                            910f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            930f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            Gt))(sort(Drv Exp))))(Secondary((id \
                            960f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            950f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            UnaryMinus))(sort(Drv Exp))))(Tile((id \
                            990f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            1))(sort(Drv Exp))))(Secondary((id \
                            9b0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            a00f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            9f0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            If))(sort(Drv Exp))(shards(0 1 \
                            2))(children(((Secondary((id \
                            a40f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            a30f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            isNat))(sort(Drv Exp))))(Secondary((id \
                            a70f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            a90f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            Ap))(sort(Drv Exp))(shards(0 \
                            1))(children(((Tile((id \
                            ab0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            5))(sort(Drv Exp))))(Secondary((id \
                            ad0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            af0f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            Minus))(sort(Drv Exp))))(Secondary((id \
                            b20f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            b10f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            3))(sort(Drv Exp)))))))))(Secondary((id \
                            b70f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \")))))((Secondary((id \
                            bc0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            bb0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            1))(sort(Drv Exp))))(Secondary((id \
                            bf0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            c40f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            c30f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            2))(sort(Drv Exp))))(Secondary((id \
                            c70f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            c90f0000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                            Eval))(sort(Drv Exp))))(Secondary((id \
                            cc0f0000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                            \"))))(Tile((id \
                            cb0f0000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                            1))(sort(Drv Exp)))))))(ancestors())))(caret \
                            Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                            -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
                         backup_text =
                           "let isNat = fun a -> a > -1 in if isNat (5 - 3) \
                            then 1 else 2 \\=/ 1\n";
                       };
                     rule = None;
                   },
                 [] );
           ];
       })
