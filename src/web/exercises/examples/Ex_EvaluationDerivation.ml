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
                540f0000-0000-4000-894f-7eb1f01610a1)(shape \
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
                Outer)(smart_rounded \
                false)))(relatives((siblings(()((Grout((id \
                530f0000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                            240f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            Let))(sort(Drv Exp))(shards(0 1 \
                            2))(children(((Secondary((id \
                            260f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            250f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            isNat))(sort(Drv Pat))))(Secondary((id \
                            270f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \")))))((Secondary((id \
                            2a0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            290f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            Fun))(sort(Drv Exp))(shards(0 \
                            1))(children(((Secondary((id \
                            2c0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            2b0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            a))(sort(Drv Pat))))(Secondary((id \
                            2d0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            300f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            2f0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            a))(sort(Drv Exp))))(Secondary((id \
                            310f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            320f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            Gt))(sort(Drv Exp))))(Secondary((id \
                            340f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            330f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            UnaryMinus))(sort(Drv Exp))))(Tile((id \
                            350f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            1))(sort(Drv Exp))))(Secondary((id \
                            360f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            3a0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            390f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            If))(sort(Drv Exp))(shards(0 1 \
                            2))(children(((Secondary((id \
                            3c0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            3b0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            isNat))(sort(Drv Exp))))(Secondary((id \
                            3d0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            3e0f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            Ap))(sort(Drv Exp))(shards(0 \
                            1))(children(((Tile((id \
                            3f0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            5))(sort(Drv Exp))))(Secondary((id \
                            400f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            410f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            Minus))(sort(Drv Exp))))(Secondary((id \
                            430f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            420f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            3))(sort(Drv Exp)))))))))(Secondary((id \
                            450f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \")))))((Secondary((id \
                            490f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            480f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            1))(sort(Drv Exp))))(Secondary((id \
                            4a0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            4e0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            4d0f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            2))(sort(Drv Exp))))(Secondary((id \
                            4f0f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            500f0000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                            Eval))(sort(Drv Exp))))(Secondary((id \
                            520f0000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                            \"))))(Tile((id \
                            510f0000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                            1))(sort(Drv Exp)))))))(ancestors())))(caret \
                            Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                            -1)(pinned_stack())(indicated_call())(time())(seq \
                            0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
                         backup_text =
                           "let isNat = fun a -> a > -1 in if isNat (5 - 3) \
                            then 1 else 2 \\=/ 1\n";
                       };
                     rule = None;
                   },
                 [] );
           ];
       })
