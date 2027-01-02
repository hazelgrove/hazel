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
             format = 2;
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded \
                false)))(relatives((siblings(()((Grout((id \
                7a130000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                0)(written false))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text = "\194\191\n";
           };
         setup =
           {
             format = 2;
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded \
                false)))(relatives((siblings(()((Grout((id \
                79130000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                0)(written false))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text = "\194\191\n";
           };
         rule_set = ALF;
         trees =
           [
             Node
               ( Just
                   {
                     starter = None;
                     jdmt =
                       {
                         format = 2;
                         zipper =
                           "((selection((focus Left)(content())(mode \
                            Normal)(anchor_caret Outer)(smart_rounded \
                            false)))(relatives((siblings(()((Tile((id \
                            21130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            Let))(sort(Drv Exp))(shards(0 1 \
                            2))(children(((Secondary((id \
                            24130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            23130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            isNat))(sort(Drv Pat))))(Secondary((id \
                            27130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \")))))((Secondary((id \
                            2c130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            2b130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            Fun))(sort(Drv Exp))(shards(0 \
                            1))(children(((Secondary((id \
                            30130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            2f130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            a))(sort(Drv Pat))))(Secondary((id \
                            33130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            38130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            37130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            a))(sort(Drv Exp))))(Secondary((id \
                            3b130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            3d130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            Gt))(sort(Drv Exp))))(Secondary((id \
                            40130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            3f130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            UnaryMinus))(sort(Drv Exp))))(Tile((id \
                            43130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            1))(sort(Drv Exp))))(Secondary((id \
                            45130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            4a130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            49130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            If))(sort(Drv Exp))(shards(0 1 \
                            2))(children(((Secondary((id \
                            4e130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            4d130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            isNat))(sort(Drv Exp))))(Secondary((id \
                            51130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            53130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            Ap))(sort(Drv Exp))(shards(0 \
                            1))(children(((Tile((id \
                            55130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            5))(sort(Drv Exp))))(Secondary((id \
                            57130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            59130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            Minus))(sort(Drv Exp))))(Secondary((id \
                            5c130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            5b130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            3))(sort(Drv Exp)))))))))(Secondary((id \
                            61130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \")))))((Secondary((id \
                            66130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            65130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            1))(sort(Drv Exp))))(Secondary((id \
                            69130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \")))))))))(Secondary((id \
                            6e130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            6d130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            2))(sort(Drv Exp))))(Secondary((id \
                            71130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            73130000-0000-4000-85c8-e572148bb40b)(form(Compound \
                            Eval))(sort(Drv Exp))))(Secondary((id \
                            76130000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                            \"))))(Tile((id \
                            75130000-0000-4000-85c8-e572148bb40b)(form(Tok \
                            1))(sort(Drv Exp)))))))(ancestors())))(caret \
                            Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                            -1)(pinned_stack())(indicated_call())(time())(seq \
                            0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
                         backup_text =
                           "let isNat = fun a -> a > -1 in if isNat (5 - 3) \
                            then 1 else 2 \\=/ 1\n";
                       };
                     rule = None;
                   },
                 [] );
           ];
       })
