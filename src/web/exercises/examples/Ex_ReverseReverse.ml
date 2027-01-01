let exercise : Exercise.t =
  Theorem
    (TheoremExercise.of_persistent
       {
         id = Haz3lcore.Id.v "f2132f9f-a452-481b-ba9a-c40e7d2346aa";
         title = "Reverse! Reverse!";
         module_name = "Ex_ReverseReverse";
         prompt =
           "Show that this implementation of list reverse is its own inverse \
            (i.e. that `rev` is *involutive*).";
         max_points = 10;
         prelude =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                1c160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                4a160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 49160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                snoc))(sort Pat)))(Secondary((id \
                4b160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                4f160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                31160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                4d160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                45160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Parens))(sort Pat)(shards(0 1))(children(((Tile((id \
                47160000-0000-4000-85c8-e572148bb40b)(form(Tok t))(sort \
                Pat)))(Tile((id \
                46160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Comma))(sort Pat)))(Secondary((id \
                4c160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 48160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                h))(sort Pat))))))))(Secondary((id \
                4e160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                67160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                68160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                69160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                32160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Case))(shards(0 1))(children(((Secondary((id \
                50160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 44160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                t))))(Secondary((id \
                53160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                54160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                55160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                28636d0c-225b-543c-aeba-3d8e7a3be115)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                51160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 38160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                []))(sort Pat)))(Secondary((id \
                52160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                56160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 37160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                h))))(Secondary((id \
                57160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                33160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Cons))))(Secondary((id \
                58160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 35160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                []))))(Secondary((id \
                5d160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                5e160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                5f160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                ebdd0ba5-4c3c-5761-a158-3576e885c236)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                59160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 43160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                h'))(sort Pat)))(Secondary((id \
                5a160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                41160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Cons))(sort Pat)))(Secondary((id \
                5b160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 42160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                t))(sort Pat)))(Secondary((id \
                5c160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                60160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 40160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                h'))))(Secondary((id \
                61160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                39160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Cons))))(Secondary((id \
                62160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 3f160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                snoc))))(Tile((id \
                3b160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                3d160000-0000-4000-85c8-e572148bb40b)(form(Tok t))))(Tile((id \
                3c160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Comma))))(Secondary((id \
                63160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 3e160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                h)))))))))(Secondary((id \
                64160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                65160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                66160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                6a160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                87160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                88160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Tile((id \
                1d160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                6b160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 30160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                rev))(sort Pat)))(Secondary((id \
                6c160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                6f160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                1f160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                6d160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2f160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                l))(sort Pat)))(Secondary((id \
                6e160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                83160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                84160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                85160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                20160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Case))(shards(0 1))(children(((Secondary((id \
                70160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2e160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                l))))(Secondary((id \
                73160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                74160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                75160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                404ae9c9-a7f9-5ac5-96db-cc7d11f5d6f8)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                71160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 23160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                []))(sort Pat)))(Secondary((id \
                72160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                76160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 21160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                []))))(Secondary((id \
                7b160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                7c160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                7d160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                0dfb6c9b-f659-5bff-b332-31ea8a1267fb)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                77160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2d160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                h))(sort Pat)))(Secondary((id \
                78160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                2b160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Cons))(sort Pat)))(Secondary((id \
                79160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2c160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                t))(sort Pat)))(Secondary((id \
                7a160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                7e160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 2a160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                snoc))))(Tile((id \
                24160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                28160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                rev))))(Tile((id \
                26160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                27160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                t)))))))))(Tile((id \
                25160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Comma))))(Secondary((id \
                7f160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 29160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                h)))))))))(Secondary((id \
                80160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                81160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                82160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                86160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                89160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Grout((id 1e160000-0000-4000-85c8-e572148bb40b)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text =
               "let snoc = fun (t, h) ->\n\
               \  case t\n\
               \  | [] => h :: []\n\
               \  | h' :: t => h' :: snoc(t, h)\n\
               \  end\n\
                in\n\n\
                let rev = fun l ->\n\
               \  case l\n\
               \  | [] => []\n\
               \  | h :: t => snoc(rev(t), h)\n\
               \  end\n\
                in \194\191\n";
           };
         lemmas =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded \
                false)))(relatives((siblings(()((Grout((id \
                1b160000-0000-4000-85c8-e572148bb40b)(shape Convex)(spaces \
                0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text = "\194\191\n";
           };
         theorem =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                00160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Theorem))(shards(0 1 2))(children(((Secondary((id \
                0f160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 0e160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                rev_rev))(sort Hyp)))(Secondary((id \
                10160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))((Secondary((id \
                13160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\"))))(Secondary((id \
                14160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Secondary((id \
                15160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                02160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Forall))(shards(0 1))(children(((Secondary((id \
                11160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 0d160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                xs))(sort Pat)))(Tile((id \
                0a160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                TypeAsc))(sort Pat)))(Tile((id \
                0b160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                ListLit))(sort Typ)(shards(0 1))(children(((Tile((id \
                0c160000-0000-4000-85c8-e572148bb40b)(form(Tok Int))(sort \
                Typ))))))))(Secondary((id \
                12160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                16160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 09160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                rev))))(Tile((id \
                05160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                08160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                rev))))(Tile((id \
                06160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                07160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                xs))))))))))))))(Secondary((id \
                17160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id \
                03160000-0000-4000-85c8-e572148bb40b)(form(Compound \
                Equals))))(Secondary((id \
                18160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Tile((id 04160000-0000-4000-85c8-e572148bb40b)(form(Tok \
                xs))))(Secondary((id \
                19160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                1a160000-0000-4000-85c8-e572148bb40b)(content(Whitespace\" \
                \"))))(Grout((id 01160000-0000-4000-85c8-e572148bb40b)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())(pinned_span())))(autoprobe_target())(pending_probe_cursor())))(reversal()))";
             backup_text =
               "theorem rev_rev =\n\
               \  forall xs:[Int] -> rev(rev(xs)) == xs\n\
                in \194\191\n";
           };
       })
