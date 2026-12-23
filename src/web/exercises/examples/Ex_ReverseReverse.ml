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
                fc110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                26120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 25120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                snoc))(sort Pat)))(Secondary((id \
                27120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                2b120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                10120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                29120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                21120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Parens))(sort Pat)(shards(0 1))(children(((Tile((id \
                23120000-0000-4000-894f-7eb1f01610a1)(form(Tok t))(sort \
                Pat)))(Tile((id \
                22120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Comma))(sort Pat)))(Secondary((id \
                28120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 24120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                h))(sort Pat))))))))(Secondary((id \
                2a120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                43120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                44120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                45120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                11120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Case))(shards(0 1))(children(((Secondary((id \
                2c120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 20120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                t))))(Secondary((id \
                2f120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                30120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                31120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                69cefcb8-f114-5b68-aa38-d821f2aa5cf5)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                2d120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 15120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                []))(sort Pat)))(Secondary((id \
                2e120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                32120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 14120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                h))))(Secondary((id \
                33120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                12120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Cons))))(Secondary((id \
                34120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 13120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                []))))(Secondary((id \
                39120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                3a120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                3b120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                af58a035-510a-5d6d-8316-93766eb48f2a)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                35120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 1f120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                h'))(sort Pat)))(Secondary((id \
                36120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                1d120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Cons))(sort Pat)))(Secondary((id \
                37120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 1e120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                t))(sort Pat)))(Secondary((id \
                38120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                3c120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 1c120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                h'))))(Secondary((id \
                3d120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                16120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Cons))))(Secondary((id \
                3e120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 1b120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                snoc))))(Tile((id \
                17120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                19120000-0000-4000-894f-7eb1f01610a1)(form(Tok t))))(Tile((id \
                18120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Comma))))(Secondary((id \
                3f120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 1a120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                h)))))))))(Secondary((id \
                40120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                41120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                42120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                46120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                63120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                64120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Tile((id \
                fd110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                47120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 0f120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                rev))(sort Pat)))(Secondary((id \
                48120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                4b120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                ff110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                49120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 0e120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                l))(sort Pat)))(Secondary((id \
                4a120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                5f120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                60120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                61120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                00120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Case))(shards(0 1))(children(((Secondary((id \
                4c120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 0d120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                l))))(Secondary((id \
                4f120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                50120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                51120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                c5d4e7b1-b94b-52a8-a1a1-0367f3d573eb)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                4d120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 02120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                []))(sort Pat)))(Secondary((id \
                4e120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                52120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 01120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                []))))(Secondary((id \
                57120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                58120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                59120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                5f0fe471-edd9-5c4b-bf5e-15960159b4d5)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                53120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 0c120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                h))(sort Pat)))(Secondary((id \
                54120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                0a120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Cons))(sort Pat)))(Secondary((id \
                55120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 0b120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                t))(sort Pat)))(Secondary((id \
                56120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                5a120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 09120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                snoc))))(Tile((id \
                03120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                07120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                rev))))(Tile((id \
                05120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                06120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                t)))))))))(Tile((id \
                04120000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Comma))))(Secondary((id \
                5b120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id 08120000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                h)))))))))(Secondary((id \
                5c120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                5d120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                5e120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                62120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                65120000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Grout((id fe110000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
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
                fb110000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text = "\194\191\n";
           };
         theorem =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                da110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Theorem))(shards(0 1 2))(children(((Secondary((id \
                dc110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id db110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                rev_rev))(sort Pat)))(Secondary((id \
                dd110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))((Secondary((id \
                e0110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\"))))(Secondary((id \
                e1110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Secondary((id \
                e2110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                df110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Forall))(shards(0 1))(children(((Secondary((id \
                e4110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id e3110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                xs))(sort Pat)))(Tile((id \
                e5110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                TypeAsc))(sort Pat)))(Tile((id \
                e6110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                ListLit))(sort Typ)(shards(0 1))(children(((Tile((id \
                e7110000-0000-4000-894f-7eb1f01610a1)(form(Tok Int))(sort \
                Typ))))))))(Secondary((id \
                e9110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                ec110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id eb110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                rev))))(Tile((id \
                ed110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                ee110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                rev))))(Tile((id \
                ef110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                f0110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                xs))))))))))))))(Secondary((id \
                f3110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id \
                f4110000-0000-4000-894f-7eb1f01610a1)(form(Compound \
                Equals))))(Secondary((id \
                f6110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Tile((id f5110000-0000-4000-894f-7eb1f01610a1)(form(Tok \
                xs))))(Secondary((id \
                f7110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                fa110000-0000-4000-894f-7eb1f01610a1)(content(Whitespace\" \
                \"))))(Grout((id f9110000-0000-4000-894f-7eb1f01610a1)(shape \
                Convex))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((call_stack())(index \
                -1)(pinned_stack())(indicated_call())(time())(seq \
                0)(step_range())(pending_focus())(anchor())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text =
               "theorem rev_rev =\n\
               \  forall xs:[Int] -> rev(rev(xs)) == xs\n\
                in \194\191\n";
           };
       })
