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
                72120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                a0120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 9f120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                snoc))(sort Pat)))(Secondary((id \
                a1120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                a5120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                87120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                a3120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                9b120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Parens))(sort Pat)(shards(0 1))(children(((Tile((id \
                9d120000-0000-4000-aa42-cff5f74dc95f)(form(Tok t))(sort \
                Pat)))(Tile((id \
                9c120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Comma))(sort Pat)))(Secondary((id \
                a2120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 9e120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                h))(sort Pat))))))))(Secondary((id \
                a4120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                bd120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                be120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                bf120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                88120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Case))(shards(0 1))(children(((Secondary((id \
                a6120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 9a120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                t))))(Secondary((id \
                a9120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                aa120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                ab120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                590586c1-8332-592c-b62e-fca494062332)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                a7120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 8e120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                []))(sort Pat)))(Secondary((id \
                a8120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                ac120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 8d120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                h))))(Secondary((id \
                ad120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                89120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Cons))))(Secondary((id \
                ae120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 8b120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                []))))(Secondary((id \
                b3120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                b4120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                b5120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                875b47b9-0d1e-5c44-8075-fdc1d3d65e08)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                af120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 99120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                h'))(sort Pat)))(Secondary((id \
                b0120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                97120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Cons))(sort Pat)))(Secondary((id \
                b1120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 98120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                t))(sort Pat)))(Secondary((id \
                b2120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                b6120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 96120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                h'))))(Secondary((id \
                b7120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                8f120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Cons))))(Secondary((id \
                b8120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 95120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                snoc))))(Tile((id \
                91120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                93120000-0000-4000-aa42-cff5f74dc95f)(form(Tok t))))(Tile((id \
                92120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Comma))))(Secondary((id \
                b9120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 94120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                h)))))))))(Secondary((id \
                ba120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                bb120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                bc120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                c0120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                dd120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                de120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Tile((id \
                73120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Let))(shards(0 1 2))(children(((Secondary((id \
                c1120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 86120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                rev))(sort Pat)))(Secondary((id \
                c2120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                c5120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                75120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Fun))(shards(0 1))(children(((Secondary((id \
                c3120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 85120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                l))(sort Pat)))(Secondary((id \
                c4120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                d9120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                da120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                db120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                76120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Case))(shards(0 1))(children(((Secondary((id \
                c6120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 84120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                l))))(Secondary((id \
                c9120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                ca120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                cb120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                7aa8e66a-6cce-5d20-86b5-36d93e23a2b6)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                c7120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 79120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                []))(sort Pat)))(Secondary((id \
                c8120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                cc120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 77120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                []))))(Secondary((id \
                d1120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                d2120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                d3120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                8ed87021-0ee3-50f8-b335-1b18f3467261)(form(Compound \
                Rule))(sort Rul)(shards(0 1))(children(((Secondary((id \
                cd120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 83120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                h))(sort Pat)))(Secondary((id \
                ce120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                81120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Cons))(sort Pat)))(Secondary((id \
                cf120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 82120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                t))(sort Pat)))(Secondary((id \
                d0120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                d4120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 80120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                snoc))))(Tile((id \
                7a120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                7e120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                rev))))(Tile((id \
                7c120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                7d120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                t)))))))))(Tile((id \
                7b120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Comma))))(Secondary((id \
                d5120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 7f120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                h)))))))))(Secondary((id \
                d6120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                d7120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                d8120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                dc120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                df120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Grout((id 74120000-0000-4000-aa42-cff5f74dc95f)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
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
                71120000-0000-4000-aa42-cff5f74dc95f)(shape Convex)(spaces \
                0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text = "\194\191\n";
           };
         theorem =
           {
             zipper =
               "((selection((focus Left)(content())(mode Normal)(anchor_caret \
                Outer)(smart_rounded false)))(relatives((siblings(()((Tile((id \
                56120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Theorem))(shards(0 1 2))(children(((Secondary((id \
                65120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 64120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                rev_rev))(sort Pat)))(Secondary((id \
                66120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))((Secondary((id \
                69120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\"))))(Secondary((id \
                6a120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Secondary((id \
                6b120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                58120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Forall))(shards(0 1))(children(((Secondary((id \
                67120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 63120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                xs))(sort Pat)))(Tile((id \
                60120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                TypeAsc))(sort Pat)))(Tile((id \
                61120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                ListLit))(sort Typ)(shards(0 1))(children(((Tile((id \
                62120000-0000-4000-aa42-cff5f74dc95f)(form(Tok Int))(sort \
                Typ))))))))(Secondary((id \
                68120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \")))))))))(Secondary((id \
                6c120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 5f120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                rev))))(Tile((id \
                5b120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                5e120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                rev))))(Tile((id \
                5c120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Ap))(shards(0 1))(children(((Tile((id \
                5d120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                xs))))))))))))))(Secondary((id \
                6d120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id \
                59120000-0000-4000-aa42-cff5f74dc95f)(form(Compound \
                Equals))))(Secondary((id \
                6e120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Tile((id 5a120000-0000-4000-aa42-cff5f74dc95f)(form(Tok \
                xs))))(Secondary((id \
                6f120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\"\\n\")))))))))(Secondary((id \
                70120000-0000-4000-aa42-cff5f74dc95f)(content(Whitespace\" \
                \"))))(Grout((id 57120000-0000-4000-aa42-cff5f74dc95f)(shape \
                Convex)(spaces 0))))))(ancestors())))(caret \
                Outer)(refractors((manuals())(multis((ids())(suppressed())(ephemerals())))(sample_focus((calls())(index \
                -1)(probe())(pinned())))(autoprobe_target())(pending_probe_cursor()))))";
             backup_text =
               "theorem rev_rev =\n\
               \  forall xs:[Int] -> rev(rev(xs)) == xs\n\
                in \194\191\n";
           };
       })
