open Alcotest;
open Language;
open Haz3lcore;
open Util;

module F = IdTagged.FreshGrammar;
let statics = z =>
  CachedStatics.init(
    ~settings=CoreSettings.on,
    ~stitch=x => x,
    ~is_dynamic_term=false,
    ~root=Sort.Exp,
    z,
  );
let calculate = editor => {
  let st = statics(editor.Editor.Model.state.zipper);
  let editor =
    Editor.Update.calculate(
      ~settings=CoreSettings.on,
      ~autoprobe_mode=AutoProbe.Off,
      ~is_edited=false,
      st,
      Dynamics.Map.empty,
      editor,
    );
  (editor, st);
};
let setup = exp => {
  let seg =
    ExpToSegment.exp_to_segment(
      ~settings=ExpToSegment.Settings.editable(~inline=true),
      exp,
    );
  let editor = Editor.Model.mk(~root=Sort.Exp, Zipper.unzip(seg));
  let (calculated, st) = calculate(editor);
  (editor, calculated, st);
};
let entry = (hole, editor: Editor.t) =>
  Id.Map.find(Typ.rep_id(hole), editor.syntax.inferred_types.entries);
let texts = (entry: InferredTypes.entry) =>
  List.map(entry.candidates, ~f=Typ.pretty_print)
  |> List.sort(~compare=String.compare);
let choose = (hole, index, editor, st) => {
  let editor =
    Editor.Update.update(
      ~settings=CoreSettings.on,
      Project(ChooseInferredType(Typ.rep_id(hole), index)),
      st,
      Dynamics.Map.empty,
      editor,
    )
    |> (
      fun
      | Ok(editor) => editor
      | Error(_) => fail("Could not apply inferred type")
    );
  let result = calculate(editor);
  AgentPulse.projector_commit := false;
  result;
};
let uses = hole =>
  F.Exp.let_(
    F.Pat.asc(F.Pat.var("x"), hole),
    F.Exp.empty_hole(),
    F.Exp.tuple([
      F.Exp.asc(F.Exp.var("x"), F.Typ.bool()),
      F.Exp.asc(F.Exp.var("x"), F.Typ.int()),
    ]),
  );
let tests = (
  "Inference.Display",
  [
    test_case(
      "Pasted cons constraints do not duplicate list suggestions",
      `Quick,
      () => {
        let initial = Editor.Model.mk(~root=Sort.Exp, Zipper.init());
        let editor =
          Editor.Update.update(
            ~settings=CoreSettings.on,
            Paste("let x:  = 3 in\nlet a:  = 3 :: x in "),
            statics(initial.state.zipper),
            Dynamics.Map.empty,
            initial,
          )
          |> (
            fun
            | Ok(editor) => editor
            | Error(_) => fail("Could not paste example")
          );
        let (editor, st) = calculate(editor);
        check(
          int,
          "both type holes have suggestions",
          2,
          Id.Map.cardinal(editor.syntax.inferred_types.entries),
        );
        Id.Map.iter(
          (_, entry: InferredTypes.entry) => {
            check(
              list(string),
              "each distinct alternative appears once",
              ["Int", "[Int]"],
              texts(entry),
            );
            switch (ProjectorInfo.inference_for_type(entry.hole, st.info_map)) {
            | Some(Many(tys)) =>
              check(
                int,
                "projector also receives only distinct alternatives",
                2,
                List.length(Lazy.force(tys)),
              )
            | _ => fail("Expected the distinct Int and [Int] alternatives")
            };
          },
          editor.syntax.inferred_types.entries,
        );
        AgentPulse.projector_commit := false;
      },
    ),
    test_case(
      "Automatic display preserves source and reuses solutions",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let (before, editor, st) = setup(F.Exp.asc(F.Exp.int(1), hole));
        check(
          bool,
          "same source including IDs",
          true,
          Poly.equal(
            Zipper.unselect_and_zip(before.state.zipper),
            Zipper.unselect_and_zip(editor.state.zipper),
          ),
        );
        check(
          list(string),
          "one grey suggestion",
          ["Int"],
          texts(entry(hole, editor)),
        );
        check(
          bool,
          "same cached inference on redraw",
          true,
          phys_equal(
            editor.syntax.inferred_types,
            InferredTypes.refresh(
              ~settings=CoreSettings.on,
              st,
              editor.syntax.inferred_types,
            ),
          ),
        );
      },
    ),
    test_case(
      "Manual edits dismiss stale suggestions before statics refresh",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let (_, editor, st) = setup(F.Exp.asc(F.Exp.int(1), hole));
        let written: Typ.t = {
          ...F.Typ.bool(),
          annotation: hole.annotation,
        };
        let segment =
          ExpToSegment.exp_to_segment(
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            F.Exp.asc(F.Exp.int(1), written),
          );
        let syntax =
          CachedSyntax.mk(
            ~info_map=st.info_map,
            ~dyn_map=Dynamics.Map.empty,
            ~inferred_types=editor.syntax.inferred_types,
            Zipper.unzip(segment),
          );
        check(
          bool,
          "stale hint hidden while keeping old statics",
          false,
          Id.Map.mem(Typ.rep_id(hole), syntax.inferred_types.entries),
        );
      },
    ),
    test_case(
      "Unconstrained holes keep their normal presentation",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let (_, editor, _) = setup(F.Exp.asc(F.Exp.empty_hole(), hole));
        check(
          bool,
          "no suggested display",
          false,
          Id.Map.mem(Typ.rep_id(hole), editor.syntax.inferred_types.entries),
        );
      },
    ),
    test_case(
      "Ghost type width shifts the following syntax without editing it",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let (before, editor, _) = setup(F.Exp.asc(F.Exp.int(1), hole));
        let id = Typ.rep_id(hole);
        let raw =
          TermData.extreme_measures(
            id,
            before.syntax.term_data,
            before.syntax.measured,
          )
          |> Option.value_exn;
        let shown =
          TermData.extreme_measures(
            id,
            editor.syntax.term_data,
            editor.syntax.measured,
          )
          |> Option.value_exn;
        check(
          int,
          "Int occupies three columns",
          3,
          snd(shown).col - fst(shown).col,
        );
        check(
          int,
          "source hole occupies one column",
          1,
          snd(raw).col - fst(raw).col,
        );
      },
    ),
    test_case(
      "Applying and switching candidates retains alternatives",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let (_, editor, st) = setup(uses(hole));
        check(
          list(string),
          "alternatives",
          ["Bool", "Int"],
          texts(entry(hole, editor)),
        );
        let (first, first_st) = choose(hole, 0, editor, st);
        check(
          list(string),
          "alternatives survive application",
          ["Bool", "Int"],
          texts(entry(hole, first)),
        );
        check(
          bool,
          "type is now written",
          true,
          Option.is_some(entry(hole, first).applied),
        );
        let (second, _) = choose(hole, 1, first, first_st);
        check(
          list(string),
          "alternatives survive switching",
          ["Bool", "Int"],
          texts(entry(hole, second)),
        );
        check(
          option(int),
          "second choice selected",
          Some(1),
          entry(hole, second).selected,
        );
        check(
          bool,
          "checking observes the selected type",
          true,
          Typ.fast_equal(
            entry(hole, second).applied |> Option.value_exn,
            Statics.Map.lookup_typ(
              Typ.rep_id(hole),
              statics(second.state.zipper).info_map,
            )
            |> Option.value_exn
            |> (i => i.user_term),
          ),
        );
      },
    ),
    test_case(
      "Surrounding edits refresh candidates from the original hole",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let (_, editor, st) = setup(uses(hole));
        let (chosen, _) = choose(hole, 0, editor, st);
        let applied = entry(hole, chosen).applied |> Option.value_exn;
        let changed =
          F.Exp.let_(
            F.Pat.asc(F.Pat.var("x"), applied),
            F.Exp.empty_hole(),
            F.Exp.asc(F.Exp.var("x"), F.Typ.string()),
          );
        let seg =
          ExpToSegment.exp_to_segment(
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            changed,
          );
        let editor = Editor.Model.mk(~root=Sort.Exp, Zipper.unzip(seg));
        let editor = {
          ...editor,
          syntax: {
            ...editor.syntax,
            inferred_types: chosen.syntax.inferred_types,
          },
        };
        let (editor, _) = calculate(editor);
        check(
          list(string),
          "new context supplies String",
          ["String"],
          texts(entry(hole, editor)),
        );
      },
    ),
    test_case(
      "Compound choices preserve the dropdown anchor",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let exp =
          F.Exp.asc(
            F.Exp.fn(
              F.Pat.asc(F.Pat.var("x"), F.Typ.int()),
              F.Exp.bool(true),
              None,
              None,
            ),
            hole,
          );
        let (_, editor, st) = setup(exp);
        let (chosen, st) = choose(hole, 0, editor, st);
        check(
          bool,
          "anchor still has its written annotation",
          true,
          Option.is_some(
            Statics.Map.lookup_typ(Typ.rep_id(hole), st.info_map),
          ),
        );
        check(
          bool,
          "record retained",
          true,
          Option.is_some(entry(hole, chosen).applied),
        );
        check(
          list(string),
          "candidate retained",
          ["Int -> Bool"],
          texts(entry(hole, chosen)),
        );
      },
    ),
    test_case(
      "Applying a sum freshens constructor IDs and retains its anchor",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let variant = name =>
          ConstructorMap.Variant(
            name,
            ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
            None,
          );
        let sum = F.Typ.sum([variant("A"), variant("B")]);
        let exp =
          F.Exp.let_(
            F.Pat.asc(F.Pat.var("x"), hole),
            F.Exp.empty_hole(),
            F.Exp.asc(F.Exp.var("x"), sum),
          );
        let (_, editor, st) = setup(exp);
        let (chosen, _) = choose(hole, 0, editor, st);
        let seen = Stdlib.Hashtbl.create(32);
        let duplicate = ref(false);
        Zipper.unselect_and_zip(chosen.state.zipper)
        |> List.iter(~f=piece => {
             let _ =
               Base.map_piece(
                 ~f_piece=
                   (continue, piece) => {
                     switch (piece) {
                     | Tile(t) =>
                       List.iter(
                         t.shards,
                         ~f=shard => {
                           let key = (t.id, shard);
                           if (Stdlib.Hashtbl.mem(seen, key)) {
                             duplicate := true;
                           };
                           Stdlib.Hashtbl.replace(seen, key, ());
                         },
                       )
                     | _ => ()
                     };
                     continue(piece);
                   },
                 piece,
               );
             ();
           });
        check(
          bool,
          "inserted constructors do not share source IDs",
          false,
          duplicate^,
        );
        check(
          bool,
          "sum choice retains original hole anchor",
          true,
          Option.is_some(entry(hole, chosen).applied),
        );
      },
    ),
    test_case(
      "Explicit projectors use the same application path",
      `Quick,
      () => {
        let inner = F.Typ.empty_hole();
        let (module P) = ProjectorInit.to_module(TypeHole);
        let projected =
          F.Typ.projector(
            {
              kind: TypeHole,
              model: P.init(Typ(inner)) |> Option.value_exn,
            },
            inner,
          );
        let (_, editor, st) = setup(F.Exp.asc(F.Exp.int(1), projected));
        check(
          bool,
          "no duplicate automatic display",
          false,
          InferredTypes.visible(entry(projected, editor)),
        );
        let (chosen, _) = choose(projected, 0, editor, st);
        check(
          bool,
          "choice survives removal of projector syntax",
          true,
          Option.is_some(entry(projected, chosen).applied),
        );
      },
    ),
  ],
);
