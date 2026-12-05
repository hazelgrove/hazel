open Alcotest;
open Language;
open Haz3lcore;

module F = IdTagged.FreshGrammar;

let tests = (
  "Inference.Projector",
  [
    test_case(
      "Wrapped type holes retain their inferred type",
      `Quick,
      () => {
        let hole = F.Typ.empty_hole();
        let (module P) = ProjectorInit.to_module(TypeHole);
        let model = P.init(Typ(hole)) |> Option.value_exn;
        let projected =
          F.Typ.projector(
            {
              kind: TypeHole,
              model,
            },
            hole,
          );
        let (statics, elaborated) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            F.Exp.asc(F.Exp.int(1), projected),
          );
        let syntax =
          ProjectorInfo.utility.term_to_seg(~inline=true, Typ(projected));
        let projector =
          List.find_map(
            ~f=
              fun
              | Base.Projector(p) => Some(p)
              | _ => None,
            syntax,
          )
          |> Option.value_exn;
        let info =
          ProjectorInfo.mk_info(
            projector,
            ~sample_focus=Sample.Focus.init,
            ~statics,
            ~dynamics=Dynamics.Map.empty,
            ~elaborated=Some(elaborated),
          );
        switch (info.inference) {
        | Some(Single(ty)) =>
          check(Test_Inference.typ, "Int in projector", F.Typ.int(), ty)
        | _ => fail("Type-hole projector did not receive its inference")
        };
        switch (MakeTerm.for_projection(syntax)) {
        | Some(
            Typ({
              term: Projector({kind: TypeHole, _}, {term: Unknown(_), _}),
              _,
            }),
          ) =>
          ()
        | _ => fail("The inferred-type projector did not roundtrip as a type")
        };
      },
    ),
    test_case(
      "An empty set of candidates remains navigable",
      `Quick,
      () => {
        let info: ProjectorBase.info = {
          id: Id.invalid,
          syntax: [],
          statics: None,
          inference: Some(Many(lazy([]))),
          dynamics: None,
          elaborated: None,
          utility: ProjectorInfo.utility,
        };
        let (module P) = ProjectorInit.to_module(TypeHole);
        let model = P.init(Any()) |> Option.value_exn;
        let result = P.update(model, info, "(MoveCursor 1)");
        check(string, "no division by zero", model, result);
      },
    ),
  ],
);
