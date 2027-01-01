open Alcotest;
open Haz3lcore;
open Language;

let program = "let y : Int = true in y";

let zipper = (~program=program, ()): Zipper.t => {
  let typed =
    Test_Indication.perform(
      Zipper.init(),
      Test_Indication.string_to_ltr_actions(program),
    );
  Test_Indication.perform(typed, Test_Indication.mv_l(8));
};

let statics_of = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings=CoreSettings.on,
    ~is_dynamic_term=false,
    ~stitch=t => t,
    ~root=Exp,
    z,
  );

let toggle = (side: Action.statics_side, z: Zipper.t): Zipper.t =>
  switch (
    Perform.go(
      ~settings=CoreSettings.on,
      ~statics=statics_of(z),
      ~syntax=CachedSyntax.init(z),
      ~root=Exp,
      Probe(ToggleStaticsSide(side)),
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => z
  | Error(err) => fail(Action.Failure.show(err))
  };

let cycle = (z: Zipper.t): Zipper.t =>
  ProbePerform.go(
    ~statics=statics_of(z),
    ~syntax=CachedSyntax.init(z),
    CycleStatics,
    z,
  );

let statics_models = (z: Zipper.t): list(string) =>
  List.filter_map(z.refractors.manuals, ~f=((_, entry: Refractors.entry)) =>
    switch (entry.kind) {
    | Statics => Some(entry.model)
    | _ => None
    }
  );

let indicated_info = (z: Zipper.t): Info.t =>
  switch (Indicated.index(z)) {
  | Some(id) =>
    switch (Statics.Map.lookup(id, statics_of(z).info_map)) {
    | Some(info) => info
    | None => fail("no info at the caret")
    }
  | None => fail("no indicated term")
  };

let typ = testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

let tests = (
  "StaticsSideProbe",
  [
    test_case("the caret is on true", `Quick, () =>
      check(
        bool,
        "true",
        true,
        switch (indicated_info(zipper())) {
        | InfoExp({ user_term: { term: Atom(Bool(true)), _ }, _ }) => true
        | _ => false
        },
      )
    ),
    test_case("the has probe opens on the self type", `Quick, () =>
      check(
        list(string),
        "models",
        [TypeProj.encode([TypeProj.mk(Self)])],
        statics_models(toggle(Has, zipper())),
      )
    ),
    test_case("the expects probe opens on the expected type", `Quick, () =>
      check(
        list(string),
        "models",
        [TypeProj.encode([TypeProj.mk(Expected)])],
        statics_models(toggle(Expects, zipper())),
      )
    ),
    test_case("both sides probe together", `Quick, () =>
      check(
        list(string),
        "models",
        [TypeProj.encode([TypeProj.mk(Self), TypeProj.mk(Expected)])],
        statics_models(zipper() |> toggle(Has) |> toggle(Expects)),
      )
    ),
    test_case("the same side again removes it", `Quick, () =>
      check(
        list(string),
        "models",
        [],
        statics_models(zipper() |> toggle(Expects) |> toggle(Expects)),
      )
    ),
    test_case(
      "the cycle passes expected, self and dynamic, then removes",
      `Quick,
      () => {
        let one = cycle(zipper());
        let two = cycle(one);
        let three = cycle(two);
        check(
          list(list(string)),
          "models",
          [
            [TypeProj.encode([TypeProj.mk(Expected)])],
            [TypeProj.encode([TypeProj.mk(Self)])],
            [TypeProj.encode([TypeProj.mk(Dynamic)])],
            [],
          ],
          List.map([one, two, three, cycle(three)], ~f=statics_models),
        );
      },
    ),
    test_case(
      "a binder has only the type its surroundings give it", `Quick, () =>
      List.iter(
        ["let pt : Int = 1 in pt", "let xy = true in xy"],
        ~f=program => {
          let typed =
            Test_Indication.perform(
              Zipper.init(),
              Test_Indication.string_to_ltr_actions(program),
            );
          let z =
            Test_Indication.perform(
              typed,
              Test_Indication.mv_l(String.length(program) - 5),
            );
          switch (indicated_info(z)) {
          | InfoPat({ cls: Pat(Var), _ }) => ()
          | _ => fail("the caret is not on the binder")
          };
          let expected = [TypeProj.encode([TypeProj.mk(Expected)])];
          check(
            list(string),
            "asking for its own type",
            expected,
            statics_models(toggle(Has, z)),
          );
          check(
            list(list(string)),
            "cycle",
            [expected, [TypeProj.encode([TypeProj.mk(Dynamic)])], []],
            List.map(
              [cycle(z), cycle(cycle(z)), cycle(cycle(cycle(z)))],
              ~f=statics_models,
            ),
          );
        },
      )
    ),
    test_case(
      "a dynamic probe can be removed",
      `Quick,
      () => {
        let z = zipper() |> cycle |> cycle |> cycle;
        let id = Option.value_exn(Indicated.index(z));
        check(
          list(string),
          "models",
          [],
          statics_models(ProbePerform.remove_dynamic_type(id, z)),
        );
      },
    ),
    test_case(
      "the two sides read the has and expected types",
      `Quick,
      () => {
        let info = indicated_info(zipper());
        check(
          option(typ),
          "self",
          Some(Typ.temp(Atom(Bool))),
          TypeProj.self_ty(info),
        );
        check(
          option(typ),
          "expected",
          Some(Typ.temp(Atom(Int))),
          TypeProj.expected_ty(info),
        );
      },
    ),
  ],
);
