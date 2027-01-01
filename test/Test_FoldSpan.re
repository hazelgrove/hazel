/* Folding a selection, and parsing and drawing what a fold hides. */

open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let parse = (src: string): Zipper.t =>
  switch (Parser.to_zipper(~root=Exp, src)) {
  | Some(z) => z
  | None => fail("could not parse " ++ src)
  };

let printed = (z: Zipper.t): string =>
  z
  |> Zipper.unselect_and_zip
  |> Printer.of_segment(
       ~holes="_",
       ~projector_to_segment=_ => [Piece.mk_grout(Convex)],
       _,
     )
  |> String.filter(~f=c => c != '\n');

let term = (z: Zipper.t): Exp.t =>
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let program = (z: Zipper.t): Exp.t =>
  term(
    Zipper.unzip(fst(FoldSpan.unfold_all(Zipper.unselect_and_zip(z)))),
  );

let nested = (z: Zipper.t): bool => {
  let rec within = (~folded: bool, seg: Segment.t): bool =>
    List.exists(seg, ~f=p =>
      switch (p) {
      | Piece.Projector({ kind: Fold, _ } as pr) =>
        folded || within(~folded=true, FoldRegion.contents(pr))
      | Projector(pr) => within(~folded, FoldRegion.contents(pr))
      | Tile(t) => List.exists(t.children, ~f=within(~folded))
      | Grout(_)
      | Secondary(_) => false
      }
    );
  within(~folded=false, Zipper.unselect_and_zip(z));
};

let act = (action: Action.project, z: Zipper.t): Zipper.t => {
  let syntax = CachedSyntax.init(z);
  switch (
    ProjectorPerform.go(
      syntax.term_data,
      action,
      z,
      syntax.projector_list,
      [],
      ~elaborated=term(z),
      ~root=Exp,
    )
  ) {
  | Ok(z) => z
  | Error(_) => fail("nothing to fold at the caret")
  };
};

let steps = (name, ~at: string, src, expected: list(string)) =>
  test_case(
    name,
    `Quick,
    () => {
      let start = parse(src);
      let rec find = (seg: Segment.t): option(Id.t) =>
        List.find_map(seg, ~f=p =>
          switch (p) {
          | Piece.Tile(t) when List.hd(Tile.label(t)) == Some(at) =>
            Some(t.id)
          | Tile(t) => List.find_map(t.children, ~f=find)
          | _ => None
          }
        );
      let z =
        find(Zipper.unselect_and_zip(start))
        |> Option.bind(~f=Move.jump_to_side_of_id(Left, start))
        |> Option.value_exn;
      let _ =
        List.fold(
          expected,
          ~init=z,
          ~f=(z, shown) => {
            let z = act(SetIndicated(Specific(Fold)), z);
            check(string, "shown", shown, printed(z));
            check(bool, "no fold inside a fold", false, nested(z));
            check(
              bool,
              "same program",
              true,
              Exp.fast_equal(program(start), program(z)),
            );
            z;
          },
        );
      ();
    },
  );

let selects = (name, src, expected: list(string)) =>
  test_case(
    name,
    `Quick,
    () => {
      let start = Test_Editing.parse_zipper(src);
      let _ =
        List.fold(
          expected,
          ~init=start,
          ~f=(z, shown) => {
            let z = act(SetIndicated(Specific(Fold)), z);
            check(string, "shown", shown, printed(z));
            check(bool, "no fold inside a fold", false, nested(z));
            check(
              bool,
              "same program",
              true,
              Exp.fast_equal(program(start), program(z)),
            );
            let syntax = CachedSyntax.init(z);
            List.iter(
              FoldRegion.flatten(Zipper.unselect_and_zip(z)).regions, ~f=pr =>
              check(
                bool,
                "the folded code has a place on screen",
                true,
                Option.is_some(
                  Option.bind(FoldRegion.head(pr), ~f=id =>
                    TermData.extreme_measures(
                      id,
                      syntax.term_data,
                      syntax.measured,
                    )
                  ),
                ),
              )
            );
            let (_, _, kept) =
              ProjectorPerform.revalidate_projectors_in_segment(
                z,
                Zipper.unselect_and_zip(z),
              );
            check(bool, "stays folded", false, kept);
            z;
          },
        );
      ();
    },
  );

let absorbs = (name, src, ~over: int, expected: list(string)) =>
  test_case(
    name,
    `Quick,
    () => {
      let start = parse(src);
      let rec first = (seg: Segment.t): option(Id.t) =>
        List.find_map(seg, ~f=p =>
          switch (p) {
          | Piece.Projector(pr) => Some(pr.id)
          | Tile(t) => List.find_map(t.children, ~f=first)
          | _ => None
          }
        );
      let selected =
        first(Zipper.unselect_and_zip(start))
        |> Option.bind(~f=Move.jump_to_side_of_id(Left, start))
        |> Fn.apply_n_times(~n=over, Option.bind(~f=Zipper.select(Right)))
        |> Option.value_exn;
      let _ =
        List.fold(
          expected,
          ~init=selected,
          ~f=(z, shown) => {
            let z = act(SetIndicated(Specific(Fold)), z);
            check(string, "shown", shown, printed(z));
            check(bool, "no fold inside a fold", false, nested(z));
            check(
              bool,
              "same program",
              true,
              Exp.fast_equal(program(start), program(z)),
            );
            z;
          },
        );
      ();
    },
  );

let span_tests = [
  selects(
    "tuple items",
    "(1, 2, §3, 4¦)",
    ["(1, 2, _)", "(1, 2, 3, 4)", "(1, 2, _)"],
  ),
  selects("list items", "[1, §2, 3, 4¦]", ["[1, _]", "[1, 2, 3, 4]"]),
  selects("items with their comma", "(1, 2§, 3, 4¦)", ["(1, 2_)"]),
  selects("arguments", "f(§1, 2¦, 3)", ["f(_, 3)"]),
  selects("all the items", "f(§1, 2¦)", ["f(_)"]),
  selects("a span that is not a term", "§1 + 2¦ * 3", ["_ * 3"]),
  selects("a span inside a sum", "1 + §2 + 3¦", ["1 + _"]),
  selects("an operator and its operand", "1 §+ 2¦ + 3", ["1 _ + 3"]),
  selects("a whole term", "1 + §2 * 3¦", ["1 + _", "1 + 2 * 3", "1 + _"]),
  selects("a cut bracket grows", "(1, (2, §3), 4¦, 5)", ["(1, _, 5)"]),
  selects("a cut name grows", "ab§c + de¦f * 2", ["_ * 2"]),
  selects(
    "a definition header",
    "let x = 1 in §let y = 2 in¦ x + y",
    [
      "let x = 1 in _ x + y",
      "let x = 1 in let y = 2 in x + y",
      "let x = 1 in _ x + y",
    ],
  ),
  selects(
    "two definition headers",
    "§let x = 1 in let y = 2 in¦ x + y",
    ["_ x + y", "let x = 1 in let y = 2 in x + y"],
  ),
  selects(
    "case arms",
    "case 1 | 1 => 2 §| 2 => 3 | 3 => 4¦ end",
    ["case 1 | 1 => 2 _ end", "case 1 | 1 => 2 | 2 => 3 | 3 => 4 end"],
  ),
  selects(
    "constructors",
    "type T = A + §B + C¦ in 1",
    ["type T = A + _ in 1"],
  ),
  selects(
    "pattern items",
    "let (a, §b, c¦) = (1, 2, 3) in a",
    ["let (a, _) = (1, 2, 3) in a"],
  ),
  absorbs(
    "folded items fold together",
    "(^^fold(1), ^^fold(2), ^^fold(3))",
    ~over=7,
    ["(_)", "(1, 2, 3)"],
  ),
  absorbs(
    "folds among other items",
    "(^^fold(1), 2, ^^fold(3), 4)",
    ~over=7,
    ["(_, 4)", "(1, 2, 3, 4)"],
  ),
];

let term_tests = [
  steps(
    ~at="let",
    "a definition folds with its body",
    "1 + (let a = 2 in a)",
    ["1 + (_)", "1 + (let a = 2 in a)"],
  ),
  steps(
    ~at="let",
    "a fold takes in the folds inside it",
    "1 + (let ^^fold(a) = ^^fold(2) in a)",
    ["1 + (_)", "1 + (let a = 2 in a)"],
  ),
  steps(
    ~at="1",
    "any other term folds",
    "let a = 1 in a",
    ["let a = _ in a", "let a = 1 in a"],
  ),
];

let folded = (src: string): Zipper.t =>
  act(SetIndicated(Specific(Fold)), Test_Editing.parse_zipper(src));

let first_region = (z: Zipper.t): Base.projector =>
  switch (FoldRegion.flatten(Zipper.unselect_and_zip(z)).regions) {
  | [pr, ..._] => pr
  | [] => fail("no region fold")
  };

let edit_tests = [
  test_case(
    "backspace after a span that is not a term opens it",
    `Quick,
    () => {
      let z = folded("1 §+ 2¦ + 3");
      let after =
        Move.jump_to_side_of_id(Right, z, first_region(z).id)
        |> Option.value_exn;
      switch (Triggers.destruct(after)) {
      | Some(z) => check(string, "opened", "1 + 2 + 3", printed(z))
      | None => fail("nothing was deleted")
      };
    },
  ),
  test_case(
    "a label keeps its sort beside a fold that hides its =",
    `Quick,
    () => {
      let seg = Zipper.unselect_and_zip(folded("(a §= 1, b =¦ 2)"));
      let sort_of_a =
        Segment.remold_deep(seg, Exp)
        |> EditingPrelude.find_tiles(t => Tile.has_label(t, ["a"]))
        |> List.map(~f=(t: Tile.t) => Sort.show(t.sort));
      check(list(string), "sorts", [Sort.show(Label)], sort_of_a);
    },
  ),
  test_case("lone brackets are no span", `Quick, () =>
    check(
      bool,
      "refused",
      true,
      Option.is_none(
        FoldSpan.fold_selection(
          Select.all(Zipper.unzip(Zipper.unselect_and_zip(parse(")(")))),
        ),
      ),
    )
  ),
];

let probe_tests = {
  let id_of = (z: Zipper.t, name: string): Id.t => {
    let (info_map, _) =
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Int)),
        MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
      );
    Id.Map.to_alist(info_map)
    |> List.find_map(~f=((id, info)) =>
         switch (info) {
         | Info.InfoExp({ user_term: { term: Var(x), _ }, _ })
             when String.equal(x, name) =>
           Some(id)
         | _ => None
         }
       )
    |> Option.value_exn;
  };
  let probed = (names, z) =>
    List.fold(names, ~init=z, ~f=(z, name) =>
      ZipperBase.add_manual(id_of(z, name), Probe, z)
    );
  let only_fold = (z: Zipper.t): Base.projector =>
    Id.Map.data(CachedSyntax.init(z).projectors)
    |> List.find_exn(~f=(pr: Base.projector) =>
         ProjectorCore.Kind.equal(pr.kind, Fold)
       );
  let hidden = (z: Zipper.t): int =>
    List.length(
      ProjectorInfo.hidden_probes(
        ~refractors=Id.Map.of_list(z.refractors.manuals),
        only_fold(z),
      ),
    );
  let placed = (z: Zipper.t): list(bool) => {
    let syntax = CachedSyntax.init(z);
    List.map(z.refractors.manuals, ~f=((id, _)) =>
      Option.is_some(Web.RefractorView.measurement_of_term(id, syntax))
    );
  };
  let fold = act(SetIndicated(Specific(Fold)));
  let at = (name, z: Zipper.t) =>
    Move.jump_to_side_of_id(Left, z, id_of(z, name)) |> Option.value_exn;
  [
    test_case(
      "folding a probed term folds the term and keeps its probe",
      `Quick,
      () => {
        let z = parse("let a = 1 in a") |> probed(["a"]);
        let z = fold(at("a", z));
        check(int, "hidden", 0, hidden(z));
        check(list(bool), "placed", [true], placed(z));
        check(
          bool,
          "on the fold",
          true,
          List.Assoc.mem(
            z.refractors.manuals,
            only_fold(z).id,
            ~equal=Id.equal,
          ),
        );
        let z = act(RemoveIndicated, z);
        check(list(bool), "placed again", [true], placed(z));
        check(
          bool,
          "on the term",
          true,
          List.Assoc.mem(
            z.refractors.manuals,
            id_of(z, "a"),
            ~equal=Id.equal,
          ),
        );
      },
    ),
    test_case("a fold counts the probes inside it", `Quick, () =>
      List.iter(
        [
          ("let a = 1 in let b = 2 in §(a, b)¦", 2),
          ("let a = 1 in let b = 2 in §(a, 3)¦ ; b", 1),
          ("let a = 1 in §let b = a in¦ b", 1),
          ("let a = 1 in let b = 2 in §(3, 4)¦ ; a + b", 0),
        ],
        ~f=((src, expected)) => {
          let z = folded(src);
          check(int, src, expected, hidden(probed(["a", "b"], z)));
        },
      )
    ),
    test_case(
      "a probe in a fold within a fold is counted",
      `Quick,
      () => {
        let z =
          parse("let a = 1 in (2, ^^fold((3, ^^fold((a)))))")
          |> probed(["a"]);
        check(
          int,
          "outer",
          1,
          Id.Map.data(CachedSyntax.init(z).projectors)
          |> List.map(~f=pr =>
               List.length(
                 ProjectorInfo.hidden_probes(
                   ~refractors=Id.Map.of_list(z.refractors.manuals),
                   pr,
                 ),
               )
             )
          |> List.reduce_exn(~f=max),
        );
      },
    ),
  ];
};

let tests = (
  "FoldSpan",
  [
    test_case(
      "the cursor on a region fold is on what it folds",
      `Quick,
      () => {
        let z = folded("§let x = 1 in¦ 3");
        let pr = first_region(z);
        let at =
          switch (Move.jump_to_side_of_id(Left, z, pr.id)) {
          | Some(z) => z
          | None => fail("cannot reach the fold")
          };
        check(
          bool,
          "index",
          true,
          Indicated.index(at) == Piece.region_head(pr),
        );
        let (map, _) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            term(z),
          );
        check(
          bool,
          "let expression",
          true,
          switch (Option.bind(Indicated.ci_of(at, map), ~f=Info.any_of)) {
          | Some(Exp(e)) =>
            switch (Exp.term_of(e)) {
            | Let(_) => true
            | _ => false
            }
          | _ => false
          },
        );
      },
    ),
    test_case(
      "opening a region opens everything in it",
      `Quick,
      () => {
        let z = folded("§let a = 1 in let b = 2 in¦ 3");
        let pr = first_region(z);
        let at_region =
          Move.jump_to_side_of_id(Left, z, pr.id) |> Option.value_exn;
        let syntax = CachedSyntax.init(at_region);
        List.iter(
          [Action.SetIndicated(Specific(Fold)), RemoveIndicated], ~f=action =>
          switch (
            ProjectorPerform.go(
              syntax.term_data,
              action,
              at_region,
              syntax.projector_list,
              [],
              ~elaborated=term(at_region),
              ~root=Exp,
            )
          ) {
          | Ok(z) =>
            check(
              string,
              "opened",
              "let a = 1 in let b = 2 in 3",
              printed(z),
            )
          | Error(_) => fail("the region did not open")
          }
        );
      },
    ),
    test_case(
      "an error folded away is marked on its fold",
      `Quick,
      () => {
        let z = folded("let a = 1 in §let b = 1 + true in let c = 2 in¦ a");
        let pr = first_region(z);
        let (info_map, _) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            term(z),
          );
        let measured = CachedSyntax.init(z).measured;
        let errors = Statics.Map.error_ids(info_map);
        check(bool, "there is an error", false, errors == []);
        check(
          bool,
          "marked on the fold",
          true,
          List.for_all(errors, ~f=id =>
            ErrorSites.located(~info_map, ~measured, id) == Some(pr.id)
          ),
        );
      },
    ),
  ]
  @ term_tests
  @ span_tests
  @ edit_tests
  @ probe_tests,
);
