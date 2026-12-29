/* Independent tests prepared for #3607 on origin/finish/modules-solid.
   Covers module-member editing cases for MakeTerm incremental reuse:
   reloaded member lists (09af36eaa0), members ending in collections/nested
   modules (d05ee096c3), settled hole IDs across regrouts (5b16ce358c), and
   root-sort switches. Left out of test/haz3ltest.re until #3607 lands. */
open Alcotest;
open Haz3lcore;
open Poly;

let same = (x, y) => compare(x, y) == 0;

let require = (what, holds) =>
  if (!holds) {
    fail(what);
  };

let act_exn = (~root: Sort.t, z: Zipper.t, a: Action.t): Zipper.t =>
  switch (
    Perform.go(
      ~settings=Language.CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z') => z'
  | Error(_) => fail("action failed: " ++ Action.show(a))
  };

let caret_at = (~root: Sort.t, marked: string): Zipper.t => {
  let (before, after) =
    switch (String.lsplit2(marked, ~on='|')) {
    | Some(pair) => pair
    | None => fail("expected '|' caret marker in: " ++ marked)
    };
  let plain = before ++ after;
  let z =
    Parser.to_zipper(~root, plain)
    |> Option.value_or_thunk(~default=() =>
         fail("failed to parse: " ++ plain)
       );
  let z = act_exn(~root, z, Move(Start));
  Fn.apply_n_times(
    ~n=String.length(before),
    z => act_exn(~root, z, Move(Local(Right, ByChar))),
    z,
  );
};

let records_agree = (name: string, a: MakeTerm.t, b: MakeTerm.t): unit => {
  require(name ++ ": term", same(a.term, b.term));
  require(name ++ ": terms", Id.Map.equal(same, a.terms, b.terms));
  require(
    name ++ ": term_data",
    Id.Map.equal(same, a.term_data, b.term_data),
  );
  require(
    name ++ ": projectors",
    Id.Map.equal(same, a.projectors, b.projectors),
  );
  require(
    name ++ ": projector_list",
    same(a.projector_list, b.projector_list),
  );
};

let check_zipper = (name: string, ~root: Sort.t, z: Zipper.t): unit => {
  let (mt, snap) = MakeTerm.from_zip_for_sem_with_completion(z, ~root);
  let whole = MakeTerm.go_impl(snap.completed);
  records_agree(name, whole, mt);
};

/* 09af36eaa0: Changing the first member of a saved literal preserves the
   entries of the others, even if the editor rebuilt the list of pieces. */
let saved_members = () =>
  List.iter(
    [
      (Sort.Mod, "let a={|1;2}"),
      (Sort.Mod, "module A={|1;2}"),
      (Sort.Exp, "let a={|1;2} in 0"),
      (Sort.Exp, "module A={|1;let y=2} in 0"),
    ],
    ~f=((root, src)) => {
      let z = caret_at(~root, src);
      check_zipper("before " ++ src, ~root, z);
      let z' = act_exn(~root, z, Action.Insert("x"));
      let printed =
        Printer.of_segment(~holes="?", Zipper.unselect_and_zip(z'));
      require(
        "inserted x before 1",
        String.is_substring(printed, ~substring="x1;"),
      );
      check_zipper("after " ++ src, ~root, z');
    },
  );

/* d05ee096c3: Members ending in lists, cases, or nested modules keep valid
   term/term_data maps after editing another member. */
let inline_collections = () =>
  List.iter(
    [
      (Sort.Exp, "module M = {\n  let a = [1, 2];\n  let b = |3\n} in M.a"),
      (
        Sort.Exp,
        "module M = {\n  module N = { let x = 1 };\n  let b = |2\n} in M.N.x",
      ),
    ],
    ~f=((root, src)) => {
      let z = caret_at(~root, src);
      check_zipper("before " ++ src, ~root, z);
      let z' = act_exn(~root, z, Action.Insert("9"));
      check_zipper("after " ++ src, ~root, z');
    },
  );

/* 5b16ce358c: A second regrout over a settled hole keeps MakeTerm coherent. */
let settled_hole_second_regrout = () => {
  let z =
    caret_at(
      ~root=Exp,
      "module M = {\n  let a = 1;\n  let b = |;\n  let c = 3\n} in M.c",
    );
  let z1 = Zipper.remold_regrout(Left, ~root=Exp, z);
  let z2 = Zipper.remold_regrout(Left, ~root=Exp, z1);
  check_zipper("after second regrout", ~root=Exp, z2);
};

let tests = (
  "Prep3607",
  [
    test_case("reloaded member list (09af36eaa0)", `Quick, saved_members),
    test_case(
      "members ending in collections/nested modules (d05ee096c3)",
      `Quick,
      inline_collections,
    ),
    test_case(
      "settled hole on second regrout (5b16ce358c)",
      `Quick,
      settled_hole_second_regrout,
    ),
  ],
);
