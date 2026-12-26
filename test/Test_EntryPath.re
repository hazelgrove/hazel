open Alcotest;
open Haz3lcore;
open Language;
open OutlineHarness;

/* Read definitions from the parser's term, independently of item spans
   and the outline's lookup of a head in the tile map. The order of
   visiting siblings in map_term is unspecified, so take source order
   from the pieces. */
let required = (seg, term) => {
  let ids = ref(Id.Set.empty);
  let add = id => ids := Id.Set.add(ids^, id);
  let f_exp = (go, e: Exp.t) => {
    switch (e.term) {
    | Let(_)
    | TyAlias(_)
    | ModuleExp(_)
    | Theorem(_)
    | Test(_)
    | HintedTest(_)
    | Use(_) => add(Exp.rep_id(e))
    | _ => ()
    };
    go(e);
  };
  let f_mod = (go, m: Mod.t) => {
    switch (m.term) {
    | ModLet(_)
    | ModType(_)
    | ModuleMod(_) => add(Mod.rep_id(m))
    | _ => ()
    };
    go(m);
  };
  ignore(Exp.map_term(~f_exp, ~f_mod, term));
  List.filter(Segment.ids(seg), ~f=Id.Set.mem(ids^));
};

let check_locations = seg => {
  let rows = Outline.build(Outline.create(), seg);
  let entries = flatten(rows);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let expected = required(seg, MakeTerm.go(seg).term);
  let actual =
    List.filter_map(entries, ~f=(r: Outline.entry) =>
      switch (r.kind) {
      | Statement
      | Result => None
      | _ => Some(r.id)
      }
    );
  let z = Zipper.unzip(seg);
  let jumps = (r: Outline.entry) =>
    switch (Move.jump_to_tile(z, r.id)) {
    | Some(z) =>
      let marked = List.last(EntryPath.at_caret(paths, z));
      let (left, right) = Zipper.generalized_neighbors(z);
      List.exists(
        [left, right],
        ~f=Option.exists(~f=p => Id.equal(Piece.id(p), r.id)),
      )
      && Option.exists(marked, ~f=m => Id.equal(m.id, r.id));
    | None => false
    };
  if (!List.equal(Id.equal, expected, actual)) {
    let ids = xs => String.concat(~sep=", ", List.map(xs, ~f=Id.str8));
    QCheck.Test.fail_reportf(
      "parsed %s\nrows %s\n%s",
      ids(expected),
      ids(actual),
      show(rows),
    );
  } else {
    switch (List.find(entries, ~f=r => !jumps(r))) {
    | None => true
    | Some(r) =>
      QCheck.Test.fail_reportf("cannot reach %s in %s", r.label, show(rows))
    };
  };
};

let after_dot = () => {
  let seg = CorpusUtil.seg_of("x.test true end");
  let rows = Outline.build(Outline.create(), seg);
  check(string, "a test at a missing label", "result [test]", show(rows));
  check(bool, "jump", true, check_locations(seg));
};

let locations =
  QuickAndSlow.law(
    ~quick=12,
    ~count=500,
    "one row per parsed definition, member, use and test, in order, with a working jump",
    QCheck_Util.arb_program(),
    e =>
    check_locations(of_exp(e))
  );

let repeated = () => {
  let rows = of_text("let x = 1 in let x = { let x = 2; let x = 3 } in x");
  let index = EntryPath.update(EntryPath.empty, rows);
  let rec check_level = (above, rows) =>
    List.iter(
      rows,
      ~f=(e: Outline.entry) => {
        let path = above @ [e];
        check(
          bool,
          e.label,
          true,
          List.equal(phys_equal, path, EntryPath.of_piece(index, e.id)),
        );
        check_level(path, e.children);
      },
    );
  check_level([], rows);
};

let tests = (
  "EntryPath",
  [
    test_case("a test after a dot", `Quick, after_dot),
    test_case("repeated names have their own paths", `Quick, repeated),
  ]
  @ locations,
);
