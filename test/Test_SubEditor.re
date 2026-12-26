open Util;
open Alcotest;
open Haz3lcore;
open Action;

/* A splice's sub-editor, a view of the main editor through one splice.
 *
 * core2's tests of this module test SubEditor.Target, the trimming of
 * separators and the confinement of edits to a region: those are for regions
 * carved out of a host tile, for the proof stepper, which this branch's
 * SubEditor does not have. What is here tests what it does: a view of a
 * table's cell, which draws the caret only when it is in that cell, and
 * which sends a point in its own frame as a point in the splice. */

module SubEditor = Web.SubEditor;

let table = (): Zipper.t =>
  Test_Editing.perform(
    Test_Editing.mk_zipper("[(a=1, b=2), (a=3, b=4)]¦"),
    [Project(SetIndicated(Specific(Table)))],
  );

let splice_ids = (z: Zipper.t): list(Id.t) =>
  Segment.splices(Zipper.unselect_and_zip(z))
  |> List.map(~f=(s: Base.splice) => s.id);

let editor = (z: Zipper.t): Editor.t => Editor.Model.mk(z, ~root=Exp);

let sub = (z: Zipper.t, id: Id.t): SubEditor.t =>
  switch (SubEditor.mk(editor(z), id)) {
  | Some(sub) => sub
  | None => fail("no sub-editor for a cell")
  };

let into = (z: Zipper.t, n: int, col: int): Zipper.t =>
  Test_Editing.perform(
    z,
    [
      Move(
        SplicePoint(
          List.nth_exn(splice_ids(z), n),
          Point.{
            row: 0,
            col,
          },
        ),
      ),
    ],
  );

let text = (seg: Segment.t): string =>
  Printer.of_segment(~holes="?", ~refractors=[], seg);

let test_mk = () => {
  let z = table();
  check(int, "cells", 4, List.length(splice_ids(z)));
  List.iter(splice_ids(z), ~f=id =>
    check(
      bool,
      "a sub-editor for each cell",
      true,
      Option.is_some(SubEditor.mk(editor(z), id)),
    )
  );
  check(
    bool,
    "none for what is no splice",
    true,
    Option.is_none(SubEditor.mk(editor(z), Id.mk())),
  );
};

let test_syntax = () => {
  let z = table();
  let ed = editor(z);
  let id = List.nth_exn(splice_ids(z), 3);
  check(
    string,
    "the cell's code",
    "4",
    text(SubEditor.syntax(sub(z, id), ed.syntax).segment),
  );
};

let test_owns_caret = () => {
  let z = table();
  let ids = splice_ids(z);
  let owns = (z, n) =>
    SubEditor.owns_caret(sub(z, List.nth_exn(ids, n)), z);
  check(bool, "outside, no cell", false, owns(z, 0));
  let z = into(z, 1, 1);
  check(bool, "its own cell", true, owns(z, 1));
  check(bool, "not another", false, owns(z, 0));
};

let test_frame_zipper = () => {
  let z = Test_Editing.perform(into(table(), 2, 1), [Insert("5")]);
  check(
    string,
    "the cell's own frame",
    "35",
    text(Zipper.unselect_and_zip(SubEditor.frame_zipper(z))),
  );
};

let test_reframe_action = () => {
  let z = table();
  let id = List.nth_exn(splice_ids(z), 0);
  let goal =
    Point.{
      row: 0,
      col: 1,
    };
  check(
    bool,
    "a point goes to the splice",
    true,
    Action.equal(
      SubEditor.reframe_action(sub(z, id), Move(Point(goal, None))),
      Move(SplicePoint(id, goal)),
    ),
  );
  check(
    bool,
    "a drag too",
    true,
    Action.equal(
      SubEditor.reframe_action(
        sub(z, id),
        Select(Resize(Point(goal, None))),
      ),
      Select(Resize(SplicePoint(id, goal))),
    ),
  );
  check(
    bool,
    "the rest as it is",
    true,
    Action.equal(
      SubEditor.reframe_action(sub(z, id), Insert("x")),
      Insert("x"),
    ),
  );
};

let tests = (
  "SubEditor",
  [
    test_case("a sub-editor for each cell", `Quick, test_mk),
    test_case("its syntax is the cell's", `Quick, test_syntax),
    test_case("it draws the caret in its cell only", `Quick, test_owns_caret),
    test_case("the caret's frame is the cell", `Quick, test_frame_zipper),
    test_case("a point in it is in the splice", `Quick, test_reframe_action),
  ],
);
