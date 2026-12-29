open Haz3lcore;
open Outline;

let rec flatten = (rows: t) =>
  List.concat_map(rows, ~f=r => [r, ...flatten(r.children)]);

let rec show = (rows: t) =>
  String.concat(
    ~sep=", ",
    List.map(rows, ~f=e =>
      e.label
      ++ (List.is_empty(e.children) ? "" : " [" ++ show(e.children) ++ "]")
    ),
  );

let seg = (~root=Sort.Exp, s) =>
  switch (Parser.to_segment(~root, s)) {
  | None => Alcotest.fail("could not read " ++ s)
  | Some(seg) => seg
  };

let text = seg => Printer.of_segment(~holes="?", ~refractors=[], seg);

/* Jumping from a row reaches its own written piece and marks that row. */
let reachable = (program, paths, r: entry) =>
  switch (Move.jump_to_tile(Zipper.unzip(program), r.id)) {
  | Some(z) =>
    let marked = List.last(EntryPath.at_caret(~jumped=r.id, paths, z));
    let (left, right) = Zipper.generalized_neighbors(z);
    List.exists(
      [left, right],
      ~f=Option.exists(~f=p => Id.equal(Piece.id(p), r.id)),
    )
    && Option.exists(marked, ~f=m => Id.equal(m.id, r.id));
  | None => false
  };

let check_jumps = (program, paths, rows) =>
  List.iter(flatten(rows), ~f=row =>
    if (!reachable(program, paths, row)) {
      QCheck.Test.fail_reportf(
        "jump to %s in %s\n%s",
        row.label,
        show(rows),
        text(program),
      );
    }
  );
