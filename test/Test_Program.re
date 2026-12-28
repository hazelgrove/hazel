open Haz3lcore;
module F = Test_RoundtripFuzz;
module Broken = Test_CompletionLaw.Broken;

let check = (z, program) => {
  let source = Zipper.zip(z);
  let copies =
    List.concat(
      List.mapi(
        Program.cells(program),
        ~f=(i, c) => {
          let first = i == 0;
          let local = Program.for_editor(~first, c);
          if (!Poly.equal(local.refractors, z.refractors)) {
            QCheck.Test.fail_report("probes differ in a copy");
          };
          Zipper.zip(Program.from_editor(~first, c, local).zipper);
        },
      ),
    );
  if (!Segment.same_pieces(source, copies)) {
    QCheck.Test.fail_report(
      "lost or repeated pieces in " ++ Printer.of_segment(source),
    );
  };
  /* Rejoining alone can hide a caret left outside its cell. */
  switch (z.caret, Program.active(program)) {
  | (Inner(_), Some(cell))
      when
        !
          Option.equal(
            String.equal,
            Zipper.caret_token(z),
            Zipper.caret_token(cell.zipper),
          ) =>
    QCheck.Test.fail_report(
      "caret token outside the active cell in " ++ Printer.of_segment(source),
    )
  | _ => ()
  };
  if (!Poly.equal(z, Program.join(program))) {
    QCheck.Test.fail_report(
      "changed caret or pieces in " ++ Printer.of_segment(source),
    );
  };
};

let partition =
  Test_CompletionLaw.holds(
    ~quick=1,
    ~count=120,
    ~differs=
      (~root, seed) => {
        let (tokens, gone) = Broken.source(~root, seed);
        List.iter(
          [
            Test_CompletionLaw.typed(
              ~root,
              Broken.text(~without=gone, tokens),
            ),
            Broken.deleted(~root, tokens, gone),
          ],
          ~f=seg => {
            let z = F.position(Zipper.unzip(seg), seed mod 18);
            check(z, Program.divide(~root, Program.whole(z)));
          },
        );
        None;
      },
    "a cut owns each piece once, even with missing delimiters",
  );

/* The outside text is fixed before applying the key. Recutting afterwards
   can give the edited definition a different set of neighbours. A deletion
   past the edge and edits of an indicated term (projection, completion)
   can intentionally reach outside this selection. */
let outside = (p, cell: Program.cell, a: Action.t, result) => {
  let can_delete = d =>
    !Selection.is_empty(cell.zipper.selection)
    || Option.is_some(Move.by_char(d, cell.zipper));
  let local =
    switch (a) {
    | Insert(_)
    | Paste(_) => true
    /* Perform treats Cut without a selection as Backspace. */
    | Cut => can_delete(Left)
    | Destruct(Local(d, ByChar)) => can_delete(d)
    /* Only direct text edits with a local range have this property. */
    | _ => false
    };
  if (local) {
    let (before, rest) =
      List.split_while(Program.cells(p), ~f=c => !Id.equal(c.id, cell.id));
    let text = Printer.of_segment(~holes="", ~concave_holes="");
    let print = cs =>
      text(
        List.concat_map(cs, ~f=(c: Program.cell) => Zipper.zip(c.zipper)),
      );
    let prefix = print(before);
    let suffix = print(List.tl_exn(rest));
    let edited = text(Zipper.zip(Program.join(result)));
    if (String.length(edited) < String.length(prefix)
        + String.length(suffix)
        || !String.is_prefix(edited, ~prefix)
        || !String.is_suffix(edited, ~suffix)) {
      QCheck.Test.fail_reportf(
        "%s changed outside [%s] [%s] [%s] to [%s]",
        Action.show(a),
        prefix,
        text(Zipper.zip(cell.zipper)),
        suffix,
        edited,
      );
    };
  };
};

let editing =
  QuickAndSlow.law(
    ~quick=1,
    ~count=300,
    "cell edits commute with join",
    QCheck.(pair(bool, F.edits_of(F.item_programs(~root=Exp)))),
    ((mod_root, (start, left, ns))) => {
      let root = mod_root ? Sort.Mod : Exp;
      let programs = F.item_programs(~root);
      let src = programs[start mod Array.length(programs)];
      let z = F.position(F.load(~root, src), left);
      let rec steps = (z, p, actions) => {
        check(z, p);
        switch (actions, Program.active(p)) {
        | ([], _) => ()
        | ([_, ..._], None) => QCheck.Test.fail_report("no active cell")
        | ([a, ...rest], Some(cell)) =>
          if (!Sort.equal(cell.root, root)) {
            QCheck.Test.fail_report("wrong cell root");
          };
          /* Compare the input to the whole edit exactly, then run it once:
             two executions would give the inserted pieces unrelated ids. */
          let expected = ref(None);
          let next =
            Program.edit(
              cell,
              joined => {
                if (!Poly.equal(z, joined)) {
                  QCheck.Test.fail_report("different edit site");
                };
                let result = F.apply_at(~root, joined, a);
                expected := Some(result);
                result;
              },
              p,
            );
          outside(p, cell, a, next);
          steps(Option.value_exn(expected^), next, rest);
        };
      };
      steps(
        z,
        Program.divide(~root, Program.whole(z)),
        List.concat_map(ns, ~f=F.wide_edit),
      );
      true;
    },
  );

/* Edit a different copy from the active one, against a whole editor
   positioned independently by line and column. */
let elsewhere =
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    "typing in another cell changes that definition alone",
    QCheck.(quad(bool, int_bound(8), int_bound(8), int_bound(9))),
    ((mod_root, above, below, digit)) => {
      let root = mod_root ? Sort.Mod : Exp;
      let sep = mod_root ? ";\n" : " in\n";
      let line = i => "let x" ++ Int.to_string(i) ++ " = 1" ++ sep;
      let index = above + 1;
      let source =
        String.concat(List.init(index + below + 1, ~f=line)) ++ "0";
      let initial = Zipper.unzip(CorpusUtil.seg_of(~root, source));
      let p = Program.divide(~root, Program.whole(initial));
      let c = List.nth_exn(Program.cells(p), index);
      let point = row =>
        Action.Move(
          Point(
            {
              row,
              col: 10,
            },
            None,
          ),
        );
      let local = Zipper.caret_to_start(Program.for_editor(~first=false, c));
      let measured = CachedSyntax.init(~root=c.root, local).measured;
      let local =
        Option.value_exn(
          Move.to_point(
            ~measured,
            ~goal={
              row: 0,
              col: 10,
            },
            local,
          ),
        );
      let action = Action.Insert(Int.to_string(digit));
      let next =
        Program.edit(
          Program.from_editor(~first=false, c, local),
          z => F.apply_at(~root, z, action),
          p,
        );
      let expected =
        F.apply_at(~root, F.apply_at(~root, initial, point(index)), action);
      let text = z => Printer.of_segment(Zipper.zip(z));
      check(initial, p);
      String.equal(text(Program.join(next)), text(expected))
      && !String.equal(text(expected), text(initial));
    },
  );

/* The selection must join exactly the cells containing selected
   pieces. Read their ids before selecting, including nested pieces. */
let selected_cells = (~root, before, z: Zipper.t) => {
  let cut = Program.divide(~root, Program.whole(z));
  check(z, cut);
  let selected = Id.Set.of_list(Segment.ids(z.selection.content));
  let reached =
    List.filter(before, ~f=(c: Program.cell) =>
      List.exists(
        Segment.ids(Zipper.zip(c.zipper)),
        ~f=Id.Set.mem(selected),
      )
    );
  let pieces = cs =>
    List.concat_map(cs, ~f=(c: Program.cell) =>
      Zipper.unselect_and_zip(c.zipper)
    );
  let same =
    !List.is_empty(reached)
    && Segment.same_pieces(
         pieces(reached),
         pieces(Option.to_list(Program.active(cut))),
       );
  if (!same) {
    QCheck.Test.fail_reportf(
      "selection %s reached %d cells: expected [%s], got [%s]",
      Test_Editing.printer(z),
      List.length(reached),
      Printer.of_segment(pieces(reached)),
      Printer.of_segment(pieces(Option.to_list(Program.active(cut)))),
    );
  };
  List.length(reached);
};

/* Growing in either direction, by piece or by character, reaches
   the same original cells as the written selection. */
let selecting = {
  let joined = QuickAndSlow.aim(~minimum=1, "multi-cell selections");
  let nonempty = QuickAndSlow.aim(~minimum=1, "nonempty selections");
  QuickAndSlow.law(
    ~aims=[joined, nonempty],
    /* Four selections per starting position, twenty in quick. */
    ~quick=5,
    ~count=300,
    "a selection joins exactly the definitions it reaches",
    QCheck.(quad(bool, int_bound(100), int_bound(24), int_range(1, 24))),
    ((mod_root, start, left, n)) => {
      let root = mod_root ? Sort.Mod : Exp;
      let programs = F.item_programs(~root);
      let src = programs[start mod Array.length(programs)];
      let seg = CorpusUtil.seg_of(~root, src);
      let initial = F.position(Zipper.unzip(seg), left);
      let before =
        Program.cells(Program.divide(~root, Program.whole(initial)));
      let rec grow = (select, z, n) =>
        switch (n == 0 ? None : select(z)) {
        | None => z
        | Some(z) => grow(select, z, n - 1)
        };
      List.iter([Util.Direction.Left, Right], ~f=d =>
        List.iter(
          [Zipper.select(d), Select.local_by_char(d)],
          ~f=select => {
            let z = grow(select, initial, n);
            if (Selection.is_empty(z.selection)) {
              check(z, Program.divide(~root, Program.whole(z)));
            } else {
              QuickAndSlow.reach(nonempty);
              if (selected_cells(~root, before, z) > 1) {
                QuickAndSlow.reach(joined);
              };
            };
          },
        )
      );
      true;
    },
  );
};

/* [join] gives the same program whichever cell has the caret, so the laws
   above say nothing about which one it is. */
let at_boundary = () => {
  let seg = CorpusUtil.seg_of("let a = 1 in\nlet b = 2 in\na + b");
  let ids = z =>
    List.map(
      Program.cells(Program.divide(~root=Exp, Program.whole(z))), ~f=c =>
      c.id
    );
  let (first, second) =
    switch (ids(Zipper.unzip(seg))) {
    | [first, second, _] => (first, second)
    | cells =>
      Alcotest.failf("expected three cells, got %d", List.length(cells))
    };
  /* after the first definition's "in" */
  let z = Zipper.add_manual(first, Probe, Zipper.unzip(seg));
  let z =
    switch (Move.jump_to_side_of_id(Right, z, first)) {
    | Some(z) => z
    | None => Alcotest.fail("no such definition")
    };
  let active = (~prefer=?, ()) =>
    Option.map(
      Program.active(Program.divide(~root=Exp, ~prefer?, Program.whole(z))),
      ~f=c =>
      Id.to_string(c.id)
    );
  let owner = Alcotest.(check(option(string)));
  owner("the cell before", Some(Id.to_string(first)), active());
  owner(
    "the cell asked for",
    Some(Id.to_string(second)),
    active(~prefer=second, ()),
  );
  let p = Program.divide(~root=Exp, Program.whole(z));
  List.iter(Program.cells(p), ~f=c =>
    Alcotest.(check(bool))(
      "an edit in any cell keeps the probes",
      true,
      Poly.equal(
        Option.map(Program.place(c, p), ~f=z => z.refractors),
        Some(z.refractors),
      ),
    )
  );
};
let boundary = [
  Alcotest.test_case("two member cells across a missing separator", `Quick, () =>
    Array.iter(
      F.member_boundaries,
      ~f=gap => {
        let src = "let x = 1" ++ gap ++ "let y = x";
        let z = Zipper.unzip(Test_CompletionLaw.typed(~root=Mod, src));
        let p = Program.divide(~root=Mod, Program.whole(z));
        check(z, p);
        Alcotest.(check(int))(src, 2, List.length(Program.cells(p)));
      },
    )
  ),
  Alcotest.test_case(
    "the caret between two cells, and probes in every cell",
    `Quick,
    at_boundary,
  ),
];

let tests = (
  "Program cells",
  partition @ selecting @ boundary @ editing @ elsewhere,
);
