open Haz3lcore;
module F = Test_RoundtripFuzz;
module Broken = Test_CompletionLaw.Broken;

let check = (z, program) => {
  let source = Zipper.zip(z);
  let copies =
    List.concat_map(Program.cells(program), ~f=c =>
      Zipper.zip(
        Program.from_editor({
          ...c,
          zipper: Program.for_editor(c),
        }).
          zipper,
      )
    );
  if (!Segment.same_pieces(source, copies)) {
    QCheck.Test.fail_report(
      "lost or repeated pieces in " ++ Printer.of_segment(source),
    );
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

let expressions = F.item_programs(~root=Exp);
let members = F.item_programs(~root=Mod);
let editing =
  QuickAndSlow.law(
    ~quick=1,
    ~count=300,
    "cell edits commute with join, and undo restores each zipper",
    F.edits_of(expressions),
    ((start, left, ns)) => {
      List.iter(
        [(Sort.Exp, expressions), (Mod, members)],
        ~f=((root, programs)) => {
          let z =
            F.position(
              CorpusUtil.seg_of(~root, programs[start]) |> Zipper.unzip,
              left,
            );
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
              steps(Option.value_exn(expected^), next, rest);
              check(z, p);
            };
          };
          steps(
            z,
            Program.divide(~root, Program.whole(z)),
            List.concat_map(ns, ~f=F.wide_edit),
          );
        },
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
    QCheck.(triple(int_bound(8), int_bound(8), int_bound(9))),
    ((above, below, digit)) => {
      let line = i => "let x" ++ Int.to_string(i) ++ " = 1 in\n";
      let index = above + 1;
      let source =
        String.concat(List.init(index + below + 1, ~f=line)) ++ "0";
      let initial = Zipper.unzip(CorpusUtil.seg_of(source));
      let p = Program.divide(~root=Exp, Program.whole(initial));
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
      let local = Zipper.caret_to_start(Program.for_editor(c));
      let measured = CachedSyntax.init(~root=c.root, local).measured;
      let local =
        Option.value_exn(
          Move.to_point(
            ~measured,
            ~goal={
              row: 1,
              col: 10,
            },
            local,
          ),
        );
      let action = Action.Insert(Int.to_string(digit));
      let next =
        Program.edit(
          Program.from_editor({
            ...c,
            zipper: local,
          }),
          z => F.apply(z, action),
          p,
        );
      let expected = F.apply(F.apply(initial, point(index)), action);
      let text = z => Printer.of_segment(Zipper.zip(z));
      check(initial, p);
      String.equal(text(Program.join(next)), text(expected))
      && !String.equal(text(expected), text(initial));
    },
  );
let tests = ("Program cells", partition @ editing @ elsewhere);
