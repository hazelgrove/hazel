open Haz3lcore;

/* A paste can make a segment of tens of thousands of pieces, and a browser's
   stack has room for a few thousand frames. So no function that a paste goes
   through may recurse along a segment. The tests run with eight times that
   stack (run_node.sh), and the segments here are longer accordingly: on them
   a frame for each piece overflows, which may also end the process, where the
   system's own limit is no higher. */
let n = 100_000;

let tile = (~sort=Sort.Exp, label) =>
  Piece.mk_tile(Form.classify_label(sort, label), []);
/* The first tile of a form, waiting for the rest of it */
let opening = label => {
  let (form, sort) = Form.classify_label(Sort.Exp, label);
  Piece.Tile(Tile.split_shards(Id.mk(), form, sort, [0]) |> List.hd_exn);
};
let space = () => Piece.Secondary(Secondary.mk_space(Id.mk()));
let linebreak = () => Piece.mk_secondary(Id.mk(), Token.linebreak);

let repeat = (mk: unit => Segment.t): Segment.t =>
  List.concat(List.init(n / 2, ~f=_ => mk()));
let words = repeat(() => [tile(["a"]), space()]);
let lines = repeat(() => [linebreak(), space()]);
let definition = [opening(["let", "=", "in"]), ...words];
/* Definitions with neither `=` nor `in`, one on each line */
let unfinished =
  List.concat(
    List.init(n, ~f=_ =>
      [opening(["let", "=", "in"]), space(), tile(["a"]), linebreak()]
    ),
  );

let safe = (name, f) =>
  Alcotest.test_case(name, `Quick, () =>
    switch (f()) {
    | () => ()
    | exception Stack_overflow => Alcotest.fail("stack overflow")
    }
  );
let on_each = (segs, f, ()) => List.iter(~f=seg => ignore(f(seg)), segs);

let remold_tests =
  List.map(
    ~f=
      sort =>
        safe(
          "remold at " ++ Sort.show(sort),
          on_each([words, lines, definition], Segment.remold(_, sort)),
        ),
    [Sort.Exp, Pat, Typ, TPat, Rul, Mod, Sig, MPat, Drv(Exp)],
  );

let concave = Nib.Shape.(concave(), concave());

let tests = (
  "Long segments",
  remold_tests
  @ [
    safe(
      "remold a pattern and a type inside an expression",
      on_each(
        [
          [tile(["a"]), tile([":"]), ...repeat(() => [tile(["B"])])],
          [opening(["fun", "->"]), ...words],
        ],
        Segment.remold(_, Sort.Exp),
      ),
    ),
    safe("regrout", on_each([words, lines], Segment.regrout(concave))),
    safe(
      "reassemble and rescan",
      on_each(
        [words, definition],
        seg => {
          ignore(Segment.reassemble(seg));
          Segment.rescan(seg);
        },
      ),
    ),
    Alcotest.test_case(
      "rescan on many unfinished definitions",
      `Quick,
      () => {
        let seg = List.take(unfinished, 4 * 5_000);
        let t0 = Stdlib.Sys.time();
        let out = Segment.rescan(seg);
        let dt = Stdlib.Sys.time() -. t0;
        Alcotest.(check(int))(
          "same piece count",
          List.length(seg),
          List.length(out),
        );
        Alcotest.(check(bool))(
          Printf.sprintf("took %.2f s", dt),
          true,
          Float.(dt < 0.5),
        );
      },
    ),
    Alcotest.test_case(
      "reassemble on many unfinished definitions",
      `Quick,
      () => {
        let seg = List.take(unfinished, 4 * 2_000);
        let t0 = Stdlib.Sys.time();
        let out = Segment.reassemble(seg);
        let rs =
          Relatives.reassemble({
            siblings: ([], seg),
            ancestors: [],
          });
        let dt = Stdlib.Sys.time() -. t0;
        Alcotest.(check(int))(
          "same piece count",
          List.length(seg),
          List.length(out),
        );
        Alcotest.(check(int))(
          "same relatives piece count",
          List.length(seg),
          List.length(snd(rs.siblings)),
        );
        Alcotest.(check(bool))(
          Printf.sprintf("took %.2f s", dt),
          true,
          Float.(dt < 0.5),
        );
        switch (
          Relatives.reassemble({
            siblings: ([], unfinished),
            ancestors: [],
          })
        ) {
        | _ => ()
        | exception Stack_overflow => Alcotest.fail("stack overflow")
        };
      },
    ),
    safe(
      "siblings",
      on_each(
        [words, lines],
        seg => {
          let (l, r) = List.split_n(seg, n / 2);
          ignore(Siblings.remold((l, r), Sort.Exp));
          Siblings.shapes((l, r));
        },
      ),
    ),
    safe(
      "re-indent a new line, as after a paste",
      on_each([[linebreak(), ...words]], seg =>
        LocalReformat.go_region(
          ~before_pieces=Some(Id.Map.empty),
          Zipper.unzip(seg),
        )
      ),
    ),
    safe(
      "partition unfinished lines, with and without blank lines between",
      on_each(
        [
          unfinished,
          List.concat_map(unfinished, ~f=p =>
            Piece.is_linebreak(p) ? [p, linebreak()] : [p]
          ),
        ],
        CanonicalCompletion.partition_segment(_),
      ),
    ),
    safe("triples of a long chain", () =>
      ignore(
        Util.Aba.aba_triples(
          Util.Aba.mk(List.init(n + 1, ~f=Fn.id), List.init(n, ~f=Fn.id)),
        ),
      )
    ),
  ],
);
