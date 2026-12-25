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
/* Built by the first test that needs them: a run of other suites must not
   pay for hundreds of thousands of pieces. */
let words = lazy(repeat(() => [tile(["a"]), space()]));
let lines = lazy(repeat(() => [linebreak(), space()]));
let definition = lazy([opening(["let", "=", "in"]), ...Lazy.force(words)]);
/* Definitions with neither `=` nor `in`, one on each line */
let unfinished =
  lazy(
    List.concat(
      List.init(n, ~f=_ =>
        [opening(["let", "=", "in"]), space(), tile(["a"]), linebreak()]
      ),
    )
  );

let safe = (name, f) =>
  Alcotest.test_case(name, `Quick, () =>
    switch (f()) {
    | () => ()
    | exception Stack_overflow => Alcotest.fail("stack overflow")
    }
  );
let on_each = (segs: list(Lazy.t(Segment.t)), f, ()) =>
  List.iter(~f=seg => ignore(f(Lazy.force(seg))), segs);

let remold_tests =
  List.map(
    ~f=
      sort =>
        safe(
          "remold at " ++ Sort.show(sort),
          on_each([words, lines, definition], Segment.remold(_, sort)),
        ),
    [Sort.Exp, Pat, Typ, TPat, Rul, Mod, Sig, MPat, Label, Drv(Exp)],
  );

let concave = Nib.Shape.(concave(), concave());

/* The same, as a list is pasted */
let numbers = count => List.init(count, ~f=string_of_int);
let row_of = (~sep, count) =>
  "[" ++ String.concat(~sep, numbers(count)) ++ "]";
let fast_parse = text =>
  switch (FastParse.parsed_of_text(~root=Exp, text)) {
  | Ok({ segment, _ }) => segment
  | Error(why) => Alcotest.fail("FastParse bailed: " ++ why)
  };
/* No message shows what differs: it would be as long as the list. */
let same_text = (msg, expected, actual) =>
  Alcotest.(check(bool))(msg, true, String.equal(expected, actual));
let same_segment = (msg, expected, actual) =>
  Alcotest.(check(bool))(msg, true, Segment.equal(expected, actual));

let tests = (
  "Long segments",
  remold_tests
  @ [
    safe(
      "remold a pattern and a type inside an expression",
      on_each(
        [
          lazy([tile(["a"]), tile([":"]), ...repeat(() => [tile(["B"])])]),
          lazy([opening(["fun", "->"]), ...Lazy.force(words)]),
        ],
        Segment.remold(_, Sort.Exp),
      ),
    ),
    safe(
      "remold labels, and a child with none",
      on_each(
        [
          lazy(repeat(() => [tile(["."]), tile(["a"])])),
          lazy(
            repeat(() =>
              [tile(["a"]), tile(["="]), tile(["b"]), tile([","])]
            )
            |> List.take(_, n)
          ),
          lazy([
            Piece.mk_tile(
              Form.classify_label(Exp, ["(", ")"]),
              [Lazy.force(words)],
            ),
          ]),
          lazy([tile(["a"]), ...repeat(() => [space(), space()])]),
        ],
        seg => {
          ignore(Segment.remold(seg, Sort.Typ));
          ignore(Segment.remold(seg, Sort.Pat));
          Segment.remold(seg, Sort.Exp);
        },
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
      on_each([lazy([linebreak(), ...Lazy.force(words)])], seg =>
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
          lazy(
            List.concat_map(Lazy.force(unfinished), ~f=p =>
              Piece.is_linebreak(p) ? [p, linebreak()] : [p]
            )
          ),
        ],
        CanonicalCompletion.partition_segment(_),
      ),
    ),
    safe("parse, keeping every token and gap", () => {
      let text = row_of(~sep=", ", n / 2);
      same_text("text", text, Printer.of_segment(fast_parse(text)));
    }),
    safe("format, and drop spaces at line ends", () => {
      let rows = String.concat(~sep=",\n  ", numbers(n / 2));
      let formatted = "[\n  " ++ rows ++ "\n]";
      let check_text = (msg, seg) =>
        same_text(msg, formatted, Printer.of_segment(seg));
      check_text(
        "formatted",
        PrettySegment.prettify(
          ~width=80,
          fast_parse(row_of(~sep=", ", n / 2)),
        ),
      );
      let trailing =
        "[  \n" ++ String.concat(~sep=",  \n", numbers(n / 2)) ++ " \n]";
      check_text(
        "re-indented",
        Indentation.reindent_segment(fast_parse(trailing)),
      );
    }),
    safe("reassemble sibling lists", () =>
      switch (fast_parse("[" ++ row_of(~sep="], [", n / 2) ++ "]")) {
      | [Tile({ children: [items], _ })] =>
        let shards =
          List.concat_map(items, ~f=(p: Piece.t) =>
            switch (p) {
            | Tile(t) => Tile.disassemble(t)
            | Grout(_)
            | Secondary(_)
            | Projector(_) => [p]
            }
          );
        same_segment("as before", items, Segment.reassemble(shards));
      | _ => Alcotest.fail("expected nested lists")
      }
    ),
    safe("print the caret in the last of many rows", () => {
      let caret: (string, Util.Point.t) = (
        "|",
        {
          row: n / 2,
          col: 1,
        },
      );
      same_text(
        "text",
        Printer.of_segment(Lazy.force(lines)) ++ "|",
        Printer.of_segment(~caret=Some(caret), Lazy.force(lines)),
      );
    }),
    safe("normalize spaces", () => {
      let seg = fast_parse(row_of(~sep=", ", n / 2));
      same_segment("already spaced", seg, SpaceNormalize.go(seg));
    }),
    safe("triples of a long chain", () =>
      ignore(
        Util.Aba.aba_triples(
          Util.Aba.mk(List.init(n + 1, ~f=Fn.id), List.init(n, ~f=Fn.id)),
        ),
      )
    ),
  ],
);
