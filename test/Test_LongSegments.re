open Haz3lcore;

/* A paste can make a segment of tens of thousands of pieces, and a browser's
   stack has room for a few thousand frames. So no function that a paste goes
   through may recurse along a segment.
   Run these in small_stack: padding the stack with apply here also counted
   Alcotest's frames, one group for every preceding case in the suite. */
let n = 12_500;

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

let safe = (~speed_level=`Quick, name, f) =>
  Alcotest.test_case(name, speed_level, f);
let on_each = (segs: list(Lazy.t(Segment.t)), f, ()) =>
  List.iter(~f=seg => ignore(f(Lazy.force(seg))), segs);

let remold_tests =
  List.map(
    ~f=
      sort =>
        safe(
          "remold at " ++ Sort.show(sort),
          on_each(
            [words, lines, definition],
            Segment.remold(~owed=[], _, sort),
          ),
        ),
    [Sort.Exp, Pat, Typ, TPat, Rul, Mod, Sig, MPat, Label, Drv(Exp)],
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
          lazy([tile(["a"]), tile([":"]), ...repeat(() => [tile(["B"])])]),
          lazy([opening(["fun", "->"]), ...Lazy.force(words)]),
        ],
        Segment.remold(~owed=[], _, Sort.Exp),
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
          ignore(Segment.remold(~owed=[], seg, Sort.Typ));
          ignore(Segment.remold(~owed=[], seg, Sort.Pat));
          Segment.remold(~owed=[], seg, Sort.Exp);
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
    safe(~speed_level=`Slow, "put unfinished forms together", () =>
      ignore(
        Relatives.reassemble({
          siblings: ([], Lazy.force(unfinished)),
          ancestors: [],
        }),
      )
    ),
    safe(
      ~speed_level=`Slow,
      "rescan unfinished forms",
      on_each([unfinished], Segment.rescan),
    ),
    Alcotest.test_case(
      "a form takes each delimiter once",
      `Quick,
      () => {
        let (form, sort) =
          Form.classify_label(Sort.Exp, ["let", "=", "in"]);
        let own =
          Tile.split_shards(Id.mk(), form, sort, [0, 1])
          |> List.map(~f=Tile.to_piece);
        let seg = own @ [tile(["in"]), tile(["in"])];
        let taken =
          List.count(Segment.rescan(seg), ~f=p =>
            Id.equal(Piece.id(p), Piece.id(List.hd_exn(own)))
          );
        Alcotest.(check(int))("its delimiters", 3, taken);
      },
    ),
    safe(
      "siblings",
      on_each(
        [words, lines],
        seg => {
          let (l, r) = List.split_n(seg, n / 2);
          ignore(Siblings.remold(~owed=[], (l, r), Sort.Exp));
          Siblings.shapes((l, r));
        },
      ),
    ),
    safe(
      "re-indent a new line, as after a paste",
      on_each([lazy([linebreak(), ...Lazy.force(words)])], seg =>
        LocalReformat.go_region(
          ~root=Exp,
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
    safe("triples of a long chain", () =>
      ignore(
        Util.Aba.aba_triples(
          Util.Aba.mk(List.init(n + 1, ~f=Fn.id), List.init(n, ~f=Fn.id)),
        ),
      )
    ),
  ],
);
