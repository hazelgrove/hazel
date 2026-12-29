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

let repeat = (~count=n / 2, mk: unit => Segment.t): Segment.t =>
  List.concat(List.init(count, ~f=_ => mk()));
/* Built by the first test that needs them: a run of other suites must not
   pay for hundreds of thousands of pieces. */
let names = count => repeat(~count, () => [tile(["a"]), space()]);
let words = lazy(names(n / 2));
let lines = lazy(repeat(() => [linebreak(), space()]));
let definition = lazy([opening(["let", "=", "in"]), ...Lazy.force(words)]);
/* Definitions with neither `=` nor `in`, one on each line */
let open_definitions = count =>
  repeat(~count, () =>
    [opening(["let", "=", "in"]), space(), tile(["a"]), linebreak()]
  );
let unfinished_lines = count => lazy(open_definitions(count));
let unfinished = unfinished_lines(n);

let safe = (~speed=`Quick, name, f) => Alcotest.test_case(name, speed, f);
let on_each = (segs: list(Lazy.t(Segment.t)), f, ()) =>
  List.iter(~f=seg => f(Lazy.force(seg)), segs);

/* On these unjoined tokens no delimiter changes owner. Preserve the
   spelling and the order of every id, including spaces and children. */
let preserved = (before, after) => {
  let text = Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);
  Alcotest.(check(bool))(
    "the same ids in order",
    true,
    List.equal(Id.equal, Segment.ids(before), Segment.ids(after)),
  );
  Alcotest.(check(string))("the same text", text(before), text(after));
};

let remold = (sort, seg) => preserved(seg, Segment.remold(seg, sort));

/* Each incomplete let starts a new part and is its sole open form. */
let partition = (count, seg) => {
  let parts = CanonicalCompletion.partition_segment(seg);
  preserved(seg, List.concat_map(parts, ~f=fst));
  let opens =
    List.filter_map(seg, ~f=p =>
      Piece.is_tile(p) |> Option.filter(~f=t => !Tile.is_complete(t))
    );
  let found = List.concat_map(parts, ~f=snd);
  Alcotest.(check(bool))(
    "each let in its own part",
    true,
    List.length(found) == count
    && List.for_all(parts, ~f=part => List.length(snd(part)) <= 1),
  );
  Alcotest.(check(bool))(
    "all and only the open forms in order",
    true,
    List.equal(
      (a: Tile.t, b: Tile.t) => Id.equal(a.id, b.id),
      opens,
      found,
    ),
  );
};

let remold_tests =
  List.map(
    ~f=
      sort =>
        safe(
          "remold at " ++ Sort.show(sort),
          on_each([words, lines, definition], remold(sort)),
        ),
    [Sort.Exp, Pat, Typ, TPat, Rul, Mod, Sig, MPat, Label, Drv(Exp)],
  );

let remold_labels = {
  let labels = [
    lazy(repeat(() => [tile(["."]), tile(["a"])])),
    lazy(
      repeat(() => [tile(["a"]), tile(["="]), tile(["b"]), tile([","])])
      |> List.take(_, n)
    ),
    lazy([
      Piece.mk_tile(
        Form.classify_label(Exp, ["(", ")"]),
        [Lazy.force(words)],
      ),
    ]),
    lazy([tile(["a"]), ...repeat(() => [space(), space()])]),
  ];
  List.map([Sort.Typ, Pat, Exp], ~f=sort =>
    safe(
      "remold labels and a child with none at " ++ Sort.show(sort),
      on_each(labels, remold(sort)),
    )
  );
};

let partitions = (speed, count, lines) =>
  safe(
    ~speed,
    Printf.sprintf(
      "partition %d unfinished lines, also with blank lines",
      count,
    ),
    on_each(
      [
        lines,
        lazy(
          List.concat_map(Lazy.force(lines), ~f=p =>
            Piece.is_linebreak(p) ? [p, linebreak()] : [p]
          )
        ),
      ],
      partition(count),
    ),
  );

let read_after_an_edit = count => {
  let a_let = () => [
    Piece.mk_tile(
      Form.classify_label(Exp, ["let", "=", "in"]),
      [
        [space(), tile(~sort=Pat, ["a"]), space()],
        [space(), tile(["1"]), space()],
      ],
    ),
    space(),
  ];
  let half = count / 2;
  List.iter(
    [
      names(half),
      [
        tile(["-"]),
        ...repeat(~count=half, () => [tile([","]), tile(["-"])]),
      ],
      repeat(~count=half, a_let) @ [tile(["a"])],
      open_definitions(count),
    ],
    ~f=seg => {
      ignore(Reassociate.read(~root=Exp, seg));
      ignore(
        Reassociate.go(
          ~was=seg @ [tile(["+"])],
          ~join=true,
          ~root=Exp,
          Zipper.unzip(seg),
        ),
      );
    },
  );
};

let concave = Nib.Shape.(concave(), concave());

let tests = (
  "Long segments",
  remold_tests
  @ remold_labels
  @ [
    safe(
      "remold a pattern and a type inside an expression",
      on_each(
        [
          lazy([tile(["a"]), tile([":"]), ...repeat(() => [tile(["B"])])]),
          lazy([opening(["fun", "->"]), ...Lazy.force(words)]),
        ],
        remold(Sort.Exp),
      ),
    ),
    safe(
      "regrout",
      on_each(
        [words, lines],
        seg => {
          let filled = Segment.regrout(concave, seg);
          preserved(seg, List.filter(filled, ~f=p => !Piece.is_grout(p)));
          /* Adjacent words need one operator each. Whitespace alone
             needs a single operand in the empty expression. */
          let expected =
            Piece.is_linebreak(List.hd_exn(seg)) ? 1 : n / 2 - 1;
          Alcotest.(check(int))(
            "one hole per gap",
            expected,
            List.length(Segment.holes(filled)),
          );
          Alcotest.(check(bool))(
            "stable after filling",
            true,
            List.equal(
              Piece.equal,
              filled,
              Segment.regrout(concave, filled),
            ),
          );
        },
      ),
    ),
    safe(
      "reassemble and rescan",
      on_each(
        [words, definition],
        seg => {
          preserved(seg, Segment.reassemble(seg));
          preserved(seg, Segment.rescan(seg));
        },
      ),
    ),
    safe(
      ~speed=`Slow,
      "put unfinished forms together",
      () => {
        let seg = Lazy.force(unfinished);
        let result =
          Relatives.reassemble({
            siblings: ([], seg),
            ancestors: [],
          });
        preserved(seg, Relatives.zip(result));
      },
    ),
    safe(
      ~speed=`Slow,
      "rescan unfinished forms",
      on_each([unfinished], seg => preserved(seg, Segment.rescan(seg))),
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
          let (l2, r2) = Siblings.remold((l, r), Sort.Exp);
          preserved(l, l2);
          preserved(r, r2);
          let shape =
            Alcotest.testable(
              Fmt.of_to_string(Nib.Shape.show),
              Nib.Shape.equal,
            );
          let expected =
            Piece.is_linebreak(List.hd_exn(seg))
              ? concave : Nib.Shape.(Convex, Convex);
          Alcotest.(check(pair(shape, shape)))(
            "the two ends",
            expected,
            Siblings.shapes((l, r)),
          );
        },
      ),
    ),
    safe("re-indent a new line, as after a paste", () => {
      let newline = linebreak();
      let tail = Lazy.force(words);
      let seg = [newline, space(), space(), ...tail];
      let after =
        LocalReformat.go_region(
          ~before_pieces=Some(Id.Map.empty),
          Zipper.unzip(seg),
        );
      preserved([newline, ...tail], Zipper.zip(after));
    }),
    partitions(`Quick, 1250, unfinished_lines(1250)),
    partitions(`Slow, n, unfinished),
    /* No sort has a form for `!!!`, so what was before it says the sort. */
    safe(
      "the sort at the caret, after unknown operators",
      on_each(
        [lazy(repeat(() => [tile(["!!!"]), space()]))],
        seg => {
          let sort_in = root =>
            Relatives.sort(
              ~root,
              {
                siblings: (seg, []),
                ancestors: [],
              },
            );
          Alcotest.(check(bool))(
            "in a module and in a type",
            true,
            Sort.equal(sort_in(Mod), Exp) && Sort.equal(sort_in(Typ), Typ),
          );
        },
      ),
    ),
    safe(
      "space the tokens of a list",
      on_each(
        [
          words,
          lazy(repeat(() => [tile([","]), tile(["-2"])])),
          lazy(repeat(() => [space(), space()])),
        ],
        seg => {
          ignore(SpaceNormalize.go(seg));
          ignore(SpaceNormalize.go(~canonicalize=true, seg));
        },
      ),
    ),
    /* `{` with definitions in it, and a `:` typed before: a signature's. */
    safe(
      ~speed=`Slow,
      "read definitions again as a signature's",
      () => {
        let definition =
          Piece.mk_tile(
            Form.classify_label(Mod, ["let", "="]),
            [[tile(~sort=Pat, ["a"])]],
          );
        let braces =
          Piece.mk_tile(
            Form.classify_label(Exp, ["{", "}"]),
            [List.init(n, ~f=_ => definition)],
          );
        let (a, colon) = (tile(["a"]), tile([":"]));
        let (_, read_again) =
          Segment.settle_reading(
            ~was=[a, braces],
            [a, colon, braces],
            Sort.Exp,
          );
        Alcotest.(check(bool))("read again", true, read_again);
      },
    ),
    /* The short ones show that they are read, the long ones that a stack is
       enough. That the work is linear, bench/scaling checks. */
    safe("read a whole text after an edit", () => read_after_an_edit(200)),
    safe(~speed=`Slow, "read a long text after an edit", () =>
      read_after_an_edit(n)
    ),
    safe("triples of a long chain", () => {
      let triples =
        Util.Aba.aba_triples(
          Util.Aba.mk(List.init(n + 1, ~f=Fn.id), List.init(n, ~f=Fn.id)),
        );
      Alcotest.(check(int))("one triple per gap", n, List.length(triples));
      List.iteri(triples, ~f=(i, (a, b, c)) =>
        if (a != i || b != i || c != i + 1) {
          Alcotest.failf("out of order at gap %d", i);
        }
      );
    }),
  ],
);
